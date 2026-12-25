(* Addresses are raw: 4 or 16 bytes. *)
open Sys_

let ip_string ip =
  if String.length ip = 4
  then Printf.sprintf "%d.%d.%d.%d" (Char.code ip.[0]) (Char.code ip.[1]) (Char.code ip.[2]) (Char.code ip.[3])
  else
    String.concat ":"
      (List.init 8 (fun i -> Printf.sprintf "%x" (String.get_uint16_be ip (2 * i))))
;;

let sockaddr ip port = Unix.ADDR_INET (Unix.inet_addr_of_string (ip_string ip), port)

(* the inverse, for addresses the system gives us *)
let raw_ip a =
  let s = Unix.string_of_inet_addr a in
  let v4 s =
    match List.map int_of_string_opt (String.split_on_char '.' s) with
    | [ Some a; Some b; Some c; Some d ] ->
      let ch n = Char.chr (n land 255) in
      Some (Printf.sprintf "%c%c%c%c" (ch a) (ch b) (ch c) (ch d))
    | _ -> None
  in
  match v4 s with
  | Some r -> r
  | None ->
    let s = match String.index_opt s '%' with Some i -> String.sub s 0 i | None -> s in
    let words part =
      if part = "" then []
      else
        List.concat_map
          (fun w ->
            match v4 w with
            | Some r -> [ String.get_uint16_be r 0; String.get_uint16_be r 2 ]
            | None -> [ Option.value (int_of_string_opt ("0x" ^ w)) ~default:0 ])
          (String.split_on_char ':' part)
    in
    let rec split i =
      if i + 1 >= String.length s then None
      else if s.[i] = ':' && s.[i + 1] = ':' then Some i
      else split (i + 1)
    in
    let all =
      match split 0 with
      | None -> words s
      | Some i ->
        let a = words (String.sub s 0 i) in
        let b = words (String.sub s (i + 2) (String.length s - i - 2)) in
        a @ List.init (max 0 (8 - List.length a - List.length b)) (fun _ -> 0) @ b
    in
    let b = Bytes.make 16 '\000' in
    List.iteri (fun i w -> if i < 8 then Bytes.set_uint16_be b (2 * i) (w land 0xffff)) all;
    let r = Bytes.to_string b in
    if String.sub r 0 12 = "\000\000\000\000\000\000\000\000\000\000\255\255"
    then String.sub r 12 4 else r
;;

(* compact peer lists: address then port *)
let peers size s =
  let step = size + 2 in
  List.init (String.length s / step) (fun i ->
    String.sub s (i * step) size, String.get_uint16_be s ((i * step) + size))
  |> List.filter (fun (_, p) -> p > 0)
;;

module Jobs = struct
  (* threads reply through one pipe *)
  let waiting : (int, string list -> unit) Hashtbl.t = Hashtbl.create 16
  let next = ref 0
  let wr = ref Unix.stdin

  let init () =
    let r, w = Unix.pipe ~cloexec:true () in
    wr := w;
    let size = dns_reply_size () in
    let b = Bytes.create size in
    ignore
      (Loop.add r (fun () -> 1) (fun _ ->
         if Unix.read r b 0 size = size
         then (
           let id = u32 b 0 in
           let ips =
             List.init (Bytes.get_uint8 b 4) (fun i ->
               let o = 5 + (17 * i) in
               Bytes.sub_string b (o + 1) (Bytes.get_uint8 b o))
           in
           match Hashtbl.find_opt waiting id with
           | Some k -> Hashtbl.remove waiting id; k ips
           | None -> ())))
  ;;

  let start go k =
    incr next;
    Hashtbl.replace waiting !next k;
    if not (go !wr !next) then (Hashtbl.remove waiting !next; k [])
  ;;

  let cache : (string, float * string list) Hashtbl.t = Hashtbl.create 16

  let resolve host k =
    match Hashtbl.find_opt cache host with
    | Some (t, l) when now () -. t < 600. -> k l
    | _ ->
      start (fun fd id -> dns_start fd id host) (fun l ->
        (* IPv4 first: many hosts have no working IPv6 *)
        let l = List.stable_sort (fun a b -> compare (String.length a) (String.length b)) l in
        if l <> [] then Hashtbl.replace cache host (now (), l);
        k l)
  ;;

  let sync paths k = start (fun fd id -> sync_start fd id paths) (fun _ -> k ())
end

(* host, port and path of udp://host:port/path *)
let split_url url =
  match String.index_opt url '/' with
  | Some i when String.length url > i + 2 && url.[i + 1] = '/' ->
    let rest = String.sub url (i + 2) (String.length url - i - 2) in
    let hostport, path =
      match String.index_opt rest '/' with
      | Some j -> String.sub rest 0 j, String.sub rest j (String.length rest - j)
      | None -> rest, ""
    in
    (match String.rindex_opt hostport ':' with
     | Some j when hostport.[String.length hostport - 1] <> ']' ->
       let port = int_of_string_opt (String.sub hostport (j + 1) (String.length hostport - j - 1)) in
       String.sub hostport 0 j, Option.value port ~default:80, path
     | _ -> hostport, 80, path)
  | _ -> "", 0, ""
;;

let encode s =
  let b = Buffer.create 64 in
  String.iter
    (function
      | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '.' | '~') as c -> Buffer.add_char b c
      | c -> Buffer.add_string b (Printf.sprintf "%%%02X" (Char.code c)))
    s;
  Buffer.contents b
;;

(* One UDP socket per family, shared by trackers and the DHT. *)
module Udp = struct
  let socks : (int * Unix.file_descr) list ref = ref []
  let on_packet : (string -> int -> Bytes.t -> int -> unit) ref = ref (fun _ _ _ _ -> ())

  let init v4 ~v6 port =
    let buf = Bytes.create 8192 in
    let one dom size any =
      try
        let fd = Unix.socket ~cloexec:true dom SOCK_DGRAM 0 in
        Unix.set_nonblock fd;
        if dom = Unix.PF_INET6 then (try Unix.setsockopt fd IPV6_ONLY true with _ -> ());
        (try Unix.bind fd (ADDR_INET (any, port))
         with Unix.Unix_error _ -> Unix.bind fd (ADDR_INET (any, 0)));
        socks := (size, fd) :: !socks;
        ignore
          (Loop.add fd (fun () -> 1) (fun _ ->
             let rec go left =
               if left > 0
               then (
                 match Unix.recvfrom fd buf 0 8192 [] with
                 | n, ADDR_INET (a, p) -> !on_packet (raw_ip a) p buf n; go (left - 1)
                 | _ -> ()
                 | exception Unix.Unix_error _ -> ())
             in
             go 50))
      with Unix.Unix_error _ -> ()
    in
    one PF_INET 4 v4;
    if v6 then one PF_INET6 16 Unix.inet6_addr_any
  ;;

  let send ip port s =
    match List.assoc_opt (String.length ip) !socks with
    | Some fd when port > 0 ->
      (try ignore (Unix.sendto_substring fd s 0 (String.length s) [] (sockaddr ip port))
       with Unix.Unix_error _ -> ())
    | _ -> ()
  ;;
end
