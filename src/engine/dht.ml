(* A read-only DHT node (BEP 5, BEP 43): it finds and announces peers but does not
   serve queries, so other nodes do not add it to their tables. *)
open Tornado_proto
open Sys_
module B = Bencode

type node = { nid : string; ip : string; port : int }

type lookup =
  { target : string
  ; mutable cands : (node * bool ref) list   (* by distance; asked? *)
  ; seen : (string * int, unit) Hashtbl.t
  ; mutable closest : (node * string) list   (* that answered, with their tokens *)
  ; mutable inflight : int
  ; mutable asked : int
  ; found : (string * int) list -> unit
  ; announce : bool
  ; since : float
  }

let id = ref ""
let good : (string * int, node) Hashtbl.t = Hashtbl.create 256
let calls : (string, float * node * lookup) Hashtbl.t = Hashtbl.create 64
let next = ref 0
let last_boot = ref neg_infinity
let routers = [ "router.bittorrent.com", 6881; "dht.transmissionbt.com", 6881; "dht.libtorrent.org", 25401 ]

let dist a b = String.init 20 (fun i -> Char.chr (Char.code a.[i] lxor Char.code b.[i]))

let send n q args tid =
  Net.Udp.send n.ip n.port
    (B.encode
       (Dict
          [ "a", Dict (("id", B.Str !id) :: args); "q", Str q; "ro", Int 1L; "t", Str tid
          ; "v", Str "TO01"; "y", Str "q" ]))
;;

let new_tid () =
  incr next;
  let b = Bytes.create 2 in
  Bytes.set_uint16_be b 0 (!next land 0xffff);
  Bytes.to_string b
;;

let ask l n =
  let tid = new_tid () in
  Hashtbl.replace calls tid (now (), n, l);
  l.inflight <- l.inflight + 1;
  l.asked <- l.asked + 1;
  send n "get_peers" [ "info_hash", Str l.target ] tid
;;

let rec take n = function x :: l when n > 0 -> x :: take (n - 1) l | _ -> []

(* the 8 closest that answered are nearer than any not asked yet *)
let settled l =
  match List.nth_opt l.closest 7, List.find_opt (fun (_, a) -> not !a) l.cands with
  | _, None -> true
  | Some (far, _), Some (n, _) -> dist far.nid l.target <= dist n.nid l.target
  | None, _ -> false
;;

let finish l =
  if l.announce && !Ctx.port > 0
  then
    List.iter
      (fun (n, token) ->
        if token <> ""
        then
          send n "announce_peer"
            [ "implied_port", Int 0L; "info_hash", Str l.target; "port", B.of_int (Ctx.announce_port ())
            ; "token", Str token ]
            (new_tid ()))
      (take 8 l.closest)
;;

let step l =
  if l.asked < 200 && not (settled l)
  then
    List.iter
      (fun (n, a) -> if l.inflight < 8 && not !a then (a := true; ask l n))
      (take 32 l.cands)
  else if l.inflight = 0
  then (
    log "dht: %d asked, %d closest" l.asked (List.length l.closest);
    finish l)
;;

let add l nodes =
  let fresh =
    List.filter
      (fun n ->
        String.length n.nid = 20 && n.port > 0
        && (not (Hashtbl.mem l.seen (n.ip, n.port)))
        && (Hashtbl.replace l.seen (n.ip, n.port) (); true))
      nodes
  in
  let cmp (a, _) (b, _) = compare (dist a.nid l.target) (dist b.nid l.target) in
  l.cands <- take 100 (List.merge cmp l.cands (List.sort cmp (List.map (fun n -> n, ref false) fresh)))
;;

let parse_nodes size s =
  let step = 20 + size + 2 in
  List.init (String.length s / step) (fun i ->
    let o = i * step in
    { nid = String.sub s o 20; ip = String.sub s (o + 20) size
    ; port = String.get_uint16_be s (o + 20 + size) })
;;

let start target ~announce found =
  let l =
    { target; cands = []; seen = Hashtbl.create 64; closest = []; inflight = 0; asked = 0; found
    ; announce; since = now () }
  in
  add l (Hashtbl.fold (fun _ n acc -> n :: acc) good []);
  if Hashtbl.length good < 20 && now () -. !last_boot > 5.
  then (
    last_boot := now ();
    List.iter
      (fun (host, port) ->
        Net.Jobs.resolve host (fun ips ->
          List.iter (fun ip -> ask l { nid = ""; ip; port }) (take 2 ips)))
      routers);
  if l.cands <> [] then step l
;;

let tick () =
  let t = now () in
  let late = Hashtbl.fold (fun tid (at, n, l) acc -> if t -. at > 4. then (tid, n, l) :: acc else acc) calls [] in
  List.iter
    (fun (tid, n, l) ->
      Hashtbl.remove calls tid;
      Hashtbl.remove good (n.ip, n.port);
      l.inflight <- l.inflight - 1;
      step l)
    late
;;

let packet ip port b n =
  match B.decode (Bytes.sub_string b 0 n) with
  | exception B.Error _ -> ()
  | v ->
    (match B.str "t" v, B.str "y" v with
     | Some tid, Some (("r" | "e") as y) ->
       (match Hashtbl.find_opt calls tid with
        | Some (_, n, l) when n.ip = ip && n.port = port ->
          Hashtbl.remove calls tid;
          l.inflight <- l.inflight - 1;
          (match y, B.get "r" v with
           | "r", Some r ->
             let nid = B.str_or "" "id" r in
             if String.length nid = 20
             then (
               let n = { n with nid } in
               if Hashtbl.length good < 400 then Hashtbl.replace good (ip, port) n;
               let cmp (a, _) (b, _) = compare (dist a.nid l.target) (dist b.nid l.target) in
               l.closest <- List.sort cmp ((n, B.str_or "" "token" r) :: l.closest));
             add l (parse_nodes 4 (B.str_or "" "nodes" r) @ parse_nodes 16 (B.str_or "" "nodes6" r));
             (match
                List.concat_map
                  (function
                    | B.Str s when String.length s = 6 -> Net.peers 4 s
                    | B.Str s when String.length s = 18 -> Net.peers 16 s
                    | _ -> [])
                  (B.list "values" r)
              with
              | [] -> ()
              | peers -> l.found peers)
           | _ -> ());
          step l
        | _ -> ())
     | _ -> ())
;;

let to_b () =
  let b = Buffer.create 1024 in
  ignore
    (Hashtbl.fold
       (fun _ n k ->
         if k < 200 && String.length n.ip = 4
         then (
           Buffer.add_string b (n.nid ^ n.ip);
           Buffer.add_uint16_be b n.port);
         k + 1)
       good 0);
  B.Dict [ "id", Str !id; "nodes", Str (Buffer.contents b) ]
;;

let load v =
  (match B.str "id" v with Some s when String.length s = 20 -> id := s | _ -> ());
  List.iter (fun n -> Hashtbl.replace good (n.ip, n.port) n) (parse_nodes 4 (B.str_or "" "nodes" v))
;;
