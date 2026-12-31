open Tornado_proto
open Sys_
module B = Bencode

type event = Started | Regular | Completed | Stopped

type stats =
  { hash : string
  ; uploaded : int64
  ; downloaded : int64
  ; left : int64
  }

type answer =
  { interval : int
  ; peers : (string * int) list
  ; seeds : int      (* in the whole swarm; -1: not said *)
  ; leechers : int
  }

type reply = (answer, string) result

(* words of the tracker, fit to be shown *)
let text s =
  let s = if String.length s > 200 then String.sub s 0 200 else s in
  if Metainfo.valid_utf8 s then s else String.map (fun c -> if c < ' ' || c > '~' then '?' else c) s
;;

let numwant = function Stopped -> 0 | _ -> 100

let http url st ev (k : reply -> unit) =
  let url =
    Printf.sprintf
      "%s%cinfo_hash=%s&peer_id=%s&port=%d&uploaded=%Ld&downloaded=%Ld&left=%Ld&compact=1&numwant=%d&key=%08x%s%s"
      url
      (if String.contains url '?' then '&' else '?')
      (Net.encode st.hash) (Net.encode !Ctx.peer_id) (Ctx.announce_port ()) st.uploaded st.downloaded st.left
      (numwant ev) !Ctx.key
      (match ev with
       | Started -> "&event=started" | Completed -> "&event=completed"
       | Stopped -> "&event=stopped" | Regular -> "")
      (match !Ctx.settings.crypt with 0 -> "" | 3 -> "&supportcrypto=1&requirecrypto=1" | _ -> "&supportcrypto=1")
  in
  let s =
    Curl.get url (fun i body ->
      match B.decode body with
      | v ->
        (match B.str "failure reason" v with
         | Some e -> k (Error (text e))
         | None ->
           let peers =
             match B.get "peers" v with
             | Some (Str s) -> Net.peers 4 s
             | Some (List l) ->
               List.filter_map
                 (fun p ->
                   match B.str "ip" p, B.int "port" p with
                   | Some ip, Some port ->
                     (match Unix.inet_addr_of_string ip with
                      | a -> Some (Net.raw_ip a, port)
                      | exception Failure _ -> None)
                   | _ -> None)
                 l
             | _ -> []
           in
           k
             (Ok
                { interval = B.int_or 1800 "interval" v; peers = peers @ Net.peers 16 (B.str_or "" "peers6" v)
                ; seeds = B.int_or (-1) "complete" v; leechers = B.int_or (-1) "incomplete" v }))
      | exception B.Error _ ->
        k (Error (if i.ok then "the tracker sent an invalid reply" else i.error)))
  in
  if s < 0 then k (Error "too many transfers")
;;

(* BEP 15 *)
type udp =
  { ip : string
  ; port : int
  ; packet : int32 -> string
  ; answer : Bytes.t -> int -> unit
  ; fail : string -> unit
  ; mutable tries : int
  ; mutable deadline : float
  }

let calls : (int32, udp) Hashtbl.t = Hashtbl.create 16
let new_id () = Int32.of_int (Random.bits ())

let rec udp_send u =
  let id = new_id () in
  if Hashtbl.mem calls id then udp_send u
  else (
    Hashtbl.replace calls id u;
    u.deadline <- now () +. (8. *. float_of_int (1 lsl u.tries));
    u.tries <- u.tries + 1;
    Net.Udp.send u.ip u.port (u.packet id))
;;

let udp_tick () =
  let t = now () in
  let late = Hashtbl.fold (fun id u l -> if t > u.deadline then (id, u) :: l else l) calls [] in
  List.iter
    (fun (id, u) ->
      Hashtbl.remove calls id;
      if u.tries < 3 then udp_send u else u.fail "the tracker does not answer")
    late
;;

let udp_packet ip b n =
  if n >= 8
  then (
    let id = Bytes.get_int32_be b 4 in
    match Hashtbl.find_opt calls id with
    | Some u when u.ip = ip ->
      Hashtbl.remove calls id;
      if Bytes.get_int32_be b 0 = 3l then u.fail (text (Bytes.sub_string b 8 (n - 8))) else u.answer b n
    | _ -> ())
;;

let packet f =
  let b = Buffer.create 128 in
  f b;
  Buffer.contents b
;;

let udp url st ev (k : reply -> unit) =
  let host, port, path = Net.split_url url in
  let call ip packet answer =
    udp_send { ip; port; packet; answer; fail = (fun e -> k (Error e)); tries = 0; deadline = 0. }
  in
  let announce ip conn =
    call ip
      (fun id ->
        packet (fun b ->
          Buffer.add_int64_be b conn;
          Buffer.add_int32_be b 1l;
          Buffer.add_int32_be b id;
          Buffer.add_string b st.hash;
          Buffer.add_string b !Ctx.peer_id;
          Buffer.add_int64_be b st.downloaded;
          Buffer.add_int64_be b st.left;
          Buffer.add_int64_be b st.uploaded;
          Buffer.add_int32_be b
            (match ev with Regular -> 0l | Completed -> 1l | Started -> 2l | Stopped -> 3l);
          Buffer.add_int32_be b 0l;
          Buffer.add_int32_be b (Int32.of_int !Ctx.key);
          Buffer.add_int32_be b (Int32.of_int (numwant ev));
          Buffer.add_uint16_be b (Ctx.announce_port ());
          (* BEP 41: the path of the URL *)
          let path = if String.length path > 255 then "" else path in
          if path <> "" && path <> "/announce"
          then (
            Buffer.add_uint8 b 2;
            Buffer.add_uint8 b (String.length path);
            Buffer.add_string b path)))
      (fun b n ->
        if n < 20 then k (Error "the tracker sent an invalid reply")
        else
          k
            (Ok
               { interval = u32 b 8; leechers = u32 b 12; seeds = u32 b 16
               ; peers = Net.peers (String.length ip) (Bytes.sub_string b 20 (n - 20)) }))
  in
  Net.Jobs.resolve host (fun ips ->
    match List.find_opt (fun ip -> List.mem_assoc (String.length ip) !Net.Udp.socks) ips with
    | None -> k (Error "the tracker's address was not found")
    | Some ip ->
      call ip
        (fun id ->
          packet (fun b ->
            Buffer.add_int64_be b 0x41727101980L;
            Buffer.add_int32_be b 0l;
            Buffer.add_int32_be b id))
        (fun b n ->
          if n < 16 then k (Error "the tracker sent an invalid reply")
          else announce ip (Bytes.get_int64_be b 8)))
;;

let announce url st ev k =
  log "announce %s" url;
  if String.length url > 6 && String.sub url 0 6 = "udp://" then udp url st ev k
  else http url st ev k
;;

(* The trackers of one torrent: every tier is asked, one tracker in each. *)
type tier =
  { mutable urls : string list
  ; mutable at : float
  ; mutable fails : int
  ; mutable busy : bool
  ; mutable known : bool       (* the tracker has seen "started" *)
  ; mutable finished : bool    (* "completed" is still to be told *)
  ; mutable note : string
  ; mutable last : answer option
  }

let tier urls =
  { urls; at = 0.; fails = 0; busy = false; known = false; finished = false; note = ""; last = None }
;;

let update t stats on_peers =
  if (not t.busy) && now () >= t.at
  then (
    match t.urls with
    | [] -> ()
    | url :: rest ->
      t.busy <- true;
      let ev = if not t.known then Started else if t.finished then Completed else Regular in
      announce url (stats ()) ev (fun r ->
        t.busy <- false;
        match r with
        | Ok ({ interval; peers; _ } as a) ->
          log "%s: %d peers, again in %d s" url (List.length peers) interval;
          t.last <- Some a;
          if ev = Completed then t.finished <- false;
          t.known <- true;
          t.fails <- 0;
          t.note <- "";
          t.at <- now () +. float_of_int (min 3600 (max 60 interval));
          on_peers peers
        | Error e ->
          log "%s: %s" url e;
          t.fails <- t.fails + 1;
          t.note <- e;
          t.urls <- rest @ [ url ];
          let round = t.fails / List.length t.urls in
          t.at
          <- (if t.fails mod List.length t.urls <> 0 then now ()
              else now () +. min 1800. (15. *. (2. ** float_of_int (min 8 round))))))
;;

let stop t stats k =
  match t.urls with
  | url :: _ when t.known ->
    t.known <- false;
    t.at <- 0.;
    announce url (stats ()) Stopped (fun _ -> k ());
    true
  | _ -> t.at <- 0.; false
;;
