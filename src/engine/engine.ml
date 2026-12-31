open Tornado_proto
open Sys_
module B = Bencode
module T = Torrent

type item = T of T.t | W of Web.t

type entry =
  { item : item
  ; mutable seq : int
  ; mutable info_saved : bool
  ; mutable queued : bool      (* waits until fewer others download *)
  ; mutable had : int64
  ; mutable moved : float      (* when data last came in *)
  }

type event =
  | Finished of Ipc.view
  | Choose of string         (* the files of this transfer are known *)
  | Problem of string

let entries : entry list ref = ref []
let seq = ref 0
let emit : (event -> unit) ref = ref ignore
let id e = match e.item with T t -> hex t.hash | W w -> w.id

let view e =
  let v = match e.item with T t -> T.view t | W w -> Web.view w in
  if e.queued then { v with state = Waiting } else v
;;

let entry item seq info_saved = { item; seq; info_saved; queued = false; had = 0L; moved = now () }
let find i = List.find_opt (fun e -> id e = i) !entries
let file e ext = Filename.concat !Ctx.save_dir (id e ^ ext)

(* ---- saving ---- *)

let save e =
  let v = match e.item with T t -> T.to_b t | W w -> Web.to_b w in
  let v = match v with B.Dict d -> B.Dict (("seq", B.of_int e.seq) :: d) | v -> v in
  try
    (match e.item with
     | T ({ info = Some i; _ }) when not e.info_saved ->
       write_atomic (file e ".info") i.raw;
       e.info_saved <- true
     | _ -> ());
    write_atomic (file e ".item") (B.encode v);
    match e.item with
    | T t -> t.dirty <- false; Option.iter Storage.collect t.st
    | W w -> w.dirty <- false
  with Unix.Unix_error (err, _, _) -> log "cannot save: %s" (Unix.error_message err)
;;

let dirty e = match e.item with T t -> t.dirty | W w -> w.dirty
let settings_file () = Filename.concat !Ctx.save_dir "settings"

let save_settings () =
  try write_atomic (settings_file ()) (B.encode (Ipc.settings_to_b !Ctx.settings))
  with Unix.Unix_error _ -> ()
;;

let save_dht () =
  try write_atomic (Filename.concat !Ctx.save_dir "dht") (B.encode (Dht.to_b ()))
  with Unix.Unix_error _ -> ()
;;

(* None while it is not known whether the files under the torrent's name are its own *)
let own_files (t : T.t) =
  match t.info with
  | Some i when t.root <> "" -> Some (match t.st with Some st -> st | None -> Storage.create ~prio:t.prio ~parts:t.parts i t.dir t.root)
  | _ -> None
;;

let forget e =
  (match e.item with
   | T t when Hashtbl.length t.parts.ext > 0 -> Option.iter Storage.drop_parts (own_files t)
   | _ -> ());
  entries := List.filter (fun x -> x != e) !entries;
  List.iter (fun x -> try Unix.unlink (file e x) with Unix.Unix_error _ -> ()) [ ".item"; ".info" ]
;;

let load_item name =
  let path = Filename.concat !Ctx.save_dir name in
  match B.decode (read_file path) with
  | exception (B.Error _ | Sys_error _ | End_of_file) -> log "cannot read %s" path; None
  | v ->
    let item =
      if B.str "kind" v = Some "web" then W (Web.of_b v)
      else (
        let info =
          match read_file (Filename.chop_suffix path ".item" ^ ".info") with
          | raw when Sha1.string raw = B.str_or "" "hash" v ->
            (try Some (Metainfo.parse_info raw) with Metainfo.Invalid _ -> None)
          | _ -> None
          | exception (Sys_error _ | End_of_file) -> None
        in
        T (T.of_b v info))
    in
    let e = entry item (B.int_or 0 "seq" v) (match item with T { info = None; _ } -> false | _ -> true) in
    seq := max !seq e.seq;
    Some e
;;

(* ---- the queue: the list in its order ---- *)

let set_dirty e = match e.item with T t -> t.dirty <- true | W w -> w.dirty <- true
let incomplete e = match e.item with T t -> not (T.complete t) | W w -> w.phase <> Web.Done

let downloading e =
  match e.item with
  | T { phase = Meta | Checking _ | Running; _ } -> incomplete e
  | T _ -> false
  | W w -> w.phase = Web.Active
;;

(* a download that gets nothing for a while does not keep others waiting *)
let stalled = 300.

let room () =
  let max = !Ctx.settings.active and n = now () in
  max = 0 || List.length (List.filter (fun e -> downloading e && n -. e.moved < stalled) !entries) < max
;;

let start_now e =
  e.queued <- false;
  e.moved <- now ();
  match e.item with T t -> T.start t | W w -> Web.start w
;;

let start e =
  if incomplete e && !Ctx.settings.active > 0 && (List.exists (fun x -> x.queued) !entries || not (room ()))
  then (
    (match e.item with T t -> t.paused <- false | W w -> w.paused <- false);
    e.queued <- true;
    set_dirty e)
  else start_now e
;;

let schedule () =
  let n = now () in
  List.iter
    (fun e ->
      let have = match e.item with T t -> t.downloaded | W w -> Web.have w in
      if have <> e.had || (match e.item with T { phase = Checking _; _ } -> true | _ -> false)
      then (
        e.had <- have;
        e.moved <- n);
      if e.queued && room () then start_now e)
    !entries
;;

let move ids where =
  let is e = List.mem (id e) ids in
  let rec up = function
    | a :: b :: l when is b && not (is a) -> b :: up (a :: l)
    | a :: l -> a :: up l
    | [] -> []
  in
  let sel, rest = List.partition is !entries in
  entries
  := (match where with
      | "top" -> sel @ rest
      | "bottom" -> rest @ sel
      | "up" -> up !entries
      | "down" -> List.rev (up (List.rev !entries))
      | _ -> !entries);
  List.iteri
    (fun i e ->
      if e.seq <> i + 1
      then (
        e.seq <- i + 1;
        set_dirty e))
    !entries;
  seq := List.length !entries
;;

let begin_item e =
  match e.item with
  | T t ->
    if t.paused || (t.hold && t.info <> None) then t.phase <- Stopped
    else if t.hold then start_now e
    else start e
  | W w -> if not w.paused then start e
;;

let load_all () =
  entries
  := Sys.readdir !Ctx.save_dir |> Array.to_list
     |> List.filter (fun n -> Filename.check_suffix n ".item")
     |> List.filter_map load_item
     |> List.sort (fun a b -> compare a.seq b.seq);
  List.iter begin_item !entries
;;

(* ---- commands ---- *)

let insert item =
  incr seq;
  let e = entry item !seq false in
  entries := !entries @ [ e ];
  begin_item e;
  save e;
  e
;;

let resume e =
  (match e.item with T t -> t.hold <- false | W _ -> ());
  if e.queued then start_now e
  else (
    match e.item with
    | T { phase = Stopped | Failed _; _ } | W { phase = Stopped | Failed _; _ } -> start e
    | _ -> ())
;;

let recheck e =
  e.queued <- false;
  match e.item with T t -> T.recheck t | W _ -> ()
;;

let pause e =
  e.queued <- false;
  (match e.item with T t -> T.pause t | W w -> Web.pause w);
  save e
;;

let remove e ~files =
  (match e.item with
   | T t ->
     T.pause t;
     if files then Option.iter Storage.delete (own_files t)
   | W w -> if files then Web.delete w else Web.pause w);
  forget e
;;

(* the files go to the Trash and the transfer leaves the list; if they cannot, it stays, paused *)
let trash e =
  pause e;
  let moved p = if Storage.exists p then Sys_.trash p else 0 in
  let status =
    match e.item with
    | W w ->
      let f = if w.phase = Web.Done then w.name else w.tmp in
      if f = "" then 0 else moved (Filename.concat w.dir f)
    | T t -> (match Option.map Storage.trash (own_files t) with Some (Error n) -> n | _ -> 0)
  in
  if status = 0 then (forget e; Ok ()) else Error (Printf.sprintf "Trash error %d" status)
;;

(* a magnet link for a torrent, the address of a web download *)
let link e =
  match e.item with
  | W w -> w.url
  | T t ->
    Metainfo.magnet ~hash:t.hash ~name:t.title
      ~trackers:(List.concat_map (fun (x : Tracker.tier) -> x.urls) t.tiers)
      ~webs:(List.map (fun (w : T.web) -> w.w_url) t.webs)
;;

let detail e =
  match e.item with
  | T t -> T.detail t
  | W w -> [ "url", B.Str w.url; "dir", Str w.dir; "conns", B.of_int (Web.live w) ]
;;

let ensure_dir dir =
  (* never recreate the mount point of a volume that is away *)
  if Sys.file_exists dir then Ok ()
  else if Sys.file_exists (Filename.dirname dir)
  then (try mkdir_p dir; Ok () with Unix.Unix_error (e, _, _) -> Error (Unix.error_message e))
  else Error (Printf.sprintf "The folder %s is not available" dir)
;;

(* it may be complete and stopped, and then has more to do *)
let set_prio e (t : T.t) l =
  let r = T.set_prio t l in
  if r = Ok () && t.phase = Stopped && not (t.paused || t.hold || e.queued || T.complete t) then start e;
  r
;;

(* a new place, as long as nothing is on the disk *)
let set_dir (t : T.t) dir =
  if t.hold && t.root = "" && dir <> t.dir then (t.dir <- dir; t.dirty <- true)
;;

let add_meta ?(ask = false) ?(pick = []) (m : Metainfo.t) dir =
  match find (hex m.hash) with
  | Some ({ item = T t; _ } as e) ->
    let known = List.concat_map (fun (x : Tracker.tier) -> x.urls) t.tiers in
    let fresh = List.filter_map (fun l -> match List.filter (fun u -> not (List.mem u known)) l with [] -> None | l -> Some l) m.tiers in
    t.tiers <- t.tiers @ List.map Tracker.tier fresh;
    T.add_webs t m.webs;
    if t.info = None && m.info <> None
    then (
      T.halt t;
      Option.iter (T.set_info t) m.info;
      if not (t.paused || e.queued) then T.start t);
    t.dirty <- true;
    (* a link that names files wants them too, not only them *)
    let skipped = List.filter (fun (_, _, w) -> w > 0) m.pick |> List.concat_map (fun (a, b, _) ->
      List.filter_map (fun k -> if k >= a && k <= b && T.u8 t.prio k = 0 then Some (k, k, 2) else None)
        (List.init (Bytes.length t.prio) Fun.id)) in
    Result.map (fun () -> e) (match skipped @ pick with [] -> Ok () | l -> set_prio e t l)
  | Some e -> Ok e
  | None ->
    (match if ask then Ok () else ensure_dir dir with
     | Error e -> Error e
     | Ok () ->
       let t = T.create ~pick:(m.pick @ pick) ~hold:ask ~webs:m.webs ~hash:m.hash ~dir ~title:m.title ~info:m.info ~tiers:m.tiers () in
       let e = insert (T t) in
       if ask && t.info <> None then !emit (Choose (id e));
       Ok e)
;;

let is_url s =
  let low = String.lowercase_ascii s in
  List.exists
    (fun p -> String.length s > String.length p && String.sub low 0 (String.length p) = p)
    [ "http://"; "https://"; "ftp://"; "ftps://" ]
;;

let web_id url dir = "w" ^ String.sub (hex (Sha1.string (url ^ "\n" ^ dir))) 0 24

let add_web url dir =
  let i = web_id url dir in
  match find i with
  | Some e -> resume e; Ok e
  | None -> (match ensure_dir dir with Error e -> Error e | Ok () -> Ok (insert (W (Web.create ~id:i ~url ~dir))))
;;

let add_torrent_data ?ask ?pick s dir =
  match Metainfo.of_torrent s with
  | m -> add_meta ?ask ?pick m dir
  | exception Metainfo.Invalid e -> Error e
;;

(* a torrent file, a magnet link or an address *)
let add ?ask ?pick src dir =
  let src = String.trim src in
  if Metainfo.is_magnet src
  then (match Metainfo.of_magnet src with m -> add_meta ?ask ?pick m dir | exception Metainfo.Invalid e -> Error e)
  else if is_url src then add_web src dir
  else (
    match read_file src with
    | s -> Result.map_error (fun e -> Filename.basename src ^ ": " ^ e) (add_torrent_data ?ask ?pick s dir)
    | exception (Sys_error _ | End_of_file) -> Error (Printf.sprintf "%s cannot be read" src))
;;

let is_torrent (w : Web.t) =
  w.ctype = "application/x-bittorrent" || Filename.check_suffix (String.lowercase_ascii w.name) ".torrent"
;;

let on_web_done (w : Web.t) =
  match find w.id with
  | None -> ()
  | Some e ->
    save e;
    let path = Filename.concat w.dir w.name in
    let small = match Unix.stat path with s -> s.st_size < 10_000_000 | exception _ -> false in
    (match if is_torrent w && small then Some (Metainfo.of_torrent (read_file path)) else None with
     | Some m ->
       (match add_meta ~ask:!Ctx.settings.ask m w.dir with
        | Ok _ -> remove e ~files:true
        | Error err -> !emit (Problem err))
     | None | (exception (Metainfo.Invalid _ | Sys_error _ | End_of_file)) -> !emit (Finished (view e)))
;;

(* mark a stopped or complete torrent as safely on the disk *)
let settle e (t : T.t) k =
  match t.st with
  | Some st when t.saved <> None || T.complete t ->
    t.syncing <- true;
    Storage.sync st (fun () ->
      t.syncing <- false;
      (match t.saved with
       | Some s when t.phase <> Running -> t.saved <- Some { s with s_clean = true; s_files = Storage.stats st; s_pstat = Storage.parts_stat st }
       | _ -> t.clean <- true);
      if List.memq e !entries then save e;
      k ())
  | _ -> k ()
;;

let on_torrent_done t =
  match List.find_opt (fun e -> match e.item with T x -> x == t | W _ -> false) !entries with
  | None -> ()
  | Some e -> save e; settle e t ignore; !emit (Finished (view e))
;;

(* ---- the network ---- *)

let listeners = ref 0

let accept fd _ =
  let rec go n =
    if n > 0
    then (
      match Unix.accept ~cloexec:true fd with
      | s, ADDR_INET (a, port) ->
        if !Ctx.conns >= Ctx.max_conns + 20 then Unix.close s
        else (
          Unix.set_nonblock s;
          ignore (T.make_peer s (Net.raw_ip a) port ~incoming:true None None));
        go (n - 1)
      | s, _ -> Unix.close s
      | exception Unix.Unix_error _ -> ())
  in
  go 20
;;

let listen port =
  let one dom any port =
    let fd = Unix.socket ~cloexec:true dom SOCK_STREAM 0 in
    try
      Unix.setsockopt fd SO_REUSEADDR true;
      if dom = Unix.PF_INET6 then Unix.setsockopt fd IPV6_ONLY true;
      Unix.bind fd (ADDR_INET (any, port));
      Unix.listen fd 50;
      Unix.set_nonblock fd;
      ignore (Loop.add fd (fun () -> 1) (accept fd));
      incr listeners;
      (match Unix.getsockname fd with ADDR_INET (_, p) -> p | _ -> 0)
    with Unix.Unix_error _ -> Unix.close fd; 0
  in
  let v4 = if !Ctx.listen_on = "" then Unix.inet_addr_any else Unix.inet_addr_of_string !Ctx.listen_on in
  let rec go n =
    if n = 10 then one PF_INET v4 0
    else (match one PF_INET v4 (port + n) with 0 -> go (n + 1) | p -> p)
  in
  let p = go 0 in
  Ctx.port := p;
  if p > 0 && !Ctx.listen_on = ""
  then (try ignore (one PF_INET6 Unix.inet6_addr_any p) with Unix.Unix_error _ -> ());
  let everywhere = !Ctx.listen_on = "" || !Ctx.dht in
  Net.Udp.init (if everywhere then Unix.inet_addr_any else v4) ~v6:everywhere p
;;

let init ~save_dir ~settings =
  Random.self_init ();
  Sys.set_signal Sys.sigpipe Signal_ignore;
  Ctx.save_dir := save_dir;
  Ctx.settings := settings;
  Ctx.apply ();
  Ctx.boot := boot_time ();
  Ctx.key := Random.bits ();
  Ctx.peer_id
  := "-TO1000-"
     ^ String.init 12 (fun _ -> "0123456789abcdefghijklmnopqrstuvwxyz".[Random.int 36]);
  raise_fd_limit 2048;
  Curl.init ();
  Net.Jobs.init ();
  Dht.id := String.init 20 (fun _ -> Char.chr (Random.int 256));
  (match B.decode (read_file (Filename.concat save_dir "dht")) with
   | v -> Dht.load v
   | exception _ -> ());
  Net.Udp.on_packet
  := (fun ip port b n ->
       if n > 0 && Bytes.get b 0 = 'd' then Dht.packet ip port b n else Tracker.udp_packet ip b n);
  T.find
  := (fun hash ->
       List.find_map (fun e -> match e.item with T t when t.hash = hash -> Some t | _ -> None) !entries);
  T.find_obf
  := (fun name ->
       List.find_map (fun e -> match e.item with T t when t.obf = name -> Some t | _ -> None) !entries);
  T.taken
  := (fun dir name ->
       let low = String.lowercase_ascii in
       List.exists
         (fun e ->
           match e.item with
           | T t -> t.dir = dir && t.root <> "" && low t.root = low name
           | W w -> w.dir = dir && w.phase <> Web.Done && low w.name = low name)
         !entries);
  T.done_cb := on_torrent_done;
  Portmap.changed
  := (fun () ->
       List.iter
         (fun e ->
           match e.item with
           | T ({ phase = Running | Meta; _ } as t) ->
             List.iter (fun (x : Tracker.tier) -> x.at <- 0.) t.tiers;
             t.next_dht <- 0.
           | _ -> ())
         !entries);
  T.choose_cb := (fun t -> !emit (Choose (hex t.hash)));
  Web.done_cb := on_web_done;
  listen settings.port
;;

(* ---- the loop ---- *)

let last_tick = ref 0.
let next_save = ref 0.
let on_tick : (unit -> unit) ref = ref ignore

let checking () =
  List.find_map
    (fun e -> match e.item with T ({ phase = Checking c; _ } as t) -> Some (t, c) | _ -> None)
    !entries
;;

(* one speed limit for everything: equal parts for each web connection and all torrents *)
let share_limit () =
  let limit = Ctx.down_limit () in
  if limit > 0 || !Web.share > 0
  then (
    let conns, speed, torrents =
      List.fold_left
        (fun (c, s, t) e ->
          match e.item with
          | W w when w.phase = Web.Active -> c + max 1 (Web.live w), s + Rate.get w.rate, t
          | T x when x.phase = T.Running && not (T.complete x) -> c, s, 1
          | _ -> c, s, t)
        (0, 0, 0) !entries
    in
    let share = if limit = 0 then 0 else max 1024 (limit / max 1 (conns + torrents)) in
    Ctx.down.per_s <- (if limit = 0 then 0 else max 1024 (limit - min speed (conns * share)));
    if share <> !Web.share
    then (
      Web.share := share;
      List.iter
        (fun e ->
          match e.item with
          | W w -> List.iter (fun (p : Web.part) -> if p.slot >= 0 then Curl.set_limit p.slot share) w.parts
          | T _ -> ())
        !entries))
;;

let tick dt =
  share_limit ();
  T.tick_strays ();
  List.iter (fun e -> match e.item with T t -> Webseed.share t; T.tick t dt; Webseed.tick t dt | W w -> Web.tick w dt) !entries;
  Tracker.udp_tick ();
  Dht.tick ();
  Portmap.tick ();
  schedule ();
  keep_awake
    (List.exists
       (fun e ->
         match (view e).state with
         | Checking | Metadata | Connecting | Downloading | Retrying -> true
         | _ -> false)
       !entries);
  if now () > !next_save
  then (
    next_save := now () +. 5.;
    List.iter (fun e -> if dirty e then save e) !entries);
  !on_tick ()
;;

let step () =
  let check = checking () in
  if Ctx.down.per_s > 0 then Limit.refill Ctx.down;
  if Ctx.up.per_s > 0 then Limit.refill Ctx.up;
  let ms =
    if check <> None || List.exists (fun e -> match e.item with T t -> t.exports <> [] && t.phase = T.Running | W _ -> false) !entries then 0
    else if not (Limit.ok Ctx.down && Limit.ok Ctx.up && Queue.is_empty T.waiting) then 30
    else 250
  in
  Loop.once ms;
  Curl.pump ();
  T.pump_powers ();
  Portmap.step ();
  (match check with
   | Some (t, c) -> (match t.phase with Checking c' when c' == c -> T.check_step t c (now () +. 0.03) | _ -> ())
   | None -> ());
  List.iter
    (fun e -> match e.item with W w -> Web.watch w | T t -> Webseed.pump t; if t.exports <> [] then T.export_step t (now () +. 0.03))
    !entries;
  let n = now () in
  if n -. !last_tick >= 1.
  then (
    let dt = if !last_tick = 0. then 1. else n -. !last_tick in
    last_tick := n;
    tick dt)
;;

(* tell the trackers, write everything out, and return when it is on the disk *)
let shutdown () =
  let trackers = ref 0 and syncs = ref 0 and maps = ref 0 in
  if Portmap.stop (fun () -> decr maps) then incr maps;
  List.iter
    (fun e ->
      match e.item with
      | T t ->
        trackers := !trackers + T.stop_trackers t (fun () -> decr trackers);
        let was = t.phase in
        (match t.phase with
         | Running | Meta -> T.halt t; t.phase <- Stopped
         | _ -> ());
        save e;
        if was = Running && not t.clean then (incr syncs; settle e t (fun () -> decr syncs))
      | W w ->
        if w.phase = Web.Active
        then (
          Web.release w;
          w.phase <- Web.Stopped;
          incr syncs;
          save e;
          Net.Jobs.sync [| Filename.concat w.dir w.tmp |] (fun () ->
            decr syncs;
            w.clean <- true;
            w.safe <- List.map (fun (p : Web.part) -> p.from, p.stop) w.parts, w.next;
            save e))
        else save e)
    !entries;
  save_dht ();
  keep_awake false;
  let limit = now () +. 3. in
  while !syncs > 0 || ((!trackers > 0 || !maps > 0) && now () < limit) do
    Loop.once 100;
    Curl.pump ();
    Portmap.step ();
    Tracker.udp_tick ()
  done
;;
