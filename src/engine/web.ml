(* HTTP and FTP downloads in ranges that follow each other closely, so the file on
   HFS+ never has a large hole; see Torrent.max_hole. *)
open Tornado_proto
open Sys_
module B = Bencode

let range = 33554432L

type part =
  { mutable from : int64
  ; mutable stop : int64       (* last byte, -1: until the end *)
  ; mutable slot : int         (* the transfer, or -1 *)
  ; mutable at : float         (* not before *)
  ; mutable seen : bool        (* the reply was looked at *)
  }

type mode = Unknown | Many | Single | Plain   (* Plain: cannot be resumed *)
type phase = Active | Stopped | Done | Failed of string

type t =
  { id : string
  ; url : string
  ; dir : string
  ; mutable name : string
  ; mutable tmp : string       (* file name in [dir] while incomplete *)
  ; mutable total : int64
  ; mutable next : int64       (* everything from here on is not assigned yet *)
  ; mutable parts : part list
  ; mutable mode : mode
  ; mutable validator : string
  ; mutable ctype : string
  ; mutable conns : int
  ; mutable fd : Unix.file_descr option
  ; mutable phase : phase
  ; mutable paused : bool
  ; mutable fails : int
  ; mutable restarts : int
  ; mutable note : string
  ; mutable before : int64     (* for the speed *)
  ; rate : Rate.t
  ; mutable safe : (int64 * int64) list * int64   (* what is on the platter *)
  ; mutable next_sync : float
  ; mutable syncing : bool
  ; mutable boot : int64
  ; mutable clean : bool
  ; mutable dirty : bool
  }

let is_ftp t = String.length t.url > 3 && String.lowercase_ascii (String.sub t.url 0 3) = "ftp"
let live t = List.length (List.filter (fun p -> p.slot >= 0) t.parts)
let at p = if p.slot >= 0 then Curl.pos p.slot else p.from

let have t =
  match t.phase with
  | Done -> t.total
  | _ ->
    List.fold_left
      (fun n p -> if p.stop < 0L then Int64.add n (at p) else Int64.sub n (Int64.succ (Int64.sub p.stop (at p))))
      t.next t.parts
;;

let part ?(from = 0L) stop = { from; stop; slot = -1; at = 0.; seen = false }

(* the speed limit of one connection, set by the engine *)
let share = ref 0

let restart t =
  List.iter (fun p -> Curl.cancel p.slot; p.slot <- -1) t.parts;
  t.total <- -1L;
  t.validator <- "";
  t.safe <- [], 0L;
  t.before <- 0L;
  Option.iter (fun fd -> try Unix.ftruncate fd 0 with Unix.Unix_error _ -> ()) t.fd;
  if t.mode = Plain || is_ftp t
  then (
    if is_ftp t then t.mode <- Single;
    t.next <- 0L;
    t.parts <- [ part (-1L) ])
  else (
    t.mode <- Unknown;
    t.next <- range;
    t.parts <- [ part (Int64.pred range) ]);
  t.dirty <- true
;;

let release t =
  List.iter
    (fun p ->
      if p.slot >= 0
      then (
        p.from <- Curl.pos p.slot;
        Curl.cancel p.slot;
        p.slot <- -1;
        p.seen <- false))
    t.parts;
  Option.iter close_later t.fd;
  t.fd <- None;
  Rate.reset t.rate;
  t.dirty <- true
;;

let fail t why =
  log "%s: %s" t.url why;
  let nothing = have t = 0L in
  release t;
  if nothing && t.tmp <> ""
  then (try Unix.unlink (Filename.concat t.dir t.tmp) with Unix.Unix_error _ -> ());
  t.phase <- Failed why
;;

let url_name url =
  let path = match String.index_opt url '?' with Some i -> String.sub url 0 i | None -> url in
  let path = match String.index_opt path '#' with Some i -> String.sub path 0 i | None -> path in
  let _, _, path = Net.split_url path in
  match Metainfo.percent_decode (Filename.basename path) with
  | "" | "/" | "." -> "download"
  | n -> Metainfo.clean_name n
;;

(* filename*=utf-8''... or filename="..." *)
let disposition_name s =
  let low = String.lowercase_ascii s in
  let find key =
    let n = String.length key in
    let rec go i =
      if i + n > String.length s then None
      else if String.sub low i n = key then Some (i + n)
      else go (i + 1)
    in
    go 0
  in
  let until i stop =
    let rec go j = if j < String.length s && not (List.mem s.[j] stop) then go (j + 1) else j in
    String.sub s i (go i - i)
  in
  let clean n = if String.trim n = "" then None else Some (Metainfo.clean_name (Filename.basename n)) in
  match find "filename*=" with
  | Some i ->
    let v = until i [ ';' ] in
    (match String.rindex_opt v '\'' with
     | Some j -> clean (Metainfo.percent_decode (String.trim (String.sub v (j + 1) (String.length v - j - 1))))
     | None -> None)
  | None ->
    (match find "filename=" with
     | Some i when i < String.length s && s.[i] = '"' -> clean (until (i + 1) [ '"' ])
     | Some i -> clean (String.trim (until i [ ';' ]))
     | None -> None)
;;

let looks_changed t (i : Curl.info) =
  t.total >= 0L && i.total >= 0L && i.total <> t.total
;;

let done_cb : (t -> unit) ref = ref ignore
let taken = Torrent.taken

let complete t =
  let tmp = Filename.concat t.dir t.tmp in
  let name = Storage.unique ~taken:(fun d n -> n <> t.name && !taken d n) t.dir t.name in
  (match t.fd with
   | Some fd -> (try Unix.LargeFile.ftruncate fd t.total with Unix.Unix_error _ -> ())
   | None -> ());
  release t;
  match Unix.rename tmp (Filename.concat t.dir name) with
  | exception Unix.Unix_error (e, _, _) -> t.phase <- Failed (Unix.error_message e)
  | () ->
    t.name <- name;
    t.phase <- Done;
    t.parts <- [];
    t.note <- "";
    Net.Jobs.sync [| Filename.concat t.dir name |] ignore;
    !done_cb t
;;

(* the first look at a reply *)
let look t p (i : Curl.info) =
  p.seen <- true;
  t.fails <- 0;
  t.note <- "";
  if t.mode = Unknown || t.total < 0L
  then (
    if t.mode = Unknown then t.mode <- (if i.partial && i.total >= 0L then Many else Plain);
    t.total <- i.total;
    t.ctype <- i.ctype;
    (* only a strong ETag may be used with If-Range *)
    t.validator
    <- (if i.etag <> "" && i.etag.[0] = '"' then i.etag else i.modified);
    (match t.mode with
     | Many ->
       if p.stop >= t.total then p.stop <- Int64.pred t.total;
       t.next <- Int64.succ p.stop
     | _ -> p.stop <- (if t.total >= 0L then Int64.pred t.total else -1L); t.next <- (if t.total >= 0L then t.total else 0L));
    (match if i.disposition <> "" then disposition_name i.disposition else None with
     | Some n -> t.name <- n
     | None when i.final_url <> t.url && not (String.contains t.name '.') -> t.name <- url_name i.final_url
     | None -> ());
    let need = Int64.sub t.total (have t) and free = free_space t.dir in
    t.dirty <- true;
    if t.total >= 0L && free >= 0L && Int64.compare need free > 0
    then
      fail t
        (Printf.sprintf "Not enough disk space: %s needed, %s free" (Torrent.size_text need)
           (Torrent.size_text free)))
  else if looks_changed t i then restart t
;;

let retry t p why =
  t.fails <- t.fails + 1;
  t.note <- why;
  p.at <- now () +. min 300. (3. *. (2. ** float_of_int (min 8 t.fails)))
;;

let rec finished t p (i : Curl.info) _ =
  let moved = Int64.compare i.at p.from > 0 in
  p.slot <- -1;
  (* the reply may be over before anybody looked at it *)
  if (not p.seen) && (i.ok || moved) && t.phase = Active then look t p i;
  p.seen <- false;
  if t.phase = Active && List.memq p t.parts
  then (
    p.from <- i.at;
    if moved then (t.fails <- 0; t.clean <- false; t.dirty <- true);
    if i.errno <> 0 then fail t (errno_text i.errno)
    else if i.ok && p.stop < 0L
    then (
      t.total <- p.from;
      t.next <- p.from;
      t.parts <- [])
    else if p.stop >= 0L && Int64.compare p.from p.stop > 0
    then t.parts <- List.filter (fun q -> q != p) t.parts
    else if i.no_range || i.status = 416
    then
      if t.restarts >= 5 then fail t "The file on the server keeps changing"
      else (
        if i.status = 416 && p.from = 0L then t.mode <- Plain;
        if i.no_range && t.mode = Single then t.mode <- Plain;
        t.restarts <- t.restarts + 1;
        log "%s: starting over" t.url;
        restart t)
    else (
      let others = live t in
      log "%s: %s (status %d)" t.url i.error i.status;
      if i.status >= 400 && t.conns > 1 && have t > 0L
      then (
        (* it served us before: too many connections at once *)
        t.conns <- max 1 others;
        p.at <- now () +. 2.)
      else if i.status >= 400 && i.status < 500 && i.status <> 408 && i.status <> 429
      then
        fail t
          (match i.status with
           | 404 | 410 -> Printf.sprintf "The server does not have this file (%d)" i.status
           | 401 | 403 | 407 -> Printf.sprintf "The server denied access (%d)" i.status
           | n -> Printf.sprintf "The server refused the request (%d)" n)
      else (
        if t.mode = Plain then restart t;
        let p = if t.mode = Plain then List.hd t.parts else p in
        if moved && t.mode <> Plain then p.at <- now () +. 0.2 else retry t p i.error));
    advance t)

and launch t p =
  match t.fd with
  | None -> ()
  | Some fd ->
    let ranged =
      match t.mode with
      | Unknown | Many -> true
      | Single -> p.from > 0L
      | Plain -> false
    in
    p.seen <- false;
    p.slot
    <- Curl.start
         { url = t.url; fd = Some fd; pos = p.from; stop = p.stop; ranged
         ; validator = (if p.from > 0L || t.mode = Many then t.validator else ""); limit = !share
         ; agent = Curl.agent }
         (finished t p);
    if p.slot < 0 then p.at <- now () +. 2.

and advance t =
  if t.phase = Active
  then
    if t.total >= 0L && t.parts = [] && Int64.compare t.next t.total >= 0 then complete t
    else (
      if t.mode = Many
      then
        while List.length t.parts < t.conns && Int64.compare t.next t.total < 0 do
          let stop = min (Int64.pred (Int64.add t.next range)) (Int64.pred t.total) in
          t.parts <- t.parts @ [ part ~from:t.next stop ];
          t.next <- Int64.succ stop
        done;
      let n = now () in
      List.iter (fun p -> if p.slot < 0 && p.at <= n && live t < t.conns then launch t p) t.parts)
;;

let watch t =
  if t.phase = Active
  then (
    List.iter
      (fun p -> if t.phase = Active && p.slot >= 0 && (not p.seen) && Curl.started p.slot then look t p (Curl.info p.slot))
      t.parts;
    advance t)
;;

let open_tmp t =
  let p = Filename.concat t.dir t.tmp in
  match Unix.openfile p [ O_RDWR; O_CREAT; O_CLOEXEC ] 0o644 with
  | fd -> t.fd <- Some fd; true
  | exception Unix.Unix_error (e, _, _) -> fail t (Unix.error_message e); false
;;

let start t =
  t.paused <- false;
  if t.phase <> Done && t.phase <> Active
  then
    if not (Sys.file_exists t.dir) then fail t (Printf.sprintf "The folder %s is not available" t.dir)
    else (
      let fresh = t.tmp = "" in
      if fresh then t.tmp <- Storage.unique ~taken:!taken t.dir (t.name ^ ".part");
      let size =
        match Unix.LargeFile.stat (Filename.concat t.dir t.tmp) with
        | s -> s.st_size
        | exception Unix.Unix_error _ -> -1L
      in
      let top parts next = List.fold_left (fun m (a, _) -> min m a) next parts in
      let cur = List.map (fun p -> p.from, p.stop) t.parts in
      let usable =
        if size < 0L || t.mode = Plain then None
        else if Ctx.same_boot t.boot || t.clean then Some (cur, t.next)
        else if fst t.safe <> [] then Some t.safe
        else None
      in
      t.boot <- !Ctx.boot;
      t.phase <- Active;
      t.fails <- 0;
      t.conns <- 4;
      t.note <- "";
      if open_tmp t
      then (
        (match usable with
         | Some (parts, next) when (not fresh) && Int64.compare (top parts next) size <= 0 && (parts <> [] || next > 0L) ->
           t.parts <- List.map (fun (from, stop) -> part ~from stop) parts;
           t.next <- next
         | _ -> restart t);
        t.before <- have t;
        advance t))
;;

let pause t =
  if t.phase <> Done
  then (
    release t;
    t.phase <- Stopped);
  t.paused <- true;
  t.dirty <- true
;;

let tick t dt =
  let h = have t in
  if t.phase = Active
  then (
    Rate.add t.rate (max 0 (Int64.to_int (Int64.sub h t.before)));
    if h <> t.before then (t.dirty <- true; t.clean <- false);
    let n = now () in
    if n >= t.next_sync && (not t.syncing) && t.mode <> Plain && h > 0L
    then (
      let at = List.map (fun p -> at p, p.stop) t.parts, t.next in
      t.syncing <- true;
      t.next_sync <- n +. 60.;
      Net.Jobs.sync [| Filename.concat t.dir t.tmp |] (fun () ->
        t.syncing <- false;
        t.safe <- at)));
  t.before <- h;
  Rate.tick t.rate dt
;;

let create ~id ~url ~dir =
  { id; url; dir; name = url_name url; tmp = ""; total = -1L; next = 0L; parts = []; mode = Unknown
  ; validator = ""; ctype = ""; conns = 4; fd = None; phase = Stopped; paused = false; fails = 0
  ; restarts = 0; note = ""; before = 0L; rate = Rate.create (); safe = [], 0L
  ; next_sync = now () +. 30.; syncing = false; boot = 0L; clean = false; dirty = true }
;;

let view t =
  let state : Ipc.state =
    match t.phase with
    | Done -> Finished
    | Stopped -> Paused
    | Failed _ -> Failed
    | Active ->
      if List.exists (fun p -> p.seen) t.parts then Downloading
      else if t.fails > 0 then Retrying
      else Connecting
  in
  { Ipc.id = t.id; name = t.name; web = true; state; total = t.total; have = have t
  ; down = (if t.phase = Active then Rate.get t.rate else 0); up = 0; uploaded = 0L
  ; peers = live t; senders = live t; receivers = 0
  ; note = (match t.phase with Failed e -> e | _ -> t.note)
  ; path = Filename.concat t.dir (if t.phase = Done then t.name else t.tmp) }
;;

let modes = [ Unknown, "?"; Many, "many"; Single, "single"; Plain, "plain" ]

let to_b t =
  let parts l = B.List (List.map (fun (a, b) -> B.List [ Int a; Int b ]) l) in
  B.Dict
    [ "kind", Str "web"; "id", Str t.id; "url", Str t.url; "dir", Str t.dir; "name", Str t.name
    ; "tmp", Str t.tmp; "total", Int t.total; "next", Int t.next
    ; "parts", parts (List.map (fun p -> at p, p.stop) t.parts); "safe", parts (fst t.safe)
    ; "safenext", Int (snd t.safe); "mode", Str (List.assoc t.mode modes)
    ; "validator", Str t.validator; "ctype", Str t.ctype; "boot", Int t.boot
    ; "clean", B.of_bool t.clean; "done", B.of_bool (t.phase = Done); "paused", B.of_bool t.paused ]
;;

let of_b v =
  let s k = B.str_or "" k v and i k = B.int64_or 0L k v in
  let parts k = List.filter_map (function B.List [ Int a; Int b ] -> Some (a, b) | _ -> None) (B.list k v) in
  let t = create ~id:(s "id") ~url:(s "url") ~dir:(s "dir") in
  t.name <- s "name";
  t.tmp <- s "tmp";
  t.total <- B.int64_or (-1L) "total" v;
  t.next <- i "next";
  t.parts <- List.map (fun (from, stop) -> part ~from stop) (parts "parts");
  t.safe <- parts "safe", i "safenext";
  t.mode <- (let m = s "mode" in
             match List.find_opt (fun (_, x) -> x = m) modes with Some (m, _) -> m | None -> Unknown);
  t.validator <- s "validator";
  t.ctype <- s "ctype";
  t.boot <- i "boot";
  t.clean <- B.bool "clean" v;
  t.paused <- B.bool "paused" v;
  if B.bool "done" v then t.phase <- Done;
  t
;;

let delete t =
  pause t;
  let f = if t.phase = Done then t.name else t.tmp in
  if f <> "" then (try Unix.unlink (Filename.concat t.dir f) with Unix.Unix_error _ -> ())
;;
