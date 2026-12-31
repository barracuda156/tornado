open Tornado_proto
open Tornado_engine
module B = Bencode

let usage =
  "tornado: a BitTorrent client and download manager\n\n\
   tornado [options] SOURCE...   SOURCE: a .torrent file, a magnet link, or an http, https or ftp address\n\
   tornado                       continue interrupted downloads\n\n\
   A download that was interrupted continues when the same command is run again.\n\n\
   options:\n"
;;

let home = try Sys.getenv "HOME" with Not_found -> "."
let support = Filename.concat home "Library/Application Support/Tornado"

let lock path =
  let fd = Unix.openfile path [ O_RDWR; O_CREAT; O_CLOEXEC ] 0o600 in
  match Unix.lockf fd F_TLOCK 0 with
  | () -> Some fd
  | exception Unix.Unix_error _ -> Unix.close fd; None
;;

let stop = ref false

let on_signals () =
  let h = Sys.Signal_handle (fun _ -> if !stop then exit 130; stop := true) in
  List.iter (fun s -> Sys.set_signal s h) [ Sys.sigint; Sys.sigterm; Sys.sighup ]
;;

(* ---- behind the app: commands on stdin, events on stdout ---- *)

let service dir =
  Sys_.mkdir_p dir;
  let rec wait n =
    match lock (Filename.concat dir "lock") with
    | Some _ -> ()
    | None ->
      if n = 0 then (prerr_endline "tornado: already running"; exit 1);
      Unix.sleepf 0.25;
      wait (n - 1)
  in
  wait 1200;
  let default = { Ipc.defaults with dir = Filename.concat home "Downloads" } in
  let settings =
    match B.decode (Sys_.read_file (Filename.concat dir "settings")) with
    | v -> Ipc.settings_of_b default v
    | exception _ -> default
  in
  Engine.init ~save_dir:dir ~settings;
  let out = Buf.create 65536 in
  Unix.set_nonblock Unix.stdin;
  Unix.set_nonblock Unix.stdout;
  let send v = Buf.str out (Ipc.frame v) in
  let list () =
    if out.len = 0
    then
      send
        (Dict
           [ "ev", Str "list"
           ; "items", List (List.map (fun e -> Ipc.view_to_b (Engine.view e)) !Engine.entries)
           ; "free", Int (Sys_.free_space !Ctx.settings.dir)
           ; "port", B.of_int (Ctx.announce_port ()); "portnote", Str !Portmap.note ])
  in
  let tell_settings () = send (Dict [ "ev", Str "settings"; "s", Ipc.settings_to_b !Ctx.settings ]) in
  let problem ?title s =
    send (Dict ([ "ev", B.Str "error"; "msg", Str s ] @ match title with Some t -> [ "title", B.Str t ] | None -> []))
  in
  let command v =
    let entry f = Option.iter f (Option.bind (B.str "id" v) Engine.find) in
    (match B.str_or "" "cmd" v with
     | "add" ->
       (match Engine.add ~ask:(B.bool "ask" v) (B.str_or "" "src" v) (B.str_or !Ctx.settings.dir "dir" v) with
        | Ok _ -> ()
        | Error e -> problem e)
     | "pause" -> entry Engine.pause
     | "resume" ->
       entry (fun e ->
         match e.item, B.str "dir" v with
         | Engine.T t, Some dir when t.hold && t.root = "" ->
           (match Engine.ensure_dir dir with
            | Ok () -> Engine.set_dir t dir; Engine.resume e
            | Error msg -> problem ~title:"The transfer could not be started" msg)
         | _ -> Engine.resume e)
     | "files" ->
       entry (fun e ->
         match e.item with
         | T t ->
           let from = B.int_or 0 "from" v in
           let n, l = Torrent.files t from in
           send (Dict [ "ev", Str "files"; "id", Str (Engine.id e); "from", B.of_int from; "n", B.of_int n; "files", List l
                      ; "dir", Str t.dir; "name", Str t.title ])
         | W _ -> ())
     | "fstat" ->
       entry (fun e ->
         match e.item with
         | T t -> send (Dict (("ev", B.Str "fstat") :: ("id", Str (Engine.id e)) :: Torrent.file_state t (B.int_or (-1) "rev" v)))
         | W _ -> ())
     | "prio" ->
       entry (fun e ->
         match e.item with
         | T t ->
           (match Engine.set_prio e t (Torrent.ranges (B.list "set" v)) with
            | Ok () -> ()
            | Error msg -> problem ~title:"The files could not be chosen" msg);
           send (Dict (("ev", B.Str "fstat") :: ("id", Str (Engine.id e)) :: Torrent.file_state t (-1)))
         | W _ -> ())
     | "move" ->
       let ids = List.filter_map (function B.Str s -> Some s | _ -> None) (B.list "ids" v) in
       Engine.move ids (B.str_or "" "to" v)
     | "check" -> entry (fun e -> match e.item with Engine.T _ -> Engine.recheck e | W _ -> ())
     | "remove" -> entry (Engine.remove ~files:(B.bool "files" v))
     | "trash" ->
       entry (fun e ->
         let (v : Ipc.view) = Engine.view e in
         match Engine.trash e with
         | Ok () -> ()
         | Error msg -> send (Dict [ "ev", Str "notrash"; "id", Str v.id; "name", Str v.name; "msg", Str msg ]))
     | "detail" -> entry (fun e -> send (Dict (("ev", B.Str "detail") :: ("id", Str (Engine.id e)) :: Engine.detail e)))
     | "links" ->
       let ids = List.filter_map (function B.Str s -> Some s | _ -> None) (B.list "ids" v) in
       send
         (Dict
            [ "ev", Str "links"
            ; "links", List (List.filter_map (fun i -> Option.map (fun e -> B.Str (Engine.link e)) (Engine.find i)) ids) ])
     | "set" ->
       Ctx.settings := Ipc.settings_of_b !Ctx.settings (Option.value (B.get "s" v) ~default:(B.Dict []));
       Ctx.apply ();
       Engine.save_settings ();
       tell_settings ()
     | "quit" -> stop := true
     | _ -> ());
    list ()
  in
  let reader = Ipc.Reader.create () in
  let src = ref None in
  src
  := Some
       (Loop.add Unix.stdin (fun () -> 1) (fun _ ->
          if not (Ipc.Reader.read reader Unix.stdin command)
          then (
            stop := true;
            Option.iter Loop.remove !src)));
  ignore
    (Loop.add Unix.stdout
       (fun () -> if out.len > 0 then 2 else 0)
       (fun _ ->
         match Unix.write Unix.stdout out.b out.pos out.len with
         | n -> Buf.drop out n
         | exception Unix.Unix_error ((EAGAIN | EINTR), _, _) -> ()
         | exception Unix.Unix_error _ -> Buf.drop out out.len));
  (Engine.emit
   := function
      | Finished v -> send (Dict [ "ev", Str "done"; "item", Ipc.view_to_b v ])
      | Choose id -> send (Dict [ "ev", Str "choose"; "id", Str id ])
      | Problem s -> problem s);
  Engine.on_tick := list;
  tell_settings ();
  Engine.load_all ();
  list ();
  while not !stop do
    Engine.step ()
  done;
  Engine.shutdown ()
;;

(* ---- on a terminal ---- *)

let short s n =
  if String.length s <= n then s
  else (
    let rec cut k = if k > 0 && Char.code s.[k] land 0xc0 = 0x80 then cut (k - 1) else k in
    String.sub s 0 (cut (n - 3)) ^ "...")
;;

let seeding = ref false

let line (v : Ipc.view) =
  let sz = Torrent.size_text in
  let pct =
    if Int64.compare v.total 0L > 0 then Printf.sprintf "%5.1f%%" (Int64.to_float v.have *. 100. /. Int64.to_float v.total)
    else "      "
  in
  let detail =
    match v.state with
    | Checking -> "checking"
    | Metadata -> Printf.sprintf "getting the file list, %d peers" v.peers
    | Connecting -> "connecting"
    | Downloading ->
      let left = Int64.to_float (Int64.sub v.total v.have) in
      let eta =
        if v.down <= 0 || v.total < 0L then ""
        else (
          let s = left /. float_of_int v.down in
          if s > 360000. then ""
          else (
            let s = int_of_float s in
            Printf.sprintf ", %d:%02d:%02d left" (s / 3600) (s / 60 mod 60) (s mod 60)))
      in
      Printf.sprintf "%s of %s, %s/s, %d %s%s" (sz v.have)
        (if v.total < 0L then "?" else sz v.total)
        (sz (Int64.of_int v.down)) v.peers (if v.web then "connections" else "peers") eta
    | Seeding when not !seeding -> "done, " ^ sz v.total
    | Seeding -> Printf.sprintf "seeding, %s/s, %d peers, %s sent" (sz (Int64.of_int v.up)) v.receivers (sz v.uploaded)
    | Finished -> "done, " ^ sz v.total
    | Paused -> "stopped"
    | Waiting -> "waiting for its turn"
    | Choosing -> "waiting for the choice of files"
    | Retrying -> "waiting: " ^ v.note
    | Failed -> v.note
  in
  let note = if v.state = Downloading && v.peers = 0 && v.note <> "" then " (" ^ v.note ^ ")" else "" in
  pct, detail ^ note
;;

(* print what is in the torrents and leave *)
let list_files dir sources =
  let bad = ref false in
  let show (i : Metainfo.info) =
    Printf.printf "%s: %s in %d files\n" i.name (Text.size i.total) (Array.length i.files);
    Array.iteri
      (fun k (f : Metainfo.file) -> if not f.pad then Printf.printf "%5d %10s  %s\n" (k + 1) (Text.size f.length) (if f.path = "" then i.name else f.path))
      i.files;
    flush stdout
  in
  let problem s = prerr_endline ("tornado: " ^ s); bad := true in
  let links = List.filter Metainfo.is_magnet sources in
  List.iter
    (fun s ->
      if not (Metainfo.is_magnet s)
      then (
        match Metainfo.of_torrent (Sys_.read_file s) with
        | { info = Some i; _ } -> show i
        | _ -> ()
        | exception Metainfo.Invalid e -> problem (s ^ ": " ^ e)
        | exception Sys_error e -> problem e))
    sources;
  if links <> []
  then (
    let tmp = Filename.temp_dir "tornado" "" in
    Engine.init ~save_dir:tmp ~settings:{ !Ctx.settings with dir };
    (Engine.emit := function Problem s -> problem s | _ -> ());
    List.iter (fun s -> match Engine.add ~ask:true s dir with Ok _ -> () | Error e -> problem e) links;
    while (not !stop) && !Engine.entries <> [] do
      Engine.step ();
      List.iter
        (fun (e : Engine.entry) ->
          match e.item with
          | T { info = Some i; _ } -> show i; Engine.forget e
          | T { phase = Failed why; _ } -> problem why; Engine.forget e
          | _ -> ())
        !Engine.entries
    done;
    List.iter Engine.forget !Engine.entries;
    Array.iter (fun n -> Sys.remove (Filename.concat tmp n)) (Sys.readdir tmp);
    Unix.rmdir tmp);
  if !stop then exit 130;
  if !bad then exit 1
;;

let run dir seed check pick sources =
  let save = Filename.concat support "cli" in
  Sys_.mkdir_p save;
  let settings = { !Ctx.settings with dir } in
  Engine.init ~save_dir:save ~settings;
  let failed = ref false in
  seeding := seed;
  (Engine.emit := function Problem s -> prerr_endline ("tornado: " ^ s); failed := true | Finished _ | Choose _ -> ());
  let locks = Hashtbl.create 4 in
  let claim id =
    match lock (Filename.concat save (id ^ ".lock")) with
    | Some fd -> Hashtbl.replace locks id fd; true
    | None -> Printf.eprintf "tornado: another tornado is downloading %s\n%!" id; failed := true; false
  in
  let unlock id = try Unix.unlink (Filename.concat save (id ^ ".lock")) with Unix.Unix_error _ -> () in
  let restore id =
    if Sys.file_exists (Filename.concat save (id ^ ".item"))
    then
      Option.iter
        (fun (e : Engine.entry) ->
          (match e.item with T t -> t.paused <- false | W w -> w.paused <- false);
          Engine.entries := !Engine.entries @ [ e ];
          Engine.begin_item e;
          match e.item with T t when check -> Torrent.recheck t | _ -> ())
        (Engine.load_item (id ^ ".item"))
  in
  (if sources = []
   then
     Array.iter
       (fun n -> if Filename.check_suffix n ".item" then (let id = Filename.chop_suffix n ".item" in if claim id then restore id))
       (Sys.readdir save)
   else
     List.iter
       (fun s ->
         let id =
           try
             if Metainfo.is_magnet s then Some (Sys_.hex (Metainfo.of_magnet s).hash)
             else if Engine.is_url s then Some (Engine.web_id s dir)
             else Some (Sys_.hex (Metainfo.of_torrent (Sys_.read_file s)).hash)
           with Metainfo.Invalid _ | Sys_error _ -> None
         in
         match id with
         | Some id when not (claim id) -> ()
         | _ ->
           Option.iter restore id;
           (match Engine.add ~pick s dir with
            | Ok { item = T ({ info = Some i; _ } as t); _ } when pick <> [] ->
              let files = Array.length i.files in
              List.iter
                (fun (a, _, _) ->
                  if a >= files then (Printf.eprintf "tornado: %s has only %d files\n%!" t.title files; failed := true))
                pick
            | Ok _ -> ()
            | Error e -> prerr_endline ("tornado: " ^ e); failed := true))
       sources);
  if !Engine.entries = [] then (if sources = [] then print_endline "Nothing to continue."; exit (if !failed then 1 else 0));
  let tty = Unix.isatty Unix.stdout in
  let drawn = ref 0 in
  let last = Hashtbl.create 4 in
  let show () =
    let views = List.map Engine.view !Engine.entries in
    if tty
    then (
      if !drawn > 0 then Printf.printf "\027[%dA" !drawn;
      List.iter
        (fun (v : Ipc.view) ->
          let pct, d = line v in
          Printf.printf "\r\027[K%s\n\r\027[K%s %s\n" (short v.name 78) pct (short d 71))
        views;
      drawn := 2 * List.length views)
    else
      List.iter
        (fun (v : Ipc.view) ->
          let pct, d = line v in
          let key = v.state, (if v.total > 0L then Int64.to_int (Int64.div (Int64.mul v.have 10L) v.total) else 0) in
          if Hashtbl.find_opt last v.id <> Some key
          then (
            Hashtbl.replace last v.id key;
            Printf.printf "%s: %s %s\n" v.name (String.trim pct) d))
        views;
    flush stdout
  in
  let show () = try show () with Sys_error _ -> stop := true in
  Engine.on_tick := show;
  let is_done (v : Ipc.view) =
    match v.state with
    | Finished -> true
    | Seeding -> not seed
    | Failed -> failed := true; true
    | _ -> false
  in
  while (not !stop) && not (List.for_all (fun e -> is_done (Engine.view e)) !Engine.entries) do
    Engine.step ()
  done;
  show ();
  Engine.shutdown ();
  let finished = List.filter (fun (e : Engine.entry) ->
    match e.item with T t -> Torrent.complete t | W w -> w.phase = Web.Done) !Engine.entries in
  List.iter Engine.forget finished;
  Hashtbl.iter (fun id _ -> unlock id) locks;
  if !stop && List.length finished < List.length !Engine.entries + List.length finished then exit 130;
  if !failed then exit 1
;;

let () =
  let dir = ref "." and seed = ref false and check = ref false and engine = ref false in
  let state = ref support and sources = ref [] and pick = ref [] and list = ref false in
  let gateway s =
    match String.split_on_char ':' s with
    | [ ip; a; b ] when int_of_string_opt a <> None && int_of_string_opt b <> None ->
      Ctx.gateway := Some (ip, int_of_string a, int_of_string b)
    | _ -> raise (Arg.Bad "--gateway needs ADDRESS:PORT:PORT")
  in
  let choose s =
    match Metainfo.parse_files s with
    | l -> pick := l
    | exception Metainfo.Invalid e -> raise (Arg.Bad e)
  in
  let s = ref { Ipc.defaults with dir = "."; ratio = 0; active = 0; ask = false } in
  let spec =
    Arg.align
      [ "-d", Arg.Set_string dir, "DIR  download into DIR (default: the current folder)"
      ; "-s", Arg.Set seed, "  keep seeding when complete, until interrupted"
      ; "-c", Arg.Set check, "  check the files on the disk again first"
      ; "--list", Arg.Set list, "  show the files in the torrents and leave"
      ; "--files", Arg.String choose, "SPEC  which files to download: 2,5-7 or 3=skip or '*=low,1=high'"
      ; "--down", Arg.Int (fun n -> s := { !s with down_limit = max 0 n }), "N  limit the download speed to N KB/s"
      ; "--up", Arg.Int (fun n -> s := { !s with up_limit = max 0 n }), "N  limit the upload speed to N KB/s"
      ; "-p", Arg.Int (fun n -> s := { !s with port = n }), "PORT  listen on PORT (default: 51413)"
      ; "--listen", Arg.Set_string Ctx.listen_on, "ADDR  accept connections on this IPv4 address only"
      ; ( "--crypt"
        , Arg.Symbol
            ( [ "off"; "allowed"; "preferred"; "required" ]
            , fun x ->
                s := { !s with crypt = (match x with "off" -> 0 | "allowed" -> 1 | "preferred" -> 2 | _ -> 3) } )
        , "  encrypted connections to peers (default: preferred)" )
      ; "--no-dht", Arg.Clear Ctx.dht, "  ask only the trackers for peers"
      ; "--no-map", Arg.Unit (fun () -> s := { !s with map = false }), "  do not ask the router to open the port"
      ; "--gateway", Arg.String gateway, ""
      ; "-v", Arg.Set Sys_.verbose, "  write a log to stderr"
      ; "--engine", Arg.Set engine, "  serve the Tornado app on stdin and stdout"
      ; "--state", Arg.Set_string state, "DIR  where --engine keeps its state" ]
  in
  Arg.parse spec (fun x -> sources := x :: !sources) usage;
  if !Ctx.listen_on <> ""
  then (
    match Unix.inet_addr_of_string !Ctx.listen_on with
    | _ -> ()
    | exception Failure _ -> prerr_endline "tornado: --listen needs an IPv4 address"; exit 2);
  on_signals ();
  if !engine then service !state
  else (
    let dir = if Filename.is_relative !dir then Filename.concat (Sys.getcwd ()) !dir else !dir in
    let dir = if Filename.basename dir = "." then Filename.dirname dir else dir in
    if not (Sys.file_exists dir && Sys.is_directory dir) then (Printf.eprintf "tornado: no folder %s\n" dir; exit 1);
    Ctx.settings := { !s with ratio = (if !seed then -1 else 0) };
    if !list then list_files dir (List.rev !sources) else run dir !seed !check !pick (List.rev !sources))
;;
