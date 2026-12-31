open AppKit
open Runtime
open Cocoa
open Tornado_proto
module B = Bencode

let views : Ipc.view array ref = ref [||]
let settings = ref None
let free = ref (-1L)
let port_note = ref ""
let window = ref nil
let table = ref nil
let status_left = ref nil
let status_right = ref nil
let controller = ref nil
let finished = ref 0
let restarts = ref 0
let quitting = ref false
let app () = NSApplication.self |> NSApplicationClass.sharedApplication
let view i = if i >= 0 && i < Array.length !views then Some !views.(i) else None

let selection () =
  let picked i =
    Objc.(msg_send ~self:!table ~cmd:(selector "isRowSelected:") ~typ:(nsinteger @-> returning bool))
      (Signed.LLong.of_int i)
  in
  List.filteri (fun i _ -> picked i) (Array.to_list !views)
;;

let select ids =
  let set = get (cls "NSMutableIndexSet") "indexSet" in
  Array.iteri (fun i (v : Ipc.view) -> if List.mem v.id ids then int_ set "addIndex:" i) !views;
  !table |> NSTableView.selectRowIndexes set ~byExtendingSelection:false
;;

(* ---- what the engine says ---- *)

let validate_toolbar () =
  let t = get !window "toolbar" in
  if not (is_nil t) then call t "validateVisibleItems"
;;

let show_status () =
  let n = Array.length !views in
  let sum f = Array.fold_left (fun a v -> a + f v) 0 !views in
  let left =
    Printf.sprintf "%s%s"
      (if n = 1 then "1 transfer" else Printf.sprintf "%d transfers" n)
      (if !free >= 0L then Printf.sprintf ", %s free" (Text.size !free) else "")
  in
  call1 !status_left "setStringValue:" (str left);
  call1 !status_right "setStringValue:"
    (str
       (Printf.sprintf "\xe2\x86\x93 %s    \xe2\x86\x91 %s"
          (Text.speed (sum (fun (v : Ipc.view) -> v.down)))
          (Text.speed (sum (fun (v : Ipc.view) -> v.up)))))
;;

let badge () =
  call1 (get (app ()) "dockTile") "setBadgeLabel:"
    (str (if !finished = 0 then "" else string_of_int !finished))
;;

let on_list v =
  let l = Array.of_list (List.map Ipc.view_of_b (B.list "items" v)) in
  let old = !views in
  free := B.int64_or (-1L) "free" v;
  port_note := B.str_or "" "portnote" v;
  if l <> old
  then (
    let ids a = Array.map (fun (v : Ipc.view) -> v.id) a in
    if ids l <> ids old
    then (
      let keep = List.map (fun (v : Ipc.view) -> v.id) (selection ()) in
      views := l;
      call !table "reloadData";
      select keep)
    else (
      views := l;
      flag !table "setNeedsDisplay:" true);
    show_status ();
    validate_toolbar ())
;;

(* ---- commands ---- *)

let command_on views c = List.iter (fun (v : Ipc.view) -> Link.command c [ "id", B.Str v.id ]) views

let add src =
  let ask = match !settings with Some (s : Ipc.settings) -> s.ask | None -> true in
  Link.command "add" [ "src", B.Str src; "ask", B.of_bool ask ]
;;

(* one that waits for the choice of files gets its window instead *)
let resume l =
  let asking, l = List.partition (fun (v : Ipc.view) -> v.state = Choosing) l in
  List.iter (fun (v : Ipc.view) -> Files.open_ v.id ~asking:true) asking;
  command_on l "resume"
;;

let has_files (v : Ipc.view) = (not v.web) && v.state <> Metadata
let show_files () =
  List.iter (fun (v : Ipc.view) -> if has_files v then Files.open_ v.id ~asking:(v.state = Choosing)) (selection ())
;;

let is_link s =
  let low = String.lowercase_ascii s in
  List.exists
    (fun p -> String.length low > String.length p && String.sub low 0 (String.length p) = p)
    [ "magnet:?"; "http://"; "https://"; "ftp://"; "ftps://" ]
;;

let links s =
  String.split_on_char '\n' (String.map (function '\r' -> '\n' | c -> c) s)
  |> List.map String.trim |> List.filter is_link
;;

let pasteboard_text pb = to_string (get1 pb "stringForType:" (constant "NSStringPboardType"))
let general () = get (cls "NSPasteboard") "generalPasteboard"

let open_files () =
  let panel = get (cls "NSOpenPanel") "openPanel" in
  flag panel "setAllowsMultipleSelection:" true;
  flag panel "setCanChooseDirectories:" false;
  call1 panel "setAllowedFileTypes:" (array [ str "torrent" ]);
  if get_int panel "runModal" = 1
  then List.iter (fun u -> add (to_string (get u "path"))) (list_of (get panel "URLs"))
;;

let open_address () =
  let text = match links (pasteboard_text (general ())) with s :: _ -> s | [] -> "" in
  let f = field ~text 0. 0. 380. 22. in
  if alert ~accessory:f "Download from an address" "A web address or a magnet link:" [ "Download"; "Cancel" ] = 0
  then (
    let s = String.trim (string_of_control f) in
    if s <> ""
    then
      if is_link s then add s
      else ignore (alert "This address cannot be used" "Tornado handles http, https, ftp and magnet addresses." [ "OK" ]))
;;

let paste () = List.iter add (links (pasteboard_text (general ())))

let reveal (v : Ipc.view) =
  let ws = get (cls "NSWorkspace") "sharedWorkspace" in
  let path = if Sys.file_exists v.path then v.path else Filename.dirname v.path in
  ignore
    (Objc.(
       msg_send ~self:ws ~cmd:(selector "selectFile:inFileViewerRootedAtPath:")
         ~typ:(id @-> id @-> returning bool))
       (str path) (str ""))
;;

let what = function
  | [ (v : Ipc.view) ] -> Printf.sprintf "\xe2\x80\x9c%s\xe2\x80\x9d" v.name
  | l -> Printf.sprintf "%d transfers" (List.length l)
;;

let remove () =
  match selection () with
  | [] -> ()
  | l ->
    let unfinished = List.exists (fun (v : Ipc.view) -> v.state <> Finished && v.state <> Seeding) l in
    if (not unfinished)
       || alert (Printf.sprintf "Remove %s from the list?" (what l))
            "The transfer is not complete. The files stay on the disk." [ "Remove"; "Cancel" ] = 0
    then List.iter (fun (v : Ipc.view) -> Link.command "remove" [ "id", B.Str v.id ]) l
;;

let trash () =
  match selection () with
  | [] -> ()
  | l ->
    if alert (Printf.sprintf "Move %s to the Trash?" (what l))
         "The downloaded files are moved to the Trash and the transfer leaves the list."
         [ "Move to Trash"; "Cancel" ] = 0
    then command_on l "trash"
;;

let no_trash v =
  if alert ~style:2
       (Printf.sprintf "\xe2\x80\x9c%s\xe2\x80\x9d could not be moved to the Trash." (B.str_or "" "name" v))
       "Delete it immediately? This cannot be undone." [ "Delete"; "Cancel" ] = 0
  then Link.command "remove" [ "id", B.Str (B.str_or "" "id" v); "files", B.of_bool true ]
;;

let copy_links () =
  match selection () with
  | [] -> ()
  | l -> Link.command "links" [ "ids", B.List (List.map (fun (v : Ipc.view) -> B.Str v.id) l) ]
;;

let copy_text s =
  let pb = general () in
  let kind = constant "NSStringPboardType" in
  ignore
    (Objc.(msg_send ~self:pb ~cmd:(selector "declareTypes:owner:") ~typ:(id @-> id @-> returning nsinteger))
       (array [ kind ]) nil);
  ignore
    (Objc.(msg_send ~self:pb ~cmd:(selector "setString:forType:") ~typ:(id @-> id @-> returning bool))
       (str s) kind)
;;

let move where =
  Link.command "move"
    [ "ids", B.List (List.map (fun (v : Ipc.view) -> B.Str v.id) (selection ())); "to", Str where ]
;;

let toggle (v : Ipc.view) = if Row.offers_pause v then command_on [ v ] "pause" else resume [ v ]

let clicked () =
  match view (get_int !table "clickedRow") with
  | None -> ()
  | Some v ->
    let p = Objc.(msg_send_stret ~self:(get (app ()) "currentEvent") ~cmd:(selector "locationInWindow")
                    ~typ:(returning CoreGraphics.CGPoint.t) ~return_type:CoreGraphics.CGPoint.t) in
    let p =
      Objc.(
        msg_send_stret ~self:!table ~cmd:(selector "convertPoint:fromView:")
          ~typ:(CoreGraphics.CGPoint.t @-> id @-> returning CoreGraphics.CGPoint.t)
          ~return_type:CoreGraphics.CGPoint.t)
        p nil
    in
    let row = get_int !table "clickedRow" in
    let x, y, w, _ = coords (!table |> NSTableView.rectOfRow row) in
    (match
       Row.hit (x +. w -. CoreGraphics.CGPoint.x p) (CoreGraphics.CGPoint.y p -. y)
     with
     | `Toggle -> toggle v
     | `Reveal -> reveal v
     | `Row -> ())
;;

type prefs =
  { p_window : Objc.object_t
  ; p_dir : Objc.object_t
  ; p_down : Objc.object_t
  ; p_up : Objc.object_t
  ; p_port : Objc.object_t
  ; p_ratio : Objc.object_t
  ; p_active : Objc.object_t
  ; p_ask : Objc.object_t
  ; p_crypt : Objc.object_t
  ; p_map : Objc.object_t
  ; p_note : Objc.object_t
  }

let prefs : prefs option ref = ref None
(* ---- what the engine says, continued ---- *)

let on_event v =
  match B.str_or "" "ev" v with
  | "list" -> restarts := 0; on_list v; Inspector.follow (selection ()); Files.follow !views; Files.tick ();
    Option.iter (fun p -> call1 p.p_note "setStringValue:" (str !port_note)) !prefs
  | "detail" -> Inspector.answer v
  | "files" -> Files.on_files v
  | "fstat" -> Files.on_state v
  | "choose" -> Files.open_ (B.str_or "" "id" v) ~asking:true
  | "settings" ->
    settings := Option.map (Ipc.settings_of_b Ipc.defaults) (B.get "s" v)
  | "error" -> ignore (alert (B.str_or "The transfer could not be added" "title" v) (B.str_or "" "msg" v) [ "OK" ])
  | "done" ->
    if not (get_int (app ()) "isActive" land 255 <> 0)
    then (
      incr finished;
      badge ();
      int_ (app ()) "requestUserAttention:" 10)
  | "notrash" -> no_trash v
  | "links" ->
    let l = List.filter_map (function B.Str s -> Some s | _ -> None) (B.list "links" v) in
    if l <> [] then copy_text (String.concat "\n" l)
  | _ -> ()
;;

let poll () =
  let events = ref [] in
  let alive = Link.poll (fun v -> events := v :: !events) in
  List.iter on_event (List.rev !events);
  if (not alive) && not !quitting
  then (
    incr restarts;
    if !restarts <= 3 then (Files.forget_state (); Link.start ())
    else
      ignore
        (alert ~style:2 "The download engine has stopped"
           "Tornado could not start its engine again. Quit and reopen Tornado; interrupted transfers \
            will continue where they were."
           [ "OK" ]))
;;

(* ---- preferences ---- *)

let ratios = [ "Do not seed", 0; "Until ratio 1", 100; "Until ratio 2", 200; "Until ratio 3", 300; "Forever", -1 ]
let encryption = [ "Never"; "When a peer wants it"; "Whenever possible"; "Always; no other peers" ]

let make_prefs target =
  let rows = 9 in
  let height = 66. +. (34. *. float_of_int rows) in
  let win = make_window "Preferences" 460. height 3 in
  let content = get win "contentView" in
  let add v = call1 content "addSubview:" v; v in
  let row i text = ignore (add (label ~right:true text 12. (height -. 38. -. (34. *. float_of_int i)) 150.)) in
  let y i = height -. 41. -. (34. *. float_of_int i) in
  row 0 "Download to:";
  row 2 "Download limit:";
  row 3 "Upload limit:";
  row 4 "Seed torrents:";
  row 5 "Downloads at once:";
  row 6 "Encryption:";
  row 7 "Port for peers:";
  let dir = add (field 170. (y 0) 190. 22.) in
  int_ (get dir "cell") "setLineBreakMode:" 5;
  ignore (add (button target "Choose\xe2\x80\xa6" "chooseFolder:" 362. (y 0 -. 4.) 92.));
  let ask = add (check "Choose files and folder for each torrent" 168. (y 1 +. 6.) 280.) in
  let down = add (field 170. (y 2) 70. 22.) in
  ignore (add (label "KB/s  (0: no limit)" 246. (y 2 +. 3.) 180.));
  let up = add (field 170. (y 3) 70. 22.) in
  ignore (add (label "KB/s  (0: no limit)" 246. (y 3 +. 3.) 180.));
  let popup i w titles =
    let p =
      add
        (Objc.(
           msg_send ~self:(alloc (cls "NSPopUpButton")) ~cmd:(selector "initWithFrame:pullsDown:")
             ~typ:(CoreGraphics.CGRect.t @-> bool @-> returning id))
           (rect 168. (y i -. 2.) w 26.) false)
    in
    List.iter (fun t -> call1 p "addItemWithTitle:" (str t)) titles;
    p
  in
  let ratio = popup 4 160. (List.map fst ratios) in
  let crypt = popup 6 240. encryption in
  let active = add (field 170. (y 5) 70. 22.) in
  ignore (add (label "(0: no limit)" 246. (y 5 +. 3.) 180.));
  let port = add (field 170. (y 7) 70. 22.) in
  ignore (add (label "used after a restart" 246. (y 7 +. 3.) 180.));
  let map = add (check "Ask the router to open it" 168. (y 8 +. 12.) 280.) in
  let note = add (label ~small:true "" 170. (y 8 -. 6.) 280.) in
  let ok = add (button target "Save" "savePreferences:" 362. 12. 86.) in
  call1 ok "setKeyEquivalent:" (str "\r");
  let cancel = add (button target "Cancel" "closePreferences:" 274. 12. 86.) in
  call1 cancel "setKeyEquivalent:" (str "\027");
  call win "center";
  { p_window = win; p_dir = dir; p_down = down; p_up = up; p_port = port; p_ratio = ratio; p_active = active; p_ask = ask; p_crypt = crypt; p_map = map; p_note = note }
;;

let show_prefs target =
  match !settings with
  | None -> ()
  | Some s ->
    let p = match !prefs with Some p -> p | None -> let p = make_prefs target in prefs := Some p; p in
    let set f v = call1 f "setStringValue:" (str v) in
    set p.p_dir s.dir;
    set p.p_down (string_of_int s.down_limit);
    set p.p_up (string_of_int s.up_limit);
    set p.p_port (string_of_int s.port);
    set p.p_active (string_of_int s.active);
    int_ p.p_ask "setState:" (Bool.to_int s.ask);
    int_ p.p_crypt "selectItemAtIndex:" s.crypt;
    int_ p.p_map "setState:" (Bool.to_int s.map);
    let rec index i = function [] -> 2 | (_, r) :: l -> if r = s.ratio then i else index (i + 1) l in
    int_ p.p_ratio "selectItemAtIndex:" (index 0 ratios);
    call1 p.p_window "makeKeyAndOrderFront:" nil
;;

let save_prefs () =
  match !prefs, !settings with
  | Some p, Some s ->
    let num f d = match int_of_string_opt (String.trim (string_of_control f)) with Some n when n >= 0 -> n | _ -> d in
    let dir = String.trim (string_of_control p.p_dir) in
    let s =
      { Ipc.dir = (if dir = "" then s.dir else dir)
      ; down_limit = num p.p_down s.down_limit
      ; up_limit = num p.p_up s.up_limit
      ; port = num p.p_port s.port
      ; ratio = snd (List.nth ratios (max 0 (get_int p.p_ratio "indexOfSelectedItem")))
      ; active = num p.p_active s.active; ask = get_int p.p_ask "state" = 1
      ; crypt = max 0 (get_int p.p_crypt "indexOfSelectedItem")
      ; map = get_int p.p_map "state" = 1 }
    in
    if Sys.file_exists s.dir && Sys.is_directory s.dir
    then (
      Link.command "set" [ "s", Ipc.settings_to_b s ];
      call1 p.p_window "orderOut:" nil)
    else ignore (alert "This folder does not exist" s.dir [ "OK" ])
  | _ -> ()
;;

let choose_folder () =
  Option.iter
    (fun p ->
      let panel = get (cls "NSOpenPanel") "openPanel" in
      flag panel "setCanChooseDirectories:" true;
      flag panel "setCanChooseFiles:" false;
      flag panel "setCanCreateDirectories:" true;
      if get_int panel "runModal" = 1
      then
        match list_of (get panel "URLs") with
        | u :: _ -> call1 p.p_dir "setStringValue:" (get u "path")
        | [] -> ())
    !prefs
;;

(* ---- which commands make sense now ---- *)

let enabled item =
  let action = Objc.(msg_send ~self:item ~cmd:(selector "action") ~typ:(returning _SEL)) in
  let any f = List.exists f in
  if Ctypes.(is_null (coerce Objc._SEL (ptr void) action)) then true
  else (
    match string_of_selector action with
    | "pauseSelected:" -> any Row.can_pause (selection ())
    | "resumeSelected:" -> any Row.can_resume (selection ())
    | "pauseAll:" -> any Row.can_pause (Array.to_list !views)
    | "resumeAll:" -> any Row.can_resume (Array.to_list !views)
    | "removeSelected:" | "trashSelected:" | "revealSelected:" | "copyLinks:" -> selection () <> []
    | "moveUp:" | "moveDown:" -> selection () <> [] && Array.length !views > 1
    | "showFiles:" -> any has_files (selection ())
    | "checkSelected:" -> any (fun (v : Ipc.view) -> not v.web) (selection ())
    | "paste:" -> links (pasteboard_text (general ())) <> []
    | _ -> true)
;;

(* ---- toolbar ---- *)

let tool_items =
  let icon draw = lazy (new_image 32. 32. draw) in
  let dark = lazy (color 0.30 0.30 0.32) and warm = lazy (color 0.80 0.25 0.20) in
  let box c x y w h = polygon (Lazy.force c) [ x, y; x +. w, y; x +. w, y +. h; x, y +. h ] in
  let good = lazy (color 0.25 0.60 0.28) in
  [ "open", ("Open", "Add a torrent file", "openTorrent:", lazy (get (get1 (get (cls "NSWorkspace") "sharedWorkspace") "iconForFileType:" (str "'fldr'")) "copy"))
  ; "address", ("Address", "Download a web address or a magnet link", "openAddress:", lazy (named_image "NSNetwork"))
  ; "remove", ("Remove", "Remove from the list", "removeSelected:", icon (fun () ->
      polygon (Lazy.force warm) [ 7., 10.; 10., 7.; 16., 13.; 22., 7.; 25., 10.; 19., 16.; 25., 22.; 22., 25.; 16., 19.; 10., 25.; 7., 22.; 13., 16. ]))
  ; "trash", ("Trash", "Move the files to the Trash", "trashSelected:", lazy (
      let img = named_image "NSTrashFull" in
      if not (is_nil img) then img
      else
        new_image 32. 32. (fun () ->
          box dark 9. 6. 14. 15.;
          box dark 7. 22. 18. 3.;
          box dark 13. 25. 6. 2.)))
  ; "pause", ("Pause", "Pause the selected transfers", "pauseSelected:", icon (fun () -> box dark 9. 7. 5. 18.; box dark 18. 7. 5. 18.))
  ; "resume", ("Resume", "Resume the selected transfers", "resumeSelected:", icon (fun () -> polygon (Lazy.force good) [ 10., 6.; 25., 16.; 10., 26. ]))
  ; "info", ("Info", "Show or hide the Info window", "toggleInfo:", lazy (named_image "NSInfo"))
  ]
;;

let tool_order =
  [ "open"; "address"; "remove"; "trash"; "NSToolbarSeparatorItem"; "pause"; "resume"; "NSToolbarFlexibleSpaceItem"; "info" ]
;;

let tool_item name =
  match List.assoc_opt name tool_items with
  | None -> nil
  | Some (title, tip, action, image) ->
    let i = get1 (alloc (cls "NSToolbarItem")) "initWithItemIdentifier:" (str name) in
    call1 i "setLabel:" (str title);
    call1 i "setPaletteLabel:" (str title);
    call1 i "setToolTip:" (str tip);
    call1 i "setImage:" (Lazy.force image);
    call1 i "setTarget:" !controller;
    Objc.(msg_send ~self:i ~cmd:(selector "setAction:") ~typ:(_SEL @-> returning void)) (selector action);
    i
;;

(* ---- classes ---- *)

let cell_class =
  lazy
    (Class.define "TornadoRowCell" ~superclass:(cls "NSCell")
       ~methods:
         [ Define.method_spec ~cmd:(selector "drawWithFrame:inView:")
             ~typ:Objc.(CoreGraphics.CGRect.t @-> id @-> returning void)
             ~enc:"v40@0:4{_NSRect={_NSPoint=ff}{_NSSize=ff}}8@24"
             (fun self _cmd frame _view ->
               guard () (fun () ->
                 match view (int_of_number (get self "objectValue")) with
                 | Some v -> Row.draw v frame ~dark:(get_int self "interiorBackgroundStyle" = 1)
                 | None -> ())) ])
;;

let dropped info =
  let pb = get info "draggingPasteboard" in
  let files =
    list_of (get1 pb "propertyListForType:" (constant "NSFilenamesPboardType"))
    |> List.map to_string
    |> List.filter (fun f -> Filename.check_suffix (String.lowercase_ascii f) ".torrent")
  in
  if files <> [] then files else links (pasteboard_text pb)
;;

let controller_class =
  lazy
    (Class.define "TornadoController"
       ~methods:
         [ action "tick:" (fun _ _ -> poll ())
         ; action "openTorrent:" (fun _ _ -> open_files ())
         ; action "openAddress:" (fun _ _ -> open_address ())
         ; action "paste:" (fun _ _ -> paste ())
         ; action "pauseSelected:" (fun _ _ -> command_on (List.filter Row.can_pause (selection ())) "pause")
         ; action "resumeSelected:" (fun _ _ -> resume (List.filter Row.can_resume (selection ())))
         ; action "showFiles:" (fun _ _ -> show_files ())
         ; action "pauseAll:" (fun _ _ -> command_on (List.filter Row.can_pause (Array.to_list !views)) "pause")
         ; action "resumeAll:" (fun _ _ ->
             command_on (List.filter (fun (v : Ipc.view) -> Row.can_resume v && v.state <> Choosing) (Array.to_list !views)) "resume")
         ; action "checkSelected:" (fun _ _ -> command_on (selection ()) "check")
         ; action "revealSelected:" (fun _ _ -> List.iter reveal (selection ()))
         ; action "moveUp:" (fun _ _ -> move "up")
         ; action "moveDown:" (fun _ _ -> move "down")
         ; action "removeSelected:" (fun _ _ -> remove ())
         ; action "trashSelected:" (fun _ _ -> trash ())
         ; action "copyLinks:" (fun _ _ -> copy_links ())
         ; action "clicked:" (fun _ _ -> clicked ())
         ; action "doubleClicked:" (fun _ _ ->
             Option.iter
               (fun (v : Ipc.view) -> if v.state = Choosing then resume [ v ] else reveal v)
               (view (get_int !table "clickedRow")))
         ; action "showPreferences:" (fun self _ -> show_prefs self)
         ; action "savePreferences:" (fun _ _ -> save_prefs ())
         ; action "closePreferences:" (fun _ _ -> Option.iter (fun p -> call1 p.p_window "orderOut:" nil) !prefs)
         ; action "chooseFolder:" (fun _ _ -> choose_folder ())
         ; action "showWindow:" (fun _ _ -> call1 !window "makeKeyAndOrderFront:" nil)
         ; question "validateMenuItem:" enabled
         ; question "validateToolbarItem:" enabled
         ; action "tableViewSelectionDidChange:" (fun _ _ ->
             validate_toolbar ();
             Inspector.follow (selection ()))
         ; action "toggleInfo:" (fun _ _ -> Inspector.toggle (selection ()))
         ; NSTableViewDataSource.numberOfRowsInTableView' (fun _ _ _ ->
             Signed.LLong.of_int (Array.length !views))
         ; NSTableViewDataSource.tableView'objectValueForTableColumn'row' (fun _ _ _ _ row ->
             guard nil (fun () -> number (Signed.LLong.to_int row)))
         ; NSTableViewDataSource.tableView'validateDrop'proposedRow'proposedDropOperation'
             (fun _ _ _ info _ _ ->
               guard Unsigned.ULLong.zero (fun () ->
                 if dropped info = [] then Unsigned.ULLong.zero
                 else (
                   Objc.(
                     msg_send ~self:!table ~cmd:(selector "setDropRow:dropOperation:")
                       ~typ:(nsinteger @-> nsinteger @-> returning void))
                     (Signed.LLong.of_int (-1)) (Signed.LLong.of_int 0);
                   Unsigned.ULLong.one)))
         ; NSTableViewDataSource.tableView'acceptDrop'row'dropOperation' (fun _ _ _ info _ _ ->
             guard false (fun () ->
               List.iter add (dropped info);
               true))
         ; NSApplicationDelegate.application'openFile' (fun _ _ _ path ->
             guard false (fun () ->
               add (to_string path);
               true))
         ; Method.define ~cmd:(selector "openURL:reply:") ~args:Objc_type.[ id; id ] ~return:Objc_type.void
             (fun _ _ event _ ->
               guard () (fun () ->
                 let d =
                   Objc.(
                     msg_send ~self:event ~cmd:(selector "paramDescriptorForKeyword:")
                       ~typ:(uint32_t @-> returning id))
                     (Unsigned.UInt32.of_string "0x2d2d2d2d")
                 in
                 List.iter add (links (to_string (get d "stringValue")))))
         ; answer "toolbarDefaultItemIdentifiers:" (fun _ -> array (List.map str tool_order))
         ; answer "toolbarAllowedItemIdentifiers:" (fun _ -> array (List.map str (tool_order @ [ "NSToolbarSpaceItem" ])))
         ; Method.define ~cmd:(selector "toolbar:itemForItemIdentifier:willBeInsertedIntoToolbar:")
             ~args:Objc_type.[ id; id; bool ] ~return:Objc_type.id
             (fun _ _ _ name _ -> guard nil (fun () -> tool_item (to_string name)))
         ; action "applicationDidBecomeActive:" (fun _ _ -> finished := 0; badge ())
         ; Method.define ~cmd:(selector "applicationShouldHandleReopen:hasVisibleWindows:")
             ~args:Objc_type.[ id; bool ] ~return:Objc_type.bool
             (fun _ _ _ visible ->
               if not visible then guard () (fun () -> call1 !window "makeKeyAndOrderFront:" nil);
               true)
         ; action "applicationWillTerminate:" (fun _ _ ->
             quitting := true;
             Link.command "quit" [])
         ])
;;

(* ---- building it ---- *)

let build_menu target =
  let t title action key = menu_item ~target title action key in
  let holder title items = fst (submenu title items) in
  let services = menu "Services" [] in
  let services_item = menu_item "Services" "" "" in
  services_item |> NSMenuItem.setSubmenu services;
  let others = menu_item "Hide Others" "hideOtherApplications:" "h" in
  int_ others "setKeyEquivalentModifierMask:" 0x180000;
  let backspace title action mask =
    let i = t title action "\b" in
    int_ i "setKeyEquivalentModifierMask:" mask;
    i
  in
  let with_option title action key =
    let i = t title action key in
    int_ i "setKeyEquivalentModifierMask:" 0x180000;
    i
  in
  let resume_all = t "Resume All" "resumeAll:" "" and pause_all = t "Pause All" "pauseAll:" "" in
  let win, win_menu =
    submenu "Window"
      [ menu_item "Minimize" "performMiniaturize:" "m"; menu_item "Zoom" "performZoom:" ""; separator ()
      ; t "Transfers" "showWindow:" "1" ]
  in
  let bar =
    menu ""
      [ holder "Tornado"
          [ menu_item "About Tornado" "orderFrontStandardAboutPanel:" ""; separator ()
          ; t "Preferences\xe2\x80\xa6" "showPreferences:" ","; separator (); services_item; separator ()
          ; menu_item "Hide Tornado" "hide:" "h"; others; menu_item "Show All" "unhideAllApplications:" ""
          ; separator (); menu_item "Quit Tornado" "terminate:" "q" ]
      ; holder "File"
          [ t "Open Torrent\xe2\x80\xa6" "openTorrent:" "o"; t "Open Address\xe2\x80\xa6" "openAddress:" "u"
          ; separator (); menu_item "Close" "performClose:" "w" ]
      ; holder "Edit"
          [ menu_item "Undo" "undo:" "z"; separator (); menu_item "Cut" "cut:" "x"; menu_item "Copy" "copy:" "c"
          ; menu_item "Paste" "paste:" "v"; menu_item "Select All" "selectAll:" "a" ]
      ; holder "Transfers"
          [ t "Pause" "pauseSelected:" "."; t "Resume" "resumeSelected:" "/"; pause_all; resume_all
          ; separator (); with_option "Move Up" "moveUp:" "\xef\x9c\x80"; with_option "Move Down" "moveDown:" "\xef\x9c\x81"
          ; separator (); t "Info" "toggleInfo:" "i"; t "Files\xe2\x80\xa6" "showFiles:" "I"; t "Show in Finder" "revealSelected:" "r"; t "Copy Link" "copyLinks:" ""
          ; t "Check Again" "checkSelected:" ""
          ; separator (); backspace "Remove from List" "removeSelected:" 0x100000
          ; backspace "Move to Trash" "trashSelected:" 0x180000 ]
      ; win ]
  in
  call1 (app ()) "setMainMenu:" bar;
  call1 (app ()) "setServicesMenu:" services;
  call1 (app ()) "setWindowsMenu:" win_menu
;;

let build_window target =
  let win = make_window "Tornado" 560. 420. 15 in
  let content = get win "contentView" in
  let bottom = 24. in
  let scroll = alloc NSScrollView.self |> NSScrollView.initWithFrame (rect 0. bottom 560. (420. -. bottom)) in
  flag scroll "setHasVerticalScroller:" true;
  int_ scroll "setAutoresizingMask:" 18;
  let tv = alloc NSTableView.self |> NSTableView.initWithFrame (rect 0. 0. 560. 396.) in
  let column = get1 (alloc NSTableColumn.self) "initWithIdentifier:" (str "row") in
  call1 column "setDataCell:" (_new_ (Lazy.force cell_class));
  float_ column "setWidth:" 540.;
  flag column "setEditable:" false;
  int_ column "setResizingMask:" 1;
  call1 tv "addTableColumn:" column;
  call1 tv "setHeaderView:" nil;
  float_ tv "setRowHeight:" Row.height;
  int_ tv "setColumnAutoresizingStyle:" 1;
  flag tv "setUsesAlternatingRowBackgroundColors:" true;
  flag tv "setAllowsMultipleSelection:" true;
  call1 tv "setDataSource:" target;
  call1 tv "setDelegate:" target;
  tv |> NSControl.setTarget target;
  tv |> NSControl.setAction (selector "clicked:");
  tv |> NSTableView.setDoubleAction (selector "doubleClicked:");
  call1 tv "registerForDraggedTypes:"
    (array [ constant "NSFilenamesPboardType"; constant "NSStringPboardType"; constant "NSURLPboardType" ]);
  let _, context =
    submenu ""
      [ menu_item ~target "Pause" "pauseSelected:" ""; menu_item ~target "Resume" "resumeSelected:" ""
      ; menu_item ~target "Files\xe2\x80\xa6" "showFiles:" ""; menu_item ~target "Show in Finder" "revealSelected:" ""; menu_item ~target "Copy Link" "copyLinks:" ""
      ; menu_item ~target "Check Again" "checkSelected:" ""
      ; separator (); menu_item ~target "Remove from List" "removeSelected:" ""
      ; menu_item ~target "Move to Trash" "trashSelected:" "" ]
  in
  call1 tv "setMenu:" context;
  call1 scroll "setDocumentView:" tv;
  let left = label ~small:true "" 10. 3. 300. and right = label ~small:true ~right:true "" 320. 3. 226. in
  int_ left "setAutoresizingMask:" 32;
  int_ right "setAutoresizingMask:" 33;
  List.iter (call1 content "addSubview:") [ scroll; left; right ];
  Objc.(
    msg_send ~self:win ~cmd:(selector "setContentBorderThickness:forEdge:")
      ~typ:(cgfloat @-> nsinteger @-> returning void))
    bottom (Signed.LLong.of_int 1);
  table := tv;
  status_left := left;
  status_right := right;
  window := win;
  let bar = get1 (alloc (cls "NSToolbar")) "initWithIdentifier:" (str "main") in
  call1 bar "setDelegate:" target;
  flag bar "setAllowsUserCustomization:" true;
  flag bar "setAutosavesConfiguration:" true;
  call1 win "setToolbar:" bar;
  Objc.(msg_send ~self:win ~cmd:(selector "setMinSize:") ~typ:(CoreGraphics.CGSize.t @-> returning void))
    (CoreGraphics.CGSize.init ~width:380. ~height:200.);
  call win "center";
  ignore (get1 win "setFrameAutosaveName:" (str "main"));
  show_status ();
  call1 win "makeKeyAndOrderFront:" nil
;;

let handle_urls target =
  let code s = Unsigned.UInt32.of_string (Printf.sprintf "0x%02x%02x%02x%02x" (Char.code s.[0]) (Char.code s.[1]) (Char.code s.[2]) (Char.code s.[3])) in
  Objc.(
    msg_send ~self:(get (cls "NSAppleEventManager") "sharedAppleEventManager")
      ~cmd:(selector "setEventHandler:andSelector:forEventClass:andEventID:")
      ~typ:(id @-> _SEL @-> uint32_t @-> uint32_t @-> returning void))
    target (selector "openURL:reply:") (code "GURL") (code "GURL")
;;

let run ?(ready = ignore) () =
  Sys.set_signal Sys.sigpipe Signal_ignore;
  Link.start ();
  let app = app () in
  if Objc.(msg_send ~self:app ~cmd:(selector "respondsToSelector:") ~typ:(_SEL @-> returning bool))
       (selector "setActivationPolicy:")
  then ignore (get_int1 app "setActivationPolicy:" nil);
  let target = alloc (Lazy.force controller_class) |> init in
  controller := target;
  call1 app "setDelegate:" target;
  build_menu target;
  build_window target;
  handle_urls target;
  timer target "tick:" 0.2;
  flag app "activateIgnoringOtherApps:" true;
  ready target;
  call app "run"
;;
