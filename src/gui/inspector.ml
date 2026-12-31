(* The Info window: follows the selection, asks the engine once a second while it is open. *)
open AppKit
open Runtime
open Cocoa
open Tornado_proto
module B = Bencode

let window = ref nil
let current : Ipc.view option ref = ref None
let detail = ref (B.Dict [])
let asked = ref 0.
let values = ref []            (* the fields of the first tab *)
let tables : (char * Objc.object_t) list ref = ref []
let rows : (char, B.t array) Hashtbl.t = Hashtbl.create 4
let rows_of k = Option.value (Hashtbl.find_opt rows k) ~default:[||]
let is_open () = (not (is_nil !window)) && get_int !window "isVisible" land 255 <> 0

(* ---- what the cells say ---- *)

let speed n = if n = 0 then "" else Text.speed n
let count n = if n < 0 then "" else string_of_int n

let web_cell id w =
  match id, B.str_or "" "note" w, B.int_or 0 "conns" w with
  | "t:url", _, _ -> B.str_or "" "url" w
  | "t:note", "", 0 -> "Web server"
  | "t:note", "", _ -> "Web server, " ^ Text.speed (B.int_or 0 "down" w)
  | "t:note", s, _ -> s
  | _ -> ""
;;

let cell id r =
  match B.get "web" r with
  | Some w -> web_cell id w
  | None ->
  let s k = B.str_or "" k r and i k = B.int_or 0 k r in
  match id with
  | "p:ip" -> Printf.sprintf (if String.contains (s "ip") ':' then "[%s]:%d" else "%s:%d") (s "ip") (i "port")
  | "p:client" -> s "client"
  | "p:enc" -> if i "enc" <> 0 then "yes" else ""
  | "p:part" -> Printf.sprintf "%d%%" (i "part" / 10)
  | "p:down" -> speed (i "down")
  | "p:up" -> speed (i "up")
  | "t:url" -> s "url"
  | "t:note" ->
    if s "note" <> "" then s "note"
    else if i "busy" <> 0 then "Asking"
    else if i "ok" <> 0 then Printf.sprintf "%s, next in %s" (match i "peers" with 1 -> "1 peer" | n -> Printf.sprintf "%d peers" (max 0 n)) (Text.duration (i "next"))
    else "Not asked yet"
  | "t:seeds" -> count (i "seeds")
  | "t:leechers" -> count (i "leechers")
  | _ -> ""
;;

let fields = [ "Name"; "Size"; "State"; "Folder"; "Received"; "Sent"; "Pieces"; "Tracking"; "Hash"; "Address" ]

let field_text name (v : Ipc.view) d =
  let s k = B.str_or "" k d in
  match name with
  | "Name" -> v.name
  | "Size" -> if v.total < 0L then "Unknown" else Printf.sprintf "%s (%Ld bytes)" (Text.size v.total) v.total
  | "State" -> Row.below v
  | "Folder" -> s "dir"
  | "Received" -> if v.web then Text.size v.have else Text.size (B.int64_or 0L "received" d) ^ " since the start"
  | "Sent" -> if v.web then "" else Text.size v.uploaded
  | "Pieces" ->
    (match B.int_or 0 "pieces" d with
     | 0 -> ""
     | n -> Printf.sprintf "%d, %d KB each" n (B.int_or 0 "piece" d / 1024))
  | "Tracking" ->
    if v.web then "" else if B.bool "private" d then "Private: only the trackers" else "Public: trackers, DHT, peer exchange"
  | "Hash" -> s "hash"
  | "Address" -> s "url"
  | _ -> ""
;;

(* ---- keeping up ---- *)

let refresh () =
  List.iter
    (fun (name, f) ->
      let s = match !current with Some v -> field_text name v !detail | None -> "" in
      if string_of_control f <> s then call1 f "setStringValue:" (str s))
    !values;
  let set k key = Hashtbl.replace rows k (Array.of_list (B.list key !detail)) in
  set 'p' "peers";
  set 't' "trackers";
  Hashtbl.replace rows 't' (Array.append (rows_of 't') (Array.of_list (List.map (fun w -> B.Dict [ "web", w ]) (B.list "webs" !detail))));
  List.iter (fun (_, t) -> call t "reloadData") !tables;
  call1 !window "setTitle:"
    (str (match !current with Some v -> v.name ^ " \xe2\x80\x93 Info" | None -> "Info \xe2\x80\x93 nothing selected"))
;;

(* called with every new list and selection *)
let follow l =
  if is_open ()
  then (
    let v = match l with [ v ] -> Some v | _ -> None in
    let id = Option.map (fun (v : Ipc.view) -> v.id) in
    let other = id v <> id !current in
    current := v;
    if other then detail := B.Dict [];
    let n = Unix.gettimeofday () in
    (match v with
     | Some v when other || n -. !asked >= 0.9 || n < !asked ->
       asked := n;
       Link.command "detail" [ "id", B.Str v.id ]
     | _ -> ());
    if other then refresh ())
;;

let answer d =
  match !current with
  | Some v when is_open () && B.str "id" d = Some v.id -> detail := d; refresh ()
  | _ -> ()
;;

(* ---- building it ---- *)

let kind_of table =
  match list_of (get table "tableColumns") with
  | c :: _ -> (to_string (get c "identifier")).[0]
  | [] -> ' '
;;

let source_class =
  lazy
    (Class.define "TornadoInspector"
       ~methods:
         [ NSTableViewDataSource.numberOfRowsInTableView' (fun _ _ tv ->
             guard Signed.LLong.zero (fun () -> Signed.LLong.of_int (Array.length (rows_of (kind_of tv)))))
         ; NSTableViewDataSource.tableView'objectValueForTableColumn'row' (fun _ _ tv column row ->
             guard nil (fun () ->
               let l = rows_of (kind_of tv) and row = Signed.LLong.to_int row in
               if row < 0 || row >= Array.length l then str ""
               else str (cell (to_string (get column "identifier")) l.(row))))
         ])
;;

let make_table source columns r =
  let scroll = with_frame "NSScrollView" r in
  flag scroll "setHasVerticalScroller:" true;
  flag scroll "setAutohidesScrollers:" true;
  int_ scroll "setBorderType:" 2;
  int_ scroll "setAutoresizingMask:" 18;
  let tv = with_frame "NSTableView" r in
  List.iter
    (fun (id, title, width, right) ->
      let c = get1 (alloc NSTableColumn.self) "initWithIdentifier:" (str id) in
      call1 (get c "headerCell") "setStringValue:" (str title);
      float_ c "setWidth:" width;
      flag c "setEditable:" false;
      let cell = get c "dataCell" in
      int_ cell "setControlSize:" 1;
      call1 cell "setFont:"
        (Objc.(msg_send ~self:(cls "NSFont") ~cmd:(selector "systemFontOfSize:") ~typ:(cgfloat @-> returning Objc.id)) 11.);
      int_ cell "setLineBreakMode:" 5;
      if right
      then (
        int_ cell "setAlignment:" 1;
        int_ (get c "headerCell") "setAlignment:" 1);
      call1 tv "addTableColumn:" c)
    columns;
  float_ tv "setRowHeight:" 15.;
  flag tv "setUsesAlternatingRowBackgroundColors:" true;
  int_ tv "setColumnAutoresizingStyle:" 4;
  call1 tv "setDataSource:" source;
  call1 scroll "setDocumentView:" tv;
  tables := (kind_of tv, tv) :: !tables;
  scroll
;;

let make_general r =
  let view = with_frame "NSView" r in
  let _, _, w, h = coords r in
  values
  := List.mapi
       (fun i name ->
         let y = h -. 30. -. (24. *. float_of_int i) in
         let key = label ~small:true ~right:true (name ^ ":") 8. y 80. in
         int_ key "setAutoresizingMask:" 8;
         call1 view "addSubview:" key;
         let f = label ~small:true "" 92. y (w -. 104.) in
         flag f "setSelectable:" true;
         int_ (get f "cell") "setLineBreakMode:" 5;
         int_ f "setAutoresizingMask:" 10;
         call1 view "addSubview:" f;
         name, f)
       fields;
  view
;;

let build () =
  let w = 480. and h = 330. in
  let win =
    Objc.(
      msg_send ~self:(alloc (cls "NSPanel")) ~cmd:(selector "initWithContentRect:styleMask:backing:defer:")
        ~typ:(CoreGraphics.CGRect.t @-> nsinteger @-> nsinteger @-> bool @-> returning id))
      (rect 0. 0. w h) (Signed.LLong.of_int 27) (Signed.LLong.of_int 2) false
  in
  flag win "setReleasedWhenClosed:" false;
  flag win "setHidesOnDeactivate:" true;
  let source = alloc (Lazy.force source_class) |> init in
  let tabs = with_frame "NSTabView" (rect 8. 8. (w -. 16.) (h -. 14.)) in
  int_ tabs "setAutoresizingMask:" 18;
  int_ tabs "setControlSize:" 1;
  let inner = rect 0. 0. (w -. 36.) (h -. 56.) in
  let add title view =
    let i = get1 (alloc (cls "NSTabViewItem")) "initWithIdentifier:" (str title) in
    call1 i "setLabel:" (str title);
    call1 i "setView:" view;
    call1 tabs "addTabViewItem:" i
  in
  add "General" (make_general inner);
  add "Peers"
    (make_table source
       [ "p:ip", "Address", 125., false; "p:client", "Client", 100., false; "p:enc", "Secret", 40., false
       ; "p:part", "Has", 36., true; "p:down", "Down", 58., true; "p:up", "Up", 58., true ]
       inner);
  add "Trackers"
    (make_table source
       [ "t:url", "Tracker", 180., false; "t:note", "Status", 150., false; "t:seeds", "Seeds", 45., true
       ; "t:leechers", "Leechers", 50., true ]
       inner);
  call1 (get win "contentView") "addSubview:" tabs;
  Objc.(msg_send ~self:win ~cmd:(selector "setMinSize:") ~typ:(CoreGraphics.CGSize.t @-> returning void))
    (CoreGraphics.CGSize.init ~width:380. ~height:320.);
  call win "center";
  ignore (get1 win "setFrameAutosaveName:" (str "info"));
  window := win
;;

let toggle selection =
  if is_nil !window then build ();
  if is_open () then call1 !window "orderOut:" nil
  else (
    call1 !window "orderFront:" nil;
    current := None;
    follow selection;
    refresh ())
;;
