(* The files of one torrent: what to download, in which order, and how much is here.
   For a new torrent also where to put them; it starts with a button. *)
open AppKit
open Runtime
open Cocoa
open Tornado_proto
module B = Bencode

type file = { index : int; path : string; size : int64 }

type t =
  { id : string
  ; asking : bool                  (* the transfer waits for the choice *)
  ; win : Objc.object_t
  ; list : Objc.object_t
  ; status : Objc.object_t
  ; folder : Objc.object_t         (* nil unless [asking] *)
  ; mutable total : int            (* of all files; -1: not known yet *)
  ; mutable pages : file list      (* newest first, until all are here *)
  ; mutable files : file array     (* without the padding *)
  ; mutable seen : int             (* files received, padding too *)
  ; mutable prio : Bytes.t
  ; mutable have : string
  ; mutable rev : int
  }

let windows : t list ref = ref []
let levels = [ "Skip"; "Low"; "Normal"; "High" ]
let of_window n = List.find_opt (fun w -> get_int w.win "windowNumber" = n) !windows
let of_control c = of_window (get_int (get c "window") "windowNumber")
let level w f = if f.index < Bytes.length w.prio then Char.code (Bytes.get w.prio f.index) else 2
let here w f = if String.length w.have >= 8 * (f.index + 1) then String.get_int64_be w.have (8 * f.index) else 0L

let show_status w =
  let n = ref 0 and size = ref 0L and all = ref 0L in
  Array.iter
    (fun f ->
      all := Int64.add !all f.size;
      if level w f > 0
      then (
        incr n;
        size := Int64.add !size f.size))
    w.files;
  call1 w.status "setStringValue:"
    (str
       (if w.total < 0 then "Getting the list of files"
        else Printf.sprintf "%d of %d files, %s of %s" !n (Array.length w.files) (Text.size !size) (Text.size !all)));
  if w.asking
  then
    List.iter
      (fun b -> if get_int b "tag" = 1 then flag b "setEnabled:" (!n > 0))
      (list_of (get (get w.win "contentView") "subviews"))
;;

let refresh w =
  call w.list "reloadData";
  show_status w
;;

(* ---- what the engine says ---- *)

let ask_state w = Link.command "fstat" [ "id", B.Str w.id; "rev", B.of_int w.rev ]
let ask_page w = Link.command "files" [ "id", B.Str w.id; "from", B.of_int w.seen ]
let for_id v f = List.iter (fun w -> if Some w.id = B.str "id" v then f w) !windows

let on_files v =
  for_id v (fun w ->
    let page = B.list "files" v in
    if B.int_or (-1) "from" v = w.seen && w.total <> w.seen
    then (
      List.iteri
        (fun k f ->
          match f with
          | B.List [ Str path; Int size; Int 0L ] -> w.pages <- { index = w.seen + k; path; size } :: w.pages
          | _ -> ())
        page;
      w.seen <- w.seen + List.length page;
      let n = B.int_or 0 "n" v in
      if w.seen < n && page <> [] then ask_page w
      else (
        w.total <- w.seen;
        w.files <- Array.of_list (List.rev w.pages);
        w.pages <- [];
        (* the names decide: "sub/9.txt" before "sub/10.txt" is the torrent's order, keep it *)
        call1 w.win "setTitle:" (str (B.str_or "" "name" v));
        if w.asking && string_of_control w.folder = "" then call1 w.folder "setStringValue:" (str (B.str_or "" "dir" v));
        refresh w)))
;;

let on_state v =
  for_id v (fun w ->
    w.rev <- B.int_or (-1) "rev" v;
    match B.str "prio" v, B.str "have" v with
    | Some p, Some h ->
      w.prio <- Bytes.of_string p;
      w.have <- h;
      refresh w
    | _ -> ())
;;

(* a new engine counts from the start *)
let forget_state () = List.iter (fun w -> w.rev <- -1) !windows
let last = ref 0.

(* called often *)
let tick () =
  let n = Unix.gettimeofday () in
  if !windows <> [] && (n -. !last >= 0.9 || n < !last)
  then (
    last := n;
    List.iter ask_state !windows)
;;

(* ---- what the user does ---- *)

let set w rows value =
  let l = List.filter (fun r -> r >= 0 && r < Array.length w.files) rows |> List.map (fun r -> w.files.(r)) in
  let l = List.filter (fun f -> level w f <> value && f.index < Bytes.length w.prio) l in
  if l <> []
  then (
    List.iter (fun f -> Bytes.set w.prio f.index (Char.chr value)) l;
    let rec ranges = function
      | f :: rest ->
        let rec upto b = function g :: rest when g.index = b + 1 -> upto g.index rest | rest -> b, rest in
        let b, rest = upto f.index rest in
        B.List [ B.of_int f.index; B.of_int b; B.of_int value ] :: ranges rest
      | [] -> []
    in
    Link.command "prio" [ "id", B.Str w.id; "set", B.List (ranges l) ];
    refresh w)
;;

let set_all w value = set w (List.init (Array.length w.files) Fun.id) value

(* a change of a selected row is one of all selected rows *)
let changed w column row value =
  let is r =
    Objc.(msg_send ~self:w.list ~cmd:(selector "isRowSelected:") ~typ:(nsinteger @-> returning bool)) (Signed.LLong.of_int r)
  in
  let all = List.init (Array.length w.files) Fun.id in
  let rows = List.filter (if is row then is else Int.equal row) all in
  match column with
  | "on" -> set w (if value = 0 then rows else List.filter (fun r -> level w w.files.(r) = 0) rows) (if value = 0 then 0 else 2)
  | "level" -> set w rows value
  | _ -> ()
;;

let choose_folder w =
  let panel = get (cls "NSOpenPanel") "openPanel" in
  flag panel "setCanChooseDirectories:" true;
  flag panel "setCanChooseFiles:" false;
  flag panel "setCanCreateDirectories:" true;
  if get_int panel "runModal" = 1
  then (
    match list_of (get panel "URLs") with
    | u :: _ -> call1 w.folder "setStringValue:" (get u "path")
    | [] -> ())
;;

let close w = call w.win "close"

let start w =
  Link.command "resume" [ "id", B.Str w.id; "dir", Str (string_of_control w.folder) ];
  close w
;;

let cancel w =
  Link.command "remove" [ "id", B.Str w.id ];
  close w
;;

(* ---- the window ---- *)

let value w column f =
  match column with
  | "on" -> number (if level w f > 0 then 1 else 0)
  | "level" -> number (level w f)
  | "name" -> str f.path
  | "size" -> str (Text.size f.size)
  | "part" -> str (if f.size = 0L then "" else Printf.sprintf "%Ld%%" (Int64.div (Int64.mul (here w f) 100L) f.size))
  | _ -> str ""
;;

let of_table tv = List.nth_opt (List.filter (fun w -> get_int w.list "tag" = get_int tv "tag") !windows) 0

let target_class =
  lazy
    (Class.define "TornadoFiles"
       ~methods:
         [ NSTableViewDataSource.numberOfRowsInTableView' (fun _ _ tv ->
             guard Signed.LLong.zero (fun () ->
               Signed.LLong.of_int (match of_table tv with Some w -> Array.length w.files | None -> 0)))
         ; NSTableViewDataSource.tableView'objectValueForTableColumn'row' (fun _ _ tv column row ->
             guard nil (fun () ->
               let row = Signed.LLong.to_int row in
               match of_table tv with
               | Some w when row >= 0 && row < Array.length w.files -> value w (to_string (get column "identifier")) w.files.(row)
               | _ -> str ""))
         ; NSTableViewDataSource.tableView'setObjectValue'forTableColumn'row' (fun _ _ tv v column row ->
             guard () (fun () ->
               Option.iter
                 (fun w -> changed w (to_string (get column "identifier")) (Signed.LLong.to_int row) (int_of_number v))
                 (of_table tv)))
         ; action "allFiles:" (fun _ c -> Option.iter (fun w -> set_all w 2) (of_control c))
         ; action "noFiles:" (fun _ c -> Option.iter (fun w -> set_all w 0) (of_control c))
         ; action "folder:" (fun _ c -> Option.iter choose_folder (of_control c))
         ; action "download:" (fun _ c -> Option.iter start (of_control c))
         ; action "cancel:" (fun _ c -> Option.iter cancel (of_control c))
         ; action "windowWillClose:" (fun _ note ->
             let n = get_int (get note "object") "windowNumber" in
             Option.iter (fun w -> call1 w.list "setDataSource:" nil) (of_window n);
             windows := List.filter (fun w -> get_int w.win "windowNumber" <> n) !windows)
         ])
;;

let target = lazy (alloc (Lazy.force target_class) |> init)
let tags = ref 0

let make id ~asking =
  let target = Lazy.force target in
  let w = 560. and h = 400. in
  let win = make_window "Files" w h 15 in
  let content = get win "contentView" in
  let add v = call1 content "addSubview:" v; v in
  let bottom = if asking then 112. else 44. in
  let scroll = add (with_frame "NSScrollView" (rect 0. bottom w (h -. bottom))) in
  flag scroll "setHasVerticalScroller:" true;
  int_ scroll "setAutoresizingMask:" 18;
  let list = with_frame "NSTableView" (rect 0. 0. w (h -. bottom)) in
  incr tags;
  int_ list "setTag:" !tags;
  let font =
    (Objc.(msg_send ~self:(cls "NSFont") ~cmd:(selector "systemFontOfSize:") ~typ:(cgfloat @-> returning Objc.id)) 11.)
  in
  List.iter
    (fun (id, title, width) ->
      let c = get1 (alloc NSTableColumn.self) "initWithIdentifier:" (str id) in
      call1 (get c "headerCell") "setStringValue:" (str title);
      float_ c "setWidth:" width;
      let cell =
        match id with
        | "on" ->
          let cell = _new_ (cls "NSButtonCell") in
          int_ cell "setButtonType:" 3;
          call1 cell "setTitle:" (str "");
          cell
        | "level" ->
          let cell =
            Objc.(
              msg_send ~self:(alloc (cls "NSPopUpButtonCell")) ~cmd:(selector "initTextCell:pullsDown:")
                ~typ:(Objc.id @-> bool @-> returning Objc.id))
              (str "") false
          in
          List.iter (fun l -> call1 cell "addItemWithTitle:" (str l)) levels;
          flag cell "setBordered:" false;
          cell
        | _ ->
          let cell = get c "dataCell" in
          flag c "setEditable:" false;
          int_ cell "setLineBreakMode:" 5;
          if id <> "name" then int_ cell "setAlignment:" 1;
          cell
      in
      int_ cell "setControlSize:" 1;
      call1 cell "setFont:" font;
      call1 c "setDataCell:" cell;
      if id <> "name" then int_ c "setResizingMask:" 2;
      call1 list "addTableColumn:" c)
    [ "on", "", 18.; "name", "Name", 300.; "size", "Size", 66.; "part", "Here", 42.; "level", "Priority", 80. ];
  float_ list "setRowHeight:" 17.;
  int_ list "setColumnAutoresizingStyle:" 1;
  flag list "setUsesAlternatingRowBackgroundColors:" true;
  flag list "setAllowsMultipleSelection:" true;
  call1 list "setDataSource:" target;
  call1 scroll "setDocumentView:" list;
  let fixed v = int_ v "setAutoresizingMask:" 32; v in
  let right v = int_ v "setAutoresizingMask:" 33; v in
  let small v = int_ (get v "cell") "setControlSize:" 1; call1 v "setFont:" font; v in
  let line = bottom -. 34. in
  ignore (add (fixed (small (button target "All" "allFiles:" 10. line 60.))));
  ignore (add (fixed (small (button target "None" "noFiles:" 70. line 60.))));
  let status = add (label ~small:true "" 140. (line +. 6.) (w -. 154.)) in
  int_ status "setAutoresizingMask:" 34;
  let folder =
    if not asking then nil
    else (
      ignore (add (fixed (label "Download to:" 14. 50. 90.)));
      let f = add (label "" 106. 50. (w -. 216.)) in
      int_ (get f "cell") "setLineBreakMode:" 5;
      int_ f "setAutoresizingMask:" 34;
      ignore (add (right (button target "Choose\xe2\x80\xa6" "folder:" (w -. 104.) 44. 92.)));
      let go = add (right (button target "Download" "download:" (w -. 118.) 10. 106.)) in
      call1 go "setKeyEquivalent:" (str "\r");
      int_ go "setTag:" 1;
      ignore (add (right (button target "Cancel" "cancel:" (w -. 210.) 10. 92.)));
      f)
  in
  Objc.(msg_send ~self:win ~cmd:(selector "setMinSize:") ~typ:(CoreGraphics.CGSize.t @-> returning void))
    (CoreGraphics.CGSize.init ~width:420. ~height:240.);
  call1 win "setDelegate:" target;
  call win "center";
  (* several at once do not hide each other *)
  let k = float_of_int (List.length !windows mod 8) *. 22. in
  let x, y, _, _ =
    coords
      Objc.(msg_send_stret ~self:win ~cmd:(selector "frame") ~typ:(returning CoreGraphics.CGRect.t) ~return_type:CoreGraphics.CGRect.t)
  in
  Objc.(msg_send ~self:win ~cmd:(selector "setFrameOrigin:") ~typ:(CoreGraphics.CGPoint.t @-> returning void))
    (point (x +. k) (y -. k));
  call1 win "makeKeyAndOrderFront:" nil;
  let w =
    { id; asking; win; list; status; folder; total = -1; pages = []; files = [||]; seen = 0; prio = Bytes.empty; have = ""; rev = -1 }
  in
  windows := w :: !windows;
  show_status w;
  ask_page w;
  ask_state w
;;

let open_ id ~asking =
  match List.find_opt (fun w -> w.id = id) !windows with
  | Some w when w.asking = asking -> call1 w.win "makeKeyAndOrderFront:" nil
  | other -> Option.iter close other; make id ~asking
;;

(* transfers that are gone, or started another way *)
let follow (views : Ipc.view array) =
  List.iter
    (fun w ->
      match Array.find_opt (fun (v : Ipc.view) -> v.id = w.id) views with
      | None -> if w.total >= 0 then close w
      | Some v -> if w.asking && w.total >= 0 && v.state <> Choosing then close w)
    !windows
;;
