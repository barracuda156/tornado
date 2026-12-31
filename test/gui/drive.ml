(* The app, driven by $DRIVE: steps separated by ';', one every 0.5 s.
   sel N | all | none | do SELECTOR | hit N toggle/reveal | button N (in a modal panel)
   type TEXT (into the first responder of the modal panel) | field N TEXT (preferences)
   files (what the windows show) | check ROW 0/1 | level ROW 0-3 | press TITLE (in the first Files window)
   tab N (of the Info window) | info (what it shows)
   wait SECONDS | state | time (longest gap between ticks) | key (modal's name) | log TEXT | quit *)
open Tornado_gui
open Cocoa
open Runtime

let steps = ref (String.split_on_char ';' (try Sys.getenv "DRIVE" with Not_found -> ""))
let hold = ref 0.
let gap = ref 0.
let last = ref (Unix.gettimeofday ())
let say fmt = Printf.ksprintf (fun s -> Printf.eprintf "drive: %s\n%!" s) fmt

let nudge () =
  let e =
    Objc.(
      msg_send ~self:(cls "NSEvent")
        ~cmd:
          (selector
             "otherEventWithType:location:modifierFlags:timestamp:windowNumber:context:subtype:data1:data2:")
        ~typ:
          (nsinteger @-> CoreGraphics.CGPoint.t @-> nsinteger @-> double @-> nsinteger @-> id @-> short
           @-> nsinteger @-> nsinteger @-> returning id))
      (Signed.LLong.of_int 15) (point 0. 0.) Signed.LLong.zero 0. Signed.LLong.zero nil 0 Signed.LLong.zero
      Signed.LLong.zero
  in
  Objc.(msg_send ~self:(App.app ()) ~cmd:(selector "postEvent:atStart:") ~typ:(id @-> bool @-> returning void))
    e false
;;

let click row what =
  let open CoreGraphics in
  let x, y, w, _ = coords (AppKit.NSTableView.rectOfRow row !App.table) in
  let dx = match what with "toggle" -> Row.pause_at -. 8. | "reveal" -> Row.reveal_at -. 8. | _ -> w /. 2. in
  let p =
    Objc.(
      msg_send_stret ~self:!App.table ~cmd:(selector "convertPoint:toView:")
        ~typ:(CGPoint.t @-> id @-> returning CGPoint.t) ~return_type:CGPoint.t)
      (point (x +. w -. dx) (y +. 39.)) nil
  in
  let number = get_int !App.window "windowNumber" in
  let event kind =
    Objc.(
      msg_send ~self:(cls "NSEvent")
        ~cmd:
          (selector
             "mouseEventWithType:location:modifierFlags:timestamp:windowNumber:context:eventNumber:clickCount:pressure:")
        ~typ:
          (nsinteger @-> CGPoint.t @-> nsinteger @-> double @-> nsinteger @-> id @-> nsinteger @-> nsinteger
           @-> float @-> returning id))
      (Signed.LLong.of_int kind) p Signed.LLong.zero 0. (Signed.LLong.of_int number) nil Signed.LLong.zero
      Signed.LLong.one 1.
  in
  let post e =
    Objc.(
      msg_send ~self:(App.app ()) ~cmd:(selector "postEvent:atStart:") ~typ:(id @-> bool @-> returning void))
      e false
  in
  post (event 1);
  post (event 2)
;;

let rec views_of kind v =
  let subs = list_of (get v "subviews") in
  let is =
    Objc.(msg_send ~self:v ~cmd:(selector "isKindOfClass:") ~typ:(_Class @-> returning bool)) (cls kind)
  in
  (if is then [ v ] else []) @ List.concat_map (views_of kind) subs
;;

let storm_target = ref nil
let storms = ref 0

let storm () =
  incr storms;
  let open Tornado_proto in
  let change i (v : Ipc.view) = { v with down = (1 + ((!storms + i) mod 900)) * 1024 } in
  let l = Array.to_list (Array.mapi change !App.views) in
  App.on_event (Bencode.Dict [ "ev", Str "list"; "free", Int 1000000000L; "items", List (List.map Ipc.view_to_b l) ])
;;

let step s =
  let word, rest =
    match String.index_opt s ' ' with
    | Some i -> String.sub s 0 i, String.sub s (i + 1) (String.length s - i - 1)
    | None -> s, ""
  in
  let id i = (Option.get (App.view (int_of_string i))).id in
  match word with
  | "sel" -> App.select (List.map id (String.split_on_char ',' rest))
  | "all" -> call1 !App.table "selectAll:" nil
  | "none" -> App.select []
  | "do" ->
    Objc.(
      msg_send ~self:!App.controller ~cmd:(selector "performSelector:withObject:afterDelay:")
        ~typ:(_SEL @-> id @-> double @-> returning void))
      (selector rest) nil 0.
  | "hit" ->
    (match String.split_on_char ' ' rest with
     | [ n; w ] -> click (int_of_string n) w
     | _ -> ())
  | "button" ->
    let w = get (App.app ()) "modalWindow" in
    if is_nil w then say "no modal window"
    else (
      let b = List.filter (fun b -> to_string (get b "title") = rest) (views_of "NSButton" (get w "contentView")) in
      say "button %s: %d" rest (List.length b);
      List.iter (fun b -> call1 b "performClick:" nil) b;
      (* a modal loop ends only when another event comes in *)
      nudge ())
  | "type" ->
    let w = get (App.app ()) "modalWindow" in
    List.iter
      (fun f -> if get_int f "isEditable" land 255 <> 0 then call1 f "setStringValue:" (str rest))
      (views_of "NSTextField" (get w "contentView"))
  | "text" ->
    let w = get (App.app ()) "modalWindow" in
    if not (is_nil w)
    then
      List.iter (fun f -> say "  \"%s\"" (string_of_control f)) (views_of "NSTextField" (get w "contentView"))
  | "tab" ->
    List.iter
      (fun t -> int_ t "selectTabViewItemAtIndex:" (int_of_string rest))
      (views_of "NSTabView" (get !Inspector.window "contentView"))
  | "info" ->
    List.iter (fun (n, f) -> say "  %s: %s" n (string_of_control f)) !Inspector.values;
    List.iter
      (fun (k, t) ->
        Array.iter
          (fun r ->
            say "  %c| %s" k
              (String.concat " | " (List.map (fun c -> Inspector.cell (to_string (get c "identifier")) r) (list_of (get t "tableColumns")))))
          (Inspector.rows_of k))
      !Inspector.tables
  | "files" ->
    List.iter
      (fun (w : Files.t) ->
        say "  %s, to %s: %s" (to_string (get w.win "title")) (if is_nil w.folder then "-" else string_of_control w.folder) (string_of_control w.status);
        Array.iter (fun (f : Files.file) -> say "    [%d] %s, %s" (Files.level w f) f.path (to_string (Files.value w "part" f))) w.files)
      !Files.windows
  | "check" | "level" ->
    (match !Files.windows, List.map int_of_string (String.split_on_char ' ' rest) with
     | w :: _, [ row; v ] -> Files.changed w (if word = "check" then "on" else word) row v
     | _ -> say "no window")
  | "press" ->
    (match !Files.windows with
     | w :: _ ->
       let b = List.filter (fun b -> to_string (get b "title") = rest) (views_of "NSButton" (get w.win "contentView")) in
       say "press %s: %d" rest (List.length b);
       List.iter (fun b -> call1 b "performClick:" nil) b
     | [] -> say "no window")
  | "enabled" ->
    List.iter
      (fun i -> say "  %s %b" (to_string (get i "label")) (get_int i "isEnabled" land 255 <> 0))
      (list_of (get (get !App.window "toolbar") "items"))
  | "state" ->
    Array.iter
      (fun (v : Tornado_proto.Ipc.view) ->
        say "  %s: %s | %s | %.3f" v.name (Row.above v) (Row.below v) (Row.progress v))
      !App.views
  | "gap" ->
    say "longest gap %.0f ms" (!gap *. 1000.);
    gap := 0.
  | "storm" ->
    (* lists that change 50 times a second, for the memory *)
    timer !storm_target "storm:" 0.02;
    hold := Unix.gettimeofday () +. float_of_string rest
  | "wait" -> hold := Unix.gettimeofday () +. float_of_string rest
  | "quit" -> call1 (App.app ()) "terminate:" nil
  | _ -> ()
;;

let next () =
  let n = Unix.gettimeofday () in
  gap := max !gap (n -. !last -. 0.1);
  last := n
;;

let driver =
  lazy
    (Class.define "TornadoDriver"
       ~methods:
         [ action "beat:" (fun _ _ -> next ())
         ; action "storm:" (fun _ _ -> storm ())
         ; action "step:" (fun _ _ ->
             if Unix.gettimeofday () >= !hold
             then (
               match !steps with
               | s :: l ->
                 steps := l;
                 if s <> "" then (say "%s" s; step s)
               | [] -> ()))
         ])
;;

let () =
  App.run
    ~ready:(fun _ ->
      let d = alloc (Lazy.force driver) |> init in
      storm_target := d;
      timer d "beat:" 0.1;
      timer d "step:" 0.5)
    ()
;;
