(* One transfer, drawn the way Transmission does it. *)
open AppKit
open Runtime
open Cocoa
open Tornado_proto

let height = 62.
let button = 16.

(* x of the two buttons, from the right edge *)
let pause_at = 52.
let reveal_at = 28.

let progress (v : Ipc.view) =
  if v.state = Finished || v.state = Seeding then 1.
  else if Int64.compare v.total 0L > 0
  then min 1. (Int64.to_float v.have /. Int64.to_float v.total)
  else 0.
;;

let above (v : Ipc.view) =
  let total = Text.size v.total in
  match v.state with
  | Metadata -> "Magnet link"
  | Finished -> total
  | Seeding ->
    let ratio = if v.total > 0L then Int64.to_float v.uploaded /. Int64.to_float v.total else 0. in
    Printf.sprintf "%s, uploaded %s (ratio %.2f)" total (Text.size v.uploaded) ratio
  | _ when v.total < 0L -> if v.have > 0L then Text.size v.have else "Size unknown"
  | _ ->
    let left = Int64.to_float (Int64.sub v.total v.have) in
    let eta =
      if v.state <> Downloading || v.down <= 0 || left /. float_of_int v.down > 8e6 then ""
      else "  \xe2\x80\x93  " ^ Text.duration (int_of_float (left /. float_of_int v.down)) ^ " remaining"
    in
    Printf.sprintf "%s of %s (%.1f%%)%s"
      (Text.size v.have)
      total
      (Float.of_int (int_of_float (progress v *. 1000.)) /. 10.)
      eta
;;

let below (v : Ipc.view) =
  let plural n = if n = 1 then "" else "s" in
  let speeds =
    (if v.down > 0 then "  \xe2\x86\x93 " ^ Text.speed v.down else "")
    ^ if v.up > 0 then "  \xe2\x86\x91 " ^ Text.speed v.up else ""
  in
  match v.state with
  | Checking -> "Checking the files"
  | Metadata ->
    if v.peers = 0 then (if v.note = "" then "Looking for peers" else v.note)
    else Printf.sprintf "Getting the file list from %d peer%s" v.peers (plural v.peers)
  | Connecting -> "Connecting"
  | Retrying -> "Waiting to try again: " ^ v.note
  | Downloading when v.web ->
    Printf.sprintf "Downloading over %d connection%s%s" v.peers (plural v.peers) speeds
  | Downloading ->
    if v.peers = 0 then (if v.note = "" then "Looking for peers" else v.note)
    else Printf.sprintf "Downloading from %d of %d peer%s%s" v.senders v.peers (plural v.peers) speeds
  | Seeding when v.peers = 0 -> "Seeding, no peers connected"
  | Seeding -> Printf.sprintf "Seeding to %d of %d peer%s%s" v.receivers v.peers (plural v.peers) speeds
  | Finished -> "Complete"
  | Paused -> "Paused"
  | Waiting -> "Waiting for other downloads"
  | Choosing -> "Choose the files to download"
  | Failed -> v.note
;;

(* ---- fonts and colours ---- *)

let attrs size bold color =
  let font =
    Objc.(
      msg_send ~self:(cls "NSFont")
        ~cmd:(selector (if bold then "boldSystemFontOfSize:" else "systemFontOfSize:"))
        ~typ:(cgfloat @-> returning id))
      size
  in
  let style = _new_ (cls "NSMutableParagraphStyle") in
  int_ style "setLineBreakMode:" (if bold then 5 else 4);
  dict [ str "NSFont", font; str "NSColor", color; str "NSParagraphStyle", style ] |> retain
;;

let white = lazy (color 1. 1. 1.)
let pair size bold c = lazy (attrs size bold c, attrs size bold (Lazy.force white))
let name_font = lazy (Lazy.force (pair 12. true (color 0. 0. 0.)))
let text_font = lazy (Lazy.force (pair 10. false (color 0.38 0.38 0.38)))
let error_font = lazy (Lazy.force (pair 10. false (color 0.7 0.1 0.1)))
let shade a b = lazy (gradient (a ()) (b ()))
let blue = shade (fun () -> color 0.35 0.62 0.93) (fun () -> color 0.22 0.46 0.82)
let green = shade (fun () -> color 0.45 0.80 0.45) (fun () -> color 0.25 0.62 0.28)
let grey = shade (fun () -> color 0.72 0.72 0.72) (fun () -> color 0.58 0.58 0.58)
let amber = shade (fun () -> color 0.96 0.80 0.35) (fun () -> color 0.88 0.64 0.15)
let red = shade (fun () -> color 0.90 0.45 0.42) (fun () -> color 0.75 0.25 0.22)
let trough = shade (fun () -> color 0.88 0.88 0.88) (fun () -> color 0.94 0.94 0.94)
let border = lazy (color 0.6 0.6 0.6)

(* ---- icons ---- *)

let icons = Hashtbl.create 16

let icon (v : Ipc.view) =
  let name = if Filename.check_suffix v.name ".part" then Filename.chop_suffix v.name ".part" else v.name in
  let ext = match Filename.extension name with "" -> "" | e -> String.sub e 1 (String.length e - 1) in
  let ext = if String.length ext > 8 || String.contains ext ' ' then "" else ext in
  let kind = if ext = "" && not v.web then "'fldr'" else ext in
  match Hashtbl.find_opt icons kind with
  | Some i -> i
  | None ->
    let ws = get (cls "NSWorkspace") "sharedWorkspace" in
    let i = get (get1 ws "iconForFileType:" (str kind)) "copy" in
    flag i "setFlipped:" true;
    Hashtbl.replace icons kind i;
    i
;;

let disc draw =
  let i =
    new_image button button (fun () ->
      oval (color 0.5 0.5 0.5) (rect 0. 0. button button);
      draw (color 1. 1. 1.))
  in
  flag i "setFlipped:" true;
  i
;;

let box c x y w h = polygon c [ x, y; x +. w, y; x +. w, y +. h; x, y +. h ]
let pause_image = lazy (disc (fun c -> box c 5. 4.5 2. 7.; box c 9. 4.5 2. 7.))
let resume_image = lazy (disc (fun c -> polygon c [ 6., 4.; 12., 8.; 6., 12. ]))

let reveal_image =
  lazy
    (disc (fun c ->
       oval c (rect 4. 5.5 6.5 6.5);
       oval (color 0.5 0.5 0.5) (rect 5.5 7. 3.5 3.5);
       polygon c [ 9., 7.; 12.5, 3.5; 11.5, 2.8; 8., 6. ]))
;;

let can_pause (v : Ipc.view) =
  match v.state with
  | Checking | Metadata | Connecting | Downloading | Seeding | Retrying | Waiting -> true
  | Finished | Paused | Failed | Choosing -> false
;;

let can_resume (v : Ipc.view) =
  match v.state with Paused | Failed | Waiting | Choosing -> true | Finished -> not v.web | _ -> false
;;

(* the button: a waiting transfer is started at once *)
let offers_pause (v : Ipc.view) = can_pause v && v.state <> Waiting

let draw (v : Ipc.view) frame ~dark =
  let x, y, w, _ = coords frame in
  let choose f = let a, b = Lazy.force f in if dark then b else a in
  draw_image (icon v) (rect (x +. 8.) (y +. 14.) 32. 32.);
  let left = x +. 50. in
  let width = w -. 50. -. 8. in
  let bar_width = max 20. (width -. 52.) in
  draw_text v.name (choose name_font) (rect left (y +. 3.) width 16.);
  draw_text (above v) (choose text_font) (rect left (y +. 19.) width 14.);
  let by = y +. 34. and bh = 11. in
  call (Lazy.force border) "set";
  fill_rect (rect left by bar_width bh);
  fill_gradient (Lazy.force trough) (rect (left +. 1.) (by +. 1.) (bar_width -. 2.) (bh -. 2.));
  let done_ = Float.round ((bar_width -. 2.) *. progress v) in
  if done_ >= 1.
  then
    fill_gradient
      (Lazy.force
         (match v.state with
          | Downloading -> blue
          | Seeding | Finished -> green
          | Checking | Retrying -> amber
          | Failed -> red
          | _ -> grey))
      (rect (left +. 1.) (by +. 1.) done_ (bh -. 2.));
  let right = x +. w in
  if offers_pause v then draw_image (Lazy.force pause_image) (rect (right -. pause_at) (y +. 31.) button button)
  else if can_resume v
  then draw_image (Lazy.force resume_image) (rect (right -. pause_at) (y +. 31.) button button);
  draw_image (Lazy.force reveal_image) (rect (right -. reveal_at) (y +. 31.) button button);
  draw_text (below v)
    (choose (if v.state = Failed then error_font else text_font))
    (rect left (y +. 46.) width 14.)
;;

(* which button is at a distance from the right edge and the top of a row *)
let hit dx dy =
  if dy < 29. || dy > 49. then `Row
  else if dx <= pause_at && dx >= pause_at -. button then `Toggle
  else if dx <= reveal_at && dx >= reveal_at -. button then `Reveal
  else `Row
;;
