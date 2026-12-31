(* Small wrappers over camlkit. *)
open AppKit
open Runtime

let cls = Objc.get_class
let str = new_string
let sel = selector

let rect x y width height = CoreGraphics.CGRect.make ~x ~y ~width ~height

let coords r =
  let open CoreGraphics in
  let o = CGRect.origin r and s = CGRect.size r in
  CGPoint.x o, CGPoint.y o, CGSize.width s, CGSize.height s
;;

let call o s = Objc.(msg_send ~self:o ~cmd:(selector s) ~typ:(returning void))
let call1 o s x = Objc.(msg_send ~self:o ~cmd:(selector s) ~typ:(id @-> returning void)) x
let get o s = Objc.(msg_send ~self:o ~cmd:(selector s) ~typ:(returning id))
let get1 o s x = Objc.(msg_send ~self:o ~cmd:(selector s) ~typ:(id @-> returning id)) x
let flag o s x = Objc.(msg_send ~self:o ~cmd:(selector s) ~typ:(bool @-> returning void)) x
let float_ o s x = Objc.(msg_send ~self:o ~cmd:(selector s) ~typ:(cgfloat @-> returning void)) x
let int_ o s x =
  Objc.(msg_send ~self:o ~cmd:(selector s) ~typ:(nsinteger @-> returning void)) (Signed.LLong.of_int x)
let get_int o s =
  Objc.(msg_send ~self:o ~cmd:(selector s) ~typ:(returning nsinteger)) |> Signed.LLong.to_int
let get_int1 o s x =
  Objc.(msg_send ~self:o ~cmd:(selector s) ~typ:(id @-> returning nsinteger)) x |> Signed.LLong.to_int

let constant name = string_constant name

let number n =
  Objc.(msg_send ~self:(cls "NSNumber") ~cmd:(selector "numberWithInt:") ~typ:(int @-> returning id)) n
;;

let int_of_number n =
  if is_nil n then -1 else Objc.(msg_send ~self:n ~cmd:(selector "intValue") ~typ:(returning int))
;;

let list_of arr =
  if is_nil arr then []
  else
    List.init (get_int arr "count") (fun i ->
      Objc.(msg_send ~self:arr ~cmd:(selector "objectAtIndex:") ~typ:(nsinteger @-> returning id))
        (Signed.LLong.of_int i))
;;

let array l =
  let a = get (cls "NSMutableArray") "array" in
  List.iter (call1 a "addObject:") l;
  a
;;

let dict l =
  let d = get (cls "NSMutableDictionary") "dictionary" in
  List.iter
    (fun (k, v) ->
      Objc.(msg_send ~self:d ~cmd:(selector "setObject:forKey:") ~typ:(id @-> id @-> returning void)) v k)
    l;
  d
;;

(* An OCaml exception must not unwind through Cocoa's frames. *)
let guard default f =
  try f () with
  | e ->
    Printf.eprintf "tornado: %s\n%!" (Printexc.to_string e);
    default
;;

let action name f =
  Method.define ~cmd:(selector name) ~args:Objc_type.[ id ] ~return:Objc_type.void
    (fun self _cmd sender -> guard () (fun () -> f self sender))
;;

let question name f =
  Method.define ~cmd:(selector name) ~args:Objc_type.[ id ] ~return:Objc_type.bool
    (fun _ _cmd x -> guard false (fun () -> f x))
;;

let answer name f =
  Method.define ~cmd:(selector name) ~args:Objc_type.[ id ] ~return:Objc_type.id
    (fun _ _cmd x -> guard nil (fun () -> f x))
;;

let timer target name seconds =
  let t =
    Objc.(
      msg_send ~self:(cls "NSTimer")
        ~cmd:(selector "timerWithTimeInterval:target:selector:userInfo:repeats:")
        ~typ:(double @-> id @-> _SEL @-> id @-> bool @-> returning id))
      seconds target (selector name) nil true
  in
  (* common modes: also in menus, live resize and modal panels *)
  Objc.(
    msg_send ~self:(get (cls "NSRunLoop") "currentRunLoop") ~cmd:(selector "addTimer:forMode:")
      ~typ:(id @-> id @-> returning void))
    t (constant "NSRunLoopCommonModes")
;;

let color r g b =
  Objc.(
    msg_send ~self:(cls "NSColor") ~cmd:(selector "colorWithCalibratedRed:green:blue:alpha:")
      ~typ:(cgfloat @-> cgfloat @-> cgfloat @-> cgfloat @-> returning id))
    r g b 1.
  |> retain
;;

let gradient a b =
  Objc.(
    msg_send ~self:(alloc (cls "NSGradient")) ~cmd:(selector "initWithStartingColor:endingColor:")
      ~typ:(id @-> id @-> returning id))
    a b
;;

let fill_gradient g r =
  Objc.(
    msg_send ~self:g ~cmd:(selector "drawInRect:angle:")
      ~typ:(CoreGraphics.CGRect.t @-> cgfloat @-> returning void))
    r 90.
;;

let fill_rect = Foreign.foreign "NSRectFill" Ctypes.(CoreGraphics.CGRect.t @-> returning void)

let draw_text s attrs r =
  Objc.(
    msg_send ~self:(str s) ~cmd:(selector "drawInRect:withAttributes:")
      ~typ:(CoreGraphics.CGRect.t @-> id @-> returning void))
    r attrs
;;

let draw_image img r =
  Objc.(
    msg_send ~self:img ~cmd:(selector "drawInRect:fromRect:operation:fraction:")
      ~typ:
        (CoreGraphics.CGRect.t @-> CoreGraphics.CGRect.t @-> nsinteger @-> cgfloat @-> returning void))
    r (rect 0. 0. 0. 0.) (Signed.LLong.of_int 2) 1.
;;

let new_image w h draw =
  let i =
    Objc.(
      msg_send ~self:(alloc (cls "NSImage")) ~cmd:(selector "initWithSize:")
        ~typ:(CoreGraphics.CGSize.t @-> returning id))
      (CoreGraphics.CGSize.init ~width:w ~height:h)
  in
  call i "lockFocus";
  draw ();
  call i "unlockFocus";
  i
;;

let named_image n = get1 (cls "NSImage") "imageNamed:" (str n)

let point x y = CoreGraphics.CGPoint.init ~x ~y

(* a filled polygon *)
let polygon c = function
  | [] -> ()
  | (x, y) :: l ->
    let p = get (cls "NSBezierPath") "bezierPath" in
    let at s x y =
      Objc.(
        msg_send ~self:p ~cmd:(selector s) ~typ:(CoreGraphics.CGPoint.t @-> returning void))
        (point x y)
    in
    at "moveToPoint:" x y;
    List.iter (fun (x, y) -> at "lineToPoint:" x y) l;
    call p "closePath";
    call c "set";
    call p "fill"
;;

let oval c r =
  let p =
    Objc.(
      msg_send ~self:(cls "NSBezierPath") ~cmd:(selector "bezierPathWithOvalInRect:")
        ~typ:(CoreGraphics.CGRect.t @-> returning id))
      r
  in
  call c "set";
  call p "fill"
;;

(* the index of the button pressed, from 0 *)
let alert ?(style = 0) ?accessory title text buttons =
  let a = _new_ NSAlert.self in
  call1 a "setMessageText:" (str title);
  call1 a "setInformativeText:" (str text);
  int_ a "setAlertStyle:" style;
  List.iter (fun b -> ignore (get1 a "addButtonWithTitle:" (str b))) buttons;
  Option.iter
    (fun v ->
      call1 a "setAccessoryView:" v;
      call a "layout";
      call1 (get a "window") "setInitialFirstResponder:" v)
    accessory;
  let r = get_int a "runModal" in
  release a;
  r - 1000
;;

let field ?(text = "") x y w h =
  let f = alloc NSTextField.self |> NSTextField.initWithFrame (rect x y w h) in
  f |> NSControl.setStringValue (str text);
  f
;;

let label ?(small = false) ?(right = false) text x y w =
  let f = field ~text x y w 17. in
  f |> NSTextField.setBezeled false;
  f |> NSTextField.setDrawsBackground false;
  f |> NSTextField.setEditable false;
  if right then int_ f "setAlignment:" 1;
  if small
  then (
    let font =
      Objc.(
        msg_send ~self:(cls "NSFont") ~cmd:(selector "systemFontOfSize:") ~typ:(cgfloat @-> returning id))
        11.
    in
    call1 f "setFont:" font);
  f
;;

let string_of_control c = to_string (get c "stringValue")

let menu_item ?target ?(tag = 0) title action key =
  let action =
    if action = "" then Ctypes.(coerce (ptr void) Objc._SEL null) else selector action
  in
  let i =
    alloc NSMenuItem.self |> NSMenuItem.initWithTitle (str title) ~action ~keyEquivalent:(str key)
  in
  Option.iter (fun t -> i |> NSMenuItem.setTarget t) target;
  int_ i "setTag:" tag;
  i
;;

let separator () = get NSMenuItem.self "separatorItem"

let menu title items =
  let m = alloc NSMenu.self |> NSMenu.initWithTitle (str title) in
  List.iter (fun i -> m |> NSMenu.addItem i) items;
  m
;;

let submenu title items =
  let holder = menu_item title "" "" in
  let m = menu title items in
  holder |> NSMenuItem.setSubmenu m;
  holder, m
;;

let with_frame name r =
  Objc.(
    msg_send ~self:(alloc (cls name)) ~cmd:(selector "initWithFrame:") ~typ:(CoreGraphics.CGRect.t @-> returning id))
    r
;;

let button target title action x y w =
  let b = alloc NSButton.self |> NSButton.initWithFrame (rect x y w 28.) in
  call1 b "setTitle:" (str title);
  int_ b "setBezelStyle:" 1;
  b |> NSControl.setTarget target;
  b |> NSControl.setAction (selector action);
  b
;;

let check title x y w =
  let b = with_frame "NSButton" (rect x y w 18.) in
  int_ b "setButtonType:" 3;
  call1 b "setTitle:" (str title);
  b
;;

let make_window title w h mask =
  let win =
    alloc NSWindow.self
    |> NSWindow.initWithContentRect (rect 0. 0. w h) ~styleMask:mask ~backing:_NSBackingStoreBuffered
         ~defer:false
  in
  call1 win "setTitle:" (str title);
  flag win "setReleasedWhenClosed:" false;
  win
;;
