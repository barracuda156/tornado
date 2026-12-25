(* One poll for every descriptor; bits: 1 read, 2 write, 4 error. *)
external poll : Unix.file_descr array -> int array -> int -> int -> unit = "tn_poll"

type src =
  { fd : Unix.file_descr
  ; want : unit -> int
  ; ready : int -> unit
  ; mutable slot : int
  }

let srcs = ref [||]
let fds = ref [||]
let evs = ref [||]
let n = ref 0

let add fd want ready =
  let s = { fd; want; ready; slot = !n } in
  if !n = Array.length !srcs
  then (
    let grow a x = Array.append a (Array.make (max 32 !n) x) in
    srcs := grow !srcs s;
    fds := grow !fds fd;
    evs := grow !evs 0);
  !srcs.(!n) <- s;
  !fds.(!n) <- fd;
  incr n;
  s
;;

let remove s =
  if s.slot >= 0
  then (
    decr n;
    let last = !srcs.(!n) in
    !srcs.(s.slot) <- last;
    !fds.(s.slot) <- last.fd;
    last.slot <- s.slot;
    s.slot <- -1)
;;

let once ms =
  for i = 0 to !n - 1 do
    !evs.(i) <- !srcs.(i).want ()
  done;
  poll !fds !evs !n ms;
  let hits = ref [] in
  for i = !n - 1 downto 0 do
    if !evs.(i) <> 0 then hits := (!srcs.(i), !evs.(i)) :: !hits
  done;
  List.iter (fun (s, e) -> if s.slot >= 0 then s.ready e) !hits
;;
