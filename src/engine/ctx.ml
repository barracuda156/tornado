(* What all transfers of the process share. *)
open Tornado_proto

let settings =
  ref { Ipc.dir = "."; down_limit = 0; up_limit = 0; port = 51413; ratio = 200 }
;;

let peer_id = ref ""
let key = ref 0
let port = ref 0           (* where we really listen; 0: nowhere *)
let boot = ref 0L
let down = Sys_.Limit.create ()
let up = Sys_.Limit.create ()
let conns = ref 0
let max_conns = 200
let half_open = ref 0
let save_dir = ref ""
let dht = ref true
let listen_on = ref ""     (* an address; "": all *)

(* [down] is what the web downloads leave to the torrents *)
let down_limit () = !settings.down_limit * 1024

let apply () =
  down.per_s <- down_limit ();
  up.per_s <- !settings.up_limit * 1024
;;

(* the clock may be set while we run, which moves the boot time a little *)
let same_boot b = Int64.compare (Int64.abs (Int64.sub b !boot)) 30L < 0
