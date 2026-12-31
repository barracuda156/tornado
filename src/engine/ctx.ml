(* What all transfers of the process share. *)
open Tornado_proto

let settings = ref { Ipc.defaults with dir = "." }

let peer_id = ref ""
let key = ref 0
let port = ref 0           (* where we really listen; 0: nowhere *)
let ext_port = ref 0       (* what the router made of it; 0: nothing *)
let announce_port () = if !ext_port > 0 then !ext_port else !port
let gateway : (string * int * int) option ref = ref None  (* for tests: address, NAT-PMP and SSDP ports *)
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
