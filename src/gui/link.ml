(* The engine: a process of its own, so nothing here can hold up a transfer. *)
open Tornado_proto
module B = Bencode

type t =
  { cmd : Unix.file_descr
  ; events : Unix.file_descr
  ; reader : Ipc.Reader.t
  }

let current = ref None

let program () =
  match Sys.getenv_opt "TORNADO_ENGINE" with
  | Some p -> p
  | None ->
    (* HFS+ ignores case: inside the application "tornado" would be the application itself *)
    let dir = Filename.dirname Sys.executable_name in
    let itself = String.lowercase_ascii (Filename.basename Sys.executable_name) = "tornado" in
    let near =
      Filename.concat dir "tornado-engine" :: (if itself then [] else [ Filename.concat dir "tornado" ])
    in
    Option.value (List.find_opt Sys.file_exists near) ~default:"tornado-engine"
;;

let start () =
  let in_r, in_w = Unix.pipe ~cloexec:true () in
  let out_r, out_w = Unix.pipe ~cloexec:true () in
  let p = program () in
  let args =
    match Sys.getenv_opt "TORNADO_STATE" with
    | Some d -> [| p; "--engine"; "--state"; d |]
    | None -> [| p; "--engine" |]
  in
  let args =
    match Sys.getenv_opt "TORNADO_ARGS" with
    | Some a -> Array.append args (Array.of_list (String.split_on_char ' ' a))
    | None -> args
  in
  ignore (Unix.create_process p args in_r out_w Unix.stderr);
  Unix.close in_r;
  Unix.close out_w;
  Unix.set_nonblock out_r;
  current := Some { cmd = in_w; events = out_r; reader = Ipc.Reader.create () }
;;

let send l =
  match !current with
  | None -> ()
  | Some t ->
    let s = Ipc.frame (B.Dict l) in
    (try ignore (Unix.write_substring t.cmd s 0 (String.length s)) with Unix.Unix_error _ -> ())
;;

let command c args = send (("cmd", B.Str c) :: args)

(* false when the engine has gone *)
let poll f =
  match !current with
  | None -> true
  | Some t ->
    if Ipc.Reader.read t.reader t.events f then true
    else (
      Unix.close t.cmd;
      Unix.close t.events;
      current := None;
      false)
;;
