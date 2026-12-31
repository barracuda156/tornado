type req =
  { url : string
  ; fd : Unix.file_descr option   (* None: collect the body in memory *)
  ; pos : int64
  ; stop : int64                  (* last byte wanted, or -1 *)
  ; ranged : bool
  ; validator : string
  ; limit : int                   (* bytes per second, 0: none *)
  ; agent : string
  ; post : string                 (* "": GET *)
  ; headers : string list
  ; local : bool                  (* a device on the LAN: no proxy, no redirect, errors have a body *)
  ; stream : bool                 (* the body is taken with [take] as it comes *)
  }

type info =
  { ok : bool
  ; status : int
  ; errno : int
  ; partial : bool
  ; no_range : bool
  ; total : int64
  ; at : int64
  ; etag : string
  ; modified : string
  ; disposition : string
  ; ctype : string
  ; final_url : string
  ; error : string
  ; http : bool
  }

external init : unit -> unit = "tn_curl_init"
external start_ : req -> int = "tn_curl_start"
external free_ : int -> unit = "tn_curl_free"
external pos : int -> int64 = "tn_curl_pos"
external started : int -> bool = "tn_curl_started"
external set_end : int -> int64 -> unit = "tn_curl_set_end"
external set_limit : int -> int -> unit = "tn_curl_set_limit" [@@noalloc]
external info : int -> info = "tn_curl_info"
external body : int -> string = "tn_curl_body"
external take : int -> Bytes.t -> int -> int -> int = "tn_curl_take" [@@noalloc]
external next_done : unit -> int = "tn_curl_next_done"

let agent = "Tornado/1.0"
let none (_ : info) (_ : string) = ()
let handlers = Array.make 256 none

let start req k =
  let s = start_ req in
  if s >= 0 then handlers.(s) <- k;
  s
;;

let cancel s =
  if s >= 0
  then (
    handlers.(s) <- none;
    free_ s)
;;

let request url =
  { url; fd = None; pos = 0L; stop = -1L; ranged = false; validator = ""; limit = 0; agent; post = ""
  ; headers = []; local = false; stream = false }
;;

let get url k =
  let s = start (request url) k in
  if s < 0 then Sys_.log "too many transfers: %s" url;
  s
;;

let rec pump () =
  let s = next_done () in
  if s >= 0
  then (
    let i = info s in
    let b = body s in
    let k = handlers.(s) in
    cancel s;
    k i b;
    pump ())
;;
