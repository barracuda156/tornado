(* What the engine tells its front end, and the framing of the pipe:
   a 4-byte length, then a bencoded dictionary. *)
module B = Bencode

type state =
  | Checking
  | Metadata      (* fetching the description of a magnet link *)
  | Connecting    (* a web download waiting for the server *)
  | Downloading
  | Seeding
  | Finished
  | Paused
  | Waiting       (* for its turn *)
  | Choosing      (* for the user to choose the files *)
  | Retrying      (* web download, waiting to try again *)
  | Failed

type view =
  { id : string
  ; name : string
  ; web : bool
  ; state : state
  ; total : int64       (* -1: unknown *)
  ; have : int64
  ; down : int          (* bytes per second *)
  ; up : int
  ; uploaded : int64
  ; peers : int         (* connected peers, or connections to the server *)
  ; senders : int
  ; receivers : int
  ; note : string       (* the error, or the tracker's *)
  ; path : string
  }

type settings =
  { dir : string
  ; down_limit : int    (* KB/s, 0: none *)
  ; up_limit : int
  ; port : int
  ; ratio : int         (* percent; stop seeding there. 0: do not seed, -1: no limit *)
  ; active : int        (* downloads at the same time, 0: no limit *)
  ; ask : bool          (* for the files and the folder of a new torrent *)
  ; crypt : int         (* connections to peers. 0: plain only, 1: encrypted when they want it,
                           2: encrypted when they can, 3: encrypted only *)
  ; map : bool          (* ask the router to open the port *)
  }

let defaults = { dir = ""; down_limit = 0; up_limit = 0; port = 51413; ratio = 200; active = 5; ask = true; crypt = 2; map = true }

let states =
  [ Checking, "check"; Metadata, "meta"; Connecting, "conn"; Downloading, "down"
  ; Seeding, "seed"; Finished, "done"; Paused, "paused"; Waiting, "wait"; Choosing, "ask"; Retrying, "retry"; Failed, "error" ]
;;

let view_to_b v =
  B.Dict
    [ "id", Str v.id; "name", Str v.name; "web", B.of_bool v.web
    ; "state", Str (List.assoc v.state states); "total", Int v.total; "have", Int v.have
    ; "down", B.of_int v.down; "up", B.of_int v.up; "sent", Int v.uploaded
    ; "peers", B.of_int v.peers; "from", B.of_int v.senders; "to", B.of_int v.receivers
    ; "note", Str v.note; "path", Str v.path ]
;;

let view_of_b b =
  let s k = B.str_or "" k b and i k = B.int_or 0 k b in
  { id = s "id"; name = s "name"; web = B.bool "web" b
  ; state =
      (let n = s "state" in
       match List.find_opt (fun (_, x) -> x = n) states with Some (st, _) -> st | None -> Failed)
  ; total = B.int64_or (-1L) "total" b; have = B.int64_or 0L "have" b
  ; down = i "down"; up = i "up"; uploaded = B.int64_or 0L "sent" b
  ; peers = i "peers"; senders = i "from"; receivers = i "to"
  ; note = s "note"; path = s "path" }
;;

let settings_to_b s =
  B.Dict
    [ "dir", Str s.dir; "down", B.of_int s.down_limit; "up", B.of_int s.up_limit
    ; "port", B.of_int s.port; "ratio", B.of_int s.ratio; "active", B.of_int s.active
    ; "ask", B.of_bool s.ask; "crypt", B.of_int s.crypt; "map", B.of_bool s.map ]
;;

let settings_of_b d b =
  { dir = B.str_or d.dir "dir" b
  ; down_limit = max 0 (B.int_or d.down_limit "down" b)
  ; up_limit = max 0 (B.int_or d.up_limit "up" b)
  ; port = (let p = B.int_or d.port "port" b in if p > 0 && p < 65536 then p else d.port)
  ; ratio = B.int_or d.ratio "ratio" b
  ; active = max 0 (B.int_or d.active "active" b)
  ; ask = B.int_or (Bool.to_int d.ask) "ask" b <> 0
  ; crypt = (let n = B.int_or d.crypt "crypt" b in if n >= 0 && n <= 3 then n else d.crypt)
  ; map = B.int_or (Bool.to_int d.map) "map" b <> 0 }
;;

let frame v =
  let s = B.encode v in
  let n = String.length s in
  let b = Bytes.create (n + 4) in
  Bytes.set_int32_be b 0 (Int32.of_int n);
  Bytes.blit_string s 0 b 4 n;
  Bytes.unsafe_to_string b
;;

(* Collects bytes and hands out complete messages. *)
module Reader = struct
  type t = { mutable buf : Bytes.t; mutable len : int }

  let create () = { buf = Bytes.create 4096; len = 0 }

  (* false at end of file *)
  let read t fd f =
    if t.len = Bytes.length t.buf then t.buf <- Bytes.extend t.buf 0 (Bytes.length t.buf);
    match Unix.read fd t.buf t.len (Bytes.length t.buf - t.len) with
    | 0 -> false
    | n ->
      t.len <- t.len + n;
      let rec go pos =
        if t.len - pos >= 4
        then (
          let n = Int32.to_int (Bytes.get_int32_be t.buf pos) in
          if n < 0 || n > 8_000_000 then failwith "bad message";
          if t.len - pos >= 4 + n
          then (
            let s = Bytes.sub_string t.buf (pos + 4) n in
            (match B.decode s with v -> f v | exception B.Error _ -> ());
            go (pos + 4 + n))
          else pos)
        else pos
      in
      let used = go 0 in
      Bytes.blit t.buf used t.buf 0 (t.len - used);
      t.len <- t.len - used;
      true
    | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK | EINTR), _, _) -> true
  ;;
end
