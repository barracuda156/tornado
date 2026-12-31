external now : unit -> float = "tn_now"
external boot_time : unit -> int64 = "tn_boot_time"
external free_space : string -> int64 = "tn_free_space"
external trash_stub : string -> int = "tn_trash"
external raise_fd_limit : int -> unit = "tn_raise_fd_limit" [@@noalloc]
external keep_awake : bool -> unit = "tn_keep_awake" [@@noalloc]
external pwrite : Unix.file_descr -> Bytes.t -> int -> int -> int64 -> int = "tn_pwrite" [@@noalloc]
external pread : Unix.file_descr -> Bytes.t -> int -> int -> int64 -> int = "tn_pread" [@@noalloc]
external close_later : Unix.file_descr -> unit = "tn_close_later" [@@noalloc]
external recv : Unix.file_descr -> Bytes.t -> int -> int -> int = "tn_recv" [@@noalloc]
external send : Unix.file_descr -> Bytes.t -> int -> int -> int = "tn_send" [@@noalloc]
external dns_start : Unix.file_descr -> int -> string -> bool = "tn_dns_start" [@@noalloc]
external sync_start : Unix.file_descr -> int -> string array -> bool = "tn_sync_start" [@@noalloc]
external dns_reply_size : unit -> int = "tn_dns_reply_size" [@@noalloc]

let errno_text n =
  match n with
  | -1 -> "the file is shorter than expected"
  | 28 -> "the disk is full"
  | 5 -> "disk input/output error"
  | 13 -> "permission denied"
  | 30 -> "the disk is read-only"
  | 2 -> "no such file"
  | n -> Printf.sprintf "disk error %d" n
;;

let verbose = ref false

let log fmt =
  Printf.ksprintf (fun s -> if !verbose then Printf.eprintf "[%.2f] %s\n%!" (now ()) s) fmt
;;

let hex s =
  String.concat "" (List.map (fun c -> Printf.sprintf "%02x" (Char.code c)) (List.of_seq (String.to_seq s)))
;;

(* Big-endian numbers from the network; those that do not fit an int are max_int. *)
let u32 b o =
  let n = Bytes.get_int32_be b o in
  if Int32.compare n 0l < 0 || (Sys.int_size < 32 && Int32.compare n 0x3fffffffl > 0)
  then max_int
  else Int32.to_int n
;;

let set_u32 b o n = Bytes.set_int32_be b o (Int32.of_int n)

module Sha1 = struct
  external size : unit -> int = "tn_sha1_size" [@@noalloc]
  external init : Bytes.t -> unit = "tn_sha1_init" [@@noalloc]
  external bytes : Bytes.t -> Bytes.t -> int -> int -> unit = "tn_sha1_bytes" [@@noalloc]
  external file : Bytes.t -> Unix.file_descr -> int64 -> int -> int = "tn_sha1_file" [@@noalloc]
  external final : Bytes.t -> Bytes.t -> unit = "tn_sha1_final" [@@noalloc]

  let start () =
    let c = Bytes.create (size ()) in
    init c;
    c
  ;;

  let finish c =
    let r = Bytes.create 20 in
    final c r;
    Bytes.unsafe_to_string r
  ;;

  let string s =
    let c = start () in
    bytes c (Bytes.unsafe_of_string s) 0 (String.length s);
    finish c
  ;;
end

(* Bytes per second, smoothed; [tick] once a second. *)
module Rate = struct
  type t = { mutable n : int; mutable rate : float }

  let create () = { n = 0; rate = 0. }
  let add t n = t.n <- t.n + n

  let tick t dt =
    let r = float_of_int t.n /. dt in
    t.n <- 0;
    t.rate <- (if t.rate = 0. then r else t.rate +. ((r -. t.rate) *. 0.25));
    if t.rate < 16. then t.rate <- 0.
  ;;

  let get t = int_of_float t.rate

  let reset t =
    t.n <- 0;
    t.rate <- 0.
  ;;
end

(* Token bucket shared by all torrents. *)
module Limit = struct
  type t = { mutable per_s : int; mutable tokens : float; mutable last : float }

  let create () = { per_s = 0; tokens = 0.; last = now () }

  let refill t =
    let n = now () in
    let r = float_of_int t.per_s in
    t.tokens <- min (r /. 2.) (t.tokens +. (r *. (n -. t.last)));
    t.last <- n
  ;;

  let ok t = t.per_s = 0 || t.tokens > 0.
  let take t n = if t.per_s > 0 then t.tokens <- t.tokens -. float_of_int n
end

let rec mkdir_p d =
  if not (Sys.file_exists d)
  then (
    mkdir_p (Filename.dirname d);
    try Unix.mkdir d 0o755 with Unix.Unix_error (EEXIST, _, _) -> ())
;;

(* Survives a crash at any point: the old file or the new one, never a mix. *)
let write_atomic path s =
  let tmp = path ^ ".new" in
  let fd = Unix.openfile tmp [ O_WRONLY; O_CREAT; O_TRUNC; O_CLOEXEC ] 0o644 in
  Fun.protect
    ~finally:(fun () -> Unix.close fd)
    (fun () ->
      let n = String.length s in
      let rec go o = if o < n then go (o + Unix.write_substring fd s o (n - o)) in
      go 0;
      Unix.fsync fd);
  Unix.rename tmp path
;;

let read_file path =
  let ic = open_in_bin path in
  Fun.protect ~finally:(fun () -> close_in ic) (fun () ->
    really_input_string ic (in_channel_length ic))
;;

(* 0, or the OSStatus of the failure *)
let trash path =
  let path = if Filename.is_relative path then Filename.concat (Sys.getcwd ()) path else path in
  trash_stub path
;;
