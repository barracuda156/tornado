(* Pieces go straight to their place in the files, at 64-bit offsets. *)
open Sys_
module M = Metainfo

(* A piece can lie over a wanted file and one the user does not want. The bytes of the latter go to
   a hidden file, until it is wanted and complete. Regions: 2k is the start of file k, 2k+1 its end. *)
type parts =
  { ext : (int, int64) Hashtbl.t   (* where a region is in the hidden file *)
  ; mutable pend : int64           (* where the next one goes *)
  ; mutable pfd : Unix.file_descr option
  ; mutable copied : int           (* of the region that is being moved to its own file *)
  }

type t =
  { info : M.info
  ; dir : string
  ; root : string
  ; prio : Bytes.t                 (* per file, 0: not wanted *)
  ; sizes : int64 array            (* of the files on the disk; -1: missing *)
  ; parts : parts
  ; fds : Unix.file_descr option array
  ; used : float array
  ; mutable nopen : int
  }

let max_open = 32
let no_parts () = { ext = Hashtbl.create 4; pend = 0L; pfd = None; copied = 0 }

let path t i =
  let f = t.info.files.(i) in
  let base = Filename.concat t.dir t.root in
  if f.path = "" then base else base ^ "/" ^ f.path
;;

(* size and modification time; (-1, 0) when it is missing *)
let stat p =
  match Unix.LargeFile.stat p with
  | { st_size; st_mtime; st_kind = S_REG; _ } -> st_size, Int64.of_float st_mtime
  | _ -> -1L, 0L
  | exception Unix.Unix_error _ -> -1L, 0L
;;

let stats t =
  Array.to_list t.info.files
  |> List.mapi (fun i (f : M.file) ->
       if f.pad then 0L, 0L else stat (path t i))
;;

let create ?prio ?(parts = no_parts ()) info dir root =
  let n = Array.length info.M.files in
  let prio = match prio with Some p -> p | None -> Bytes.make n '\002' in
  let t = { info; dir; root; prio; sizes = Array.make n (-1L); parts; fds = Array.make n None; used = Array.make n 0.; nopen = 0 } in
  List.iteri (fun i (size, _) -> t.sizes.(i) <- size) (stats t);
  t
;;

let parts_path t =
  let taken n = Array.exists (fun (f : M.file) -> String.lowercase_ascii f.path = n) t.info.files in
  let rec free k =
    let n = if k = 0 then ".tornado.parts" else Printf.sprintf ".tornado.parts.%d" k in
    if taken n then free (k + 1) else n
  in
  Filename.concat (Filename.concat t.dir t.root) (free 0)
;;

let close t =
  Array.iteri
    (fun i fd ->
      match fd with
      | Some fd -> close_later fd; t.fds.(i) <- None
      | None -> ())
    t.fds;
  t.nopen <- 0;
  Option.iter close_later t.parts.pfd;
  t.parts.pfd <- None
;;

let errno_of = function
  | Unix.ENOENT -> 2 | EACCES | EPERM -> 13 | ENOSPC -> 28 | EROFS -> 30 | EIO -> 5
  | EMFILE -> 24 | ENOTDIR -> 20 | EISDIR -> 21 | EUNKNOWNERR n -> n | _ -> 22
;;

let get t i ~write =
  match t.fds.(i) with
  | Some fd -> t.used.(i) <- now (); Ok fd
  | None ->
    if t.nopen >= max_open
    then (
      let old = ref (-1) in
      Array.iteri
        (fun j fd -> if fd <> None && (!old < 0 || t.used.(j) < t.used.(!old)) then old := j)
        t.fds;
      Option.iter close_later t.fds.(!old);
      t.fds.(!old) <- None;
      t.nopen <- t.nopen - 1);
    let p = path t i in
    (try
       if write && t.info.files.(i).path <> "" then mkdir_p (Filename.dirname p);
       let fd =
         try Unix.openfile p (if write then [ O_RDWR; O_CREAT; O_CLOEXEC ] else [ O_RDWR; O_CLOEXEC ]) 0o644
         with Unix.Unix_error ((EACCES | EPERM | EROFS), _, _) when not write ->
           Unix.openfile p [ O_RDONLY; O_CLOEXEC ] 0
       in
       t.fds.(i) <- Some fd;
       t.used.(i) <- now ();
       t.nopen <- t.nopen + 1;
       Ok fd
     with Unix.Unix_error (e, _, _) -> Error (errno_of e))
;;

let parts_fd t ~write =
  match t.parts.pfd with
  | Some fd -> Ok fd
  | None ->
    let p = parts_path t in
    (try
       if write then mkdir_p (Filename.dirname p);
       let fd = Unix.openfile p (if write then [ O_RDWR; O_CREAT; O_CLOEXEC ] else [ O_RDWR; O_CLOEXEC ]) 0o644 in
       t.parts.pfd <- Some fd;
       Ok fd
     with Unix.Unix_error (e, _, _) -> Error (errno_of e))
;;

let start_of t region =
  let k = region / 2 in
  if region land 1 = 0 then 0L else Int64.sub t.info.files.(k).length (Int64.of_int (snd (M.ends t.info k)))
;;

let length_of t region = (if region land 1 = 0 then fst else snd) (M.ends t.info (region / 2))

(* a file that is not there is not made for the sake of its neighbour, nor is it stretched *)
let divert t k region start =
  match Hashtbl.find_opt t.parts.ext region with
  | Some _ as r -> r
  | None when Bytes.get t.prio k = '\000'
              && (Int64.compare t.sizes.(k) 0L < 0 || (region land 1 = 1 && Int64.compare t.sizes.(k) start < 0)) ->
    let at = t.parts.pend in
    Hashtbl.replace t.parts.ext region at;
    t.parts.pend <- Int64.add at (Int64.of_int (length_of t region));
    Some at
  | None -> None
;;

(* [f fd position offset length] for the places where a range of file [k] is kept *)
let route t k at ofs n ~write f =
  let head, tail = M.ends t.info k in
  let head = Int64.of_int head and rear = Int64.sub t.info.files.(k).length (Int64.of_int tail) in
  let rec go at ofs n =
    if n = 0 then 0
    else (
      let region, start, stop =
        if Int64.compare at head < 0 then 2 * k, 0L, head
        else if Int64.compare at rear < 0 then -1, head, rear
        else (2 * k) + 1, rear, t.info.files.(k).length
      in
      let m = Int64.to_int (min (Int64.of_int n) (Int64.sub stop at)) in
      let place =
        if region < 0 then None
        else if write then divert t k region start
        else Hashtbl.find_opt t.parts.ext region
      in
      let r =
        match place with
        | Some ext ->
          (match parts_fd t ~write with
           | Ok fd -> f fd (Int64.add ext (Int64.sub at start)) ofs m
           | Error e -> e)
        | None ->
          (match get t k ~write with
           | Error e -> e
           | Ok fd ->
             let r = f fd at ofs m in
             if write && r = 0 then t.sizes.(k) <- max t.sizes.(k) (Int64.add at (Int64.of_int m));
             r)
      in
      if r = 0 then go (Int64.add at (Int64.of_int m)) (ofs + m) (n - m) else r)
  in
  go at ofs n
;;

let write t pos b ofs len =
  M.iter t.info pos len (fun k at o n ->
    if t.info.files.(k).pad then 0
    else route t k at (ofs + o) n ~write:true (fun fd at ofs n -> pwrite fd b ofs n at))
;;

let read t pos b ofs len =
  M.iter t.info pos len (fun k at o n ->
    if t.info.files.(k).pad then (Bytes.fill b (ofs + o) n '\000'; 0)
    else route t k at (ofs + o) n ~write:false (fun fd at ofs n -> pread fd b ofs n at))
;;

let zeros = Bytes.make 65536 '\000'

let hash t ctx pos len =
  M.iter t.info pos len (fun k at o n ->
    if t.info.files.(k).pad
    then (
      let rec go n = if n > 0 then (Sha1.bytes ctx zeros 0 (min n 65536); go (n - 65536)) in
      go n;
      0)
    else route t k at o n ~write:false (fun fd at _ n -> Sha1.file ctx fd at n))
;;

(* ---- moving regions out of the hidden file ---- *)

type exported = Done | More | Failed of int

let has_parts parts k = Hashtbl.mem parts.ext (2 * k) || Hashtbl.mem parts.ext ((2 * k) + 1)
let buffer = Bytes.create 65536

(* at most [max] bytes; the regions stay in the hidden file until the record that says so is saved *)
let export t k ~max:left =
  let rec go regions left =
    match regions with
    | [] -> Done
    | region :: rest ->
      (match Hashtbl.find_opt t.parts.ext region with
       | None -> go rest left
       | Some ext ->
         let len = length_of t region in
         if t.parts.copied >= len
         then (
           Hashtbl.remove t.parts.ext region;
           t.parts.copied <- 0;
           go rest left)
         else if left <= 0 then More
         else (
           let n = min 65536 (len - t.parts.copied) in
           let at = Int64.of_int t.parts.copied in
           let to_ = Int64.add (start_of t region) at in
           match parts_fd t ~write:false, get t k ~write:true with
           | Error e, _ | _, Error e -> Failed e
           | Ok src, Ok dst ->
             (match pread src buffer 0 n (Int64.add ext at) with
              | 0 ->
                (match pwrite dst buffer 0 n to_ with
                 | 0 ->
                   t.parts.copied <- t.parts.copied + n;
                   t.sizes.(k) <- max t.sizes.(k) (Int64.add to_ (Int64.of_int n));
                   go regions (left - n)
                 | e -> Failed e)
              | e -> Failed e)))
  in
  go [ 2 * k; (2 * k) + 1 ] left
;;

(* the pieces with bytes in the hidden file *)
let pieces_in_parts info parts =
  let l = Hashtbl.create 8 in
  Hashtbl.iter
    (fun region _ -> Hashtbl.replace l ((if region land 1 = 0 then M.first_piece else M.last_piece) info (region / 2)) ())
    parts.ext;
  l
;;

let parts_stat t = stat (parts_path t)

let drop_parts t =
  Option.iter Unix.close t.parts.pfd;
  t.parts.pfd <- None;
  if t.info.files.(0).path <> "" then (try Unix.unlink (parts_path t) with Unix.Unix_error _ -> ());
  Hashtbl.reset t.parts.ext;
  t.parts.pend <- 0L;
  t.parts.copied <- 0
;;

(* only when a record is on the disk that does not need the hidden file any more *)
let collect t = if t.parts.pend > 0L && Hashtbl.length t.parts.ext = 0 then drop_parts t

let real t f =
  Array.iteri (fun i (file : M.file) -> if not file.pad then f i file) t.info.files
;;

(* empty files never receive a write *)
let create_empty t =
  real t (fun i f ->
    if f.length = 0L && Bytes.get t.prio i <> '\000' && not (Sys.file_exists (path t i))
    then (
      let p = path t i in
      mkdir_p (Filename.dirname p);
      Unix.close (Unix.openfile p [ O_WRONLY; O_CREAT; O_CLOEXEC ] 0o644)))
;;

let any_file t = List.exists (fun (n, _) -> Int64.compare n 0L > 0) (stats t) || (Hashtbl.length t.parts.ext > 0 && fst (parts_stat t) > 0L)

let unique ?(taken = fun _ _ -> false) dir name =
  let rec go n =
    let ext = Filename.extension name in
    let c =
      if n = 1 then name else Printf.sprintf "%s (%d)%s" (Filename.remove_extension name) n ext
    in
    if taken dir c || Sys.file_exists (Filename.concat dir c) then go (n + 1) else c
  in
  go 1
;;

let sync t k =
  let l = ref [] in
  real t (fun i _ -> if Sys.file_exists (path t i) then l := path t i :: !l);
  if Hashtbl.length t.parts.ext > 0 then l := parts_path t :: !l;
  Net.Jobs.sync (Array.of_list !l) k
;;

(* [f path] for each file of the torrent, then the folders it leaves empty, deepest first *)
let each_file t f =
  close t;
  let dirs = Hashtbl.create 8 in
  let top = Filename.concat t.dir t.root in
  real t (fun i file ->
    let p = path t i in
    f p;
    if file.path <> ""
    then (
      let rec up d = if String.length d >= String.length top then (Hashtbl.replace dirs d (); up (Filename.dirname d)) in
      up (Filename.dirname p)));
  drop_parts t;
  Hashtbl.fold (fun d () l -> d :: l) dirs []
  |> List.sort (fun a b -> compare (String.length b) (String.length a))
  |> List.iter (fun d ->
       (try Unix.unlink (d ^ "/.DS_Store") with Unix.Unix_error _ -> ());
       try Unix.rmdir d with Unix.Unix_error _ -> ())
;;

let delete t = each_file t (fun p -> try Unix.unlink p with Unix.Unix_error _ -> ())

let exists p = match Unix.lstat p with _ -> true | exception Unix.Unix_error _ -> false

(* the folder holds the torrent's files, folders and .DS_Store, nothing else *)
let only_ours t top =
  let ours = Hashtbl.create 16 in
  real t (fun i _ -> Hashtbl.replace ours (path t i) ());
  Hashtbl.replace ours (parts_path t) ();
  let rec ok d =
    match Sys.readdir d with
    | exception Sys_error _ -> false
    | l ->
      Array.for_all
        (fun n ->
          let p = Filename.concat d n in
          match Unix.lstat p with
          | { st_kind = S_DIR; _ } -> ok p
          | { st_kind = S_REG; _ } -> Hashtbl.mem ours p || n = ".DS_Store"
          | _ -> false
          | exception Unix.Unix_error _ -> false)
        l
  in
  ok top
;;

(* Ok, or the status of the first file that could not be moved; missing files are no error *)
let trash t =
  close t;
  let top = Filename.concat t.dir t.root in
  let move p = if exists p then (match Sys_.trash p with 0 -> Ok () | n -> Error n) else Ok () in
  if t.info.files.(0).path <> "" && only_ours t top
  then move top
  else (
    let r = ref (Ok ()) in
    each_file t (fun p -> if !r = Ok () then r := move p);
    !r)
;;
