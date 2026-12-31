(* Pieces go straight to their place in the files, at 64-bit offsets. *)
open Sys_
module M = Metainfo

type t =
  { info : M.info
  ; dir : string
  ; mutable root : string
  ; fds : Unix.file_descr option array
  ; used : float array
  ; mutable nopen : int
  }

let max_open = 32

let create info dir root =
  let n = Array.length info.M.files in
  { info; dir; root; fds = Array.make n None; used = Array.make n 0.; nopen = 0 }
;;

let path t i =
  let f = t.info.files.(i) in
  let base = Filename.concat t.dir t.root in
  if f.path = "" then base else base ^ "/" ^ f.path
;;

let close t =
  Array.iteri
    (fun i fd ->
      match fd with
      | Some fd -> close_later fd; t.fds.(i) <- None
      | None -> ())
    t.fds;
  t.nopen <- 0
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

(* the last file that starts at or before [pos] *)
let locate t pos =
  let f = t.info.files in
  let rec go lo hi =
    if lo >= hi then lo
    else (
      let mid = (lo + hi + 1) / 2 in
      if Int64.compare f.(mid).offset pos <= 0 then go mid hi else go lo (mid - 1))
  in
  go 0 (Array.length f - 1)
;;

(* [f file position_in_file offset length] over the files under a range; stops at an error *)
let iter t pos len f =
  let rec go i pos ofs len =
    if len = 0 then 0
    else (
      let file = t.info.files.(i) in
      let at = Int64.sub pos file.offset in
      let left = Int64.sub file.length at in
      if Int64.compare left 0L <= 0 then go (i + 1) pos ofs len
      else (
        let n = Int64.to_int (min left (Int64.of_int len)) in
        match f i at ofs n with
        | 0 -> go (i + 1) (Int64.add pos (Int64.of_int n)) (ofs + n) (len - n)
        | e -> e))
  in
  go (locate t pos) pos 0 len
;;

let with_fd t i ~write f = match get t i ~write with Ok fd -> f fd | Error e -> e

let write t pos b ofs len =
  iter t pos len (fun i at o n ->
    if t.info.files.(i).pad then 0
    else with_fd t i ~write:true (fun fd -> pwrite fd b (ofs + o) n at))
;;

let read t pos b ofs len =
  iter t pos len (fun i at o n ->
    if t.info.files.(i).pad then (Bytes.fill b (ofs + o) n '\000'; 0)
    else with_fd t i ~write:false (fun fd -> pread fd b (ofs + o) n at))
;;

let zeros = Bytes.make 65536 '\000'

let hash t ctx pos len =
  iter t pos len (fun i at _ n ->
    if t.info.files.(i).pad
    then (
      let rec go n = if n > 0 then (Sha1.bytes ctx zeros 0 (min n 65536); go (n - 65536)) in
      go n;
      0)
    else with_fd t i ~write:false (fun fd -> Sha1.file ctx fd at n))
;;

let real t f =
  Array.iteri (fun i (file : M.file) -> if not file.pad then f i file) t.info.files
;;

(* empty files never receive a write *)
let create_empty t =
  real t (fun i f ->
    if f.length = 0L && not (Sys.file_exists (path t i))
    then (
      let p = path t i in
      mkdir_p (Filename.dirname p);
      Unix.close (Unix.openfile p [ O_WRONLY; O_CREAT; O_CLOEXEC ] 0o644)))
;;

(* size and modification time of every file; (-1, 0) when it is missing *)
let stats t =
  Array.to_list t.info.files
  |> List.mapi (fun i (f : M.file) ->
       if f.pad then 0L, 0L
       else (
         match Unix.LargeFile.stat (path t i) with
         | { st_size; st_mtime; st_kind = S_REG; _ } -> st_size, Int64.of_float st_mtime
         | _ -> -1L, 0L
         | exception Unix.Unix_error _ -> -1L, 0L))
;;

let any_file t = List.exists (fun (n, _) -> Int64.compare n 0L > 0) (stats t)

(* bytes the download will still take from the disk *)
let space_needed t =
  List.fold_left2
    (fun acc (f : M.file) (n, _) ->
      if f.pad then acc else Int64.add acc (max 0L (Int64.sub f.length (max n 0L))))
    0L (Array.to_list t.info.files) (stats t)
;;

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
