open Tornado_proto
module B = Bencode

type file =
  { path : string       (* below the torrent's own folder; "" for a single file *)
  ; length : int64
  ; offset : int64
  ; pad : bool
  }

type info =
  { name : string
  ; piece_length : int
  ; hashes : string
  ; npieces : int
  ; total : int64
  ; files : file array
  ; is_private : bool
  ; raw : string        (* the bencoded dictionary, as hashed *)
  }

type t =
  { hash : string
  ; info : info option  (* None: a magnet link *)
  ; tiers : string list list
  ; webs : string list
  ; title : string
  ; pick : (int * int * int) list   (* first file, last, priority; []: all of them *)
  }

exception Invalid of string

let invalid s = raise (Invalid s)

let valid_utf8 s =
  let n = String.length s in
  let rec go i =
    if i >= n then true
    else (
      let d = String.get_utf_8_uchar s i in
      Uchar.utf_decode_is_valid d && go (i + Uchar.utf_decode_length d))
  in
  go 0
;;

(* A name from the network, made safe as one path component. *)
let clean_name s =
  let s = String.map (function '/' | '\000' .. '\031' | '\127' -> '_' | c -> c) s in
  let s =
    if valid_utf8 s then s
    else String.concat "" (List.map (fun c -> if Char.code c < 128 then String.make 1 c else Printf.sprintf "%%%02X" (Char.code c)) (List.of_seq (String.to_seq s)))
  in
  let s =
    if String.length s <= 240 then s
    else (
      let ext = Filename.extension s in
      let ext = if String.length ext > 16 then "" else ext in
      let rec cut n = if valid_utf8 (String.sub s 0 n) then n else cut (n - 1) in
      String.sub s 0 (cut (240 - String.length ext)) ^ ext)
  in
  match s with "" | "." | ".." -> "_" | s -> s
;;

let text k v = match B.str (k ^ ".utf-8") v with Some s -> Some s | None -> B.str k v

let parse_info raw =
  let v = try B.decode raw with B.Error e -> invalid e in
  let need k = function Some x -> x | None -> invalid ("the torrent has no " ^ k) in
  let name = clean_name (need "name" (text "name" v)) in
  let piece_length = need "piece length" (B.int "piece length" v) in
  let hashes =
    match B.str "pieces" v with
    | Some s -> s
    | None when B.int "meta version" v = Some 2 -> invalid "version 2 torrents are not supported"
    | None -> invalid "the torrent has no pieces"
  in
  if piece_length < 1024 || piece_length > 0x20000000 then invalid "bad piece length";
  if String.length hashes mod 20 <> 0 || hashes = "" then invalid "bad piece hashes";
  let npieces = String.length hashes / 20 in
  let offset = ref 0L in
  let file path length pad =
    if Int64.compare length 0L < 0 then invalid "negative file length";
    let f = { path; length; offset = !offset; pad } in
    offset := Int64.add !offset length;
    if Int64.compare !offset 0L < 0 then invalid "bad length";
    f
  in
  (* HFS+ ignores case: names that differ only in it would share a file *)
  let seen = Hashtbl.create 16 in
  let rec unique ?(n = 2) path =
    let p =
      if n = 2 then path
      else (
        let ext = Filename.extension path in
        Printf.sprintf "%s (%d)%s" (Filename.remove_extension path) (n - 1) ext)
    in
    let key = String.lowercase_ascii p in
    if Hashtbl.mem seen key then unique ~n:(n + 1) path else (Hashtbl.add seen key (); p)
  in
  let files =
    match B.get "files" v with
    | None -> [ file "" (need "length" (B.int64 "length" v)) false ]
    | Some (List l) ->
      List.map
        (fun f ->
          let parts = match B.list "path.utf-8" f with [] -> B.list "path" f | l -> l in
          let parts = List.filter_map (function B.Str s when s <> "" -> Some (clean_name s) | _ -> None) parts in
          if parts = [] then invalid "a file has no name";
          file (unique (String.concat "/" parts))
            (need "file length" (B.int64 "length" f))
            (String.contains (B.str_or "" "attr" f) 'p'))
        l
    | Some _ -> invalid "bad file list"
  in
  let total = !offset in
  let pl = Int64.of_int piece_length in
  if Int64.div (Int64.add total (Int64.pred pl)) pl <> Int64.of_int npieces
  then invalid "the number of pieces does not match the size";
  { name; piece_length; hashes; npieces; total; files = Array.of_list files
  ; is_private = B.bool "private" v; raw }
;;

let good_tracker s =
  let has p = String.length s > String.length p && String.sub s 0 (String.length p) = p in
  has "http://" || has "https://" || has "udp://"
;;

let clean_tiers l =
  let seen = Hashtbl.create 8 in
  List.filter_map
    (fun tier ->
      match
        List.filter
          (fun u ->
            good_tracker u && (not (Hashtbl.mem seen u)) && (Hashtbl.add seen u (); true))
          tier
      with
      | [] -> None
      | l -> Some l)
    l
;;

(* ---- web seeds ---- *)

let max_webs = 20

let clean_webs l =
  let web s =
    let low = String.lowercase_ascii (String.sub s 0 (min 8 (String.length s))) in
    (String.length low > 7 && String.sub low 0 7 = "http://") || low = "https://"
  in
  List.fold_left
    (fun l s ->
      let s = String.concat "%20" (String.split_on_char ' ' (String.trim s)) in
      if web s && String.length s <= 2000 && String.for_all (fun c -> c > ' ' && c <> '\127') s && not (List.mem s l) then s :: l else l)
    [] l
  |> List.rev |> List.filteri (fun i _ -> i < max_webs)
;;

(* the files as addresses name them: what the torrent says, not our names *)
let web_paths i =
  let v = B.decode i.raw in
  let name = Net.encode (Option.value (text "name" v) ~default:i.name) in
  if B.get "files" v = None then [| name |]
  else
    B.list "files" v
    |> List.map (fun f ->
         let parts = match B.list "path.utf-8" f with [] -> B.list "path" f | l -> l in
         String.concat "/" (name :: List.filter_map (function B.Str s when s <> "" -> Some (Net.encode s) | _ -> None) parts))
    |> Array.of_list
;;

let web_url i base path =
  let folder = base.[String.length base - 1] = '/' in
  if i.files.(0).path = "" then if folder then base ^ path else base
  else if folder then base ^ path
  else base ^ "/" ^ path
;;

let of_torrent s =
  let raw = ref "" in
  let v =
    try fst (B.decode_prefix ~spans:(fun k a b -> if k = "info" then raw := String.sub s a (b - a)) s 0)
    with B.Error e -> invalid ("not a torrent file: " ^ e)
  in
  if !raw = "" then invalid "not a torrent file";
  let info = parse_info !raw in
  let strs l = List.filter_map (function B.Str s -> Some s | _ -> None) l in
  let tiers = List.filter_map (function B.List l -> Some (strs l) | _ -> None) (B.list "announce-list" v) in
  let tiers = clean_tiers (tiers @ [ Option.to_list (B.str "announce" v) ]) in
  { hash = Sys_.Sha1.string !raw; info = Some info; tiers; title = info.name; pick = []
  ; webs = clean_webs (match B.get "url-list" v with Some (Str s) -> [ s ] | Some (List l) -> strs l | _ -> []) }
;;

(* "2,5-7", "*=low,1=high", "3=skip": files, counted from [base], and priorities. When files are
   named without a priority the others are skipped. *)
let parse_files ?(base = 1) s =
  let bad () = invalid (Printf.sprintf "%S does not name files" s) in
  let number s =
    match int_of_string_opt s with
    | Some n when n >= base && String.for_all (function '0' .. '9' -> true | _ -> false) s -> n - base
    | _ -> bad ()
  in
  let item x =
    let range, level =
      match String.index_opt x '=' with
      | None -> x, None
      | Some i ->
        ( String.sub x 0 i
        , Some
            (match String.sub x (i + 1) (String.length x - i - 1) with
             | "skip" -> 0 | "low" -> 1 | "normal" -> 2 | "high" -> 3 | _ -> bad ()) )
    in
    let a, b =
      match range, String.index_opt range '-' with
      | "*", _ -> 0, max_int
      | _, None -> let n = number range in n, n
      | _, Some i ->
        let last = String.sub range (i + 1) (String.length range - i - 1) in
        number (String.sub range 0 i), if last = "" then max_int else number last
    in
    if b < a then bad ();
    a, b, level
  in
  let l = List.map item (String.split_on_char ',' s) in
  (if List.exists (fun (_, _, w) -> w = None) l then [ 0, max_int, 0 ] else [])
  @ List.map (fun (a, b, w) -> a, b, Option.value w ~default:2) l
;;

let unhex_char c =
  match c with
  | '0' .. '9' -> Char.code c - 48
  | 'a' .. 'f' -> Char.code c - 87
  | 'A' .. 'F' -> Char.code c - 55
  | _ -> raise Not_found
;;

let unhex s =
  if String.length s mod 2 <> 0 then raise Not_found;
  String.init (String.length s / 2) (fun i ->
    Char.chr ((unhex_char s.[2 * i] lsl 4) lor unhex_char s.[(2 * i) + 1]))
;;

let percent_decode s =
  let b = Buffer.create (String.length s) in
  let n = String.length s in
  let rec go i =
    if i < n
    then (
      match s.[i] with
      | '%' when i + 2 < n ->
        (match unhex (String.sub s (i + 1) 2) with
         | c -> Buffer.add_string b c; go (i + 3)
         | exception Not_found -> Buffer.add_char b '%'; go (i + 1))
      | c -> Buffer.add_char b c; go (i + 1))
  in
  go 0;
  Buffer.contents b
;;

let percent_encode s =
  let b = Buffer.create 64 in
  String.iter
    (function
      | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '.' | '~') as c -> Buffer.add_char b c
      | c -> Buffer.add_string b (Printf.sprintf "%%%02X" (Char.code c)))
    s;
  Buffer.contents b
;;

let magnet ~hash ~name ~trackers ~webs =
  "magnet:?xt=urn:btih:" ^ Sys_.hex hash ^ "&dn=" ^ percent_encode name
  ^ String.concat "" (List.map (fun u -> "&tr=" ^ percent_encode u) trackers)
  ^ String.concat "" (List.map (fun u -> "&ws=" ^ percent_encode u) webs)
;;

let base32 s =
  if String.length s <> 32 then raise Not_found;
  let out = Bytes.create 20 in
  let acc = ref 0 and bits = ref 0 and o = ref 0 in
  String.iter
    (fun c ->
      let v =
        match c with
        | 'A' .. 'Z' -> Char.code c - 65
        | 'a' .. 'z' -> Char.code c - 97
        | '2' .. '7' -> Char.code c - 24
        | _ -> raise Not_found
      in
      acc := ((!acc lsl 5) lor v) land 0xffff;
      bits := !bits + 5;
      if !bits >= 8
      then (
        bits := !bits - 8;
        Bytes.set out !o (Char.chr ((!acc lsr !bits) land 255));
        incr o))
    s;
  Bytes.unsafe_to_string out
;;

let is_magnet s = String.length s > 8 && String.lowercase_ascii (String.sub s 0 8) = "magnet:?"

let of_magnet s =
  let args =
    String.sub s 8 (String.length s - 8)
    |> String.split_on_char '&'
    |> List.filter_map (fun kv ->
         match String.index_opt kv '=' with
         | None -> None
         | Some i ->
           let v = String.sub kv (i + 1) (String.length kv - i - 1) in
           Some (String.lowercase_ascii (String.sub kv 0 i), v))
  in
  let plus s = percent_decode (String.map (function '+' -> ' ' | c -> c) s) in
  let args = List.map (fun (k, v) -> k, if k = "dn" then v else percent_decode v) args in
  let hash =
    List.find_map
      (fun (k, v) ->
        let p = "urn:btih:" in
        let n = String.length p in
        if (k = "xt" || (String.length k > 3 && String.sub k 0 3 = "xt."))
           && String.length v > n && String.lowercase_ascii (String.sub v 0 n) = p
        then (
          let h = String.sub v n (String.length v - n) in
          try Some (if String.length h = 40 then unhex h else base32 h) with Not_found -> None)
        else None)
      args
  in
  match hash with
  | None -> invalid "the magnet link has no usable BitTorrent hash"
  | Some hash ->
    let is_tr k = k = "tr" || (String.length k > 3 && String.sub k 0 3 = "tr.") in
    { hash; info = None
    ; tiers = clean_tiers (List.filter_map (fun (k, v) -> if is_tr k then Some [ v ] else None) args)
    ; webs = clean_webs (List.filter_map (fun (k, v) -> if k = "ws" then Some v else None) args)
    ; title = (match List.assoc_opt "dn" args with Some n -> clean_name (plus n) | None -> Sys_.hex hash)
    ; pick =
        (match List.assoc_opt "so" args with
         | Some s -> (try parse_files ~base:0 s with Invalid _ -> [])
         | None -> []) }
;;

let piece_size i n =
  let pl = Int64.of_int i.piece_length in
  let start = Int64.mul (Int64.of_int n) pl in
  Int64.to_int (min pl (Int64.sub i.total start))
;;

(* ---- which bytes belong to which file ---- *)

(* the last file that starts at or before [pos] *)
let locate i pos =
  let rec go lo hi =
    if lo >= hi then lo
    else (
      let mid = (lo + hi + 1) / 2 in
      if Int64.compare i.files.(mid).offset pos <= 0 then go mid hi else go lo (mid - 1))
  in
  go 0 (Array.length i.files - 1)
;;

(* [f file position_in_file offset length] over the files under a range, until it returns other than 0 *)
let iter i pos len f =
  let rec go k pos ofs len =
    if len = 0 then 0
    else (
      let file = i.files.(k) in
      let at = Int64.sub pos file.offset in
      let left = Int64.sub file.length at in
      if Int64.compare left 0L <= 0 then go (k + 1) pos ofs len
      else (
        let n = Int64.to_int (min left (Int64.of_int len)) in
        match f k at ofs n with
        | 0 -> go (k + 1) (Int64.add pos (Int64.of_int n)) (ofs + n) (len - n)
        | e -> e))
  in
  go (locate i pos) pos 0 len
;;

let piece_pos i n = Int64.mul (Int64.of_int n) (Int64.of_int i.piece_length)
let under i piece f = ignore (iter i (piece_pos i piece) (piece_size i piece) (fun k at _ n -> f k at n; 0))
let piece_at i pos = Int64.to_int (Int64.div pos (Int64.of_int i.piece_length))
let first_piece i k = piece_at i i.files.(k).offset
let last_piece i k = piece_at i (Int64.pred (Int64.add i.files.(k).offset i.files.(k).length))

(* How many bytes at the start and at the end of a file, that is not empty, lie in a piece
   it shares with a neighbour. A file inside one piece is all start or all end. *)
let ends i k =
  let { offset; length; _ } = i.files.(k) in
  let pl = Int64.of_int i.piece_length in
  let stop = Int64.add offset length in
  let head = if Int64.rem offset pl = 0L then 0L else min length (Int64.sub (piece_pos i (first_piece i k + 1)) offset) in
  let tail =
    if head = length || Int64.rem stop pl = 0L || stop = i.total then 0L
    else Int64.sub stop (max offset (piece_pos i (last_piece i k)))
  in
  Int64.to_int head, Int64.to_int tail
;;
