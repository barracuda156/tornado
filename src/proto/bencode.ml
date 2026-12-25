(* Integers are 64-bit: OCaml's are 31-bit on 32-bit machines. *)
type t =
  | Int of int64
  | Str of string
  | List of t list
  | Dict of (string * t) list

exception Error of string

let fail fmt = Printf.ksprintf (fun s -> raise (Error s)) fmt

(* [spans] receives the byte range of every value of the top dictionary. *)
let decode_prefix ?(spans = fun _ _ _ -> ()) s pos =
  let len = String.length s in
  let number i stop =
    let e = try String.index_from s i stop with _ -> fail "unterminated number" in
    if e - i > 20 || e = i then fail "bad number";
    match Int64.of_string_opt (String.sub s i (e - i)) with
    | Some n -> n, e + 1
    | None -> fail "bad number"
  in
  let rec value depth i =
    if i >= len then fail "truncated";
    if depth > 64 then fail "nested too deeply";
    match s.[i] with
    | 'i' ->
      let n, i = number (i + 1) 'e' in
      Int n, i
    | 'l' ->
      let rec go acc i =
        if i < len && s.[i] = 'e'
        then List (List.rev acc), i + 1
        else (
          let v, i = value (depth + 1) i in
          go (v :: acc) i)
      in
      go [] (i + 1)
    | 'd' ->
      let rec go acc i =
        if i < len && s.[i] = 'e'
        then Dict (List.rev acc), i + 1
        else (
          let k, i = str i in
          let v, e = value (depth + 1) i in
          if depth = 0 then spans k i e;
          go ((k, v) :: acc) e)
      in
      go [] (i + 1)
    | '0' .. '9' ->
      let v, i = str i in
      Str v, i
    | c -> fail "unexpected %C" c
  and str i =
    if i >= len || s.[i] < '0' || s.[i] > '9' then fail "expected a string";
    let n, i = number i ':' in
    if Int64.compare n (Int64.of_int (len - i)) > 0 then fail "truncated string";
    let n = Int64.to_int n in
    String.sub s i n, i + n
  in
  value 0 pos
;;

let decode s = fst (decode_prefix s 0)

let encode v =
  let b = Buffer.create 256 in
  let str s =
    Buffer.add_string b (string_of_int (String.length s));
    Buffer.add_char b ':';
    Buffer.add_string b s
  in
  let rec go = function
    | Int n -> Buffer.add_string b (Printf.sprintf "i%Lde" n)
    | Str s -> str s
    | List l ->
      Buffer.add_char b 'l';
      List.iter go l;
      Buffer.add_char b 'e'
    | Dict d ->
      Buffer.add_char b 'd';
      List.iter (fun (k, v) -> str k; go v)
        (List.sort (fun (a, _) (b, _) -> compare a b) d);
      Buffer.add_char b 'e'
  in
  go v;
  Buffer.contents b
;;

let get k = function Dict d -> List.assoc_opt k d | _ -> None
let str k v = match get k v with Some (Str s) -> Some s | _ -> None
let int64 k v = match get k v with Some (Int n) -> Some n | _ -> None

let int k v =
  match int64 k v with
  | Some n when Int64.of_int (Int64.to_int n) = n -> Some (Int64.to_int n)
  | _ -> None
;;

let list k v = match get k v with Some (List l) -> l | _ -> []
let str_or d k v = Option.value (str k v) ~default:d
let int_or d k v = Option.value (int k v) ~default:d
let int64_or d k v = Option.value (int64 k v) ~default:d
let of_int n = Int (Int64.of_int n)
let of_bool b = Int (if b then 1L else 0L)
let bool k v = int64_or 0L k v <> 0L
