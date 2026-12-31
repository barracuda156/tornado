(* Message Stream Encryption, the parts without a connection.
   "A" is the side that dialed. The wire format is in doc/DESIGN.md. *)
open Sys_

external modexp : string -> string -> string = "tn_modexp"
external rc4_key : Bytes.t -> string -> unit = "tn_rc4_key" [@@noalloc]
external rc4 : Bytes.t -> Bytes.t -> int -> int -> unit = "tn_rc4" [@@noalloc]
external fill_random : Bytes.t -> unit = "tn_random" [@@noalloc]

let random n = let b = Bytes.create n in fill_random b; Bytes.unsafe_to_string b
let padding () = random (Random.int 256)

let prime =
  "\xff\xff\xff\xff\xff\xff\xff\xff\xc9\x0f\xda\xa2\x21\x68\xc2\x34\xc4\xc6\x62\x8b\x80\xdc\x1c\xd1\x29\x02\x4e\x08\
   \x8a\x67\xcc\x74\x02\x0b\xbe\xa6\x3b\x13\x9b\x22\x51\x4a\x08\x79\x8e\x34\x04\xdd\xef\x95\x19\xb3\xcd\x3a\x43\x1b\
   \x30\x2b\x0a\x6d\xf2\x5f\x14\x37\x4f\xe1\x35\x6d\x6d\x51\xc2\x45\xe4\x85\xb5\x76\x62\x5e\x7e\xc6\xf4\x4c\x42\xe9\
   \xa6\x3a\x36\x21\x00\x00\x00\x00\x00\x09\x05\x63"
;;

let small n = String.make 95 '\000' ^ String.make 1 (Char.chr n)
let last = String.sub prime 0 95 ^ "\x62"     (* P - 1 *)
let public x = modexp (small 2) x

(* None for the numbers that would make the secret known to all *)
let secret y x = if String.length y = 96 && y > small 1 && y < last then Some (modexp y x) else None
let xor a b = String.mapi (fun i c -> Char.chr (Char.code c lxor Char.code b.[i])) a
let req1 s = Sha1.string ("req1" ^ s)
let obf hash = Sha1.string ("req2" ^ hash)
let unmask s x = xor x (Sha1.string ("req3" ^ s))
let req23 s hash = unmask s (obf hash)

let cipher s hash ~a =
  let b = Bytes.create 258 in
  rc4_key b (Sha1.string ((if a then "keyA" else "keyB") ^ s ^ hash));
  b
;;

(* encrypts a string, for short ones *)
let crypt state x =
  let b = Bytes.of_string x in
  rc4 state b 0 (Bytes.length b);
  Bytes.unsafe_to_string b
;;

(* where [mark] starts among [len] bytes from [pos], or -1 *)
let find b pos len mark =
  let n = String.length mark in
  let rec same i k = k = n || (Bytes.get b (i + k) = mark.[k] && same i (k + 1)) in
  let rec go i = if i + n > pos + len then -1 else if same i 0 then i else go (i + 1) in
  go pos
;;
