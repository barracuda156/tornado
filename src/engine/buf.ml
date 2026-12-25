type t = { mutable b : Bytes.t; mutable pos : int; mutable len : int }

let create n = { b = Bytes.create n; pos = 0; len = 0 }
let tail t = t.pos + t.len

(* at least [n] free bytes after the tail *)
let room t n =
  let cap = Bytes.length t.b in
  if cap - tail t < n
  then
    if cap >= t.len + n
    then (
      Bytes.blit t.b t.pos t.b 0 t.len;
      t.pos <- 0)
    else (
      let b = Bytes.create (max (t.len + n) (cap * 2)) in
      Bytes.blit t.b t.pos b 0 t.len;
      t.b <- b;
      t.pos <- 0)
;;

let drop t n =
  t.pos <- t.pos + n;
  t.len <- t.len - n;
  if t.len = 0 then t.pos <- 0
;;

let u8 t n =
  room t 1;
  Bytes.set_uint8 t.b (tail t) n;
  t.len <- t.len + 1
;;

let u32 t n =
  room t 4;
  Sys_.set_u32 t.b (tail t) n;
  t.len <- t.len + 4
;;

let str t s =
  let n = String.length s in
  room t n;
  Bytes.blit_string s 0 t.b (tail t) n;
  t.len <- t.len + n
;;
