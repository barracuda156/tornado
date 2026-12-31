(* BEP 19: takes pieces from ordinary web servers. A run is a row of pieces, state 3, fetched in order by
   one request per file; the data comes out of curl's buffer and goes the way of a peer's. *)
open Sys_
module M = Metainfo
module S = Storage
module T = Torrent

let per_torrent = 4
let in_all = 16
let run_bytes = 33554432
let patience = 30.
let live = ref 0
let buf = Bytes.create 65536

(* ---- runs end ---- *)

(* the piece under way; the last piece is short, so its end needs care *)
let current (i : M.info) (r : T.run) = if r.pos >= i.total then i.npieces else M.piece_at i r.pos

(* What was not finished goes back; the peers can go on with a piece that has some blocks. *)
let end_run (t : T.t) (r : T.run) =
  if r.r_live
  then (
    r.r_live <- false;
    decr live;
    Curl.cancel r.slot;
    r.slot <- -1;
    r.seed.w_runs <- List.filter (fun x -> x != r) r.seed.w_runs;
    if r.r_got >= 262144 then r.seed.w_speed <- int_of_float (float_of_int r.r_got /. max 0.1 (now () -. r.r_since));
    let i = Option.get t.info in
    let cur = current i r in
    if cur <= r.last
    then (
      for j = cur to r.last do
        T.set_u8 t.state j 0
      done;
      t.untouched <- t.untouched + r.last - cur + 1;
      let blocks = Int64.to_int (Int64.sub r.pos (M.piece_pos i cur)) / T.block in
      if blocks > 0 && not (Hashtbl.mem t.suspect cur)
      then (
        let a = T.activate t i cur in
        for k = 0 to blocks - 1 do
          T.set_u8 a.got k 1
        done;
        a.ngot <- blocks;
        a.free <- a.nblocks - blocks));
    t.gen <- t.gen + 1)
;;

let stop_seed t (w : T.web) = List.iter (end_run t) w.w_runs
let stop_all (t : T.t) = List.iter (stop_seed t) t.webs
let () = T.stop_webs := stop_all

let kill t (w : T.web) why =
  w.w_dead <- why;
  log "%s: no longer from %s: %s" t.T.title w.w_url why;
  stop_seed t w
;;

let strike ?(n = 1) t (w : T.web) why =
  w.w_fails <- w.w_fails + n;
  w.w_at <- now () +. min 600. (5. *. (2. ** float_of_int w.w_fails));
  w.w_note <- why;
  if !verbose then log "%s: %s: %s" t.T.title w.w_url why;
  if w.w_fails >= 6 then kill t w why
;;

(* ---- which pieces ---- *)

(* begun by peers that are gone, or before a restart *)
let orphan (t : T.t) = List.find_opt (fun (a : T.active) -> a.free = a.nblocks - a.ngot) t.actives

(* With nothing else to do: a piece its peers will need much longer for. *)
let slow (t : T.t) (w : T.web) =
  let slower (a : T.active) =
    let left = (a.nblocks - a.ngot) * T.block in
    let speed =
      List.fold_left
        (fun n (p : T.peer) -> if List.exists (fun (r : T.req) -> r.a == a) p.reqs then n + Rate.get p.down else n)
        0 t.peers
    in
    left / max 1 speed > 5 + (left / w.w_speed)
  in
  if t.untouched > 0 || w.w_speed = 0 then None
  else (
    let a = List.find_opt slower t.actives in
    Option.iter
      (fun (a : T.active) ->
        List.iter (fun p -> T.withdraw p [ a ]) t.peers;
        a.only <- None;
        Bytes.fill a.asked 0 a.nblocks '\000';
        a.free <- a.nblocks - a.ngot)
      a;
    a)
;;

(* the first of those wanted most *)
let first (t : T.t) (i : M.info) =
  let best = ref (-1) and high = ref 0 in
  let j = ref 0 in
  while !j < i.npieces do
    let w = T.u8 t.want !j in
    if w > !high && T.u8 t.state !j = 0 && T.reach t i !j
    then (
      best := !j;
      high := w;
      if w = 3 then j := i.npieces);
    incr j
  done;
  !best
;;

(* claims the untouched pieces that follow; the last one *)
let extend (t : T.t) (i : M.info) j =
  let rec go last size =
    let k = last + 1 in
    if k < i.npieces && T.u8 t.state k = 0 && T.u8 t.want k = T.u8 t.want j && size + M.piece_size i k <= run_bytes
    then (
      T.set_u8 t.state k 3;
      t.untouched <- t.untouched - 1;
      go k (size + M.piece_size i k))
    else last
  in
  go j (M.piece_size i j)
;;

(* ---- data ---- *)

let piece (t : T.t) (i : M.info) (r : T.run) j =
  let ok = Sha1.finish r.r_ctx = String.sub i.hashes (20 * j) 20 in
  r.r_ctx <- Sha1.start ();
  if ok
  then (
    r.seed.w_fails <- 0;
    r.seed.w_note <- "";
    T.have_piece t i j)
  else (
    log "%s: piece %d is bad" t.title j;
    Hashtbl.replace t.suspect j ();
    r.pos <- M.piece_pos i j;
    kill t r.seed "sends wrong data")
;;

let rec feed (t : T.t) (r : T.run) b ofs len =
  if r.r_live && len > 0
  then (
    let i = Option.get t.info in
    let j = M.piece_at i r.pos in
    let size = M.piece_size i j and off = Int64.to_int (Int64.sub r.pos (M.piece_pos i j)) in
    let n = Int64.to_int (min (Int64.of_int (min len (size - off))) (Int64.sub r.seg_end r.pos)) in
    if n > 0
    then (
      match S.write (T.storage t) r.pos b ofs n with
      | 0 ->
        if t.clean then (t.clean <- false; t.dirty <- true);
        Sha1.bytes r.r_ctx b ofs n;
        r.pos <- Int64.add r.pos (Int64.of_int n);
        if off + n = size then piece t i r j;
        feed t r b (ofs + n) (len - n)
      | e -> T.fail t (errno_text e)))
;;

let arrived (t : T.t) (r : T.run) b n =
  Rate.add r.r_rate n;
  Rate.add t.t_down n;
  Limit.take Ctx.down n;
  t.downloaded <- Int64.add t.downloaded (Int64.of_int n);
  r.r_last <- now ();
  r.r_got <- r.r_got + n;
  feed t r b 0 n
;;

(* ---- requests ---- *)

let refusal (i : Curl.info) =
  match i.status with
  | 404 | 410 -> Printf.sprintf "The server does not have the file (%d)" i.status
  | 401 | 403 | 407 -> Printf.sprintf "The server denied access (%d)" i.status
  | n when n >= 400 -> Printf.sprintf "The server refused the request (%d)" n
  | _ -> if i.ok then "The file on the server is shorter" else i.error
;;

let rec next (t : T.t) (r : T.run) =
  let i = Option.get t.info in
  let stop = min i.total (M.piece_pos i (r.last + 1)) in
  if Int64.compare r.pos stop >= 0
  then (
    end_run t r;
    begin_run t r.seed)
  else (
    let k = M.locate i r.pos in
    let f = i.files.(k) in
    let at = Int64.sub r.pos f.offset in
    let n = min (Int64.sub f.length at) (Int64.sub stop r.pos) in
    r.seg_end <- Int64.add r.pos n;
    if f.pad
    then (
      let rec zeros () =
        if r.r_live && Int64.compare r.pos r.seg_end < 0
        then (feed t r S.zeros 0 (Bytes.length S.zeros); zeros ())
      in
      zeros ();
      if r.r_live then next t r)
    else (
      r.r_from <- r.pos;
      if Array.length t.wpaths = 0 then t.wpaths <- M.web_paths i;
      r.slot
      <- Curl.start
           { (Curl.request (M.web_url i r.seed.w_url t.wpaths.(k))) with
             pos = at
           ; stop = Int64.pred (Int64.add at n)
           ; ranged = not (at = 0L && n = f.length)
           ; stream = true }
           (over t r);
      if r.slot < 0
      then (
        r.seed.w_at <- now () +. 10.;
        end_run t r)))

and over t r (i : Curl.info) rest =
  r.slot <- -1;
  if rest <> "" then arrived t r (Bytes.unsafe_of_string rest) (String.length rest);
  if r.r_live
  then
    if r.pos = r.seg_end then next t r
    else (
      let w = r.seed in
      let alone = List.length w.w_runs < 2 in
      let moved = Int64.compare (Int64.sub r.pos r.r_from) 262144L >= 0 in
      end_run t r;
      if i.no_range then kill t w "The server cannot send parts of a file"
      else if (not alone) && List.mem i.status [ 403; 429; 503 ] then w.w_conns <- 1
      else if moved then w.w_note <- refusal i
      else strike t w (refusal i) ~n:(match i.status with 401 | 403 | 404 | 410 -> 3 | _ -> 1))

and begin_run (t : T.t) (w : T.web) =
  let runs = List.fold_left (fun n (w : T.web) -> n + List.length w.w_runs) 0 t.webs in
  if t.phase = Running && w.w_dead = "" && now () >= w.w_at && List.length w.w_runs < w.w_conns && runs < per_torrent
     && !live < in_all
  then (
    let i = Option.get t.info in
    let go j pos ctx =
      T.set_u8 t.state j 3;
      incr live;
      let r =
        { T.seed = w; last = extend t i j; pos; seg_end = pos; slot = -1; r_ctx = ctx; r_last = now ()
        ; r_since = now (); r_got = 0; r_from = pos
        ; r_rate = Rate.create (); r_live = true }
      in
      w.w_runs <- r :: w.w_runs;
      next t r
    in
    match (match orphan t with None -> slow t w | a -> a) with
    | Some a ->
      (* the blocks at its start stay *)
      let lead = ref 0 in
      if not (Hashtbl.mem t.suspect a.index)
      then while !lead < a.nblocks - 1 && T.u8 a.got !lead = 1 do incr lead done;
      let start = M.piece_pos i a.index in
      let ctx, from = if a.hashed <= !lead then a.ctx, a.hashed else Sha1.start (), 0 in
      let at k = Int64.add start (Int64.of_int (k * T.block)) in
      (match if !lead > from then S.hash (T.storage t) ctx (at from) ((!lead - from) * T.block) else 0 with
       | 0 ->
         T.drop_active t a;
         go a.index (at !lead) ctx
       | e -> T.fail t (errno_text e))
    | None ->
      if t.untouched > 0
      then (
        match first t i with
        | -1 -> ()
        | j ->
          t.untouched <- t.untouched - 1;
          go j (M.piece_pos i j) (Sha1.start ())))
;;

(* ---- called by the engine ---- *)

let pump (t : T.t) =
  let rec take (r : T.run) =
    if r.r_live && r.slot >= 0 && Limit.ok Ctx.down
    then (
      let n = Curl.take r.slot buf 0 (Bytes.length buf) in
      if n > 0
      then (
        arrived t r buf n;
        if r.r_live && r.pos = r.seg_end
        then (
          Curl.cancel r.slot;
          r.slot <- -1;
          next t r)
        else take r))
  in
  if t.phase = Running then List.iter (fun (w : T.web) -> List.iter take w.w_runs) t.webs
;;

(* Peers with nothing left to ask for get the end of a run, by their speed, or its only piece when they are faster. *)
let share (t : T.t) =
  let able j (p : T.peer) =
    p.stage = Open && (not (p.choked || p.snubbed)) && p.nreqs = 0 && Bytes.length p.bits > 0 && T.has p.bits j
  in
  let idle j = List.exists (able j) t.peers in
  let speed j = List.fold_left (fun n (p : T.peer) -> if able j p then max n (Rate.get p.down) else n) 1 t.peers in
  let split (r : T.run) =
    let i = Option.get t.info in
    let cur = current i r in
    if t.untouched = 0 && r.r_live
    then
      if cur < r.last
      then (
        let ours = float_of_int (max 1 (Rate.get r.r_rate)) and theirs = float_of_int (speed r.last) in
        let mid = min r.last (cur + 1 + int_of_float (float_of_int (r.last - cur) *. ours /. (ours +. theirs))) in
        let rec up j = if j > r.last then down (mid - 1) else if idle j then j else up (j + 1)
        and down j = if j <= cur then -1 else if idle j then j else down (j - 1) in
        match up mid with
        | -1 -> ()
        | j ->
          for k = j to r.last do
            T.set_u8 t.state k 0
          done;
          t.untouched <- t.untouched + r.last - j + 1;
          t.gen <- t.gen + 1;
          r.last <- j - 1;
          let stop = M.piece_pos i j in
          if Int64.compare r.seg_end stop > 0
          then (
            r.seg_end <- stop;
            if r.slot >= 0
            then Curl.set_end r.slot (Int64.pred (Int64.sub stop i.files.(M.locate i r.pos).offset))))
      else if cur = r.last && now () -. r.r_since > 3. && idle cur
      then (
        let left = Int64.to_int (Int64.sub (Int64.add (M.piece_pos i cur) (Int64.of_int (M.piece_size i cur))) r.pos) in
        if left / max 1 (Rate.get r.r_rate) > 3 + (left / speed cur) then end_run t r)
  in
  if t.phase = Running && t.untouched = 0
  then List.iter (fun (w : T.web) -> List.iter split w.w_runs) t.webs
;;

let tick (t : T.t) dt =
  if t.phase = Running && t.webs <> []
  then
    List.iter
      (fun (w : T.web) ->
        List.iter
          (fun (r : T.run) ->
            Rate.tick r.r_rate dt;
            if now () -. r.r_last > patience && Limit.ok Ctx.down
            then (
              end_run t r;
              strike t w "The server sends nothing"))
          w.w_runs;
        for _ = List.length w.w_runs + 1 to w.w_conns do
          if not (T.complete t) then begin_run t w
        done)
      t.webs
;;
