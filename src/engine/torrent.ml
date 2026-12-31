open Tornado_proto
open Sys_
module B = Bencode
module M = Metainfo
module S = Storage

let block = 16384
let has bits i = Char.code (Bytes.unsafe_get bits (i lsr 3)) land (0x80 lsr (i land 7)) <> 0

let set bits i =
  let k = i lsr 3 in
  Bytes.unsafe_set bits k (Char.chr (Char.code (Bytes.unsafe_get bits k) lor (0x80 lsr (i land 7))))
;;

let u8 b i = Char.code (Bytes.unsafe_get b i)
let set_u8 b i n = Bytes.unsafe_set b i (Char.unsafe_chr n)
let bits_for n = Bytes.make ((n + 7) / 8) '\000'

type stage = Connecting | Crypto | Shaking | Open | Closed

(* a piece being downloaded *)
type active =
  { index : int
  ; size : int
  ; nblocks : int
  ; got : Bytes.t            (* a byte per block *)
  ; asked : Bytes.t          (* how many peers were asked for the block *)
  ; mutable ngot : int
  ; mutable free : int       (* blocks neither here nor asked for *)
  ; ctx : Bytes.t
  ; mutable hashed : int     (* leading blocks already in [ctx] *)
  ; mutable from : peer list
  ; mutable only : peer option   (* after a bad hash: one peer sends it all *)
  }

and req = { a : active; blk : int }

and peer =
  { fd : Unix.file_descr
  ; ip : string
  ; port : int
  ; incoming : bool
  ; since : float
  ; mutable src : Loop.src option
  ; inb : Buf.t
  ; outb : Buf.t
  ; mutable chunk : int
  ; mutable stage : stage
  ; mutable tor : t option
  ; mutable cand : cand option
  ; mutable pid : string
  ; mutable client : string  (* as it calls itself *)
  ; mutable fast : bool
  ; mutable ext : bool
  ; mutable x_meta : int     (* the peer's number for ut_metadata, 0: none *)
  ; mutable x_pex : int      (* the same for ut_pex *)
  ; mutable up_only : bool   (* it wants nothing more, though it may not have all *)
  ; pex_sent : (string * int, unit) Hashtbl.t
  ; mutable pex_next : float
  ; mutable x_size : int     (* the size of the metadata, as it says *)
  ; meta : Buffer.t          (* the metadata so far, all from this peer *)
  ; mutable meta_req : float (* a piece was asked for at, 0: none *)
  ; mutable meta_from : float
  ; mutable meta_next : float  (* do not ask before *)
  ; mutable choked : bool    (* the peer does not serve us *)
  ; mutable choking : bool   (* we do not serve the peer *)
  ; mutable interested : bool
  ; mutable wants : bool
  ; mutable bits : Bytes.t
  ; mutable nbits : int
  ; mutable useful : int     (* pieces it has that we miss *)
  ; mutable early : early    (* what it said before we knew the pieces *)
  ; mutable reqs : req list
  ; mutable nreqs : int
  ; asks : (int * int * int) Queue.t
  ; down : Rate.t
  ; up : Rate.t
  ; mutable last_in : float
  ; mutable last_out : float
  ; mutable last_block : float
  ; mutable snubbed : bool
  ; mutable strikes : int
  ; mutable depth : int
  ; mutable scanned : int    (* no new piece to ask for since this generation *)
  ; mutable mse : mse option (* while the encryption is being agreed *)
  ; mutable rin : Bytes.t    (* the cipher of what arrives; empty: plain *)
  ; mutable rin_left : int   (* bytes it is good for, -1: all *)
  ; mutable rout : Bytes.t   (* of what leaves *)
  ; mutable sealed : int     (* bytes at the head of [outb] that are ready to leave *)
  ; mutable shook : bool     (* our handshake is on its way *)
  ; mutable enc : bool       (* the handshake was encrypted *)
  }

(* Message Stream Encryption. Steps of the side that dials: 0 send the key, 1 wait for theirs, 2 look for
   the end of the padding, 3 their choice, 4 more padding. Of the other: 0 wait for the key, 1 look for
   the end of the padding, 2 which torrent, 3 more padding. *)
and mse =
  { dials : bool
  ; mutable step : int
  ; mutable x : string       (* our secret number *)
  ; mutable s : string       (* the shared one *)
  ; mutable mark : string    (* follows the padding *)
  ; mutable passed : int     (* padding so far *)
  ; mutable offer : int      (* 1: plain, 2: RC4 *)
  ; mutable pad : int
  ; mutable ia : int         (* bytes of theirs that stay encrypted in any case *)
  ; mutable cin : Bytes.t
  ; mutable waits : bool     (* for its turn to compute *)
  }

and early = { mutable e_bits : string; mutable e_all : bool; mutable e_have : int list }

and cand =
  { c_ip : string
  ; c_port : int
  ; mutable fails : int
  ; mutable due : float
  ; mutable live : bool
  ; mutable never : bool     (* it is ourselves, or a liar *)
  ; mutable seed : bool
  ; mutable crypt : int      (* how to dial: 0 as the settings say, 1 plain, 2 encrypted *)
  ; mutable flipped : bool   (* the other way has been tried *)
  }

and check =
  { mutable piece : int
  ; mutable off : int
  ; c_ctx : Bytes.t
  }

(* a server that has the files, BEP 19 *)
and web =
  { w_url : string
  ; mutable w_fails : int
  ; mutable w_at : float     (* not before *)
  ; mutable w_dead : string  (* why it is not used any more *)
  ; mutable w_note : string
  ; mutable w_conns : int
  ; mutable w_speed : int    (* of the last run, bytes per second *)
  ; mutable w_runs : run list
  }

and run =
  { seed : web
  ; mutable last : int       (* the pieces up to here are in state 3 *)
  ; mutable pos : int64      (* the next byte of the torrent to arrive *)
  ; mutable seg_end : int64  (* where the request under way ends *)
  ; mutable slot : int
  ; mutable r_ctx : Bytes.t  (* of the piece under [pos] *)
  ; mutable r_last : float   (* when something came *)
  ; r_since : float
  ; mutable r_got : int
  ; mutable r_from : int64   (* where the request under way began *)
  ; r_rate : Rate.t
  ; mutable r_live : bool
  }

and phase = Meta | Checking of check | Running | Stopped | Failed of string

(* what the resume file says *)
and saved =
  { s_bits : string
  ; s_parts : (int * string) list
  ; s_boot : int64
  ; s_clean : bool
  ; s_files : (int64 * int64) list
  ; s_pstat : int64 * int64      (* the same of the hidden file *)
  }

and t =
  { hash : string
  ; obf : string               (* the name of the torrent in encrypted handshakes *)
  ; mutable dir : string
  ; mutable title : string
  ; mutable info : M.info option
  ; mutable st : S.t option
  ; mutable root : string        (* "": not chosen yet *)
  ; mutable tiers : Tracker.tier list
  ; mutable phase : phase
  ; mutable paused : bool
  ; mutable hold : bool          (* wait for the choice of files; nothing touches the disk before *)
  ; mutable saved : saved option
  ; mutable have : Bytes.t
  ; mutable state : Bytes.t      (* per piece: 0 missing, 1 active, 2 here, 3 comes from a web server *)
  ; mutable avail : int array
  ; mutable ndone : int
  ; mutable nbytes : int64
  ; mutable actives : active list
  ; mutable untouched : int      (* wanted pieces in state 0 *)
  ; mutable gen : int
  ; mutable prio : Bytes.t       (* per file: 0 skip, 1 low, 2 normal, 3 high *)
  ; mutable want : Bytes.t       (* per piece: the highest of its files *)
  ; mutable left : int           (* wanted pieces that are missing *)
  ; mutable fhave : int64 array  (* per file: what is here *)
  ; mutable wsize : int64        (* of the wanted files *)
  ; mutable whave : int64
  ; mutable frev : int           (* grows when [prio] or [fhave] change *)
  ; mutable pending : (int * int * int) list  (* first, last, priority; for when the files are known *)
  ; mutable exports : int list   (* complete files with bytes in the hidden file *)
  ; parts : S.parts
  ; suspect : (int, unit) Hashtbl.t
  ; mutable webs : web list
  ; mutable wpaths : string array  (* the files as they appear in addresses; made at first use *)
  ; mutable peers : peer list
  ; known : (string * int, cand) Hashtbl.t
  ; banned : (string, unit) Hashtbl.t
  ; t_down : Rate.t
  ; t_up : Rate.t
  ; mutable uploaded : int64
  ; mutable downloaded : int64
  ; mutable next_dht : float
  ; mutable next_choke : float
  ; mutable next_lucky : float
  ; mutable lucky : peer option
  ; mutable dirty : bool         (* to be saved *)
  ; mutable clean : bool         (* everything claimed is on the platter *)
  ; mutable syncing : bool
  ; mutable finished_now : bool  (* to be told, after the exports *)
  }

let find : (string -> t option) ref = ref (fun _ -> None)
let stop_webs : (t -> unit) ref = ref ignore
let find_obf : (string -> t option) ref = ref (fun _ -> None)

(* is the name in use by another transfer in the same folder? *)
let taken : (string -> string -> bool) ref = ref (fun _ _ -> false)
let size_text = Text.size
let npieces t = match t.info with Some i -> i.npieces | None -> 0

(* all that is wanted is here *)
let complete t = match t.info with Some i -> Bytes.length t.want = i.npieces && t.left = 0 | None -> false
let settled t = complete t && t.exports = []
let is_private t = match t.info with Some i -> i.is_private | None -> false
let storage t = Option.get t.st
let pos_of (i : M.info) n = Int64.mul (Int64.of_int n) (Int64.of_int i.piece_length)

(* ---- messages out ---- *)

let msg p id args =
  Buf.u32 p.outb (1 + (4 * List.length args));
  Buf.u8 p.outb id;
  List.iter (Buf.u32 p.outb) args
;;

let msg_str p id s =
  Buf.u32 p.outb (1 + String.length s);
  Buf.u8 p.outb id;
  Buf.str p.outb s
;;

let extended p id v tail =
  let s = B.encode v in
  Buf.u32 p.outb (2 + String.length s + String.length tail);
  Buf.u8 p.outb 20;
  Buf.u8 p.outb id;
  Buf.str p.outb s;
  Buf.str p.outb tail
;;

let handshake p hash =
  Buf.str p.outb "\019BitTorrent protocol\000\000\000\000\000\016\000\004";
  Buf.str p.outb hash;
  Buf.str p.outb !Ctx.peer_id
;;

(* ---- requests ---- *)

let block_size a blk = if blk = a.nblocks - 1 then a.size - (blk * block) else block

let drop_active t a =
  t.actives <- List.filter (fun x -> x != a) t.actives;
  t.gen <- t.gen + 1
;;

let unask t r =
  let a = r.a in
  let n = u8 a.asked r.blk - 1 in
  set_u8 a.asked r.blk n;
  if n = 0 && u8 a.got r.blk = 0
  then (
    a.free <- a.free + 1;
    if a.free = a.nblocks && u8 t.state a.index = 1
    then (
      set_u8 t.state a.index 0;
      t.untouched <- t.untouched + 1;
      drop_active t a))
;;

let release t p =
  let l = p.reqs in
  p.reqs <- [];
  p.nreqs <- 0;
  List.iter (unask t) l;
  List.iter (fun a -> match a.only with Some q when q == p -> a.only <- None | _ -> ()) t.actives
;;

(* the pieces are no longer for this peer; the caller looks after them *)
let withdraw p l =
  let gone, rest = List.partition (fun r -> List.memq r.a l) p.reqs in
  p.reqs <- rest;
  p.nreqs <- List.length rest;
  List.iter (fun r -> msg p 8 [ r.a.index; r.blk * block; block_size r.a r.blk ]) gone
;;

let take p a blk =
  let n = u8 a.asked blk in
  if n = 0 then a.free <- a.free - 1;
  set_u8 a.asked blk (n + 1);
  if p.nreqs = 0 then p.last_block <- now ();
  p.reqs <- { a; blk } :: p.reqs;
  p.nreqs <- p.nreqs + 1;
  msg p 6 [ a.index; blk * block; block_size a blk ]
;;

let activate t (i : M.info) index =
  let size = M.piece_size i index in
  let nblocks = (size + block - 1) / block in
  let a =
    { index; size; nblocks; got = Bytes.make nblocks '\000'; asked = Bytes.make nblocks '\000'
    ; ngot = 0; free = nblocks; ctx = Sha1.start (); hashed = 0; from = []; only = None }
  in
  set_u8 t.state index 1;
  t.untouched <- t.untouched - 1;
  t.actives <- t.actives @ [ a ];
  a
;;

(* HFS+ has no sparse files: it fills any hole with zeros and blocks writers meanwhile.
   So a file grows by steps: the first piece index that would leave a large hole. *)
let max_hole = 268435456L

let reach t (i : M.info) index =
  let sizes = (storage t).sizes in
  let pos = pos_of i index in
  let stop = Int64.add pos (Int64.of_int (M.piece_size i index)) in
  let rec go k =
    k >= Array.length i.files
    || (let f = i.files.(k) in
        Int64.compare f.offset stop >= 0
        || if f.pad || f.length = 0L || u8 t.prio k = 0 then go (k + 1)
           else Int64.compare (Int64.sub pos f.offset) (Int64.add (max 0L sizes.(k)) max_hole) <= 0)
  in
  go (M.locate i pos)
;;

(* Of the missing pieces the peer has: the highest priority first, then the rarest.
   Those out of reach come last, the nearest first. *)
let choose t p =
  let i = Option.get t.info in
  let n = i.npieces in
  let start = Random.int n in
  let best = ref (-1) and high = ref 0 and rare = ref max_int in
  let far = ref (-1) and far_high = ref 0 in
  let top = if t.ndone < 4 then Bytes.fold_left (fun m c -> max m (Char.code c)) 0 t.prio else max_int in
  let k = ref 0 in
  while !k < n do
    let j = start + !k in
    let j = if j >= n then j - n else j in
    let w = u8 t.want j in
    if w > 0 && u8 t.state j = 0 && has p.bits j
    then (
      let av = t.avail.(j) in
      if w > !high || (w = !high && av < !rare)
      then
        if reach t i j
        then (
          best := j;
          high := w;
          rare := av;
          if w = top then k := n)
        else if w > !far_high || (w = !far_high && j < !far)
        then (
          far := j;
          far_high := w));
    incr k
  done;
  if !best >= 0 then !best else !far
;;

let pick t p n =
  let i = Option.get t.info in
  let left = ref n in
  let from a =
    let blk = ref 0 in
    while !left > 0 && a.free > 0 && !blk < a.nblocks do
      if u8 a.got !blk = 0 && u8 a.asked !blk = 0 then (take p a !blk; decr left);
      incr blk
    done
  in
  List.iter
    (fun a ->
      if !left > 0 && a.free > 0 && has p.bits a.index
         && (match a.only with Some q -> q == p | None -> true)
      then (
        if a.only = None && Hashtbl.mem t.suspect a.index then a.only <- Some p;
        from a))
    t.actives;
  while !left > 0 && t.untouched > 0 && p.scanned <> t.gen do
    match choose t p with
    | -1 -> p.scanned <- t.gen
    | j ->
      let a = activate t i j in
      if Hashtbl.mem t.suspect j then a.only <- Some p;
      from a
  done;
  (* nothing else to do: ask again for blocks other peers are late with *)
  if p.nreqs = 0
  then
    List.iter
      (fun a ->
        if a.only = None && has p.bits a.index
        then
          for blk = 0 to a.nblocks - 1 do
            if !left > 0 && u8 a.got blk = 0 && u8 a.asked blk < 3 then (take p a blk; decr left)
          done)
      t.actives
;;

let target p =
  if p.snubbed then 1
  else (
    let d = 8 + (Rate.get p.down / block * 3) in
    let d =
      if Ctx.down.per_s = 0 then d
      else min d (max 2 (Ctx.down.per_s / block * 10 / max 1 !Ctx.conns))
    in
    min d p.depth)
;;

let fill t p =
  if p.stage = Open && (not p.choked) && p.interested && t.phase = Running
  then (
    let n = target p - p.nreqs in
    if n > 0 then pick t p n)
;;

let update_interest t p =
  if p.stage = Open
  then (
    let want = p.useful > 0 && t.phase = Running in
    if want <> p.interested
    then (
      p.interested <- want;
      msg p (if want then 2 else 3) []))
;;

(* ---- closing ---- *)

let close p why =
  if p.stage <> Closed
  then (
    if !verbose then log "%s:%d closed: %s" (Net.ip_string p.ip) p.port why;
    if p.stage = Connecting then decr Ctx.half_open;
    let was = p.stage in
    p.stage <- Closed;
    decr Ctx.conns;
    Option.iter Loop.remove p.src;
    Unix.close p.fd;
    (match p.tor with
     | None -> ()
     | Some t ->
       release t p;
       t.peers <- List.filter (fun q -> q != p) t.peers;
       if Bytes.length p.bits > 0 && Array.length t.avail > 0
       then
         for i = 0 to Array.length t.avail - 1 do
           if has p.bits i then t.avail.(i) <- t.avail.(i) - 1
         done);
    match p.cand with
    | None -> ()
    | Some c ->
      c.live <- false;
      (match p.tor with
       | Some t when p.nbits > 0 -> c.seed <- p.up_only || p.nbits = Array.length t.avail
       | _ -> ());
      (* hung up on: it may take the other kind of connection *)
      let refused =
        (not p.incoming) && why <> "stopped" && (was = Crypto || (was = Shaking && p.last_in = p.since))
      in
      let both = !Ctx.settings.crypt = 1 || !Ctx.settings.crypt = 2 in
      if refused && both && not c.flipped
      then (
        c.flipped <- true;
        c.crypt <- (if was = Crypto then 1 else 2);
        c.due <- now () +. 1.)
      else (
        (* both failed: it may only be busy, with the first try even; go on with the kind tried last *)
        if refused then c.flipped <- false;
        if was = Open && now () -. p.since > 30. then c.fails <- 0 else c.fails <- c.fails + 1;
        c.due <- now () +. (10. *. (2. ** float_of_int (min 8 c.fails)))))
;;

let disconnect t = List.iter (fun p -> close p "stopped") t.peers

(* ---- resume data ---- *)

let snapshot t =
  match t.st with
  | None -> t.saved
  | Some _ when (match t.phase with Checking _ -> true | _ -> false) -> t.saved
  | Some _ when Bytes.length t.have = 0 -> t.saved
  | Some st ->
    Some
      { s_bits = Bytes.to_string t.have
      ; s_parts =
          List.filter_map
            (fun a -> if a.ngot > 0 then Some (a.index, Bytes.to_string a.got) else None)
            t.actives
      ; s_boot = !Ctx.boot
      ; s_clean = t.clean
      ; s_files = S.stats st
      ; s_pstat = S.parts_stat st
      }
;;

(* the network side only; the phase is for the caller to set *)
let halt t =
  !stop_webs t;
  t.saved <- snapshot t;
  disconnect t;
  t.actives <- [];
  Rate.reset t.t_down;
  Rate.reset t.t_up;
  (* no waiting for old peers after a pause *)
  Hashtbl.iter (fun _ c -> c.fails <- 0; c.due <- 0.) t.known;
  Option.iter S.close t.st;
  t.dirty <- true
;;

let fail t why =
  log "%s: %s" t.title why;
  halt t;
  t.phase <- Failed why
;;

(* ---- pieces ---- *)

let drop_liar p why =
  Option.iter (fun c -> c.never <- true) p.cand;
  close p why
;;

let ban t p why =
  Hashtbl.replace t.banned p.ip ();
  drop_liar p why
;;

let done_cb : (t -> unit) ref = ref ignore

let real (f : M.file) = (not f.pad) && f.length > 0L

let mark t (i : M.info) index =
  set t.have index;
  set_u8 t.state index 2;
  t.ndone <- t.ndone + 1;
  t.nbytes <- Int64.add t.nbytes (Int64.of_int (M.piece_size i index));
  if u8 t.want index > 0 then t.left <- t.left - 1;
  M.under i index (fun k _ n ->
    let n = Int64.of_int n in
    t.fhave.(k) <- Int64.add t.fhave.(k) n;
    if u8 t.prio k > 0 && real i.files.(k) then t.whave <- Int64.add t.whave n);
  t.frev <- t.frev + 1
;;

(* all that follows from [prio], [state] and [fhave] *)
let recount t (i : M.info) =
  Bytes.fill t.want 0 i.npieces '\000';
  t.wsize <- 0L;
  t.whave <- 0L;
  Array.iteri
    (fun k (f : M.file) ->
      let w = u8 t.prio k in
      if w > 0 && real f
      then (
        t.wsize <- Int64.add t.wsize f.length;
        t.whave <- Int64.add t.whave t.fhave.(k);
        for j = M.first_piece i k to M.last_piece i k do
          if u8 t.want j < w then set_u8 t.want j w
        done))
    i.files;
  t.left <- 0;
  t.untouched <- 0;
  for j = 0 to i.npieces - 1 do
    if u8 t.want j > 0
    then (
      if u8 t.state j <> 2 then t.left <- t.left + 1;
      if u8 t.state j = 0 then t.untouched <- t.untouched + 1)
  done;
  t.frev <- t.frev + 1
;;

(* wanted, complete, and partly in the hidden file *)
let to_export t (i : M.info) k = u8 t.prio k > 0 && t.fhave.(k) = i.files.(k).length && S.has_parts t.parts k

let find_exports t (i : M.info) =
  t.parts.copied <- 0;
  t.exports
  <- Hashtbl.fold (fun region _ l -> region / 2 :: l) t.parts.ext []
     |> List.sort_uniq compare |> List.filter (to_export t i)
;;

let maybe_done t =
  if t.finished_now && t.exports = []
  then (
    t.finished_now <- false;
    !done_cb t)
;;

let say_hello t p =
  extended p 0
    (Dict
       ([ "m", B.Dict (("ut_metadata", B.Int 1L) :: (if is_private t then [] else [ "ut_pex", B.Int 2L ])); "reqq", Int 500L
        ; "v", Str "Tornado 1.0" ]
        @ (if !Ctx.port > 0 then [ "p", B.of_int (Ctx.announce_port ()) ] else [])
        @ (if complete t then [ "upload_only", B.Int 1L ] else [])
        @ match t.info with
          | Some i -> [ "metadata_size", B.of_int (String.length i.raw) ]
          | None -> []))
    ""
;;

(* neither side has anything for the other *)
let both_complete t p = complete t && (p.up_only || p.nbits = npieces t)

(* [complete t] has changed *)
let tell_complete t =
  List.iter
    (fun p ->
      if p.stage = Open
      then
        if both_complete t p then close p "both complete"
        else if p.ext then say_hello t p)
    t.peers
;;

let have_piece t (i : M.info) index =
  mark t i index;
  Hashtbl.remove t.suspect index;
  t.dirty <- true;
  List.iter
    (fun p ->
      if p.stage = Open
      then
        if Bytes.length p.bits > 0 && has p.bits index
        then (
          p.useful <- p.useful - 1;
          if p.useful = 0 then update_interest t p)
        else msg p 4 [ index ])
    t.peers;
  if Hashtbl.length t.parts.ext > 0
  then M.under i index (fun k _ _ -> if to_export t i k && not (List.mem k t.exports) then t.exports <- t.exports @ [ k ]);
  if complete t
  then (
    log "%s: complete" t.title;
    (* the trackers count complete copies only *)
    List.iter (fun (x : Tracker.tier) -> x.finished <- t.ndone = i.npieces; x.at <- 0.) t.tiers;
    t.finished_now <- true;
    tell_complete t;
    maybe_done t)
;;

let piece_done t a =
  let i = Option.get t.info in
  let ok = Sha1.finish a.ctx = String.sub i.hashes (20 * a.index) 20 in
  if ok
  then (
    drop_active t a;
    List.iter (fun p -> p.strikes <- 0) a.from;
    have_piece t i a.index)
  else (
    log "%s: piece %d is bad" t.title a.index;
    set_u8 t.state a.index 0;
    t.untouched <- t.untouched + 1;
    drop_active t a;
    Hashtbl.replace t.suspect a.index ();
    (* of several senders any may be the bad one: the next try has only one *)
    match a.from with
    | [ p ] ->
      p.strikes <- p.strikes + 1;
      if p.strikes >= 2 then ban t p "sends bad data"
    | _ -> ())
;;

let got_block t p index ofs len buf at =
  Rate.add p.down len;
  Rate.add t.t_down len;
  t.downloaded <- Int64.add t.downloaded (Int64.of_int len);
  p.last_block <- now ();
  p.snubbed <- false;
  let blk = ofs / block in
  (match List.find_opt (fun r -> r.a.index = index && r.blk = blk) p.reqs with
   | Some r ->
     p.reqs <- List.filter (fun x -> x != r) p.reqs;
     p.nreqs <- p.nreqs - 1;
     (* no longer asked of this peer, but not free either until written below *)
     set_u8 r.a.asked blk (u8 r.a.asked blk - 1);
     if u8 r.a.asked blk = 0 && u8 r.a.got blk = 0 then r.a.free <- r.a.free + 1
   | None -> ());
  match List.find_opt (fun a -> a.index = index) t.actives with
  | Some a
    when ofs mod block = 0 && blk < a.nblocks && len = block_size a blk && u8 a.got blk = 0 ->
    let st = storage t in
    let base = pos_of st.info index in
    (match S.write st (Int64.add base (Int64.of_int ofs)) buf at len with
     | 0 ->
       if t.clean then (t.clean <- false; t.dirty <- true);
       if u8 a.asked blk = 0 then a.free <- a.free - 1;
       set_u8 a.got blk 1;
       a.ngot <- a.ngot + 1;
       if not (List.memq p a.from) then a.from <- p :: a.from;
       if u8 a.asked blk > 0
       then
         List.iter
           (fun q ->
             match List.find_opt (fun r -> r.a == a && r.blk = blk) q.reqs with
             | Some r ->
               q.reqs <- List.filter (fun x -> x != r) q.reqs;
               q.nreqs <- q.nreqs - 1;
               set_u8 a.asked blk (u8 a.asked blk - 1);
               msg q 8 [ index; ofs; len ]
             | None -> ())
           t.peers;
       let err = ref 0 in
       while !err = 0 && a.hashed < a.nblocks && u8 a.got a.hashed = 1 do
         let h = a.hashed in
         if h = blk then Sha1.bytes a.ctx buf at len
         else err := S.hash st a.ctx (Int64.add base (Int64.of_int (h * block))) (block_size a h);
         a.hashed <- h + 1
       done;
       if !err <> 0 then fail t (errno_text !err)
       else if a.ngot = a.nblocks then piece_done t a
     | e -> fail t (errno_text e))
  | _ -> ()
;;

(* ---- what peers have ---- *)

let set_bits t p s =
  let n = npieces t in
  if String.length s <> (n + 7) / 8 then close p "bad bitfield"
  else (
    if Bytes.length p.bits > 0
    then for i = 0 to n - 1 do if has p.bits i then t.avail.(i) <- t.avail.(i) - 1 done;
    p.bits <- Bytes.of_string s;
    p.nbits <- 0;
    p.useful <- 0;
    for i = 0 to n - 1 do
      if has p.bits i
      then (
        p.nbits <- p.nbits + 1;
        t.avail.(i) <- t.avail.(i) + 1;
        if u8 t.state i <> 2 && u8 t.want i > 0 then p.useful <- p.useful + 1)
    done;
    p.scanned <- -1;
    if both_complete t p then close p "both complete" else update_interest t p)
;;

let set_all t p = set_bits t p (String.make ((npieces t + 7) / 8) '\255')

let got_have t p i =
  let n = npieces t in
  if i < 0 || i >= n then close p "bad piece number"
  else (
    if Bytes.length p.bits = 0 then p.bits <- bits_for n;
    if not (has p.bits i)
    then (
      set p.bits i;
      p.nbits <- p.nbits + 1;
      t.avail.(i) <- t.avail.(i) + 1;
      if u8 t.state i <> 2 && u8 t.want i > 0
      then (
        p.useful <- p.useful + 1;
        p.scanned <- -1;
        update_interest t p)
      else if both_complete t p then close p "both complete"))
;;

let ready t = t.phase = Running

(* incoming connections that have not said which torrent they want *)
let strays : peer list ref = ref []

(* tell a peer what we have and use what it told us earlier *)
let adopt t p ~first =
  let n = npieces t in
  (if first
   then (
     if p.fast && t.ndone = n then msg p 14 []
     else if p.fast && t.ndone = 0 then msg p 15 []
     else if t.ndone > 0 then msg_str p 5 (Bytes.to_string t.have))
   else for i = 0 to n - 1 do if has t.have i then msg p 4 [ i ] done);
  let e = p.early in
  if e.e_all then set_all t p else if e.e_bits <> "" then set_bits t p e.e_bits;
  List.iter (fun i -> if p.stage = Open then got_have t p i) e.e_have;
  p.early <- { e_bits = ""; e_all = false; e_have = [] }
;;

let add_peer t (ip, port) =
  match Hashtbl.find_opt t.known (ip, port) with
  | Some c ->
    (* news of a peer we had stopped trying *)
    if (not c.live) && c.fails > 2
    then (
      c.fails <- 2;
      c.due <- min c.due (now () +. 5.))
  | None when port > 0 && Hashtbl.length t.known < 3000
              && not (Hashtbl.mem t.banned ip) ->
    Hashtbl.replace t.known (ip, port)
      { c_ip = ip; c_port = port; fails = 0; due = 0.; live = false; never = false; seed = false; crypt = 0
      ; flipped = false }
  | None -> ()
;;

(* ---- extensions ---- *)

let meta_piece = 16384

let got_metadata : (t -> string -> unit) ref = ref (fun _ _ -> ())

(* Each peer sends all of it into a buffer of its own, so one that lies about the size or
   the contents spoils nothing else. *)
let ask_metadata p n =
  p.meta_req <- n;
  extended p p.x_meta (Dict [ "msg_type", Int 0L; "piece", B.of_int (Buffer.length p.meta / meta_piece) ]) ""
;;

(* three peers at a time; those that take long do not count *)
let request_metadata t =
  let n = now () in
  List.iter
    (fun p -> if p.meta_req > 0. && n -. p.meta_req > 10. then (p.meta_req <- 0.; p.meta_next <- n +. 10.))
    t.peers;
  let busy = List.length (List.filter (fun p -> p.meta_req > 0. && n -. p.meta_from < 20.) t.peers) in
  List.filter
    (fun p -> p.stage = Open && p.x_meta > 0 && p.x_size > 0 && p.meta_req = 0. && p.meta_next <= n)
    t.peers
  |> List.sort (fun a b -> compare (a.meta_next, a.since) (b.meta_next, b.since))
  |> List.iteri (fun i p -> if i < 3 - busy then (p.meta_from <- n; ask_metadata p n))
;;

let got_metadata_piece t p i s =
  let have = Buffer.length p.meta in
  if i * meta_piece = have && String.length s = min meta_piece (p.x_size - have)
  then (
    Buffer.add_string p.meta s;
    if Buffer.length p.meta < p.x_size then ask_metadata p (now ())
    else (
      let raw = Buffer.contents p.meta in
      if Sha1.string raw = t.hash
      then (
        List.iter (fun q -> Buffer.reset q.meta; q.meta_req <- 0.) t.peers;
        !got_metadata t raw)
      else drop_liar p "sends bad metadata"))
;;

let on_extended t p b o n =
  let id = u8 b o in
  let s = Bytes.sub_string b (o + 1) (n - 1) in
  match B.decode_prefix s 0 with
  | exception B.Error _ -> ()
  | v, used ->
    if id = 0
    then (
      (* it may come again, with only what has changed *)
      Option.iter
        (fun m ->
          p.x_meta <- B.int_or p.x_meta "ut_metadata" m land 255;
          p.x_pex <- B.int_or p.x_pex "ut_pex" m land 255)
        (B.get "m" v);
      Option.iter (fun n -> p.up_only <- n <> 0) (B.int "upload_only" v);
      (match B.str "v" v with Some s when s <> "" -> p.client <- Tracker.text s | _ -> ());
      (match B.int "reqq" v with Some q -> p.depth <- max 1 (min 500 q) | None -> ());
      (match B.int "p" v with
       | Some port when p.incoming && port < 65536 && p.cand = None ->
         add_peer t (p.ip, port);
         (match Hashtbl.find_opt t.known (p.ip, port) with
          | Some c when not c.live -> c.live <- true; p.cand <- Some c
          | _ -> ())
       | _ -> ());
      (match B.int "metadata_size" v with
       | Some n when t.info = None && p.x_size = 0 && n > 0 && n <= 8388608 -> p.x_size <- n
       | _ -> ());
      if both_complete t p then close p "both complete")
    else if id = 1
    then (
      let i = B.int_or (-1) "piece" v in
      match B.int_or (-1) "msg_type" v, t.info with
      | 0, Some info when p.x_meta > 0 ->
        let total = String.length info.raw in
        if i >= 0 && i <= (total - 1) / meta_piece && not t.paused
        then
          extended p p.x_meta
            (Dict [ "msg_type", Int 1L; "piece", B.of_int i; "total_size", B.of_int total ])
            (String.sub info.raw (i * meta_piece) (min meta_piece (total - (i * meta_piece))))
        else extended p p.x_meta (Dict [ "msg_type", Int 2L; "piece", B.of_int i ]) ""
      | 0, None when p.x_meta > 0 ->
        extended p p.x_meta (Dict [ "msg_type", Int 2L; "piece", B.of_int i ]) ""
      | 1, None when i >= 0 && i < 1024 -> got_metadata_piece t p i (String.sub s used (String.length s - used))
      | 2, None ->
        p.meta_req <- 0.;
        p.meta_next <- now () +. 10.
      | _ -> ())
    else if id = 2 && not (is_private t)
    then (
      List.iter (add_peer t) (Net.peers 4 (B.str_or "" "added" v));
      List.iter (add_peer t) (Net.peers 16 (B.str_or "" "added6" v)))
;;

(* where others can reach a peer; unknown when it dialed us and did not say *)
let address p =
  match p.cand with
  | Some c -> Some (c.c_ip, c.c_port)
  | None -> if p.incoming then None else Some (p.ip, p.port)
;;

(* BEP 11: what changed among our peers since the last message, once a minute *)
let send_pex t p n =
  p.pex_next <- n +. 60.;
  let here = Hashtbl.create 64 in
  List.iter
    (fun q ->
      match address q with
      | Some a when q != p && q.stage = Open -> Hashtbl.replace here a q
      | _ -> ())
    t.peers;
  let first l = List.filteri (fun i _ -> i < 50) l in
  let fresh = first (Hashtbl.fold (fun a q l -> if Hashtbl.mem p.pex_sent a then l else (a, q) :: l) here []) in
  let gone = first (Hashtbl.fold (fun a () l -> if Hashtbl.mem here a then l else a :: l) p.pex_sent []) in
  List.iter (fun (a, _) -> Hashtbl.replace p.pex_sent a ()) fresh;
  List.iter (Hashtbl.remove p.pex_sent) gone;
  let of_size n l = List.filter (fun ((ip, _), _) -> String.length ip = n) l in
  let compact l =
    String.concat "" (List.map (fun ((ip, port), _) -> Printf.sprintf "%s%c%c" ip (Char.chr (port lsr 8)) (Char.chr (port land 255))) l)
  in
  (* 1: likes encryption, 2: a seed, 16: we could dial it *)
  let flags l =
    String.concat ""
      (List.map
         (fun (_, q) ->
           let seed = q.nbits = npieces t in
           String.make 1 (Char.chr ((if q.enc then 1 else 0) lor (if seed then 2 else 0) lor if q.incoming then 0 else 16)))
         l)
  in
  let gone = List.map (fun a -> a, ()) gone in
  let part key l = if l = [] then [] else [ key, B.Str (compact l) ] in
  let added key l = if l = [] then [] else [ key, B.Str (compact l); key ^ ".f", Str (flags l) ] in
  if fresh <> [] || gone <> []
  then
    extended p p.x_pex
      (Dict
         (added "added" (of_size 4 fresh) @ added "added6" (of_size 16 fresh)
          @ part "dropped" (of_size 4 gone) @ part "dropped6" (of_size 16 gone)))
      ""
;;

(* ---- serving ---- *)

let slots () =
  if Ctx.up.per_s = 0 then 10 else max 3 (min 20 (Ctx.up.per_s / 10240))
;;

let clear_asks p =
  if p.fast then Queue.iter (fun (i, o, l) -> msg p 16 [ i; o; l ]) p.asks;
  Queue.clear p.asks
;;

let set_choking p on =
  if on <> p.choking
  then (
    p.choking <- on;
    msg p (if on then 0 else 1) [];
    if on then clear_asks p)
;;

let rechoke t =
  let n = now () in
  let score p = Rate.get (if complete t then p.up else p.down) in
  let want = List.filter (fun p -> p.stage = Open && p.wants) t.peers in
  let ranked = List.stable_sort (fun a b -> compare (score b) (score a)) want in
  let k = slots () - 1 in
  let top = List.filteri (fun i _ -> i < k) ranked in
  let rest = List.filteri (fun i _ -> i >= k) ranked in
  (match t.lucky with
   | Some p when n < t.next_lucky && List.memq p rest -> ()
   | _ ->
     t.next_lucky <- n +. 30.;
     t.lucky <- (match rest with [] -> None | l -> Some (List.nth l (Random.int (List.length l)))));
  List.iter
    (fun p ->
      if p.stage = Open
      then (
        let serve =
          List.memq p top || (match t.lucky with Some q -> q == p && p.wants | None -> false)
        in
        set_choking p (not serve)))
    t.peers
;;

let load_out t p =
  while p.stage = Open && p.outb.len < 65536 && (not (Queue.is_empty p.asks)) && Limit.ok Ctx.up do
    let index, ofs, len = Queue.pop p.asks in
    let b = p.outb in
    Buf.room b (13 + len);
    let e =
      S.read (storage t)
        (Int64.add (pos_of (Option.get t.info) index) (Int64.of_int ofs))
        b.b (Buf.tail b + 13) len
    in
    if e <> 0 then fail t (if e = 2 then "The files are missing" else errno_text e)
    else (
      Buf.u32 b (9 + len);
      Buf.u8 b 7;
      Buf.u32 b index;
      Buf.u32 b ofs;
      b.len <- b.len + len;
      Limit.take Ctx.up len;
      Rate.add p.up len;
      Rate.add t.t_up len;
      t.uploaded <- Int64.add t.uploaded (Int64.of_int len))
  done
;;

(* ---- messages in ---- *)

let message t p b o n =
  let id = u8 b o in
  let arg i = if n >= 5 + (4 * i) then u32 b (o + 1 + (4 * i)) else max_int in
  match id with
  | 0 -> p.choked <- true; release t p
  | 1 -> p.choked <- false; p.scanned <- -1
  | 2 ->
    p.wants <- true;
    if ready t && p.choking
       && List.length (List.filter (fun q -> not q.choking) t.peers) < slots ()
    then set_choking p false
  | 3 -> p.wants <- false
  | 4 when ready t -> got_have t p (arg 0)
  | 4 -> if List.length p.early.e_have < 100000 then p.early.e_have <- arg 0 :: p.early.e_have
  | 5 when ready t -> set_bits t p (Bytes.sub_string b (o + 1) (n - 1))
  | 5 -> p.early.e_bits <- Bytes.sub_string b (o + 1) (n - 1)
  | 14 -> if ready t then set_all t p else p.early.e_all <- true
  | 6 ->
    let i = arg 0 and ofs = arg 1 and len = arg 2 in
    if ready t
    then (
      let info = Option.get t.info in
      let valid =
        i < info.npieces && has t.have i && len > 0 && len <= 131072
        && (let size = M.piece_size info i in ofs < size && len <= size - ofs)
      in
      if p.choking || (not valid) || Queue.length p.asks > 500
      then (if p.fast then msg p 16 [ i; ofs; len ])
      else Queue.push (i, ofs, len) p.asks)
  | 7 when n > 9 ->
    if ready t && not (complete t) then got_block t p (arg 0) (arg 1) (n - 9) b (o + 9)
  | 8 ->
    let x = arg 0, arg 1, arg 2 in
    if Queue.fold (fun f y -> f || x = y) false p.asks
    then (
      let q = Queue.copy p.asks in
      Queue.clear p.asks;
      Queue.iter (fun y -> if y <> x then Queue.push y p.asks) q;
      if p.fast then (let i, o, l = x in msg p 16 [ i; o; l ]))
  | 16 ->
    let index = arg 0 and blk = arg 1 / block in
    (match List.find_opt (fun r -> r.a.index = index && r.blk = blk) p.reqs with
     | Some r ->
       p.reqs <- List.filter (fun x -> x != r) p.reqs;
       p.nreqs <- p.nreqs - 1;
       unask t r
     | None -> ())
  | 20 when n >= 2 -> on_extended t p b (o + 1) (n - 1)
  | _ -> ()
;;

let opened t p =
  p.stage <- Open;
  (match p.cand with
   | Some c when not p.incoming ->
     c.crypt <- (if p.enc then 2 else 1);
     c.flipped <- false
   | _ -> ());
  if p.ext then say_hello t p;
  if ready t then adopt t p ~first:true
;;

(* Both ends may dial at the same moment: both keep the connection made by the side with
   the larger id. True when [p] may stay. *)
let settle_duplicate t p =
  match List.find_opt (fun q -> q != p && q.pid = p.pid) t.peers with
  | None -> true
  | Some q ->
    let wanted p = p.incoming = (p.pid > !Ctx.peer_id) in
    let loser, winner = if wanted p && not (wanted q) then q, p else p, q in
    (match loser.cand, winner.cand with
     | Some _, None ->
       winner.cand <- loser.cand;
       loser.cand <- None
     | _ -> ());
    close loser "duplicate";
    loser == q
;;

let welcome t p =
  (t.phase = Running || t.phase = Meta) && List.length t.peers < 80 && not (Hashtbl.mem t.banned p.ip)
;;

let on_handshake p =
  let b = p.inb in
  let s = Bytes.sub_string b.b b.pos 68 in
  Buf.drop b 68;
  if String.sub s 0 20 <> "\019BitTorrent protocol" then close p "not BitTorrent"
  else (
    let hash = String.sub s 28 20 in
    p.pid <- String.sub s 48 20;
    p.ext <- Char.code s.[25] land 16 <> 0;
    p.fast <- Char.code s.[27] land 4 <> 0;
    if p.pid = !Ctx.peer_id
    then (
      Option.iter (fun c -> c.never <- true) p.cand;
      close p "this is me")
    else (
      match p.tor with
      | Some t ->
        if t.hash <> hash then close p "wrong torrent"
        else if settle_duplicate t p
        then (
          if not p.shook then handshake p hash;
          opened t p)
      | None ->
        (match !find hash with
         | Some t when welcome t p ->
           if settle_duplicate t p
           then (
             p.tor <- Some t;
             t.peers <- p :: t.peers;
             handshake p hash;
             opened t p)
         | _ -> close p "unknown torrent")))
;;

(* ---- encryption ---- *)

(* what is in [outb] now leaves as it is, encrypted if a cipher is set *)
let seal p =
  let b = p.outb in
  if Bytes.length p.rout > 0 && b.len > p.sealed then Mse.rc4 p.rout b.b (b.pos + p.sealed) (b.len - p.sealed);
  p.sealed <- b.len
;;

(* Each connection needs two modular powers, some milliseconds on an old machine. They are done one
   after the other, in small portions, so that no stranger can keep us busy. *)
let powers = Limit.create ()
let () = powers.per_s <- 40
let waiting : peer Queue.t = Queue.create ()

let new_mse dials =
  { dials; step = 0; x = ""; s = ""; mark = ""; passed = 0; offer = 0; pad = 0; ia = 0; cin = Bytes.empty; waits = false }
;;

let compute p m =
  if not m.waits
  then
    if p.incoming && Queue.length waiting >= 64 then close p "too many handshakes"
    else (
      m.waits <- true;
      Queue.push p waiting)
;;

let plain_start = "\019BitTorrent protocol"
let starts_plain (b : Buf.t) = Bytes.sub_string b.b b.pos 20 = plain_start
let zeros8 = String.make 8 '\000'

(* Skips the padding, whose length nobody tells, and what ends it. *)
let pass_padding p m =
  let b = p.inb in
  let n = String.length m.mark in
  let at = Mse.find b.b b.pos b.len m.mark in
  let skip = if at < 0 then max 0 (b.len - n + 1) else at - b.pos in
  m.passed <- m.passed + skip;
  if m.passed > 512
  then (
    close p "bad encrypted handshake";
    false)
  else (
    Buf.drop b (if at < 0 then skip else skip + n);
    at >= 0)
;;

let taken_out p m n =
  let b = p.inb in
  let s = Bytes.sub b.b b.pos n in
  Buf.drop b n;
  Mse.rc4 m.cin s 0 n;
  s
;;

let agreed p =
  p.enc <- true;
  p.mse <- None;
  p.stage <- Shaking
;;

(* from here on all that arrives goes through the cipher *)
let decrypt_all p m =
  p.rin <- m.cin;
  p.rin_left <- -1;
  Mse.rc4 p.rin p.inb.b p.inb.pos p.inb.len
;;

let no_cipher_out p =
  seal p;
  p.rout <- Bytes.empty
;;

(* we were dialed: say what we chose *)
let answer p m =
  let b = p.inb in
  let choice =
    if m.offer land 2 <> 0 then 2 else if m.offer land 1 <> 0 && !Ctx.settings.crypt < 3 then 1 else 0
  in
  if choice = 0 then close p "no common encryption"
  else (
    seal p;
    p.rout <- Mse.cipher m.s (Option.get p.tor).hash ~a:false;
    Buf.str p.outb zeros8;
    Buf.u32 p.outb choice;
    Buf.str p.outb "\000\000";
    if choice = 2 then decrypt_all p m
    else (
      no_cipher_out p;
      let n = min b.len m.ia in
      Mse.rc4 m.cin b.b b.pos n;
      if n < m.ia
      then (
        p.rin <- m.cin;
        p.rin_left <- m.ia - n));
    agreed p)
;;

(* true: go on with what is there *)
let crypto p m =
  let b = p.inb in
  let next () = m.step <- m.step + 1; true in
  match m.dials, m.step with
  | true, 0 -> false
  | false, 0 ->
    if b.len > 608 then close p "bad encrypted handshake" else if b.len >= 96 then compute p m;
    false
  | true, 1 ->
    if b.len >= 20 && starts_plain b then close p "no encryption" else if b.len >= 96 then compute p m;
    false
  | _, (1 | 2) when m.mark <> "" ->
    pass_padding p m
    && (m.mark <- "";
        next ())
  | false, 2 when b.len >= 34 ->
    let name = Mse.unmask m.s (Bytes.sub_string b.b b.pos 20) in
    (match !find_obf name with
     | Some t when welcome t p ->
       Buf.drop b 20;
       p.tor <- Some t;
       t.peers <- p :: t.peers;
       m.cin <- Mse.cipher m.s t.hash ~a:true;
       let v = taken_out p m 14 in
       m.offer <- u8 v 11;
       m.pad <- (u8 v 12 * 256) + u8 v 13;
       if Bytes.sub_string v 0 8 <> zeros8 || m.pad > 512
       then (
         close p "bad encrypted handshake";
         false)
       else next ()
     | _ ->
       close p "unknown torrent";
       false)
  | false, 3 when b.len >= m.pad + 2 ->
    let v = taken_out p m (m.pad + 2) in
    m.ia <- (u8 v m.pad * 256) + u8 v (m.pad + 1);
    answer p m;
    p.stage <> Closed
  | true, 3 when b.len >= 6 ->
    let v = taken_out p m 6 in
    let choice = u8 v 3 land 3 in
    m.pad <- (u8 v 4 * 256) + u8 v 5;
    if (choice <> 1 && choice <> 2) || choice land m.offer = 0 || m.pad > 512
    then (
      close p "bad encrypted handshake";
      false)
    else (
      m.offer <- choice;
      next ())
  | true, 4 when b.len >= m.pad ->
    ignore (taken_out p m m.pad);
    if m.offer = 2 then decrypt_all p m else no_cipher_out p;
    agreed p;
    true
  | _ -> false
;;

let rec parse p =
  let b = p.inb in
  match p.stage with
  | Crypto -> (match p.mse with Some m -> if crypto p m then parse p | None -> ())
  | Shaking when p.tor = None && b.len >= 20 && not (starts_plain b) -> start_crypto p
  | Shaking when p.tor = None && b.len >= 20 && !Ctx.settings.crypt = 3 -> close p "not encrypted"
  | Shaking when b.len >= 68 -> on_handshake p; parse p
  | Open when b.len >= 4 ->
    let n = u32 b.b b.pos in
    if n = 0 then (Buf.drop b 4; parse p)
    else if n > 1100000 then close p "oversized message"
    else if b.len >= 4 + n
    then (
      message (Option.get p.tor) p b.b (b.pos + 4) n;
      if p.stage = Open then (Buf.drop b (4 + n); parse p))
    else Buf.room b (4 + n - b.len)
  | _ -> ()

and start_crypto p =
  let same q = q != p && q.ip = p.ip && q.stage = Crypto in
  if !Ctx.settings.crypt = 0 then close p "not BitTorrent"
  else if List.length (List.filter same !strays) >= 2 then close p "too many handshakes"
  else (
    p.stage <- Crypto;
    p.mse <- Some (new_mse false);
    parse p)
;;

(* its turn to compute; the number of powers done *)
let advance p m =
  m.waits <- false;
  let send_key () =
    m.x <- Mse.random 20;
    Buf.str p.outb (Mse.public m.x);
    Buf.str p.outb (Mse.padding ())
  in
  let their_key () =
    let y = Bytes.sub_string p.inb.b p.inb.pos 96 in
    Buf.drop p.inb 96;
    match Mse.secret y m.x with
    | Some s -> m.s <- s; true
    | None -> close p "bad key"; false
  in
  if m.dials && m.step = 0
  then (
    send_key ();
    m.step <- 1;
    1)
  else if m.dials
  then (
    if their_key ()
    then (
      let hash = (Option.get p.tor).hash in
      Buf.str p.outb (Mse.req1 m.s);
      Buf.str p.outb (Mse.req23 m.s hash);
      seal p;
      p.rout <- Mse.cipher m.s hash ~a:true;
      m.offer <- (if !Ctx.settings.crypt = 1 then 3 else 2);
      Buf.str p.outb zeros8;
      Buf.u32 p.outb m.offer;
      Buf.str p.outb "\000\000\000\068";
      handshake p hash;
      p.shook <- true;
      m.cin <- Mse.cipher m.s hash ~a:false;
      m.mark <- Mse.crypt m.cin zeros8;
      m.step <- 2;
      parse p);
    1)
  else (
    send_key ();
    if their_key ()
    then (
      m.mark <- Mse.req1 m.s;
      m.step <- 1;
      parse p);
    2)
;;

let pump_powers () =
  Limit.refill powers;
  let left = ref 6 in
  while !left > 0 && Limit.ok powers && not (Queue.is_empty waiting) do
    let p = Queue.pop waiting in
    match p.mse with
    | Some m when p.stage = Crypto ->
      let n = advance p m in
      Limit.take powers n;
      left := !left - n
    | _ -> ()
  done
;;

let on_read p =
  let b = p.inb in
  Buf.room b p.chunk;
  let space = if Ctx.down.per_s > 0 then 16384 else Bytes.length b.b - Buf.tail b in
  let space = min space (Bytes.length b.b - Buf.tail b) in
  match recv p.fd b.b (Buf.tail b) space with
  | -1 -> ()
  | n when n <= 0 -> close p "disconnected"
  | n ->
    if Bytes.length p.rin > 0
    then (
      let k = if p.rin_left < 0 then n else min n p.rin_left in
      Mse.rc4 p.rin b.b (Buf.tail b) k;
      if p.rin_left >= 0
      then (
        p.rin_left <- p.rin_left - k;
        if p.rin_left = 0 then p.rin <- Bytes.empty));
    b.len <- b.len + n;
    Limit.take Ctx.down n;
    p.last_in <- now ();
    if n = space && p.chunk < 131072 then p.chunk <- p.chunk * 2;
    parse p;
    (match p.tor with Some t when p.stage = Open -> fill t p | _ -> ())
;;

let flush p =
  let b = p.outb in
  if b.len > 0
  then (
    seal p;
    match send p.fd b.b b.pos b.len with
    | -1 -> ()
    | n when n <= 0 -> close p "disconnected"
    | n ->
      Buf.drop b n;
      p.sealed <- p.sealed - n;
      p.last_out <- now ())
;;

let on_ready p e =
  (if p.stage = Connecting
   then (
     match Unix.getsockopt_error p.fd with
     | Some _ -> close p "refused"
     | None when e land 2 <> 0 ->
       decr Ctx.half_open;
       (match p.mse with
        | Some m -> p.stage <- Crypto; compute p m
        | None ->
          p.stage <- Shaking;
          handshake p (Option.get p.tor).hash;
          p.shook <- true)
     | None -> if e land 4 <> 0 then close p "refused")
   else if e land 5 <> 0 then on_read p);
  if p.stage <> Closed && p.stage <> Connecting
  then (
    (match p.tor with Some t when p.stage = Open && ready t -> load_out t p | _ -> ());
    if p.stage <> Closed then flush p)
;;

let want p =
  if p.stage = Connecting then 2
  else
    (if Limit.ok Ctx.down then 1 else 0)
    lor (if p.outb.len > 0 || ((not (Queue.is_empty p.asks)) && Limit.ok Ctx.up) then 2 else 0)
;;

let make_peer ?(enc = false) fd ip port ~incoming tor cand =
  let n = now () in
  let p =
    { fd; ip; port; incoming; since = n; src = None; inb = Buf.create 2048; outb = Buf.create 512
    ; chunk = 2048; stage = (if incoming then Shaking else Connecting); tor; cand; pid = ""; client = ""
    ; fast = false; ext = false; x_meta = 0; x_pex = 0; up_only = false; pex_sent = Hashtbl.create 1; pex_next = n +. 5.; x_size = 0; meta = Buffer.create 0
    ; meta_req = 0.; meta_from = 0.; meta_next = 0.; choked = true; choking = true
    ; interested = false; wants = false; bits = Bytes.empty; nbits = 0; useful = 0
    ; early = { e_bits = ""; e_all = false; e_have = [] }; reqs = []; nreqs = 0
    ; asks = Queue.create (); down = Rate.create (); up = Rate.create (); last_in = n
    ; last_out = n; last_block = n; snubbed = false; strikes = 0; depth = 250; scanned = -1
    ; mse = (if enc then Some (new_mse true) else None); rin = Bytes.empty; rin_left = -1; rout = Bytes.empty
    ; sealed = 0; shook = false; enc = false }
  in
  incr Ctx.conns;
  (try Unix.setsockopt fd TCP_NODELAY true with Unix.Unix_error _ -> ());
  p.src <- Some (Loop.add fd (fun () -> want p) (on_ready p));
  if incoming then strays := p :: !strays;
  p
;;

let tick_strays () =
  strays
  := List.filter
       (fun p ->
         let early = p.stage = Shaking || p.stage = Crypto in
         if early && now () -. p.since > 25. then close p "no handshake";
         p.stage = Shaking || p.stage = Crypto)
       !strays
;;

let connect t c =
  let dom = if String.length c.c_ip = 4 then Unix.PF_INET else Unix.PF_INET6 in
  c.due <- now () +. 60.;
  match Unix.socket ~cloexec:true dom SOCK_STREAM 0 with
  | exception Unix.Unix_error _ -> c.fails <- c.fails + 1
  | fd ->
    Unix.set_nonblock fd;
    (match Unix.connect fd (Net.sockaddr c.c_ip c.c_port) with
     | () | (exception Unix.Unix_error ((EINPROGRESS | EINTR), _, _)) ->
       incr Ctx.half_open;
       c.live <- true;
       let enc =
         match !Ctx.settings.crypt with
         | 0 -> false
         | 3 -> true
         | n -> c.crypt = 2 || (c.crypt = 0 && n = 2)
       in
       t.peers <- make_peer ~enc fd c.c_ip c.c_port ~incoming:false (Some t) (Some c) :: t.peers
     | exception Unix.Unix_error _ ->
       Unix.close fd;
       c.fails <- c.fails + 1;
       c.due <- now () +. (60. *. (2. ** float_of_int c.fails)))
;;

let connect_more t =
  let n = now () in
  let room = min (50 - List.length t.peers) (Ctx.max_conns - !Ctx.conns) in
  let room = min room (20 - !Ctx.half_open) in
  if room > 0
  then (
    let l =
      Hashtbl.fold (fun _ c l -> if (not c.live) && c.due <= n && not (c.never || (c.seed && complete t)) then c :: l else l) t.known []
    in
    let l = List.sort (fun a b -> compare a.fails b.fails) l in
    List.iteri (fun i c -> if i < room then connect t c) l)
;;

(* ---- starting ---- *)

let reset t (i : M.info) =
  t.have <- bits_for i.npieces;
  t.state <- Bytes.make i.npieces '\000';
  t.avail <- Array.make i.npieces 0;
  t.ndone <- 0;
  t.nbytes <- 0L;
  t.actives <- [];
  t.want <- Bytes.make i.npieces '\000';
  t.fhave <- Array.make (Array.length i.files) 0L;
  t.exports <- [];
  t.gen <- t.gen + 1;
  recount t i
;;

let apply_prio (i : M.info) prio l =
  let n = Array.length i.files in
  List.iter
    (fun (a, b, w) ->
      if w >= 0 && w <= 3
      then for k = max 0 a to min b (n - 1) do if not i.files.(k).pad then set_u8 prio k w done)
    l
;;

let set_info t (i : M.info) =
  t.info <- Some i;
  t.title <- i.name;
  if Bytes.length t.prio <> Array.length i.files then t.prio <- Bytes.make (Array.length i.files) '\002';
  apply_prio i t.prio t.pending;
  t.pending <- [];
  reset t i
;;

let wants_seeding t =
  match !Ctx.settings.ratio with
  | 0 -> false
  | r when r < 0 -> true
  | r ->
    (match t.info with
     | Some _ when t.ndone = 0 -> not (complete t)
     | Some _ -> Int64.to_float t.uploaded *. 100. < Int64.to_float (max 1L t.whave) *. float_of_int r
     | None -> true)
;;

(* what the download will still take from the disk; of a file that is not wanted
   the pieces it shares with its neighbours *)
let space_needed t (st : S.t) =
  let i = st.info in
  let missing j = u8 t.want j > 0 && u8 t.state j <> 2 in
  let need = ref 0L in
  let add n = need := Int64.add !need n in
  Array.iteri
    (fun k (f : M.file) ->
      if real f
      then
        if u8 t.prio k > 0 then add (max 0L (Int64.sub f.length (max 0L st.sizes.(k))))
        else if Int64.compare st.sizes.(k) 0L < 0
        then (
          let head, tail = M.ends i k in
          let part region n j = if n > 0 && missing j && not (Hashtbl.mem t.parts.ext region) then add (Int64.of_int n) in
          part (2 * k) head (M.first_piece i k);
          part ((2 * k) + 1) tail (M.last_piece i k)))
    i.files;
  !need
;;

(* Some message when it does not fit *)
let no_space t need =
  let free = free_space t.dir in
  if need > 0L && Int64.compare free 0L >= 0 && Int64.compare need free > 0
  then Some (Printf.sprintf "Not enough disk space: %s needed, %s free" (size_text need) (size_text free))
  else None
;;

let run t =
  let st = storage t in
  if t.parts.pend = 0L then S.drop_parts st;
  match no_space t (if complete t then 0L else space_needed t st) with
  | Some e -> fail t e
  | None ->
    (match S.create_empty st with
    | exception Unix.Unix_error (e, _, _) -> fail t (Unix.error_message e)
    | () ->
      t.phase <- Running;
      t.dirty <- true;
      List.iter (fun w -> w.w_dead <- ""; w.w_note <- ""; w.w_fails <- 0; w.w_at <- 0.; w.w_conns <- 2) t.webs;
      find_exports t st.info;
      List.iter (fun (x : Tracker.tier) -> x.at <- 0.) t.tiers;
      List.iter (fun p -> if p.stage = Open then adopt t p ~first:false) t.peers)
;;

let restore_parts t (i : M.info) parts =
  List.iter
    (fun (index, got) ->
      if index >= 0 && index < i.npieces && u8 t.state index = 0 && u8 t.want index > 0
      then (
        let a = activate t i index in
        if String.length got = a.nblocks
        then
          String.iteri
            (fun k c ->
              if c = '\001'
              then (
                set_u8 a.got k 1;
                a.ngot <- a.ngot + 1;
                a.free <- a.free - 1))
            got;
        if a.ngot = 0 || a.ngot = a.nblocks
        then (
          set_u8 t.state index 0;
          t.untouched <- t.untouched + 1;
          drop_active t a)))
    parts
;;

let start t =
  t.paused <- false;
  if t.info <> None then t.hold <- false;
  match t.info with
  | None -> t.phase <- Meta; List.iter (fun (x : Tracker.tier) -> x.at <- 0.) t.tiers
  | Some i ->
    if not (Sys.file_exists t.dir)
    then fail t (Printf.sprintf "The folder %s is not available" t.dir)
    else (
      if t.root = "" && !taken t.dir i.name then t.root <- S.unique ~taken:!taken t.dir i.name;
      let st = S.create ~prio:t.prio ~parts:t.parts i t.dir (if t.root = "" then i.name else t.root) in
      t.st <- Some st;
      reset t i;
      (* all that is on the disk, not only what was recorded: hashing beats fetching *)
      let check () = t.phase <- Checking { piece = 0; off = 0; c_ctx = Sha1.start () } in
      let stats = S.stats st in
      let here (n, _) = Int64.compare n 0L > 0 in
      match t.saved with
      | Some s when String.length s.s_bits = Bytes.length t.have && List.length s.s_files = List.length stats ->
        let some = String.exists (fun c -> c <> '\000') s.s_bits in
        if some && List.exists here s.s_files && not (List.exists2 (fun a b -> here a && here b) s.s_files stats)
        then fail t "The files are missing; check again to download them anew"
        else if
          let was = s.s_pstat :: s.s_files and now = S.parts_stat st :: stats in
          if Hashtbl.length t.parts.ext > 0 && not (here (List.hd now)) then false
          else if s.s_clean then was = now
          else Ctx.same_boot s.s_boot && List.for_all2 (fun (a, _) (b, _) -> Int64.compare b a >= 0) was now
        then (
          let bits = Bytes.of_string s.s_bits in
          for k = 0 to i.npieces - 1 do
            if has bits k then mark t i k
          done;
          recount t i;
          restore_parts t i s.s_parts;
          t.clean <- s.s_clean;
          t.root <- st.root;
          run t)
        else check ()
      | _ ->
        if S.any_file st then check ()
        else (
          t.root <- st.root;
          S.drop_parts st;
          run t))
;;

let recheck t =
  if t.info <> None
  then (
    halt t;
    t.saved <- None;
    if t.root = "" then t.root <- (Option.get t.info).name;
    start t)
;;

let check_step t c deadline =
  let i = Option.get t.info in
  let st = storage t in
  let next () = c.piece <- c.piece + 1; c.off <- 0 in
  let live = ref true in
  while !live && now () < deadline do
    if c.piece >= i.npieces
    then (
      live := false;
      log "%s: checked, %d of %d pieces" t.title t.ndone i.npieces;
      t.clean <- false;
      recount t i;
      (* files of another download under the same name are not ours to overwrite *)
      if t.root = "" && t.ndone = 0
      then (
        t.root <- S.unique ~taken:!taken t.dir i.name;
        S.close st;
        t.st <- Some (S.create ~prio:t.prio ~parts:t.parts i t.dir t.root))
      else if t.root = "" then t.root <- st.root;
      run t)
    else (
      let size = M.piece_size i c.piece in
      if c.off = 0 then Sha1.init c.c_ctx;
      let n = min 262144 (size - c.off) in
      match S.hash st c.c_ctx (Int64.add (pos_of i c.piece) (Int64.of_int c.off)) n with
      | 0 ->
        c.off <- c.off + n;
        if c.off = size
        then (
          if Sha1.finish c.c_ctx = String.sub i.hashes (20 * c.piece) 20 then mark t i c.piece;
          next ())
      | -1 | 2 -> next ()
      | e -> live := false; fail t (errno_text e))
  done
;;

let stats t () =
  { Tracker.hash = t.hash; uploaded = t.uploaded; downloaded = t.downloaded
  ; left = (match t.info with Some i -> Int64.sub i.total t.nbytes | None -> 1L) }
;;

let stop_trackers t k = List.filter (fun x -> Tracker.stop x (stats t) k) t.tiers |> List.length

let pause t =
  (match t.phase with
   | Running | Meta ->
     ignore (stop_trackers t ignore);
     halt t
   | Checking _ -> Option.iter S.close t.st
   | Stopped | Failed _ -> ());
  t.paused <- true;
  t.phase <- Stopped;
  t.dirty <- true
;;

(* ---- choosing files ---- *)

let set_prio t l =
  match t.info with
  | None -> t.pending <- t.pending @ l; t.dirty <- true; Ok ()
  | Some i ->
    !stop_webs t;
    let old = Bytes.copy t.prio and was = complete t in
    let need () = match t.st with Some st when t.phase = Running -> space_needed t st | _ -> 0L in
    let before = need () in
    apply_prio i t.prio l;
    if Bytes.equal old t.prio then Ok ()
    else (
      recount t i;
      let after = need () in
      match if Int64.compare after before > 0 then no_space t after else None with
      | Some e ->
        Bytes.blit old 0 t.prio 0 (Bytes.length old);
        recount t i;
        Error e
      | None ->
        if t.phase = Running
        then (
          let drop, keep = List.partition (fun a -> u8 t.want a.index = 0) t.actives in
          t.actives <- keep;
          List.iter (fun a -> set_u8 t.state a.index 0) drop;
          t.gen <- t.gen + 1;
          List.iter
            (fun p ->
              withdraw p drop;
              if p.stage = Open && Bytes.length p.bits > 0
              then (
                p.useful <- 0;
                for j = 0 to i.npieces - 1 do
                  if has p.bits j && u8 t.state j <> 2 && u8 t.want j > 0 then p.useful <- p.useful + 1
                done;
                update_interest t p))
            t.peers;
          (match S.create_empty (storage t) with () -> () | exception Unix.Unix_error _ -> ());
          find_exports t i;
          if complete t <> was
          then (
            tell_complete t;
            if was
            then (
              List.iter (fun (x : Tracker.tier) -> x.at <- 0.) t.tiers;
              t.next_dht <- 0.;
              Hashtbl.iter (fun _ c -> if c.seed then c.due <- 0.) t.known));
          List.iter (fun p -> fill t p) t.peers);
        t.dirty <- true;
        Ok ())
;;

let export_step t deadline =
  let rec go () =
    match t.exports with
    | k :: rest when now () < deadline ->
      (match S.export (storage t) k ~max:1048576 with
       | Done -> t.exports <- rest; go ()
       | More -> go ()
       | Failed e -> fail t (errno_text e))
    | _ -> ()
  in
  if t.exports <> [] && t.phase = Running
  then (
    t.clean <- false;
    t.dirty <- true;
    go ();
    if t.phase = Running then maybe_done t)
;;

let add_webs t l =
  let l = List.filter (fun u -> not (List.exists (fun w -> w.w_url = u) t.webs)) l in
  t.webs
  <- t.webs
     @ List.map (fun u -> { w_url = u; w_fails = 0; w_at = 0.; w_dead = ""; w_note = ""; w_conns = 2; w_speed = 0; w_runs = [] }) l
     |> List.filteri (fun i _ -> i < M.max_webs)
;;

let create ?(pick = []) ?(hold = false) ?(webs = []) ~hash ~dir ~title ~info ~tiers () =
  let t =
  { hash; obf = Mse.obf hash; dir; title; info = None; st = None; root = ""; tiers = List.map Tracker.tier tiers
  ; phase = Stopped; paused = false; hold; saved = None; have = Bytes.empty; state = Bytes.empty
  ; avail = [||]; ndone = 0; nbytes = 0L; actives = []; untouched = 0; gen = 0; prio = Bytes.empty; want = Bytes.empty
  ; left = 0; fhave = [||]; wsize = 0L; whave = 0L; frev = 1; pending = pick; exports = []; parts = S.no_parts ()
  ; suspect = Hashtbl.create 4; webs = []; wpaths = [||]; peers = []; known = Hashtbl.create 64; banned = Hashtbl.create 4
  ; t_down = Rate.create (); t_up = Rate.create (); uploaded = 0L; downloaded = 0L; next_dht = 0.
  ; next_choke = 0.; next_lucky = 0.; lucky = None; dirty = true; clean = false; syncing = false; finished_now = false }
  in
  Option.iter (set_info t) info;
  add_webs t webs;
  t
;;

let choose_cb : (t -> unit) ref = ref ignore

let () =
  got_metadata
  := fun t raw ->
       match M.parse_info raw with
       | exception M.Invalid e -> fail t e
       | i ->
         log "%s: got the metadata, %d pieces" t.title i.npieces;
         set_info t i;
         if i.is_private then t.next_dht <- infinity;
         if t.hold
         then (
           ignore (stop_trackers t ignore);
           halt t;
           t.phase <- Stopped;
           !choose_cb t)
         else start t
;;

(* ---- once a second ---- *)

let finished t = complete t && t.phase = Stopped && not t.paused

let tick t dt =
  let n = now () in
  Rate.tick t.t_down dt;
  Rate.tick t.t_up dt;
  match t.phase with
  | Stopped | Failed _ | Checking _ -> ()
  | Running when settled t && not (wants_seeding t) ->
    ignore (stop_trackers t ignore);
    halt t;
    t.phase <- Stopped
  | Running | Meta ->
    List.iter
      (fun p ->
        Rate.tick p.down dt;
        Rate.tick p.up dt;
        let idle = n -. p.last_in in
        match p.stage with
        | Connecting -> if n -. p.since > 12. then close p "no answer"
        | Crypto when (match p.mse with Some m -> m.dials && m.step = 1 && not m.waits | None -> false) && n -. p.last_out > 10. ->
          close p "no encryption"
        | Shaking | Crypto -> if n -. p.since > 25. then close p "no handshake"
        | Open ->
          if idle > 200. then close p "silent"
          else (
            if n -. p.last_out > 100. then (Buf.u32 p.outb 0; p.last_out <- n);
            let limit = if Ctx.down.per_s > 0 then 120. else 30. in
            if p.nreqs > 0 && n -. p.last_block > limit
            then (
              let l = p.reqs in
              release t p;
              List.iter (fun r -> msg p 8 [ r.a.index; r.blk * block; block_size r.a r.blk ]) l;
              if p.snubbed && n -. p.last_block > 4. *. limit then close p "sends nothing"
              else p.snubbed <- true);
            if p.stage = Open then fill t p;
            if p.stage = Open && p.x_pex > 0 && n >= p.pex_next && t.info <> None && not (is_private t)
            then send_pex t p n)
        | Closed -> ())
      t.peers;
    if n >= t.next_choke then (t.next_choke <- n +. 10.; rechoke t);
    if not (complete t && List.length t.peers >= 30) then connect_more t;
    let on_peers = List.iter (add_peer t) in
    List.iter (fun x -> Tracker.update x (stats t) on_peers) t.tiers;
    if !Ctx.dht && n >= t.next_dht && not (is_private t)
    then (
      t.next_dht <- n +. (if List.length t.peers < 5 && not (complete t) then 120. else 900.);
      Dht.start t.hash ~announce:true on_peers);
    if t.info = None then request_metadata t
;;

let view t =
  let state : Ipc.state =
    match t.phase with
    | Meta -> Metadata
    | Checking _ -> Checking
    | Running -> if settled t then Seeding else Downloading
    | Stopped ->
      if t.paused then Paused
      else if t.hold && t.info <> None then Choosing
      else if complete t then Finished
      else Paused
    | Failed _ -> Failed
  in
  let count f = List.length (List.filter (fun p -> p.stage = Open && f p) t.peers) in
  let runs = List.concat_map (fun w -> w.w_runs) t.webs in
  { Ipc.id = hex t.hash; name = t.title; web = false; state
  ; total = (match t.info, t.phase with Some i, Checking _ -> i.total | Some _, _ -> t.wsize | None, _ -> -1L)
  ; have =
      (match t.phase, t.info with
       | Checking c, Some i -> min i.total (pos_of i c.piece)
       | _ -> t.whave)
  ; down = (if state = Seeding then 0 else Rate.get t.t_down); up = Rate.get t.t_up; uploaded = t.uploaded
  ; peers = count (fun _ -> true) + List.length runs
  ; senders = count (fun p -> Rate.get p.down > 0) + List.length (List.filter (fun r -> Rate.get r.r_rate > 0) runs)
  ; receivers = count (fun p -> Rate.get p.up > 0)
  ; note =
      (match t.phase with
       | Failed e -> e
       | (Running | Meta) when t.peers = [] ->
         (match List.find_opt (fun (x : Tracker.tier) -> x.note = "") t.tiers with
          | Some _ -> ""
          | None ->
            (match t.tiers, t.webs with
             | x :: _, _ -> x.note
             | [], w :: _ -> if w.w_dead <> "" then w.w_dead else w.w_note
             | [], [] -> ""))
       | _ -> "")
  ; path =
      (match t.st with
       | Some st -> Filename.concat st.dir st.root
       | None -> Filename.concat t.dir (if t.root = "" then t.title else t.root))
  }
;;

(* the two letters of the usual peer id, -XX1234- *)
let clients =
  [ "TR", "Transmission"; "qB", "qBittorrent"; "UT", "\xc2\xb5Torrent"; "UM", "\xc2\xb5Torrent Mac"
  ; "lt", "rTorrent"; "LT", "libtorrent"; "DE", "Deluge"; "AZ", "Vuze"; "BI", "BiglyBT"; "KT", "KTorrent"
  ; "BC", "BitComet"; "BT", "BitTorrent"; "XL", "Xunlei"; "A2", "aria2"; "TO", "Tornado"; "WW", "WebTorrent" ]
;;

let client_name p =
  if p.client <> "" then p.client
  else if String.length p.pid = 20 && p.pid.[0] = '-' && p.pid.[7] = '-'
  then (
    match List.assoc_opt (String.sub p.pid 1 2) clients with
    | Some n -> Printf.sprintf "%s %c.%c.%c" n p.pid.[3] p.pid.[4] p.pid.[5]
    | None -> Tracker.text (String.sub p.pid 1 6))
  else ""
;;

(* for the front end, only when it asks *)
let detail t =
  let n = npieces t in
  let peers =
    List.filter_map
      (fun p ->
        if p.stage <> Open then None
        else
          Some
            (B.Dict
               [ "ip", Str (Net.ip_string p.ip); "port", B.of_int p.port; "client", Str (client_name p)
               ; "in", B.of_bool p.incoming; "enc", B.of_bool (Bytes.length p.rout > 0); "down", B.of_int (Rate.get p.down); "up", B.of_int (Rate.get p.up)
               ; "part", B.of_int (if n = 0 then 0 else p.nbits * 1000 / n) ]))
      t.peers
  in
  let trackers =
    List.map
      (fun (x : Tracker.tier) ->
        let of_last f = B.of_int (match x.last with Some a -> f a | None -> -1) in
        B.Dict
          [ "url", Str (match x.urls with u :: _ -> u | [] -> ""); "note", Str x.note; "ok", B.of_bool x.known
          ; "busy", B.of_bool x.busy; "next", B.of_int (max 0 (int_of_float (min 1e6 (x.at -. now ()))))
          ; "seeds", of_last (fun a -> a.seeds); "leechers", of_last (fun a -> a.leechers)
          ; "peers", of_last (fun a -> List.length a.peers) ])
      t.tiers
  in
  let webs =
    List.map
      (fun w ->
        B.Dict
          [ "url", B.Str w.w_url; "note", Str (if w.w_dead <> "" then w.w_dead else w.w_note); "conns", B.of_int (List.length w.w_runs)
          ; "down", B.of_int (List.fold_left (fun n r -> n + Rate.get r.r_rate) 0 w.w_runs) ])
      t.webs
  in
  [ "peers", B.List peers; "trackers", B.List trackers; "webs", B.List webs; "hash", B.Str (hex t.hash); "dir", Str t.dir
  ; "pieces", B.of_int n; "piece", B.of_int (match t.info with Some i -> i.piece_length | None -> 0)
  ; "private", B.of_bool (is_private t); "received", Int t.downloaded; "sent", Int t.uploaded ]
;;

(* a page of the file list: path, length, padding *)
let files t from =
  match t.info with
  | None -> 0, []
  | Some i ->
    let n = Array.length i.files in
    let from = max 0 (min from n) in
    ( n
    , Array.sub i.files from (min 1000 (n - from))
      |> Array.map (fun (f : M.file) ->
           B.List [ Str (if f.path = "" then i.name else f.path); Int f.length; B.of_bool f.pad ])
      |> Array.to_list )
;;

(* what changes in it: 8 bytes per file say how much is here *)
let file_state t rev =
  ("rev", B.of_int t.frev)
  ::
  (if rev = t.frev then []
   else (
     let b = Bytes.create (8 * Array.length t.fhave) in
     Array.iteri (fun k n -> Bytes.set_int64_be b (8 * k) n) t.fhave;
     [ "prio", Str (Bytes.to_string t.prio); "have", Str (Bytes.unsafe_to_string b) ]))
;;

let to_b t =
  let resume =
    match (match t.phase with Running -> snapshot t | _ -> t.saved) with
    | None -> []
    | Some s ->
      (* what is in the hidden file is kept apart: older versions do not know of it *)
      let hidden = match t.info with Some i -> S.pieces_in_parts i t.parts | None -> Hashtbl.create 1 in
      let bits = Bytes.of_string s.s_bits in
      let pbits = Bytes.make (Bytes.length bits) '\000' in
      Hashtbl.iter
        (fun j () ->
          if j lsr 3 < Bytes.length bits && has bits j
          then (
            set pbits j;
            let b = u8 bits (j lsr 3) in
            set_u8 bits (j lsr 3) (b land lnot (0x80 lsr (j land 7)))))
        hidden;
      let parts l = B.List (List.map (fun (i, g) -> B.List [ B.of_int i; Str g ]) l) in
      let apart, plain = List.partition (fun (j, _) -> Hashtbl.mem hidden j) s.s_parts in
      [ ( "resume"
        , B.Dict
            ([ "bits", B.Str (Bytes.to_string bits); "boot", Int s.s_boot; "clean", B.of_bool s.s_clean
             ; "files", List (List.map (fun (a, b) -> B.List [ Int a; Int b ]) s.s_files); "parts", parts plain ]
             @
             if Hashtbl.length hidden = 0 then []
             else
               [ "pbits", B.Str (Bytes.to_string pbits); "xparts", parts apart
               ; "pstat", List [ Int (fst s.s_pstat); Int (snd s.s_pstat) ] ]) ) ]
  in
  let chosen =
    (if Bytes.exists (fun c -> c <> '\002') t.prio then [ "prio", B.Str (Bytes.to_string t.prio) ] else [])
    @ (if t.hold then [ "hold", B.Int 1L ] else [])
    @ (if t.pending = [] then []
       else [ "pending", B.List (List.map (fun (a, b, w) -> B.List [ B.of_int a; B.of_int b; B.of_int w ]) t.pending) ])
    @
    if Hashtbl.length t.parts.ext = 0 then []
    else
      [ "ext", B.List (Hashtbl.fold (fun r at l -> B.List [ B.of_int r; Int at ] :: l) t.parts.ext []); "pend", Int t.parts.pend ]
  in
  B.Dict
    ([ "kind", B.Str "torrent"; "hash", Str t.hash; "dir", Str t.dir; "title", Str t.title
     ; "root", Str t.root; "paused", B.of_bool t.paused; "sent", Int t.uploaded
     ; ( "tiers"
       , List (List.map (fun (x : Tracker.tier) -> B.List (List.map (fun u -> B.Str u) x.urls)) t.tiers) ) ]
     @ (if t.webs = [] then [] else [ "webs", B.List (List.map (fun w -> B.Str w.w_url) t.webs) ])
     @ chosen @ resume)
;;

(* [first, last, priority]; the largest numbers do not fit an int on 32 bits *)
let ranges l =
  let int n = Int64.to_int (max (-1L) (min n (Int64.of_int max_int))) in
  List.filter_map (function B.List [ Int a; Int b; Int w ] -> Some (int a, int b, int w) | _ -> None) l
;;

let of_b v info =
  let strs l = List.filter_map (function B.Str s -> Some s | _ -> None) l in
  let tiers = List.filter_map (function B.List l -> Some (strs l) | _ -> None) (B.list "tiers" v) in
  let t =
    create ~hash:(B.str_or "" "hash" v) ~dir:(B.str_or "." "dir" v) ~title:(B.str_or "?" "title" v)
      ~hold:(B.bool "hold" v) ~webs:(M.clean_webs (strs (B.list "webs" v))) ~info ~tiers ()
  in
  (match t.info, B.str "prio" v with
   | Some i, Some p when String.length p = Array.length i.files ->
     Bytes.iteri (fun k _ -> set_u8 t.prio k (min 3 (Char.code p.[k]))) t.prio
   | _ -> ());
  t.pending <- ranges (B.list "pending" v);
  let regions = 2 * match t.info with Some i -> Array.length i.files | None -> 0 in
  List.iter
    (function
      | B.List [ Int r; Int at ] when Int64.compare r (Int64.of_int regions) < 0 && r >= 0L && at >= 0L ->
        Hashtbl.replace t.parts.ext (Int64.to_int r) at
      | _ -> ())
    (B.list "ext" v);
  if Hashtbl.length t.parts.ext > 0 then t.parts.pend <- B.int64_or 0L "pend" v;
  t.root <- B.str_or "" "root" v;
  t.uploaded <- B.int64_or 0L "sent" v;
  t.paused <- B.bool "paused" v;
  (match B.get "resume" v with
   | None -> ()
   | Some r ->
     let parts k = List.filter_map (function B.List [ Int a; Str b ] -> Some (Int64.to_int a, b) | _ -> None) (B.list k r) in
     let bits = B.str_or "" "bits" r and pbits = B.str_or "" "pbits" r in
     let both k c = if k < String.length pbits then Char.chr (Char.code c lor Char.code pbits.[k]) else c in
     t.saved
     <- Some
          { s_bits = String.mapi both bits
          ; s_boot = B.int64_or 0L "boot" r
          ; s_clean = B.bool "clean" r
          ; s_files =
              List.filter_map (function B.List [ Int a; Int b ] -> Some (a, b) | _ -> None) (B.list "files" r)
          ; s_parts = parts "parts" @ parts "xparts"
          ; s_pstat = (match B.list "pstat" r with [ Int a; Int b ] -> a, b | _ -> -1L, 0L) });
  (* what a paused transfer shows until it is resumed *)
  (match t.info, t.saved with
   | Some i, Some r when String.length r.s_bits = (i.npieces + 7) / 8 ->
     let bits = Bytes.of_string r.s_bits in
     for k = 0 to i.npieces - 1 do
       if has bits k then mark t i k
     done;
     recount t i
   | Some i, _ -> recount t i
   | None, _ -> ());
  t
;;
