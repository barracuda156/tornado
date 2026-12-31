open Tornado_proto
open Tornado_engine
module B = Bencode
module M = Metainfo

let failed = ref 0

let check name ok =
  if not ok
  then (
    incr failed;
    Printf.printf "FAIL %s\n%!" name)
;;

let raises f = match f () with _ -> false | exception (B.Error _ | M.Invalid _) -> true

let bencode () =
  let v = B.Dict [ "a", Int 5000000000L; "b", List [ Str "x"; Int (-3L) ]; "c", Str "" ] in
  check "round trip" (B.decode (B.encode v) = v);
  check "keys are sorted" (B.encode (Dict [ "b", Int 1L; "a", Int 2L ]) = "d1:ai2e1:bi1ee");
  List.iter
    (fun s -> check (Printf.sprintf "refuses %S" s) (raises (fun () -> B.decode s)))
    [ ""; "i"; "ie"; "i5"; "5:abc"; "l"; "d1:a"; "di1ei2ee"; "99999999999999999999:"; "9999999999:a"; "x"
    ; String.make 100000 'l' ]
;;

let info ?(pieces = 2) ?(name = "n") rest =
  B.encode
    (Dict ([ "name", B.Str name; "piece length", Int 16384L; "pieces", Str (String.make (20 * pieces) 'h') ] @ rest))
;;

let file ?(attr = []) len path =
  B.Dict ([ "length", B.Int len; "path", List (List.map (fun s -> B.Str s) path) ] @ attr)
;;

let metainfo () =
  let i = M.parse_info (info [ "length", Int 20000L ]) in
  check "last piece" (M.piece_size i 1 = 20000 - 16384);
  check "size and pieces must agree" (raises (fun () -> M.parse_info (info [ "length", Int 40000L ])));
  let big = 6_000_000_000L in
  let n = Int64.to_int (Int64.div (Int64.add big 16383L) 16384L) in
  let i = M.parse_info (info ~pieces:n [ "length", Int big ]) in
  check "beyond 4 GB" (i.total = big && i.npieces = n);
  let i =
    M.parse_info
      (info ~name:"../evil"
         [ ( "files"
           , List
               [ file 10L [ ".."; ".."; "etc"; "passwd" ]; file 0L [ "Read Me" ]; file 5L [ "read me" ]
               ; file 20000L [ "a/b"; "c" ] ~attr:[ "attr", Str "p" ] ] ) ])
  in
  let paths = Array.to_list (Array.map (fun (f : M.file) -> f.path) i.files) in
  check "no way out of the folder"
    (List.for_all (fun p -> not (List.mem ".." (String.split_on_char '/' p))) paths
     && not (String.contains i.name '/'));
  check "names that differ in case" (List.nth paths 1 <> List.nth paths 2 && List.nth paths 2 = "read me (2)");
  check "padding" i.files.(3).pad;
  check "offsets" (i.files.(3).offset = 15L);
  let t = B.encode (Dict [ "announce", Str "http://t/a"; "announce-list", List [ List [ Str "http://t/a"; Str "udp://u:1" ]; List [ Str "wss://no" ] ]; "info", B.decode (info [ "length", Int 20000L ]) ]) in
  let m = M.of_torrent t in
  check "tiers" (m.tiers = [ [ "http://t/a"; "udp://u:1" ] ]);
  check "hash" (m.hash = Sys_.Sha1.string (info [ "length", Int 20000L ]));
  check "not a torrent" (raises (fun () -> M.of_torrent "<html>"))
;;

let magnets () =
  let hex = "0123456789abcdef0123456789abcdef01234567" in
  let m = M.of_magnet ("magnet:?dn=A+b%20c%2Fd&xt=urn:btih:" ^ hex ^ "&tr=http%3A%2F%2Ft%2Fa%3Fx%3D1") in
  check "hex hash" (Sys_.hex m.hash = hex);
  check "name" (m.title = "A b c_d");
  check "tracker" (m.tiers = [ [ "http://t/a?x=1" ] ]);
  check "base32 hash"
    (Sys_.hex (M.of_magnet "magnet:?xt=urn:btih:AERUKZ4JVPG66AJDIVTYTK6N54ASGRLH").hash = hex);
  check "no hash" (raises (fun () -> M.of_magnet "magnet:?dn=x"));
  let name = "A&b+c d\xc3\xa9\xe2\x82\xac%=#" and hash = String.init 20 (fun i -> Char.chr (i * 13)) in
  let link = M.magnet ~hash ~name ~trackers:[ "http://t/a?x=1&y=2+3"; "udp://u:1/announce" ] ~webs:[ "http://w/a%20b?c=1&d" ] in
  check "magnet starts" (String.sub link 0 20 = "magnet:?xt=urn:btih:");
  check "magnet has no raw separators" (List.length (String.split_on_char '&' link) = 5 && not (String.contains link ' '));
  let m = M.of_magnet link in
  check "magnet round trip" (m.hash = hash && m.title = name && m.tiers = [ [ "http://t/a?x=1&y=2+3" ]; [ "udp://u:1/announce" ] ]);
  check "magnet with a web server" (m.webs = [ "http://w/a%20b?c=1&d" ]);
  check "magnet without trackers" ((M.of_magnet (M.magnet ~hash ~name:"x" ~trackers:[] ~webs:[])).tiers = []);
  check "percent" (M.percent_decode "a%41%zz%4" = "aA%zz%4" && M.percent_decode "%41" = "A")
;;

let sha () =
  check "sha1" (Sys_.hex (Sys_.Sha1.string "abc") = "a9993e364706816aba3e25717850c26c9cd0d89d")
;;

let network () =
  let ip s = Net.ip_string (Net.raw_ip (Unix.inet_addr_of_string s)) in
  check "ipv4" (ip "10.1.2.3" = "10.1.2.3");
  check "ipv6" (ip "2001:db8::1" = "2001:db8:0:0:0:0:0:1" && ip "::1" = "0:0:0:0:0:0:0:1");
  check "mapped" (ip "::ffff:1.2.3.4" = "1.2.3.4");
  check "url" (Net.split_url "udp://h.org:80/announce" = ("h.org", 80, "/announce"));
  check "peers" (Net.peers 4 "\001\002\003\004\000\080\001\001\001\001\000\000" = [ "\001\002\003\004", 80 ])
;;

(* a torrent of several files written block by block and read back *)
let storage () =
  let dir = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "tornado-unit-%d" (Unix.getpid ())) in
  Unix.mkdir dir 0o700;
  let i =
    M.parse_info
      (info ~pieces:4
         [ ( "files"
           , List
               [ file 10L [ "a" ]; file 0L [ "e" ]; file 30000L [ "d"; "b" ]
               ; file 6000L [ "p" ] ~attr:[ "attr", Str "p" ]; file 20000L [ "c" ] ] ) ])
  in
  let st = Storage.create i dir "t" in
  let n = Int64.to_int i.total in
  let data = Bytes.init n (fun k -> if k >= 30010 && k < 36010 then '\000' else Char.chr (k * 7 land 255)) in
  let ok = ref true in
  List.iter
    (fun p ->
      let len = min 16384 (n - (p * 16384)) in
      if Storage.write st (Int64.of_int (p * 16384)) data (p * 16384) len <> 0 then ok := false)
    [ 3; 1; 0; 2 ];
  Storage.create_empty st;
  let back = Bytes.create n in
  check "write" !ok;
  check "read" (Storage.read st 0L back 0 n = 0 && back = data);
  let c = Sys_.Sha1.start () in
  check "hash across files" (Storage.hash st c 5L (n - 5) = 0 && Sys_.Sha1.finish c = Sys_.Sha1.string (Bytes.sub_string data 5 (n - 5)));
  check "no padding file" (not (Sys.file_exists (Storage.path st 3)));
  check "empty file" (Sys.file_exists (Storage.path st 1));
  check "missing data" (Storage.read (Storage.create i dir "other") 0L back 0 10 = 2);
  let top = Filename.concat dir "t" in
  let touch p = close_out (open_out p) in
  check "only the torrent's files" (Storage.only_ours st top);
  touch (top ^ "/.DS_Store");
  check "a .DS_Store does not count" (Storage.only_ours st top);
  touch (top ^ "/d/x");
  check "a foreign file counts" (not (Storage.only_ours st top));
  Unix.unlink (top ^ "/d/x");
  check "a foreign folder counts" (Storage.only_ours st top);
  Storage.delete st;
  check "nothing left" (Sys.readdir dir = [||]);
  Unix.rmdir dir
;;

let names () =
  let d = Web.disposition_name in
  check "quoted" (d "attachment; filename=\"a b.zip\"" = Some "a b.zip");
  check "encoded" (d "attachment; filename=x; filename*=UTF-8''%C3%A9.zip" = Some "\xc3\xa9.zip");
  check "no path" (d "attachment; filename=\"../../x\"" = Some "x");
  check "from the address" (Web.url_name "http://h/a/b%20c.iso?x=/y" = "b c.iso");
  check "no name" (Web.url_name "http://h/" = "download");
  check "long name" (String.length (M.clean_name (String.make 400 'a' ^ ".iso")) <= 240)
;;

let messages () =
  let v =
    { Ipc.id = "i"; name = "n"; web = true; state = Retrying; total = 9_000_000_000L; have = 5L; down = 1; up = 2
    ; uploaded = 3L; peers = 4; senders = 5; receivers = 6; note = "x"; path = "/p" }
  in
  check "view" (Ipc.view_of_b (Ipc.view_to_b v) = v);
  let r, w = Unix.pipe () in
  let s = Ipc.frame (Str "one") ^ Ipc.frame (Int 2L) in
  let got = ref [] and rd = Ipc.Reader.create () in
  String.iter
    (fun c ->
      ignore (Unix.write_substring w (String.make 1 c) 0 1);
      ignore (Ipc.Reader.read rd r (fun v -> got := v :: !got)))
    s;
  check "frames in pieces" (!got = [ B.Int 2L; Str "one" ])
;;

let geometry () =
  (* 40, 10, 14 (padding), 0, 100, 5 bytes in pieces of 32, stretched to the smallest legal size *)
  let k n = Int64.of_int (n * 1024) in
  let pad = [ "attr", B.Str "p" ] in
  let i =
    M.parse_info
      (B.encode
         (Dict
            [ "name", B.Str "g"; "piece length", Int 32768L; "pieces", Str (String.make (20 * 6) 'h')
            ; "files", List [ file (k 40) [ "a" ]; file (k 10) [ "b" ]; file ~attr:pad (k 14) [ ".pad"; "14" ]; file 0L [ "e" ]
                            ; file (k 100) [ "c" ]; file (k 5) [ "d" ] ] ]))
  in
  let ends k' = let a, b = M.ends i k' in a / 1024, b / 1024 in
  check "a file from a border" (ends 0 = (0, 8));
  check "a file inside one piece" (ends 1 = (10, 0));
  check "a tail behind whole pieces" (ends 4 = (0, 4));
  check "the last file" (ends 5 = (5, 0));
  check "pieces of a file" (M.first_piece i 4 = 2 && M.last_piece i 4 = 5);
  let l = ref [] in
  M.under i 1 (fun f at n -> l := (f, Int64.to_int at / 1024, n / 1024) :: !l);
  check "files under a piece" (List.rev !l = [ 0, 32, 8; 1, 0, 10; 2, 0, 14 ]);
  i
;;

let chosen i =
  let dir = Filename.temp_dir "tornado" "" in
  let n = Int64.to_int i.M.total in
  let data = Bytes.init n (fun k -> Char.chr ((k * 7) lxor (k lsr 8) land 255)) in
  (* the padding is zeros *)
  Bytes.fill data (50 * 1024) (14 * 1024) '\000';
  let prio = Bytes.of_string "\002\000\002\002\000\002" and parts = Storage.no_parts () in
  let make () = Storage.create ~prio ~parts i dir "g" in
  let st = make () in
  let ok = ref true in
  let piece p =
    let ofs = p * 32768 in
    let len = min 32768 (n - ofs) in
    if Storage.write st (Int64.of_int ofs) data ofs len <> 0 then ok := false
  in
  List.iter piece [ 5; 1; 0 ];
  Storage.create_empty st;
  let is k = Sys.file_exists (Storage.path st k) in
  let back = Bytes.create 32768 in
  let same st p =
    let ofs = p * 32768 in
    let len = min 32768 (n - ofs) in
    Storage.read st (Int64.of_int ofs) back 0 len = 0 && Bytes.sub back 0 len = Bytes.sub data ofs len
  in
  check "writes" !ok;
  check "only chosen files" (is 0 && (not (is 1)) && (not (is 4)) && is 5);
  check "sizes" (st.sizes.(0) = 40960L && st.sizes.(1) = -1L && st.sizes.(5) = 5120L);
  check "reads" (same st 0 && same st 1 && same st 5);
  let c = Sys_.Sha1.start () in
  check "hash" (Storage.hash st c 32768L 32768 = 0 && Sys_.Sha1.finish c = Sys_.Sha1.string (Bytes.sub_string data 32768 32768));
  check "the size of the hidden file" (fst (Storage.parts_stat st) = 14336L);
  check "pieces in it" (List.sort compare (Hashtbl.fold (fun p () l -> p :: l) (Storage.pieces_in_parts i parts) []) = [ 1; 5 ]);
  Storage.close st;
  let st = make () in
  check "reads later" (same st 1 && same st 5);
  Bytes.set prio 1 '\002';
  check "in steps" (Storage.export st 1 ~max:0 = More);
  check "to its end" (Storage.export st 1 ~max:1048576 = Done);
  check "exported" (is 1 && (Unix.stat (Storage.path st 1)).st_size = 10240 && not (Storage.has_parts parts 1));
  check "reads the file" (same st 1);
  Storage.collect st;
  check "still needed" (fst (Storage.parts_stat st) > 0L);
  Bytes.set prio 4 '\002';
  List.iter piece [ 2; 3; 4 ];
  check "nothing goes there any more" (Hashtbl.length parts.ext = 1);
  check "the rest" (Storage.export st 4 ~max:1048576 = Done);
  Storage.collect st;
  check "gone" (fst (Storage.parts_stat st) = -1L);
  Storage.close st;
  Bytes.fill prio 0 6 '\000';
  let st = make () in
  Unix.truncate (Storage.path st 4) 1000;
  let st = { st with sizes = Array.copy st.sizes } in
  st.sizes.(4) <- 1000L;
  ignore (Storage.write st (Int64.of_int (5 * 32768)) data (5 * 32768) (n - (5 * 32768)));
  check "a short file is not stretched" ((Unix.stat (Storage.path st 4)).st_size = 1000);
  Storage.delete st;
  check "all deleted" (Sys.readdir dir = [||]);
  Unix.rmdir dir
;;

let priorities (i : M.info) =
  let t = Torrent.create ~pick:[ 1, 1, 0; 4, 5, 3 ] ~hash:(String.make 20 'x') ~dir:"/nonexistent" ~title:"g" ~info:(Some i) ~tiers:[] () in
  let k n = Int64.of_int (n * 1024) in
  check "wanted pieces" (Bytes.to_string t.want = "\002\002\003\003\003\003" && t.left = 6 && t.untouched = 6);
  check "wanted size" (t.wsize = k 145 && t.whave = 0L);
  check "skip" (Torrent.set_prio t [ 4, max_int, 0 ] = Ok () && t.left = 2 && t.wsize = k 40);
  Torrent.mark t i 0;
  Torrent.mark t i 2;
  check "marks" (t.left = 1 && t.whave = k 32 && t.fhave.(4) = k 32 && t.ndone = 2 && not (Torrent.complete t));
  Torrent.mark t i 1;
  check "complete" (Torrent.complete t && t.whave = t.wsize);
  let same (a : Torrent.t) (b : Torrent.t) =
    a.prio = b.prio && a.want = b.want && a.left = b.left && a.fhave = b.fhave && a.wsize = b.wsize && a.whave = b.whave
    && a.ndone = b.ndone && a.nbytes = b.nbytes && a.untouched = b.untouched
  in
  Hashtbl.replace t.parts.ext 2 512L;
  t.parts.pend <- 10752L;
  t.saved
  <- Some
       { s_bits = Bytes.to_string t.have; s_parts = [ 3, "\001\000"; 1, "\000\001" ]; s_boot = 1L; s_clean = true
       ; s_files = [ 1L, 2L ]; s_pstat = 3L, 4L };
  let v = Torrent.to_b t in
  let u = Torrent.of_b (B.decode (B.encode v)) (Some i) in
  Torrent.recount t i;
  check "saved and loaded" (same t u && u.saved = t.saved);
  check "the hidden file is saved" (Hashtbl.find_opt u.parts.ext 2 = Some 512L && u.parts.pend = 10752L);
  let r = Option.get (B.get "resume" v) in
  check "older versions do not trust it" (B.str "bits" r = Some "\160" && B.str "pbits" r = Some "\064" && List.length (B.list "parts" r) = 1);
  let old = Option.get (B.get "resume" v) in
  let strip keys = function B.Dict d -> B.Dict (List.filter (fun (k, _) -> not (List.mem k keys)) d) | v -> v in
  let v = B.Dict (List.map (fun (k, x) -> k, if k = "resume" then strip [ "pbits"; "xparts"; "pstat" ] old else x)
                    (match strip [ "prio"; "ext"; "pend" ] v with B.Dict d -> d | _ -> [])) in
  let u = Torrent.of_b v (Some i) in
  check "an old record" (Bytes.for_all (( = ) '\002') u.prio && u.ndone = 2 && u.left = 4);
  check "everything again" (Torrent.set_prio t [ 0, max_int, 2 ] = Ok () && t.left = 3 && t.wsize = k 155)
;;

let specs () =
  let p = M.parse_files in
  check "files" (p "2,5-7" = [ 0, max_int, 0; 1, 1, 2; 4, 6, 2 ]);
  check "levels" (p "*=low,1=high" = [ 0, max_int, 1; 0, 0, 3 ]);
  check "skip" (p "3=skip" = [ 2, 2, 0 ]);
  check "open range" (p "3-" = [ 0, max_int, 0; 2, max_int, 2 ]);
  List.iter (fun s -> check (Printf.sprintf "refuses %S" s) (raises (fun () -> p s))) [ ""; "0"; "x"; "3-2"; "1=top"; "-3"; "1,,2"; "0x3" ];
  let m = M.of_magnet ("magnet:?xt=urn:btih:" ^ String.make 40 'a' ^ "&so=0,2,4-6") in
  check "files of a link" (m.pick = [ 0, max_int, 0; 0, 0, 2; 2, 2, 2; 4, 6, 2 ])
;;

let encryption () =
  let un s = M.unhex (String.concat "" (String.split_on_char ' ' s)) in
  let hex = Sys_.hex in
  let xa = un "0102030405060708090a0b0c0d0e0f1011121314" and xb = un "15161718191a1b1c1d1e1f202122232425262728" in
  let ya = Mse.public xa and yb = Mse.public xb in
  check "public A"
    (hex ya
     = "96e112dab29e8c5272accb9b17b26887ce54a144a4e3b697c7d159b7a817e556b0918db2b4c658e02a87f7e5fb14b18a553e084cbf3dad2d30f16596ccb982d406258c61b30c5c1dae2ddc60bdbd48d79896312aad63238c39e1a633821eb693");
  check "public B"
    (hex yb
     = "a3e981e821087e74b889c5bfc373ec5be9ed09c85282b9cdb6b07dbaabe0ee5138a91e6245657219d1019ce47ed3613f037c6932a69069a3928b146b354e79cbfeaad601d12598943c43b5b5529915b2c604e43fd6f9ced4efbe68f9edfaeee7");
  let s = Option.get (Mse.secret ya xb) in
  check "the secret" (Mse.secret yb xa = Some s);
  check "its value"
    (hex s
     = "994aac6c359990cf4f678a1742b587eb1a5248ec7fcc0d0bcfcb12d2461bc1fe25417b70869697d9ca884832f1c5f2a2fd3318c22a5a6ba170d36aac91405457c1e8137b1534a776865ed353f12422ff6afc58435f8bd443f61dd051a37bcdeb");
  let k = un "0123456789abcdef0123456789abcdef01234567" in
  check "req1" (hex (Mse.req1 s) = "83c8d8a3d91a5bf40d723666c4258731c8427ccb");
  check "req2, req3" (hex (Mse.req23 s k) = "1899eaed58b8a45a414a490c1eeacb2a2eb8d4d3" && Mse.unmask s (Mse.req23 s k) = Mse.obf k);
  let a = Mse.cipher s k ~a:true and b = Mse.cipher s k ~a:false in
  let vc = String.make 8 '\000' in
  check "A's stream" (hex (Mse.crypt a vc) = "68f05332bccd1aa6" && hex (Mse.crypt a "\000\000\000\003\000\000\000\068") = "8c2b788769233f32");
  check "B's stream"
    (hex (Mse.crypt b vc) = "d2672d44d51699ab" && hex (Mse.crypt b "\000\000\000\002\000\000") = "c4ba6b137af0"
     && hex (Mse.crypt b "\019BitTorrent protocol") = "be82e5caa2e084f49ecd2e1614bcf6eb24595aaf");
  let r = Bytes.create 258 in
  Mse.rc4_key r (un "0102030405");
  check "rc4, RFC 6229" (hex (Mse.crypt r (String.make 16 '\000')) = "30abbcc7c20b01609f23ee2d5f6bb7df");
  for _ = 1 to 5 do
    let a = Mse.random 20 and b = Mse.random 20 in
    check "both sides agree" (Mse.secret (Mse.public a) b = Mse.secret (Mse.public b) a)
  done;
  List.iter
    (fun (n, y) -> check ("refuses " ^ n) (Mse.secret y xa = None))
    [ "0", Mse.small 0; "1", Mse.small 1; "P - 1", Mse.last; "P", Mse.prime; "all ones", String.make 96 '\255'; "a short one", "\002" ];
  let f s m = Mse.find (Bytes.of_string s) 1 (String.length s - 1) m in
  check "find" (f "abcabd" "abd" = 3 && f "xab" "ab" = 1 && f "abc" "abc" = -1 && f "xxab" "abc" = -1);
  let t = Sys_.now () in
  for _ = 1 to 100 do ignore (Mse.public xa) done;
  Printf.printf "a modular power takes %.2f ms\n" ((Sys_.now () -. t) *. 10.)
;;

let webs () =
  let make ?(list = B.List []) info =
    M.of_torrent (B.encode (Dict [ "info", B.Dict ([ "piece length", B.Int 16384L; "pieces", Str (String.make 20 'x') ] @ info); "url-list", list ]))
  in
  let str s = B.Str s in
  let one = make ~list:(str "http://h/a b.iso") [ "length", Int 5L; "name", str "a b.iso" ] in
  let i = Option.get one.info in
  check "one address" (one.webs = [ "http://h/a%20b.iso" ]);
  check "one file" (M.web_url i "http://h/x.iso" (M.web_paths i).(0) = "http://h/x.iso");
  check "one file in a folder" (M.web_url i "http://h/x/" (M.web_paths i).(0) = "http://h/x/a%20b.iso");
  let file l = B.Dict [ "length", B.Int 5L; "path", List (List.map str l) ] in
  let many =
    make ~list:(List [ str "HTTPS://h/d"; str "ftp://h/"; str "http://h/\n/"; str "http://"; str "HTTPS://h/d"; Int 1L; str (" http://h/" ^ String.make 2000 'a'); str "http://g/" ])
      [ "name", str "50%"; "files", List [ file [ "a"; ""; "\xc3\xbc?.txt" ]; file [ "A"; "\xc3\xbc?.txt" ]; file [ ".." ] ] ]
  in
  let i = Option.get many.info in
  check "several addresses" (many.webs = [ "HTTPS://h/d"; "http://g/" ]);
  check "several files"
    (Array.to_list (Array.map (M.web_url i "http://h/d") (M.web_paths i))
     = [ "http://h/d/50%25/a/%C3%BC%3F.txt"; "http://h/d/50%25/A/%C3%BC%3F.txt"; "http://h/d/50%25/.." ]);
  check "several files in a folder" (M.web_url i "http://h/d/" (M.web_paths i).(0) = "http://h/d/50%25/a/%C3%BC%3F.txt");
  check "ws" ((M.of_magnet ("magnet:?xt=urn:btih:" ^ String.make 40 'a' ^ "&ws=http%3A%2F%2Fh%2Fx&ws=udp%3A%2F%2Fh")).webs = [ "http://h/x" ])
;;

let router () =
  let module P = Portmap in
  let un = M.unhex in
  check "map" (P.pmp_map ~port:51413 ~suggest:51414 ~life:3600 = un "00020000c8d5c8d600000e10");
  let r s = P.pmp_reply ~port:51413 (un s) in
  check "granted" (r "0082000000000010c8d5c8d600000e10" = Granted (51414, 3600));
  check "a short lease" (r "0082000000000010c8d5c8d500000004" = Granted (51413, 120));
  check "an endless lease" (r "0082000000000010c8d5c8d5ffffffff" = Granted (51413, 3600));
  check "refused" (r "0082000200000010c8d5000000000000" = Refused 2 && r "0082000100000010" = Refused 1);
  List.iter (fun s -> check ("junk " ^ s) (r s = Junk))
    [ ""; "00"; "0082"; "0082000000000010c8d6c8d600000e10"; "0081000000000010c8d5c8d600000e10"; "0082000000000010c8d5c8d600000e1000" ];
  let gw = "192.168.1.1" in
  check "address" (P.on_gateway gw "http://192.168.1.1:5000/a/b?c" = Some ("http://192.168.1.1:5000", "/a/b?c"));
  check "no port" (P.on_gateway gw "HTTP://192.168.1.1" = Some ("http://192.168.1.1:80", "/"));
  List.iter (fun u -> check ("refuses " ^ u) (P.on_gateway gw u = None))
    [ "http://192.168.1.10/"; "http://192.168.1.1.evil.org/"; "http://192.168.1.1@evil.org/"; "https://192.168.1.1/"; "http://192.168.1.1:99999/"
    ; "http://192.168.1.1:x/"; "http://192.168.1.1/a b"; "http:///"; ""; "http://192.168.1.1/" ^ String.make 600 'a' ];
  let reply = "HTTP/1.1 200 OK\r\nST: x\r\nlocation:  http://192.168.1.1:80/d.xml \r\n\r\n" in
  check "location" (P.location gw reply = Some "http://192.168.1.1:80/d.xml");
  check "another host" (P.location "192.168.1.2" reply = None);
  check "not a reply" (P.location gw ("NOTIFY" ^ reply) = None && P.location gw "" = None && P.location gw "HTTP/1.1 404 No\r\nLOCATION: http://192.168.1.1/\r\n" = None);
  let service k c = Printf.sprintf "<service><serviceType>urn:schemas-upnp-org:service:%s</serviceType><controlURL>%s</controlURL></service>" k c in
  let d l = "<root><device><deviceList><device><serviceList>" ^ String.concat "\n" l ^ "</serviceList></device></deviceList></device></root>" in
  let from = "http://192.168.1.1:5000/igd/d.xml" in
  let get x = List.map (fun (s : P.service) -> s.control, String.sub s.kind 29 (String.length s.kind - 29)) (P.services gw ~from x) in
  check "services in order"
    (get (d [ service "Layer3Forwarding:1" "/x"; service "WANPPPConnection:1" "/p"; service "WANIPConnection:1" "/c?a=1&amp;b=2" ])
     = [ "http://192.168.1.1:5000/c?a=1&b=2", "WANIPConnection:1"; "http://192.168.1.1:5000/p", "WANPPPConnection:1" ]);
  check "beside" (get (d [ service "WANIPConnection:1" "ctl" ]) = [ "http://192.168.1.1:5000/igd/ctl", "WANIPConnection:1" ]);
  check "URLBase" (get ("<URLBase>http://192.168.1.1:80/</URLBase>" ^ d [ service "WANIPConnection:1" "ctl" ]) = [ "http://192.168.1.1:80/ctl", "WANIPConnection:1" ]);
  check "a foreign base is not used" (get ("<URLBase>http://10.0.0.1/</URLBase>" ^ d [ service "WANIPConnection:1" "/c" ]) = [ "http://192.168.1.1:5000/c", "WANIPConnection:1" ]);
  check "a foreign control address" (get (d [ service "WANIPConnection:1" "http://10.0.0.1/c" ]) = []);
  let whole = d [ service "WANIPConnection:1" "/c" ] in
  for n = 0 to String.length whole - 1 do ignore (get (String.sub whole 0 n)) done;
  check "deep and useless" (get (String.concat "" (List.init 20000 (fun _ -> "<service>"))) = []);
  check "soap"
    (P.soap "urn:schemas-upnp-org:service:WANIPConnection:1" "DeletePortMapping" (P.delete_args 7)
     = "<?xml version=\"1.0\"?>\n<s:Envelope xmlns:s=\"http://schemas.xmlsoap.org/soap/envelope/\" s:encodingStyle=\"http://schemas.xmlsoap.org/soap/encoding/\"><s:Body><u:DeletePortMapping xmlns:u=\"urn:schemas-upnp-org:service:WANIPConnection:1\"><NewRemoteHost></NewRemoteHost><NewExternalPort>7</NewExternalPort><NewProtocol>TCP</NewProtocol></u:DeletePortMapping></s:Body></s:Envelope>\n");
  check "private" (List.for_all P.private_ip [ "10.0.0.1"; "172.16.0.1"; "172.31.9.9"; "192.168.0.1"; "100.64.0.1" ]);
  check "public" (not (List.exists P.private_ip [ "8.8.8.8"; "172.32.0.1"; "192.169.0.1"; "100.128.0.1"; ""; "10.0.0" ]))
;;

let () =
  let files () = let i = geometry () in chosen i; priorities i in
  List.iter (fun f -> f ()) [ bencode; metainfo; magnets; sha; network; storage; names; messages; specs; files; encryption; router; webs ];
  if !failed > 0 then exit 1 else print_endline "all passed"
;;
