(* Asks the router to pass the peers' port on to us: NAT-PMP first, then UPnP.
   One thing at a time: a question, its answer or a timeout, the next question.
   Everything goes only to the default gateway, and only its answers count. *)
open Sys_

external gateway : unit -> string = "tn_gateway"

type service = { control : string; kind : string }

type via =
  | Pmp
  | Upnp of service

type link =
  { gw : string                    (* dotted *)
  ; own : string
  ; pmp : Unix.sockaddr
  ; ssdp : Unix.sockaddr list
  }

let lease = 3600
let again = 1800.                  (* when nothing worked *)
let note = ref ""
let link : link option ref = ref None
let mapped : via option ref = ref None
let renew_at = ref infinity        (* by the wall clock, which goes on while the machine sleeps *)
let ends_at = ref 0.
let retry_at = ref infinity
let permanent = ref false          (* the router knows no leases *)
let changed : (unit -> unit) ref = ref ignore

let say s =
  if s <> !note
  then (
    note := s;
    if s <> "" then log "portmap: %s" s)
;;

(* ---- one question at a time ---- *)

let timer : (float * (unit -> unit)) option ref = ref None
let after dt f = timer := Some (now () +. dt, f)
let socket : (Unix.file_descr * Loop.src) option ref = ref None
let slot = ref (-1)

let close_socket () =
  Option.iter (fun (fd, src) -> Loop.remove src; Unix.close fd) !socket;
  socket := None
;;

let drop () =
  timer := None;
  close_socket ();
  Curl.cancel !slot;
  slot := -1
;;

(* [f] gets a packet and where it came from; None is an error *)
let open_socket fd f =
  close_socket ();
  Unix.set_nonblock fd;
  let b = Bytes.create 2049 in
  let ready _ =
    match Unix.recvfrom fd b 0 2049 [] with
    | n, from -> f (Some (Bytes.sub_string b 0 n, from))
    | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK | EINTR), _, _) -> ()
    | exception Unix.Unix_error _ -> f None
  in
  socket := Some (fd, Loop.add fd (fun () -> 1) ready)
;;

(* ---- NAT-PMP, RFC 6886 ---- *)

let u16 s i = String.get_uint16_be s i
let u32_ s i = Int64.logand (Int64.of_int32 (String.get_int32_be s i)) 0xffffffffL

let pmp_map ~port ~suggest ~life =
  let b = Bytes.make 12 '\000' in
  Bytes.set b 1 '\002';
  Bytes.set_uint16_be b 4 port;
  Bytes.set_uint16_be b 6 suggest;
  Bytes.set_int32_be b 8 (Int32.of_int life);
  Bytes.to_string b
;;

type pmp_reply =
  | Granted of int * int           (* port, seconds *)
  | Refused of int
  | Junk

let pmp_reply ~port s =
  if String.length s = 16 && String.sub s 0 2 = "\000\130" && u16 s 8 = port
  then (
    match u16 s 2 with
    | 0 when u16 s 10 > 0 -> Granted (u16 s 10, max 120 (Int64.to_int (min (u32_ s 12) (Int64.of_int lease))))
    | 0 -> Refused 0
    | n -> Refused n)
  else if String.length s >= 4 && String.length s < 16 && s.[0] = '\000' && Char.code s.[1] >= 128 && u16 s 2 > 0
  then Refused (u16 s 2)           (* some send no more than the error *)
  else Junk
;;

(* sends it again after each of [waits]; [f] says whether the packet was the answer *)
let pmp_ask link packet waits ~answer ~none =
  let fd = Unix.socket ~cloexec:true PF_INET SOCK_DGRAM 0 in
  let over = ref false in
  let finish k = if not !over then (over := true; timer := None; close_socket (); k ()) in
  match Unix.connect fd link.pmp with
  | exception Unix.Unix_error _ -> Unix.close fd; none ()
  | () ->
    open_socket fd (function
      | None -> finish none
      | Some (s, _) -> (match answer s with Some k -> finish k | None -> ()));
    let rec go = function
      | [] -> finish none
      | w :: l ->
        (try ignore (Unix.write_substring fd packet 0 (String.length packet)) with Unix.Unix_error _ -> ());
        after w (fun () -> go l)
    in
    go waits
;;

(* ---- UPnP: texts ---- *)

let find_from s i what =
  let n = String.length what and len = String.length s in
  let rec go i = if i + n > len then None else if String.sub s i n = what then Some i else go (i + 1) in
  let rec fast i =
    match String.index_from_opt s i what.[0] with
    | None -> None
    | Some j -> if j + n > len then None else if String.sub s j n = what then go j else fast (j + 1)
  in
  if n = 0 || i > len then None else fast i
;;

(* the text between two marks, and the position behind it *)
let between s i a b =
  match find_from s i a with
  | None -> None
  | Some j ->
    let from = j + String.length a in
    Option.map (fun k -> String.trim (String.sub s from (k - from)), k + String.length b) (find_from s from b)
;;

let element s name = Option.map fst (between s 0 ("<" ^ name ^ ">") ("</" ^ name ^ ">"))

(* http://GW[:PORT]/PATH, taken apart; nothing for any other host *)
let on_gateway gw url =
  let p = "http://" in
  let n = String.length p in
  if String.length url > 512 || String.length url <= n || String.lowercase_ascii (String.sub url 0 n) <> p
     || String.exists (fun c -> c <= ' ' || c >= '\127') url
  then None
  else (
    let slash = Option.value (String.index_from_opt url n '/') ~default:(String.length url) in
    let host = String.sub url n (slash - n) in
    let path = if slash = String.length url then "/" else String.sub url slash (String.length url - slash) in
    let name, port =
      match String.index_opt host ':' with
      | None -> host, Some 80
      | Some i -> String.sub host 0 i, int_of_string_opt (String.sub host (i + 1) (String.length host - i - 1))
    in
    match port with
    | Some port when name = gw && port > 0 && port < 65536 -> Some (Printf.sprintf "http://%s:%d" gw port, path)
    | _ -> None)
;;

let search gw target =
  ignore gw;
  "M-SEARCH * HTTP/1.1\r\nHOST: 239.255.255.250:1900\r\nMAN: \"ssdp:discover\"\r\nMX: 2\r\nST: " ^ target ^ "\r\n\r\n"
;;

let location gw reply =
  match String.split_on_char '\n' reply with
  | first :: headers when String.length reply <= 2048 && String.length first >= 12
                          && String.sub first 0 7 = "HTTP/1." && String.sub first 8 4 = " 200" ->
    List.find_map
      (fun h ->
        match String.index_opt h ':' with
        | Some i when String.lowercase_ascii (String.trim (String.sub h 0 i)) = "location" ->
          let url = String.trim (String.sub h (i + 1) (String.length h - i - 1)) in
          Option.map (fun _ -> url) (on_gateway gw url)
        | _ -> None)
      headers
  | _ -> None
;;

let kinds =
  List.map (( ^ ) "urn:schemas-upnp-org:service:") [ "WANIPConnection:1"; "WANIPConnection:2"; "WANPPPConnection:1" ]
;;

(* the services that can open a port, the likeliest first *)
let services gw ~from xml =
  let base =
    match Option.bind (element xml "URLBase") (on_gateway gw) with Some b -> Some b | None -> on_gateway gw from
  in
  match base with
  | None -> []
  | Some (host, path) ->
    let beside = String.sub path 0 (match String.rindex_opt path '/' with Some i -> i + 1 | None -> 0) in
    let absolute c =
      let c = String.concat "&" (let rec amp s = match find_from s 0 "&amp;" with
        | Some i -> String.sub s 0 i :: amp (String.sub s (i + 5) (String.length s - i - 5)) | None -> [ s ] in amp c) in
      if String.length c > 7 && String.lowercase_ascii (String.sub c 0 7) = "http://"
      then Option.map (fun (h, p) -> h ^ p) (on_gateway gw c)
      else if c = "" || String.length c > 256 || String.exists (fun c -> c <= ' ' || c >= '\127') c then None
      else if c.[0] = '/' then Some (host ^ c)
      else Some (host ^ beside ^ c)
    in
    let rec all i left =
      if left = 0 then []
      else (
        match between xml i "<service>" "</service>" with
        | None -> []
        | Some (s, next) ->
          (match element s "serviceType", Option.bind (element s "controlURL") absolute with
           | Some kind, Some control when List.mem kind kinds -> [ { control; kind } ]
           | _ -> [])
          @ all next (left - 1))
    in
    let l = all 0 64 in
    List.concat_map (fun k -> List.filter (fun s -> s.kind = k) l) kinds |> List.filteri (fun i _ -> i < 3)
;;

let soap kind action args =
  Printf.sprintf
    "<?xml version=\"1.0\"?>\n\
     <s:Envelope xmlns:s=\"http://schemas.xmlsoap.org/soap/envelope/\" \
     s:encodingStyle=\"http://schemas.xmlsoap.org/soap/encoding/\"><s:Body><u:%s xmlns:u=\"%s\">%s</u:%s></s:Body></s:Envelope>\n"
    action kind
    (String.concat "" (List.map (fun (k, v) -> Printf.sprintf "<%s>%s</%s>" k v k) args))
    action
;;

let add_args ~external_ ~port ~own ~life =
  [ "NewRemoteHost", ""; "NewExternalPort", string_of_int external_; "NewProtocol", "TCP"
  ; "NewInternalPort", string_of_int port; "NewInternalClient", own; "NewEnabled", "1"
  ; "NewPortMappingDescription", "Tornado"; "NewLeaseDuration", string_of_int life ]
;;

let delete_args external_ = [ "NewRemoteHost", ""; "NewExternalPort", string_of_int external_; "NewProtocol", "TCP" ]

let ask_http req k =
  slot
  := Curl.start { req with Curl.local = true } (fun i body ->
       slot := -1;
       k i body);
  if !slot < 0 then k { Curl.ok = false; status = 0; errno = 0; partial = false; no_range = false; total = -1L; at = 0L
                      ; etag = ""; modified = ""; disposition = ""; ctype = ""; final_url = ""; error = ""; http = false } ""
;;

let call s action args k =
  ask_http
    { (Curl.request s.control) with
      post = soap s.kind action args
    ; headers = [ "Content-Type: text/xml; charset=\"utf-8\""; Printf.sprintf "SOAPAction: \"%s#%s\"" s.kind action ] }
    (fun i body ->
      let code = Option.value (Option.bind (element body "errorCode") int_of_string_opt) ~default:0 in
      k (if i.status = 200 then Ok body else Error code))
;;

(* ---- what is agreed ---- *)

let private_ip ip =
  match List.filter_map int_of_string_opt (String.split_on_char '.' ip) with
  | [ 10; _; _; _ ] | [ 192; 168; _; _ ] | [ 169; 254; _; _ ] -> true
  | [ 172; b; _; _ ] -> b >= 16 && b < 32
  | [ 100; b; _; _ ] -> b >= 64 && b < 128
  | _ -> false
;;

let set_port n =
  if !Ctx.ext_port <> n
  then (
    Ctx.ext_port := n;
    !changed ())
;;

let forget () =
  drop ();
  mapped := None;
  renew_at := infinity;
  retry_at := infinity;
  set_port 0
;;

let failed s =
  forget ();
  say s;
  retry_at := now () +. again
;;

let done_ via port seconds =
  let n = Unix.gettimeofday () in
  mapped := Some via;
  renew_at := n +. (float_of_int seconds /. 2.);
  ends_at := n +. float_of_int seconds;
  retry_at := infinity;
  set_port port;
  let how = match via with Pmp -> "NAT-PMP" | Upnp _ -> "UPnP" in
  say
    (if port = !Ctx.port then Printf.sprintf "Port %d is open on the router (%s)" port how
     else Printf.sprintf "Open on the router as port %d (%s)" port how)
;;

(* an address that others cannot reach either *)
let outside ip =
  if private_ip ip && !Ctx.gateway = None then say (Printf.sprintf "The router is behind another router (%s)" ip)
;;

(* ---- the sequence ---- *)

let add_mapping link l =
  let rec go ~first ~random = function
    | [] ->
      failed (if first = 0 then "The router did not answer" else Printf.sprintf "The router refused (error %d)" first)
    | s :: rest as all ->
      let port = !Ctx.port in
      let external_ = if random = 0 then port else 20000 + Random.int 40000 in
      let life = if !permanent then 0 else lease in
      call s "AddPortMapping" (add_args ~external_ ~port ~own:link.own ~life) (function
        | Ok _ ->
          done_ (Upnp s) external_ lease;
          call s "GetExternalIPAddress" [] (function
            | Ok body -> Option.iter outside (element body "NewExternalIPAddress")
            | Error _ -> ())
        | Error 725 when not !permanent ->
          permanent := true;
          go ~first ~random all
        | Error 718 when random < 3 -> go ~first ~random:(random + 1) all
        | Error e -> go ~first:(if first = 0 then e else first) ~random:0 rest)
  in
  go ~first:0 ~random:0 l
;;

let upnp link ~said =
  let nothing () = failed (if said <> "" then said else "The router did not answer") in
  let describe url =
    ask_http (Curl.request url) (fun i body ->
      match if i.status = 200 then services link.gw ~from:url body else [] with
      | [] -> nothing ()
      | l -> add_mapping link l)
  in
  let rec look = function
    | [] -> nothing ()
    | target :: rest ->
      (match
         let fd = Unix.socket ~cloexec:true PF_INET SOCK_DGRAM 0 in
         (try Unix.bind fd (ADDR_INET (Unix.inet_addr_of_string link.own, 0)) with e -> Unix.close fd; raise e);
         fd
       with
       | exception Unix.Unix_error _ -> nothing ()
       | fd ->
         open_socket fd (function
           | Some (s, ADDR_INET (a, _)) when Unix.string_of_inet_addr a = link.gw ->
             Option.iter
               (fun url ->
                 timer := None;
                 close_socket ();
                 describe url)
               (location link.gw s)
           | _ -> ());
         let packet = search link.gw target in
         let send () =
           List.iter
             (fun a -> try ignore (Unix.sendto_substring fd packet 0 (String.length packet) [] a) with Unix.Unix_error _ -> ())
             link.ssdp
         in
         send ();
         after 1. (fun () ->
           send ();
           after 2. (fun () ->
             close_socket ();
             look rest)))
  in
  look [ "urn:schemas-upnp-org:device:InternetGatewayDevice:1"; "upnp:rootdevice" ]
;;

let pmp_answer s =
  match pmp_reply ~port:!Ctx.port s with
  | Junk -> None
  | r -> Some r
;;

let begin_ link =
  let port = !Ctx.port in
  pmp_ask link (pmp_map ~port ~suggest:port ~life:lease) [ 0.25; 0.5; 1.; 2. ]
    ~none:(fun () -> upnp link ~said:"")
    ~answer:(fun s ->
      Option.map
        (fun r () ->
          match r with
          | Granted (ext, life) ->
            done_ Pmp ext life;
            pmp_ask link "\000\000" [ 0.5; 1. ] ~none:ignore ~answer:(fun s ->
              if String.length s = 12 && String.sub s 0 4 = "\000\128\000\000"
              then Some (fun () -> outside (Net.ip_string (String.sub s 8 4)))
              else None)
          | Refused 1 -> upnp link ~said:"The router speaks only PCP"
          | Refused n -> upnp link ~said:(Printf.sprintf "The router refused (error %d)" n)
          | Junk -> ())
        (pmp_answer s))
;;

let find_link () =
  let gw, pmp, ssdp, fake =
    match !Ctx.gateway with
    | Some (ip, a, b) -> ip, a, [ ip, b ], true
    | None ->
      let g = gateway () in
      let ip = if g = "" then "" else Net.ip_string g in
      ip, 5351, [ "239.255.255.250", 1900; ip, 1900 ], false
  in
  if gw = "" then None
  else (
    let addr (ip, port) = Unix.ADDR_INET (Unix.inet_addr_of_string ip, port) in
    let fd = Unix.socket ~cloexec:true PF_INET SOCK_DGRAM 0 in
    let own =
      match Unix.connect fd (addr (gw, pmp)); Unix.getsockname fd with
      | ADDR_INET (a, _) -> Unix.string_of_inet_addr a
      | _ | (exception Unix.Unix_error _) -> ""
    in
    Unix.close fd;
    if own = "" || not (fake || private_ip own) then None
    else Some { gw; own; pmp = addr (gw, pmp); ssdp = List.map addr ssdp })
;;

let start () =
  forget ();
  permanent := false;
  link := find_link ();
  match !link with
  | None -> say ""                 (* not behind a router, or no network *)
  | Some l -> begin_ l
;;

let renew l via =
  renew_at := infinity;
  match via with
  | Upnp s ->
    call s "AddPortMapping"
      (add_args ~external_:!Ctx.ext_port ~port:!Ctx.port ~own:l.own ~life:(if !permanent then 0 else lease))
      (function Ok _ -> done_ via !Ctx.ext_port lease | Error _ -> start ())
  | Pmp ->
    pmp_ask l (pmp_map ~port:!Ctx.port ~suggest:!Ctx.ext_port ~life:lease) [ 0.25; 0.5; 1.; 2. ]
      ~none:(fun () ->
        let n = Unix.gettimeofday () in
        if n >= !ends_at then start () else renew_at := n +. 60.)
      ~answer:(fun s ->
        Option.map
          (fun r () -> match r with Granted (ext, life) -> done_ Pmp ext life | _ -> start ())
          (pmp_answer s))
;;

(* True: [k] is called when the router has answered or enough time has passed. *)
let stop k =
  let was = !mapped and port = !Ctx.ext_port in
  drop ();
  mapped := None;
  renew_at := infinity;
  retry_at := infinity;
  say "";
  match was, !link with
  | Some Pmp, Some l ->
    pmp_ask l (pmp_map ~port:!Ctx.port ~suggest:0 ~life:0) [ 0.25; 0.5; 0.75 ] ~none:k ~answer:(fun s ->
      if String.length s = 16 && String.sub s 0 2 = "\000\130" then Some k else None);
    true
  | Some (Upnp s), _ -> call s "DeletePortMapping" (delete_args port) (fun _ -> k ()); true
  | _ -> false
;;

(* ---- called by the engine ---- *)

let wanted () = !Ctx.settings.map && !Ctx.port > 0 && (!Ctx.gateway <> None || !Ctx.listen_on = "")
let on = ref false
let look_at = ref 0.
let skew = ref nan                 (* wall clock less the one that stands still in sleep *)

let step () =
  match !timer with
  | Some (t, f) when now () >= t ->
    timer := None;
    f ()
  | _ -> ()
;;

let tick () =
  let wall = Unix.gettimeofday () and n = now () in
  let slept = Float.abs (wall -. n -. !skew) > 10. in
  skew := wall -. n;
  if wanted () <> !on
  then (
    on := not !on;
    look_at := n +. 15.;
    if !on then start ()
    else (
      ignore (stop ignore);
      set_port 0))
  else if !on
  then (
    if n >= !look_at || slept
    then (
      look_at := n +. 15.;
      if find_link () <> !link then start ());
    match !link, !mapped with
    | Some l, Some via when !timer = None && !slot < 0 && !renew_at < infinity && (wall >= !renew_at || slept) -> renew l via
    | Some _, None when n >= !retry_at -> start ()
    | _ -> ())
;;
