let size n =
  let f = Int64.to_float n in
  if f >= 1e9 then Printf.sprintf "%.2f GB" (f /. 1e9)
  else if f >= 1e6 then Printf.sprintf "%.1f MB" (f /. 1e6)
  else Printf.sprintf "%.0f KB" (f /. 1e3)
;;

let speed n = size (Int64.of_int n) ^ "/s"

let duration s =
  let unit n name = Printf.sprintf "%d %s%s" n name (if n = 1 then "" else "s") in
  let two a b = if b = "" then a else a ^ " " ^ b in
  if s >= 86400 then two (unit (s / 86400) "day") (match s / 3600 mod 24 with 0 -> "" | h -> unit h "hour")
  else if s >= 3600 then two (unit (s / 3600) "hour") (match s / 60 mod 60 with 0 -> "" | m -> unit m "minute")
  else if s >= 60 then two (unit (s / 60) "minute") (match s mod 60 with 0 -> "" | x when s < 600 -> unit x "second" | _ -> "")
  else unit s "second"
;;
