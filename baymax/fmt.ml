open Core

let accent = Theme.accent
let dim = Theme.dim
let green = Theme.green
let red = Theme.red
let yellow = Theme.yellow
let blue = Theme.blue

let format_duration (seconds : float) : string =
  let total = Int.max 0 (Int.of_float (Float.round seconds)) in
  if total < 60
  then Printf.sprintf "%ds" total
  else Printf.sprintf "%dm %02ds" (total / 60) (total mod 60)
;;

let format_short_duration (seconds : float) : string =
  if Float.(seconds < 10.)
  then Printf.sprintf "%.1fs" seconds
  else format_duration seconds
;;

let abbreviate_home (path : string) : string =
  match Sys.getenv "HOME" with
  | None -> path
  | Some home ->
    if String.equal path home
    then "~"
    else (
      match String.chop_prefix path ~prefix:(home ^ "/") with
      | Some rest -> "~/" ^ rest
      | None -> path)
;;
