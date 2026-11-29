open Core

let strip_quotes value =
  let len = String.length value in
  if len >= 2
  then (
    let first = value.[0]
    and last = value.[len - 1] in
    if
      (Char.equal first '"' && Char.equal last '"')
      || (Char.equal first '\'' && Char.equal last '\'')
    then String.subo value ~pos:1 ~len:(len - 2)
    else value)
  else value
;;

let parse_line line =
  let line = String.strip line in
  if String.is_empty line || String.is_prefix line ~prefix:"#"
  then None
  else (
    let line =
      String.strip (Option.value (String.chop_prefix line ~prefix:"export") ~default:line)
    in
    match String.index line '=' with
    | None -> None
    | Some index ->
      let key = String.strip (String.prefix line index) in
      let value = String.strip (String.suffix line (String.length line - index - 1)) in
      if String.is_empty key then None else Some (key, strip_quotes value))
;;

let parse content = content |> String.split_lines |> List.filter_map ~f:parse_line

let load ?(path = ".env") () =
  match In_channel.read_all path with
  | exception Sys_error _ -> []
  | content -> parse content
;;
