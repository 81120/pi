open Core

let member key = function
  | `Assoc fields -> List.Assoc.find ~equal:String.equal fields key
  | _ -> None
;;

let string_arg args name =
  match member name args with
  | Some (`String value) -> value
  | Some _ -> raise_s [%message "argument must be a string" (name : string)]
  | None -> raise_s [%message "missing required argument" (name : string)]
;;

let int_arg args name default =
  match member name args with
  | Some (`Int value) -> value
  | Some (`Float value) -> Int.of_float value
  | _ -> default
;;

let resolve fs cwd path =
  if Filename.is_relative path then Eio.Path.(cwd / path) else Eio.Path.(fs / path)
;;
