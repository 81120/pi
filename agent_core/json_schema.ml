open Core
open Types

let type_matches expected value =
  match expected with
  | "object" ->
    (match value with
     | `Assoc _ -> true
     | _ -> false)
  | "array" ->
    (match value with
     | `List _ -> true
     | _ -> false)
  | "string" ->
    (match value with
     | `String _ -> true
     | _ -> false)
  | "number" ->
    (match value with
     | `Int _ | `Float _ -> true
     | _ -> false)
  | "integer" ->
    (match value with
     | `Int _ -> true
     | `Float f -> Float.is_integer f
     | _ -> false)
  | "boolean" ->
    (match value with
     | `Bool _ -> true
     | _ -> false)
  | "null" ->
    (match value with
     | `Null -> true
     | _ -> false)
  | _ -> true
;;

let json_equal = Yojson.Safe.equal
let member key fields = List.Assoc.find ~equal:String.equal fields key

let validate_type path expected value =
  let raw_types =
    match expected with
    | `String s -> [ s ]
    | `List xs ->
      List.filter_map xs ~f:(function
        | `String s -> Some s
        | _ -> None)
    | _ -> []
  in
  let expected = List.filter raw_types ~f:(fun t -> not (String.equal t "null")) in
  let value_is_null =
    match value with
    | `Null -> true
    | _ -> false
  in
  let null_is_allowed = List.mem raw_types "null" ~equal:String.equal in
  if value_is_null && null_is_allowed
  then []
  else if List.is_empty expected
  then []
  else if List.exists expected ~f:(fun t -> type_matches t value)
  then []
  else [ Printf.sprintf "%s: expected %s" path (String.concat ~sep:" or " expected) ]
;;

let rec validate schema value path =
  match schema with
  | `Assoc fields ->
    let errors = ref [] in
    let add e = errors := e :: !errors in
    (match member "type" fields with
     | Some t -> errors := validate_type path t value @ !errors
     | None -> ());
    (match member "enum" fields with
     | Some (`List allowed) when not (List.exists allowed ~f:(json_equal value)) ->
       add (Printf.sprintf "%s: value is not one of the allowed values" path)
     | _ -> ());
    (match member "const" fields with
     | Some expected when not (json_equal value expected) ->
       add (Printf.sprintf "%s: value does not match const" path)
     | _ -> ());
    (match member "minimum" fields, value with
     | Some (`Int min), `Int n when n < min ->
       add (Printf.sprintf "%s: must be >= %d" path min)
     | Some (`Float minimum), `Int n when Float.(of_int n < minimum) ->
       add (Printf.sprintf "%s: must be >= %g" path minimum)
     | Some (`Float minimum), `Float n when Float.(n < minimum) ->
       add (Printf.sprintf "%s: must be >= %g" path minimum)
     | _ -> ());
    (match member "maximum" fields, value with
     | Some (`Int max), `Int n when n > max ->
       add (Printf.sprintf "%s: must be <= %d" path max)
     | Some (`Float maximum), `Int n when Float.(of_int n > maximum) ->
       add (Printf.sprintf "%s: must be <= %g" path maximum)
     | Some (`Float maximum), `Float n when Float.(n > maximum) ->
       add (Printf.sprintf "%s: must be <= %g" path maximum)
     | _ -> ());
    (match member "minLength" fields, value with
     | Some (`Int min), `String s when String.length s < min ->
       add (Printf.sprintf "%s: must have at least %d characters" path min)
     | _ -> ());
    (match member "maxLength" fields, value with
     | Some (`Int max), `String s when String.length s > max ->
       add (Printf.sprintf "%s: must have at most %d characters" path max)
     | _ -> ());
    (match value, member "properties" fields with
     | `Assoc props, Some (`Assoc schemas) ->
       List.iter props ~f:(fun (key, v) ->
         match member key schemas with
         | Some s -> errors := validate s v (path ^ "." ^ key) @ !errors
         | None -> ());
       (match member "required" fields with
        | Some (`List reqs) ->
          List.iter reqs ~f:(function
            | `String key when not (List.Assoc.mem ~equal:String.equal props key) ->
              add (Printf.sprintf "%s: missing required property %S" path key)
            | _ -> ())
        | _ -> ());
       (match member "additionalProperties" fields with
        | Some (`Bool false) ->
          List.iter props ~f:(fun (key, _) ->
            if not (List.Assoc.mem ~equal:String.equal schemas key)
            then add (Printf.sprintf "%s: unexpected property %S" path key))
        | _ -> ())
     | _ -> ());
    (match value, member "items" fields with
     | `List items, Some item_schema ->
       List.iteri items ~f:(fun i v ->
         errors := validate item_schema v (Printf.sprintf "%s[%d]" path i) @ !errors)
     | _ -> ());
    (match member "allOf" fields with
     | Some (`List schemas) ->
       List.iter schemas ~f:(fun s -> errors := validate s value path @ !errors)
     | _ -> ());
    (match member "anyOf" fields with
     | Some (`List schemas)
       when not (List.exists schemas ~f:(fun s -> List.is_empty (validate s value path)))
       -> add (Printf.sprintf "%s: does not match anyOf" path)
     | _ -> ());
    List.rev !errors
  | _ -> []
;;

let validate_arguments (tool : tool) (args : json) =
  match args with
  | `Assoc _ ->
    (match validate tool.parameters args "$" with
     | [] -> Result.Ok ()
     | errors -> Result.Error (String.concat ~sep:"; " errors))
  | _ -> Result.Error "tool arguments must be a JSON object"
;;
