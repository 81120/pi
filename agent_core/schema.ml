open Core

let obj ?(required = []) fields =
  `Assoc
    ([ "type", `String "object"; "properties", `Assoc fields ]
     @
     if List.is_empty required
     then []
     else [ "required", `List (List.map ~f:(fun key -> `String key) required) ])
;;

let str ?description ?enum () =
  `Assoc
    ([ "type", `String "string" ]
     @ (match description with
        | Some d -> [ "description", `String d ]
        | None -> [])
     @
     match enum with
     | Some values -> [ "enum", `List (List.map ~f:(fun v -> `String v) values) ]
     | None -> [])
;;

let int ?description () =
  `Assoc
    ([ "type", `String "integer" ]
     @
     match description with
     | Some d -> [ "description", `String d ]
     | None -> [])
;;

let number ?description () =
  `Assoc
    ([ "type", `String "number" ]
     @
     match description with
     | Some d -> [ "description", `String d ]
     | None -> [])
;;

let boolean ?description () =
  `Assoc
    ([ "type", `String "boolean" ]
     @
     match description with
     | Some d -> [ "description", `String d ]
     | None -> [])
;;

let array ?description item =
  `Assoc
    ([ "type", `String "array"; "items", item ]
     @
     match description with
     | Some d -> [ "description", `String d ]
     | None -> [])
;;
