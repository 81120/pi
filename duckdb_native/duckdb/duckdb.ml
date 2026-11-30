open Core

exception Error of string

type value =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | Text of string
  | Blob of string
[@@deriving equal]

let () = Stdlib.Callback.register_exception "Duckdb.Error" (Error "")

external open_stub : string option -> nativeint = "duckdb_open_stub"
external close_stub : nativeint -> unit = "duckdb_close_stub"
external connect_stub : nativeint -> nativeint = "duckdb_connect_stub"
external disconnect_stub : nativeint -> unit = "duckdb_disconnect_stub"

external query_stub
  :  nativeint
  -> string
  -> string array * value array array * int
  = "duckdb_query_stub"

external prepare_stub : nativeint -> string -> nativeint = "duckdb_prepare_stub"
external destroy_prepare_stub : nativeint -> unit = "duckdb_destroy_prepare_stub"
external nparams_stub : nativeint -> int = "duckdb_nparams_stub"
external clear_bindings_stub : nativeint -> unit = "duckdb_clear_bindings_stub"
external bind_one_stub : nativeint -> int -> value -> unit = "duckdb_bind_one_stub"

external execute_stub
  :  nativeint
  -> string array * value array array * int
  = "duckdb_execute_prepared_stub"

type database = { mutable db : nativeint option }

let create_database ?path () =
  let t = { db = Some (open_stub path) } in
  Stdlib.Gc.finalise (fun d -> Option.iter d.db ~f:close_stub) t;
  t
;;

let close_database t =
  Option.iter t.db ~f:close_stub;
  t.db <- None
;;

type connection = { mutable con : nativeint option }

let connect d =
  match d.db with
  | None -> raise (Error "duckdb: database is closed")
  | Some h ->
    let t = { con = Some (connect_stub h) } in
    Stdlib.Gc.finalise (fun c -> Option.iter c.con ~f:disconnect_stub) t;
    t
;;

let disconnect t =
  Option.iter t.con ~f:disconnect_stub;
  t.con <- None
;;

type result =
  { columns : string array
  ; data : value array array
  ; rows_changed : int
  }

let query c ~sql =
  match c.con with
  | None -> raise (Error "duckdb: connection is closed")
  | Some h ->
    let columns, data, rows_changed = query_stub h sql in
    { columns; data; rows_changed }
;;

type statement = { mutable stmt : nativeint option }

let prepare c ~sql =
  match c.con with
  | None -> raise (Error "duckdb: connection is closed")
  | Some h ->
    let t = { stmt = Some (prepare_stub h sql) } in
    Stdlib.Gc.finalise (fun s -> Option.iter s.stmt ~f:destroy_prepare_stub) t;
    t
;;

let close_statement t =
  Option.iter t.stmt ~f:destroy_prepare_stub;
  t.stmt <- None
;;

let param_count t =
  match t.stmt with
  | None -> raise (Error "duckdb: statement is closed")
  | Some h -> nparams_stub h
;;

let clear_bindings t =
  match t.stmt with
  | None -> raise (Error "duckdb: statement is closed")
  | Some h -> clear_bindings_stub h
;;

let bind t ~params =
  match t.stmt with
  | None -> raise (Error "duckdb: statement is closed")
  | Some h -> List.iteri params ~f:(fun i v -> bind_one_stub h (i + 1) v)
;;

let execute t =
  match t.stmt with
  | None -> raise (Error "duckdb: statement is closed")
  | Some h ->
    let columns, data, rows_changed = execute_stub h in
    { columns; data; rows_changed }
;;

let row_count (r : result) : int = Array.length r.data
let column_count (r : result) : int = Array.length r.columns

let get r ~row ~col =
  if row < 0 || row >= Array.length r.data
  then raise_s [%message "Duckdb.get: row index out of bounds" ~(row : int)];
  if col < 0 || col >= Array.length r.columns
  then raise_s [%message "Duckdb.get: col index out of bounds" ~(col : int)];
  r.data.(row).(col)
;;

let get_row r ~row =
  if row < 0 || row >= Array.length r.data
  then raise_s [%message "Duckdb.get_row: row index out of bounds" ~(row : int)];
  r.data.(row)
;;
