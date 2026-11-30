exception Error of string

type value =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | Text of string
  | Blob of string
[@@deriving equal]

type database
type connection
type statement

type result =
  { columns : string array
  ; data : value array array
  ; rows_changed : int
  }

val create_database : ?path:string -> unit -> database
val close_database : database -> unit
val connect : database -> connection
val disconnect : connection -> unit
val query : connection -> sql:string -> result
val prepare : connection -> sql:string -> statement
val param_count : statement -> int
val clear_bindings : statement -> unit
val bind : statement -> params:value list -> unit
val execute : statement -> result
val close_statement : statement -> unit
val row_count : result -> int
val column_count : result -> int
val get : result -> row:int -> col:int -> value
val get_row : result -> row:int -> value array
