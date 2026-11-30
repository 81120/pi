type t =
  | Float32
  | Float16
  | BFloat16
  | Float64
  | Int32
  | Int64
  | Uint32
  | Bool
[@@deriving sexp_of, equal]

val to_int : t -> int
val of_int : int -> t
