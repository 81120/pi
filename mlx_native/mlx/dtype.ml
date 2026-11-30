open Core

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

let to_int : t -> int = function
  | Float32 -> 0
  | Float16 -> 1
  | BFloat16 -> 2
  | Float64 -> 3
  | Int32 -> 4
  | Int64 -> 5
  | Uint32 -> 6
  | Bool -> 7
;;

let of_int : int -> t = function
  | 0 -> Float32
  | 1 -> Float16
  | 2 -> BFloat16
  | 3 -> Float64
  | 4 -> Int32
  | 5 -> Int64
  | 6 -> Uint32
  | 7 -> Bool
  | n -> failwithf "Mlx.Dtype.of_int: unknown tag %d" n ()
;;
