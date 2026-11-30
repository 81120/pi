type t = int

external shape : t -> int list = "mlxh_shape"
external ndim : t -> int = "mlxh_ndim"
external size : t -> int = "mlxh_size"
external dtype_raw : t -> int = "mlxh_dtype"
external eval : t -> unit = "mlxh_eval"
external to_float_array : t -> float array = "mlxh_to_float_array"
external from_float_array : float array -> int list -> int -> t = "mlxh_from_float_array"
external from_int_array : int array -> int list -> int -> t = "mlxh_from_int_array"

let dtype t = Dtype.of_int (dtype_raw t)
let of_float_array ~data ~shape ~dtype = from_float_array data shape (Dtype.to_int dtype)
let of_int_array ~data ~shape ~dtype = from_int_array data shape (Dtype.to_int dtype)
