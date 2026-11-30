type t

val shape : t -> int list
val ndim : t -> int
val size : t -> int
val dtype : t -> Dtype.t
val eval : t -> unit
val to_float_array : t -> float array
val of_float_array : data:float array -> shape:int list -> dtype:Dtype.t -> t
val of_int_array : data:int array -> shape:int list -> dtype:Dtype.t -> t
