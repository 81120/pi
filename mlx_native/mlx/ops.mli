val add : Array.t -> Array.t -> Array.t
val sub : Array.t -> Array.t -> Array.t
val mul : Array.t -> Array.t -> Array.t
val div : Array.t -> Array.t -> Array.t
val matmul : Array.t -> Array.t -> Array.t
val neg : Array.t -> Array.t
val sigmoid : Array.t -> Array.t
val exp : Array.t -> Array.t
val sqrt : Array.t -> Array.t
val rsqrt : Array.t -> Array.t
val square : Array.t -> Array.t
val sin : Array.t -> Array.t
val cos : Array.t -> Array.t
val silu : Array.t -> Array.t
val reshape : Array.t -> shape:int list -> Array.t
val transpose : Array.t -> Array.t
val transpose_axes : Array.t -> axes:int list -> Array.t
val matrix_transpose : Array.t -> Array.t
val expand_dims : Array.t -> axis:int -> Array.t
val squeeze : Array.t -> axis:int -> Array.t
val take_int : Array.t -> index:int -> axis:int -> Array.t
val take_array : Array.t -> indices:Array.t -> axis:int -> Array.t
val concatenate : Array.t list -> axis:int -> Array.t
val stack : Array.t list -> axis:int -> Array.t
val astype : Array.t -> dtype:Dtype.t -> Array.t
val softmax : Array.t -> axes:int list option -> precise:bool -> Array.t
val sum : Array.t -> axes:int list option -> keepdims:bool -> Array.t
val mean : Array.t -> axes:int list option -> keepdims:bool -> Array.t
val max : Array.t -> axes:int list option -> keepdims:bool -> Array.t
val arange : start:float -> stop:float -> step:float -> dtype:Dtype.t -> Array.t
val quantized_matmul : Array.t -> Array.t -> Array.t -> Array.t -> int -> int -> Array.t
val dequantize : Array.t -> Array.t -> Array.t -> int -> int -> Array.t
