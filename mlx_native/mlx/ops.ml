external add : Array.t -> Array.t -> Array.t = "mlxh_add"
external sub : Array.t -> Array.t -> Array.t = "mlxh_sub"
external mul : Array.t -> Array.t -> Array.t = "mlxh_mul"
external div : Array.t -> Array.t -> Array.t = "mlxh_div"
external matmul : Array.t -> Array.t -> Array.t = "mlxh_matmul"
external neg : Array.t -> Array.t = "mlxh_neg"
external sigmoid : Array.t -> Array.t = "mlxh_sigmoid"
external exp : Array.t -> Array.t = "mlxh_exp"
external sqrt : Array.t -> Array.t = "mlxh_sqrt"
external rsqrt : Array.t -> Array.t = "mlxh_rsqrt"
external square : Array.t -> Array.t = "mlxh_square"
external sin : Array.t -> Array.t = "mlxh_sin"
external cos : Array.t -> Array.t = "mlxh_cos"
external transpose : Array.t -> Array.t = "mlxh_transpose"
external matrix_transpose : Array.t -> Array.t = "mlxh_matrix_transpose"
external transpose_axes : Array.t -> int list -> Array.t = "mlxh_transpose_axes"
external reshape : Array.t -> int list -> Array.t = "mlxh_reshape"
external expand_dims : Array.t -> int -> Array.t = "mlxh_expand_dims"
external squeeze : Array.t -> int -> Array.t = "mlxh_squeeze"
external take_int : Array.t -> int -> int -> Array.t = "mlxh_take_int"
external take_array : Array.t -> Array.t -> int -> Array.t = "mlxh_take_array"
external concatenate : Array.t list -> int -> Array.t = "mlxh_concatenate"
external stack : Array.t list -> int -> Array.t = "mlxh_stack"
external astype_ : Array.t -> int -> Array.t = "mlxh_astype"
external softmax_raw : Array.t -> int list option -> bool -> Array.t = "mlxh_softmax"
external sum_raw : Array.t -> int list option -> bool -> Array.t = "mlxh_sum"
external mean_raw : Array.t -> int list option -> bool -> Array.t = "mlxh_mean"
external max_raw : Array.t -> int list option -> bool -> Array.t = "mlxh_max"
external arange_raw : float -> float -> float -> int -> Array.t = "mlxh_arange"

external quantized_matmul
  :  Array.t
  -> Array.t
  -> Array.t
  -> Array.t
  -> int
  -> int
  -> Array.t
  = "mlxh_quantized_matmul" "mlxh_quantized_matmul_native"

external dequantize
  :  Array.t
  -> Array.t
  -> Array.t
  -> int
  -> int
  -> Array.t
  = "mlxh_dequantize"

let silu x = mul x (sigmoid x)
let reshape a ~shape = reshape a shape
let transpose_axes a ~axes = transpose_axes a axes
let expand_dims a ~axis = expand_dims a axis
let squeeze a ~axis = squeeze a axis
let take_int a ~index ~axis = take_int a index axis
let take_array a ~indices ~axis = take_array a indices axis
let concatenate arrs ~axis = concatenate arrs axis
let stack arrs ~axis = stack arrs axis
let astype a ~dtype = astype_ a (Dtype.to_int dtype)
let softmax a ~axes ~precise = softmax_raw a axes precise
let sum a ~axes ~keepdims = sum_raw a axes keepdims
let mean a ~axes ~keepdims = mean_raw a axes keepdims
let max a ~axes ~keepdims = max_raw a axes keepdims
let arange ~start ~stop ~step ~dtype = arange_raw start stop step (Dtype.to_int dtype)
