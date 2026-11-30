external rms_norm : Array.t -> Array.t option -> float -> Array.t = "mlxh_fast_rms_norm"

external rope
  :  Array.t
  -> int
  -> bool
  -> float
  -> float
  -> int
  -> Array.t
  = "mlxh_fast_rope" "mlxh_fast_rope_native"

external sdpa
  :  Array.t
  -> Array.t
  -> Array.t
  -> float
  -> string
  -> Array.t option
  -> Array.t
  = "mlxh_fast_sdpa" "mlxh_fast_sdpa_native"

let rms_norm ~x ~weight ~eps = rms_norm x weight eps

let rope ~x ~dims ~traditional ~base ~scale ~offset =
  rope x dims traditional base scale offset
;;

let scaled_dot_product_attention ~q ~k ~v ~scale ~mask_mode ~mask =
  sdpa q k v scale mask_mode mask
;;
