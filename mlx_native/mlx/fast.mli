val rms_norm : x:Array.t -> weight:Array.t option -> eps:float -> Array.t

val rope
  :  x:Array.t
  -> dims:int
  -> traditional:bool
  -> base:float
  -> scale:float
  -> offset:int
  -> Array.t

val scaled_dot_product_attention
  :  q:Array.t
  -> k:Array.t
  -> v:Array.t
  -> scale:float
  -> mask_mode:string
  -> mask:Array.t option
  -> Array.t
