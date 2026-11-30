type t
type cache

val load : dir:string -> t
val hidden_states : t -> int array array -> Mlx.Array.t
val new_cache : t -> cache
val forward_cached : t -> cache -> int array array -> Mlx.Array.t
val embed_weights : t -> Mlx.Array.t
val lm_head : t -> Mlx.Array.t option
