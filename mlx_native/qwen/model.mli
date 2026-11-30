type t

val load : ?dir:string -> string -> t
val default_instruct : string
val embed : ?instruct:string -> t -> string -> float array
val embed_batch : ?instruct:string -> t -> string list -> float array list
val rerank : ?instruct:string -> t -> query:string -> document:string -> float

val rerank_batch
  :  ?instruct:string
  -> t
  -> query:string
  -> documents:string list
  -> float list

val generate
  :  ?max_tokens:int
  -> ?temperature:float
  -> ?top_k:int
  -> ?top_p:float
  -> ?seed:int
  -> ?on_text:(string -> unit)
  -> t
  -> string
  -> string
