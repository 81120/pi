type t

val make
  :  vocab:(string * int) list
  -> merges:(string * string) list
  -> added:(string * int) list
  -> eos_id:int
  -> t

val load : path:string -> t
val encode : ?add_eos:bool -> ?max_length:int -> t -> string -> int array
val decode : t -> int list -> string
val id_of_byte_level_token : t -> string -> int option
val nfc : string -> string
val pretokenize : string -> string list
val byte_level : string -> string
