type t

val load : string -> t
val embed_urls : (string * string) list -> t -> t
val save : string -> t -> unit
