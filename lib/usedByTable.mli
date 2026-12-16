type path = string * string

type t

val find : t -> path -> (path * int list) list option

val from_globs : Glob.t list -> t

val referenced_modules: t -> string -> string list
val referencing_modules: t -> string -> string list
