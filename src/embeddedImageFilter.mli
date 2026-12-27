type t

val create : unit -> t
val feed : t -> string -> string
val finish : t -> string
