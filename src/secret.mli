(** The API key, kept abstract so the toplevel and printers show [<abstr>], never the key. *)

type t

val make : string -> t
val reveal : t -> string
