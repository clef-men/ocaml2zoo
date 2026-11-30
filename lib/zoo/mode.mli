type t =
  | Types
  | Code
  | Opaque
  | Spec

val to_string :
  t -> string
