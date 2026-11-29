type t =
  | Const of Lpath.t
  | Var of Var.t

val pp :
  sep:string -> ?mod_:string -> t Fmt.t
