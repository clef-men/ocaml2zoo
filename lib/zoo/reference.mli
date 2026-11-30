type t =
  | Const of Gpath.t
  | Var of Var.t

val pp :
  sep:string -> t Fmt.t
