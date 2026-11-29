type t =
  | Const of Lpath.t
  | Var of Var.t

let pp ~sep ?mod_ ppf = function
  | Const path ->
      Lpath.pp ~sep ?mod_ ppf path
  | Var var ->
      Fmt.string ppf var
