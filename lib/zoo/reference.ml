type t =
  | Const of Gpath.t
  | Var of Var.t

let pp ~sep ppf = function
  | Const path ->
      Gpath.pp ~sep ppf path
  | Var var ->
      Fmt.string ppf var
