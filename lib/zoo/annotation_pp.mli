open Annotation

type mode =
  | Source
  | Rocq

val pp_btyp :
  mode:mode -> btyp Fmt.t

val pp_typ :
  mode:mode -> typ Fmt.t

val pp_spec :
  mod_:string -> (Lpath.t * spec) Fmt.t
