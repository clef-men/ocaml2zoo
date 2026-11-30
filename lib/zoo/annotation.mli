include module type of struct
  include Annotation_common
end

type btyp =
  | Unit
  | Bool
  | Int
  | Val

type typ =
  | Type_basic of btyp
  | Type_iprop
  | Type_arrow of typ * typ

type 'a scheme =
  { scheme_parameters: 'a list
  ; scheme_result: 'a
  }

type typ_scheme =
  typ scheme

type property =
  | Exclusive
  | Persistent

type predicate =
  { predicate_path: Lpath.t
  ; predicate_type: typ
  ; predicate_properties: property list
  }

type parameter =
  | Param_unit
  | Param_ident of Var.t * btyp

type expr =
  | Expr_unit
  | Expr_int of int
  | Expr_ident of Var.t
  | Expr_result
  | Expr_binop of binary_op * expr * expr

type assertion =
  | Assertion_true
  | Assertion_comparison of comparison_op * expr * expr
  | Assertion_predicate of Reference.t * expr list

type quantifier =
  Var.t * typ

type spec =
  { spec_name: string option
  ; spec_parameters: parameter list
  ; spec_result: btyp
  ; spec_requires_quantifiers: quantifier list
  ; spec_requires: assertion list
  ; spec_ensures_quantifiers: quantifier list
  ; spec_ensures: assertion list
  }

type item =
  | Item_predicate of predicate
  | Item_spec of Lpath.t * spec list

type t =
  { library: string
  ; module_: string
  ; items: item list
  }

val typ_propositional :
  typ -> bool

val scheme_of_typ :
  typ -> typ scheme
val scheme_arity :
  'a scheme -> int
val scheme_is_predicate :
  typ_scheme -> bool

val parameter_quantifiers :
  parameter -> quantifier list

val is_empty :
  t -> bool
