include Annotation_common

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

let typ_propositional = function
  | Type_iprop ->
      true
  | Type_basic _
  | Type_arrow _ ->
      false

let rec scheme_of_typ acc ty =
  match ty with
  | Type_basic _
  | Type_iprop ->
      { scheme_parameters= List.rev acc
      ; scheme_result= ty
      }
  | Type_arrow (ty1, ty2) ->
      scheme_of_typ (ty1 :: acc) ty2
let scheme_of_typ =
  scheme_of_typ []

let scheme_arity scheme =
  List.length scheme.scheme_parameters

let scheme_is_predicate scheme =
  typ_propositional scheme.scheme_result

let parameter_quantifiers = function
  | Param_unit ->
      []
  | Param_ident (id, bty) ->
      [id, Type_basic bty]

let is_empty t =
  t.items = []
