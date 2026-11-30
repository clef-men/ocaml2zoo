type binder =
  Var.t option

type rec_flag = Asttypes.rec_flag =
  | Nonrecursive
  | Recursive

type mutability = Asttypes.mutable_flag =
  | Immutable
  | Mutable

type constancy =
  | Constant
  | Nonconstant

type constructor_mutability =
  | Constr_immutable_nongenerative
  | Constr_immutable_generative_weak
  | Constr_immutable_generative_strong
  | Constr_mutable

type pattern =
  | Pat_var of Var.t
  | Pat_tuple of binder list
  | Pat_constr of Gpath.t * binder list

type unary_op =
  | Unop_neg
  | Unop_minus

type binary_op =
  | Binop_plus | Binop_minus | Binop_mult | Binop_quot | Binop_rem
  | Binop_land | Binop_lor | Binop_lsl | Binop_lsr
  | Binop_eq | Binop_ne | Binop_le | Binop_lt | Binop_ge | Binop_gt
  | Binop_and | Binop_or
  | Binop_structeq | Binop_structne

type primitive =
  | Alloc
  | Assert
  | Assume
  | Cas
  | Diverge
  | Faa
  | Fail
  | Tag
  | Size
  | Id
  | Immediate
  | Load
  | Proph
  | Ref
  | Resolve
  | Skip
  | Store
  | Xchg

type expression =
  | Const of Gpath.t
  | Var of Var.t
  | Bool of bool
  | Int of int
  | Fun of binder list * expression
  | Apply of expression * expression list
  | Let of pattern * expression * expression
  | Letrec of rec_flag * Var.t * binder list * expression * expression
  | Seq of expression * expression
  | If of expression * expression * expression
  | While of expression * expression
  | For of binder * expression * expression * expression
  | Match of expression * branch list * fallback option
  | Unop of unary_op * expression
  | Binop of binary_op * expression * expression
  | Primitive of primitive
  | Tuple of expression list
  | Record of expression list
  | Constr of constructor_mutability * Gpath.t * expression list
  | Proj of expression * Gpath.t
  | Ref_get of expression
  | Ref_set of expression * expression
  | Record_get of expression * Gpath.t
  | Record_set of expression * Gpath.t * expression
  | Atomic_loc of expression * Gpath.t
and branch =
  { branch_tag: Gpath.t
  ; branch_fields: binder list
  ; branch_as: binder
  ; branch_expr: expression
  }
and fallback =
  { fallback_as: binder
  ; fallback_expr: expression
  }

type value =
  | Val_expr of Lpath.t * expression
  | Val_fun of Lpath.t * binder list * expression
  | Val_recs of (Lpath.t * Var.t * binder list * expression) list
  | Val_opaque of Lpath.t

type typ_kind =
  | Type_normal
  | Type_inline of string

type constructor =
  { constructor_tag: string
  ; constructor_constancy: constancy
  }

type typ =
  | Type_record of mutability * string list
  | Type_variant of constructor list

type declaration =
  | Type of Lpath.t * typ_kind * typ
  | Val of value

type t =
  { library: string
  ; module_: string
  ; declarations: declaration list
  ; transparent: bool
  }

let rec expression_is_value = function
  | Const _
  | Bool _
  | Int _
  | Fun _ ->
      true
  | Tuple exprs
  | Constr ((Constr_immutable_nongenerative | Constr_immutable_generative_weak), _, exprs) ->
      List.for_all expression_is_value exprs
  | Var _
  | Let _
  | Letrec _
  | Seq _
  | If _
  | While _
  | For _
  | Record _
  | Constr _
  | Proj _
  | Match _
  | Ref_get _
  | Ref_set _
  | Record_get _
  | Record_set _
  | Atomic_loc _
  | Unop _
  | Binop _
  | Primitive _
  | Apply _ ->
      false
