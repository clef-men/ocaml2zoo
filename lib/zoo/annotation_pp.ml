open Annotation

module Keyword =
  Annotation_keyword

module Symbol = struct
  let pure_left =
    "⌜"
  let pure_right =
    "⌝"

  let sep =
    "∗"

  let to_val =
    "#"

  let _True =
    "True"

  let unit =
    "()"
end

type mode =
  | Source
  | Rocq

let binary_op_to_string = function
  | Binop_plus ->
      "+"
  | Binop_minus ->
      "-"
  | Binop_mult ->
      "*"
let pp_binary_op ppf op =
  op
  |> binary_op_to_string
  |> Fmt.string ppf

let comparison_op_to_string = function
  | Comparison_le ->
      "≤"
  | Comparison_lt ->
      "<"
let pp_comparison_op ppf op =
  op
  |> comparison_op_to_string
  |> Fmt.string ppf

let btyp_to_string ~mode = function
  | Unit ->
      "unit"
  | Bool ->
      "bool"
  | Int ->
      begin match mode with
      | Source ->
          "int"
      | Rocq ->
          "Z"
      end
  | Val ->
      "val"
let pp_btyp ~mode ppf bty =
  bty
  |> btyp_to_string ~mode
  |> Fmt.string ppf

let rec pp_typ ~mode ppf = function
  | Type_basic bty ->
      pp_btyp ~mode ppf bty
  | Type_iprop ->
      Fmt.string ppf
        begin match mode with
        | Source ->
            "iprop"
        | Rocq ->
            "iProp Σ"
        end
  | Type_arrow (ty1, ty2) ->
      Fmt.pf ppf "%a %s %a"
        (pp_typ_protect ~mode) ty1
        begin match mode with
        | Source ->
            "->"
        | Rocq ->
            "→"
        end
        (pp_typ ~mode) ty2
and pp_typ_protect ~mode ppf ty =
  match ty with
  | Type_basic _
  | Type_iprop ->
      pp_typ ~mode ppf ty
  | Type_arrow _ ->
      Fmt.pf ppf "(%a)"
        (pp_typ ~mode) ty

let rec pp_expr ppf = function
  | Expr_unit ->
      Fmt.string ppf Symbol.unit
  | Expr_int n ->
      Fmt.int ppf n
  | Expr_ident id ->
      Fmt.string ppf id
  | Expr_result ->
      Fmt.string ppf Keyword.result
  | Expr_binop (op, expr1, expr2) ->
      Fmt.pf ppf "%a %a %a"
        pp_expr_protect expr1
        pp_binary_op op
        pp_expr_protect expr2
and pp_expr_protect ppf expr =
  match expr with
  | Expr_unit
  | Expr_int _
  | Expr_ident _
  | Expr_result ->
      pp_expr ppf expr
  | Expr_binop _ ->
      Fmt.pf ppf "(%a)"
        pp_expr expr

let pp_assertion ppf = function
  | Assertion_true ->
      Fmt.string ppf Symbol._True
  | Assertion_comparison (op, expr1, expr2) ->
      Fmt.pf ppf "@[%s%a %a %a%s%%Z@]"
        Symbol.pure_left
        pp_expr expr1
        pp_comparison_op op
        pp_expr expr2
        Symbol.pure_right
  | Assertion_predicate (ref, exprs) ->
      Fmt.pf ppf "@[<hv>%a@;<1 2>@[%a@]@]"
        (Reference.pp ~sep:Separator.cdot1) ref
        Fmt.(list ~sep:sp pp_expr_protect) exprs

let pp_assertions ppf assertions =
  Fmt.pf ppf "@[<v>%a@]"
    ( Fmt.list
        ~sep:(fun ppf () ->
          Fmt.pf ppf " %s@,"
            Symbol.sep
        )
        pp_assertion
    )
    assertions

let pp_quantifier ppf (id, ty) =
  Fmt.pf ppf "(%s : %a)"
    id
    (pp_typ ~mode:Rocq) ty

let pp_quantifiers ppf quantifiers =
  Fmt.pf ppf "@[<v>%a@]"
    (Fmt.list pp_quantifier) quantifiers ;
  if quantifiers <> [] then
    Fmt.pf ppf ",@,"

let pp_spec ~mod_ ppf (path, spec) =
  let requires_quantifiers =
    ( spec.spec_parameters
      |> List.map parameter_quantifiers
      |> List.concat
    ) @
    spec.spec_requires_quantifiers
  in
  let requires =
    if spec.spec_requires = [] then
      [Assertion_true]
    else
      spec.spec_requires
  in
  let ensures_quantifiers =
    match spec.spec_result with
    | Unit ->
        spec.spec_ensures_quantifiers
    | Bool
    | Int
    | Val ->
        (Keyword.result, Type_basic spec.spec_result) :: spec.spec_ensures_quantifiers
  in
  let ensures =
    if spec.spec_ensures = [] then
      [Assertion_true]
    else
      spec.spec_ensures
  in
  if requires_quantifiers <> [] then
    Fmt.pf ppf "∀ %a"
      pp_quantifiers requires_quantifiers ;
  Fmt.pf ppf "{{{@,  %a@,}}}@,  @[<hv>%a@;<1 2>@[%a@]@]@,{{{@,  @[<v>%aRET %s%s;@,%a@]@,}}}"
    pp_assertions requires
    (Lpath.pp ~sep:Separator.cdot2 ~mod_) path
    ( Fmt.list ~sep:Fmt.sp @@ fun ppf param ->
        Fmt.string ppf
          begin match param with
          | Param_unit ->
              Symbol.unit
          | Param_ident (id, _bty) ->
              id
          end
    ) spec.spec_parameters
    pp_quantifiers ensures_quantifiers
    ( match spec.spec_result with
      | Unit
      | Val ->
          ""
      | Bool
      | Int ->
          Symbol.to_val
    )
    ( match spec.spec_result with
      | Unit ->
          Symbol.unit
      | Bool
      | Int
      | Val ->
          Keyword.result
    )
    pp_assertions ensures
