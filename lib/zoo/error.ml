let pp_keyword =
  Fmt.(styled `Bold string)

module Unsupported = struct
  module Shadowing = struct
    type t =
      | Constructor
      | Label
      | Predicate

    let to_string = function
      | Constructor ->
          "constructor"
      | Label ->
          "label"
      | Predicate ->
          "predicate"
  end

  type t =
    | Literal_non_integer
    | Pattern_alias
    | Pattern_constant
    | Pattern_variant
    | Pattern_record
    | Pattern_array
    | Pattern_or
    | Pattern_lazy
    | Pattern_guard
    | Pattern_constr
    | Pattern_nested
    | Pattern_invalid
    | Pattern_non_trivial
    | Default_variable
    | Handler_exception
    | Expr_let_rec_non_function
    | Expr_let_mutual
    | Expr_for_downward
    | Expr_array
    | Expr_try
    | Expr_variant
    | Expr_send
    | Expr_new
    | Expr_inst_var
    | Expr_set_inst_var
    | Expr_overwrite
    | Expr_lazy
    | Expr_object
    | Expr_pack
    | Expr_let_op
    | Expr_unreachable
    | Expr_extension
    | Expr_struct_item
    | Argument_omitted
    | Module_packed
    | Functor
    | Type_extensible
    | Type_external
    | Decl_recursive
    | Decl_invalid
    | Decl_pattern
    | Decl_eval
    | Decl_external
    | Decl_exception
    | Decl_module_unnamed
    | Decl_module_rec
    | Decl_module_alias
    | Decl_module_type
    | Decl_class
    | Decl_class_type
    | Decl_include
    | Open
    | Shadowing of Shadowing.t

  let pp ppf = function
    | Literal_non_integer ->
        Fmt.pf ppf "non-integer literal"
    | Pattern_alias ->
        Fmt.pf ppf "%a pattern"
          pp_keyword "as"
    | Pattern_constant ->
        Fmt.pf ppf "constant pattern"
    | Pattern_variant ->
        Fmt.pf ppf "variant pattern"
    | Pattern_record ->
        Fmt.pf ppf "invalid record pattern"
    | Pattern_array ->
        Fmt.pf ppf "array pattern"
    | Pattern_or ->
        Fmt.pf ppf "disjunction pattern"
    | Pattern_lazy ->
        Fmt.pf ppf "%a pattern"
          pp_keyword "lazy"
    | Pattern_guard ->
        Fmt.pf ppf "guard expression"
    | Pattern_constr ->
        Fmt.pf ppf "invalid constructor pattern"
    | Pattern_nested ->
        Fmt.pf ppf "nested pattern"
    | Pattern_invalid ->
        Fmt.pf ppf "invalid pattern"
    | Pattern_non_trivial ->
        Fmt.pf ppf "non-trivial pattern in function parameter"
    | Default_variable ->
        Fmt.pf ppf "default value of optional parameter refers to a local variable"
    | Handler_exception ->
        Fmt.pf ppf "exception handler"
    | Expr_let_rec_non_function ->
        Fmt.pf ppf "recursive binding must bind a function"
    | Expr_let_mutual ->
        Fmt.pf ppf "mutually recursive let-bindings"
    | Expr_for_downward ->
        Fmt.pf ppf "downward %a loop"
          pp_keyword "for"
    | Expr_array ->
        Fmt.pf ppf "array expression"
    | Expr_try ->
        Fmt.pf ppf "%a expression"
          pp_keyword "try"
    | Expr_variant ->
        Fmt.pf ppf "variant expression"
    | Expr_send ->
        Fmt.pf ppf "method call"
    | Expr_new ->
        Fmt.pf ppf "%a expression"
          pp_keyword "new"
    | Expr_inst_var ->
        Fmt.pf ppf "instance variable"
    | Expr_set_inst_var ->
        Fmt.pf ppf "instance variable assignment"
    | Expr_overwrite ->
        Fmt.pf ppf "overwrite expression"
    | Expr_lazy ->
        Fmt.pf ppf "%a expression"
          pp_keyword "lazy"
    | Expr_object ->
        Fmt.pf ppf "object expression"
    | Expr_pack ->
        Fmt.pf ppf "module expression"
    | Expr_let_op ->
        Fmt.pf ppf "binding operator"
    | Expr_unreachable ->
        Fmt.pf ppf "unreachable branch"
    | Expr_extension ->
        Fmt.pf ppf "extension"
    | Argument_omitted ->
        Fmt.pf ppf "omitted function argument"
    | Module_packed ->
        Fmt.pf ppf "first-class module"
    | Functor ->
        Fmt.pf ppf "module functor"
    | Type_extensible ->
        Fmt.pf ppf "extensible variant"
    | Type_external ->
        Fmt.pf ppf "external type"
    | Decl_recursive ->
        Fmt.pf ppf "recursive toplevel declaration must be a function"
    | Decl_invalid ->
        Fmt.pf ppf "toplevel declaration must be a constant or a function"
    | Decl_pattern ->
        Fmt.pf ppf "toplevel declaration pattern must be a variable"
    | Decl_eval ->
        Fmt.pf ppf "evaluated expression"
    | Decl_external ->
        Fmt.pf ppf "external declaration"
    | Decl_exception ->
        Fmt.pf ppf "exception declaration"
    | Decl_module_unnamed ->
        Fmt.pf ppf "unnamed module"
    | Decl_module_rec ->
        Fmt.pf ppf "recursive module"
    | Decl_module_alias ->
        Fmt.pf ppf "module alias"
    | Decl_module_type ->
        Fmt.pf ppf "module type declaration"
    | Decl_class ->
        Fmt.pf ppf "class declaration"
    | Decl_class_type ->
        Fmt.pf ppf "class type declaration"
    | Decl_include ->
        Fmt.pf ppf "%a declaration"
          pp_keyword "include"
    | Open ->
        Fmt.pf ppf "opened module must be an identifier"
    | Shadowing shadowing ->
        Fmt.pf ppf "%s shadowing"
          (Shadowing.to_string shadowing)
    | Expr_struct_item ->
        Fmt.pf ppf "unsupported local structure item (only basic open statements are supported)"
end

module Overwrite = struct
  type t =
    | Invalid
    | Typing

  let pp (kind : Attribute.overwrite_kind) ppf = function
    | Invalid ->
        Fmt.pf ppf "payload must be %s"
          begin match kind with
          | Overwrite _ ->
              "an expression"
          | Raw ->
              "of the form library.module.identifier"
          end
    | Typing ->
        Fmt.pf ppf "cannot infer type"
end

module Annotation = struct
  module Lexing = struct
    type t =
      | Illegal_character of char
      | Invalid_integer_literal

    let pp ppf = function
      | Illegal_character chr ->
          Fmt.pf ppf "illegal character: %c"
            chr
      | Invalid_integer_literal ->
          Fmt.pf ppf "invalid integer literal"
  end

  module Unbound = struct
    type t =
      | Module of Longident.t
      | Predicate of Longident.t
      | Type of Longident.t
      | Variable of string

    let pp ppf = function
      | Module lid ->
          Fmt.pf ppf "unbound module: %a"
            Longident.pp lid
      | Predicate lid ->
          Fmt.pf ppf "unbound predicate: %a"
            Longident.pp lid
      | Type lid ->
          Fmt.pf ppf "unbound ghost type: %a"
            Longident.pp lid
      | Variable id ->
          Fmt.pf ppf "unbound variable in spec: %s"
            id
  end

  module Typing = struct
    type t =
      | Ident of string
      | Return
      | Expr

    let pp ppf = function
      | Ident id ->
          Fmt.pf ppf "identifier %s"
            id
      | Return ->
          Fmt.pf ppf "result"
      | Expr ->
          Fmt.pf ppf "expression"
  end

  type t =
    | Lexing of Lexing.t
    | Parsing
    | Unbound of Unbound.t
    | Predicate_result
    | Predicate_property of string
    | Predicate_arity of
      { predicate: Reference.t
      ; arity: int
      ; num_argument: int
      }
    | Spec_unit_parameter
    | Spec_duplicate_parameter of string
    | Spec_too_many_parameters
    | Spec_result
    | Typing of
      { kind: Typing.t
      ; expected: Annotation.typ
      ; inferred: Annotation.typ
      }

  let pp ppf = function
    | Lexing err ->
        Fmt.pf ppf "lexing error: %a"
          Lexing.pp err
    | Parsing ->
        Fmt.pf ppf "parsing error"
    | Unbound err ->
        Unbound.pp ppf err
    | Predicate_result ->
        Fmt.pf ppf "predicate return type should be %a"
          (Annotation_pp.pp_typ ~mode:Source) Type_iprop
    | Predicate_property property ->
        Fmt.pf ppf "invalid predicate property: %s"
          property
    | Predicate_arity { predicate; arity; num_argument } ->
        Fmt.pf ppf "too %s arguments for predicate %a"
          (if arity < num_argument then "many" else "few")
          (Reference.pp ~sep:Separator.dot) predicate
    | Spec_unit_parameter ->
        Fmt.pf ppf "spec parameter should have type unit"
    | Spec_duplicate_parameter arg ->
        Fmt.pf ppf "duplicate parameter in spec: %s"
          arg
    | Spec_too_many_parameters ->
        Fmt.pf ppf "too many parameters in spec"
    | Spec_result ->
        Fmt.pf ppf "%a is only allowed in %a clause"
          pp_keyword Annotation_keyword.result
          pp_keyword Annotation_keyword.ensures
    | Typing { kind; expected; inferred } ->
        Fmt.pf ppf "%a should have type %a but has type %a"
          Typing.pp kind
          (Annotation_pp.pp_typ ~mode:Source) expected
          (Annotation_pp.pp_typ ~mode:Source) inferred
end

type t =
  | Envaux of Ocaml_common.Envaux.error
  | Unsupported of Unsupported.t
  | Overwrite of Attribute.overwrite_kind * Overwrite.t
  | Annotation of Annotation.t

let pp ppf = function
  | Envaux err ->
      Fmt.pf ppf "internal Envaux error: %a"
        Ocaml_common.Envaux.report_error err
  | Unsupported unsupported ->
      Fmt.pf ppf "unsupported feature: %a"
        Unsupported.pp unsupported
  | Overwrite (kind, err) ->
      Fmt.pf ppf {|attribute "%s%s": %a|}
        Attribute.overwrite
        (Attribute.overwrite_kind_to_string kind)
        (Overwrite.pp kind) err
  | Annotation err ->
      Annotation.pp ppf err

exception Error of Location.t * t

let raise ~loc t =
  raise @@ Error (loc, t)
