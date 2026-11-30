open Annotation

let transl_item = function
  | Item_predicate pred ->
      [Rocq.Zoo_predicate (pred.predicate_path, pred.predicate_type)]
  | Item_spec (path, specs) ->
      specs |> List.map (fun spec -> Rocq.Zoo_spec (path, spec))

let transl t : Rocq.t =
  let prelude =
    [ Rocq.Comment Config.ocaml2zoo_header
    ; Rocq.Newline
    ; Rocq.Require (Require_import, "zoo.prelude")
    ; Rocq.Require (Require_import, "zoo.base")
    ; Dependency.make t.library t.module_ ~mode:Code
      |> Dependency.to_rocq ~require_kind:Require_export
    ; Rocq.Require (Require_import, "zoo.options")
    ]
  in
  let body =
    t.items
    |> List.map transl_item
    |> List.interleave ~sep:[Rocq.Newline]
    |> List.concat
    |> (fun body -> Rocq.Zoo_section body)
    |> List.singleton
  in
  let items =
    prelude @
    [Rocq.Newline] @
    body
  in
  { library= t.library
  ; module_= t.module_
  ; items
  }
