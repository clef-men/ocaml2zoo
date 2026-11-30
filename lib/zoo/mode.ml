type t =
  | Types
  | Code
  | Opaque
  | Spec

let to_string = function
  | Types ->
      "__types"
  | Code ->
      "__code"
  | Opaque ->
      "__opaque"
  | Spec ->
      "__spec"
