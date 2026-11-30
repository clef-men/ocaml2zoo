exception Error of Cmdliner.Cmd.Exit.code Cmdliner.Term.ret

let raise ?(usage = true) fmt =
  if usage then
    fmt |> Fmt.kstr @@ fun msg ->
      raise @@ Error (`Error (true, msg))
  else
    let fmt = "@[<v>%s:@,  @[<v>" ^^ fmt ^^ "@]@]@." in
    Fmt.kpf
      (fun _ppf -> raise @@ Error (`Ok Cmdliner.Cmd.Exit.some_error))
      Fmt.stderr fmt
        Zoo.Config.ocaml2zoo

let invalid_file ?(usage = true) ~filetype fmt =
  raise ~usage ("invalid %a file" ^^ fmt)
    Filetype.pp filetype
let invalid_directory ?(usage = true) () =
  raise ~usage "invalid directory"
