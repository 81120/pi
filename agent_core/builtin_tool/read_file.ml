open Core
open Types

let create ~fs ~cwd =
  make_tool
    ~name:"read_file"
    ~label:"Read file"
    ~description:
      "Read a UTF-8 text file. Returns at most 2000 lines by default. Use offset and \
       limit to page through larger files."
    ~parameters:
      (Schema.obj
         ~required:[ "path" ]
         [ "path", Schema.str ~description:"Path to the file" ()
         ; ( "offset"
           , Schema.int
               ~description:"1-based line number to start reading from (default 1)"
               () )
         ; ( "limit"
           , Schema.int ~description:"Maximum number of lines to return (default 2000)" ()
           )
         ])
    (fun context ->
       let path = Tool_helpers.string_arg context.args "path" in
       let content = Eio.Path.load (Tool_helpers.resolve fs cwd path) in
       let lines = String.split ~on:'\n' content in
       let total = List.length lines in
       let offset = max 1 (Tool_helpers.int_arg context.args "offset" 1) in
       let limit = max 1 (Tool_helpers.int_arg context.args "limit" 2000) in
       let shown =
         List.take (List.drop lines (offset - 1)) limit |> String.concat ~sep:"\n"
       in
       let last = min total (offset - 1 + limit) in
       let text =
         if offset > 1 || last < total
         then Printf.sprintf "%s\n\n[showing lines %d-%d of %d]" shown offset last total
         else shown
       in
       tool_text
         ~details:
           (`Assoc
               [ "path", `String path
               ; "total_lines", `Int total
               ; "offset", `Int offset
               ; "limit", `Int limit
               ])
         text)
;;
