open Core
open Types

let create ~fs ~cwd =
  make_tool
    ~name:"write_file"
    ~label:"Write file"
    ~description:"Create or overwrite a UTF-8 text file. Parent directories must exist."
    ~parameters:
      (Schema.obj
         ~required:[ "path"; "content" ]
         [ "path", Schema.str ~description:"Path to the file" ()
         ; "content", Schema.str ~description:"Full file contents" ()
         ])
    (fun context ->
       let path = Tool_helpers.string_arg context.args "path" in
       let content = Tool_helpers.string_arg context.args "content" in
       Eio.Path.save
         ~create:(`Or_truncate 0o644)
         (Tool_helpers.resolve fs cwd path)
         content;
       tool_textf
         ~details:(`Assoc [ "path", `String path; "bytes", `Int (String.length content) ])
         "Wrote %d bytes to %s"
         (String.length content)
         path)
;;
