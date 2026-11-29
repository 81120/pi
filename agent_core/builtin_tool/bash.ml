open Core
open Types

let create ~env =
  make_tool
    ~name:"bash"
    ~label:"Run shell command"
    ~description:
      "Run a command with sh -c and return combined stdout/stderr. Commands run in the \
       agent's working directory."
    ~parameters:
      (Schema.obj
         ~required:[ "command" ]
         [ "command", Schema.str ~description:"Shell command to execute" () ])
    (fun context ->
       let command = Tool_helpers.string_arg context.args "command" in
       let stdout = Buffer.create 1024 in
       let stderr = Buffer.create 512 in
       let status =
         Eio.Switch.run
         @@ fun sw ->
         let process =
           Eio.Process.spawn
             ~sw
             (Eio.Stdenv.process_mgr env)
             ~cwd:(Eio.Stdenv.cwd env)
             ~stdin:(Eio.Flow.string_source "")
             ~stdout:(Eio.Flow.buffer_sink stdout)
             ~stderr:(Eio.Flow.buffer_sink stderr)
             [ "sh"; "-c"; command ]
         in
         Eio.Process.await process
       in
       let output =
         let out = Buffer.contents stdout in
         let err = Buffer.contents stderr in
         if String.is_empty err
         then out
         else if String.is_empty out
         then err
         else out ^ "\n" ^ err
       in
       let output =
         if String.length output > 50_000
         then String.prefix output 50_000 ^ "\n[output truncated at 50000 characters]"
         else output
       in
       match status with
       | `Exited 0 ->
         tool_text
           ~details:(`Assoc [ "exit_code", `Int 0; "command", `String command ])
           (if String.is_empty output then "(no output)" else output)
       | `Exited code ->
         tool_text
           ~details:(`Assoc [ "exit_code", `Int code; "command", `String command ])
           ~is_error:true
           (Printf.sprintf "Command exited with code %d\n%s" code output)
       | `Signaled signal ->
         tool_text
           ~is_error:true
           (Printf.sprintf "Command was killed by signal %d\n%s" signal output))
;;
