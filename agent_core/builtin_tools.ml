let create ~env () =
  let fs = Eio.Stdenv.fs env in
  let cwd = Eio.Stdenv.cwd env in
  [ Read_file.create ~fs ~cwd; Write_file.create ~fs ~cwd; Bash.create ~env ]
;;
