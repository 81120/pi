open Core

let () =
  let ok =
    String.equal
      (Hub.cache_dirname "Qwen/Qwen3-Embedding-0.6B")
      "models--Qwen--Qwen3-Embedding-0.6B"
  in
  if not ok
  then (
    eprintf "FAIL hub cache_dirname\n";
    exit 1);
  Printf.printf "hub unit: %s\n" "all OK"
;;
