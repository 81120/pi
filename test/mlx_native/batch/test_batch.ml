open Core

let embed_dir =
  "/Users/leo/.cache/huggingface/hub/models--Qwen--Qwen3-Embedding-0.6B/snapshots/97b0c614be4d77ee51c0cef4e5f07c00f9eb65b3"
;;

let rerank_dir =
  "/Users/leo/.cache/huggingface/hub/models--Qwen--Qwen3-Reranker-0.6B/snapshots/e61197ed45024b0ed8a2d74b80b4d909f1255473"
;;

let failures = ref 0

let check (name : string) (ok : bool) : unit =
  if not ok
  then (
    incr failures;
    eprintf "FAIL %s\n%!" name)
;;

let cos (a : float array) (b : float array) : float =
  Array.fold2_exn a b ~init:0.0 ~f:(fun acc x y -> acc +. (x *. y))
;;

let () =
  if not (Stdlib.Sys.file_exists (Filename.concat embed_dir "config.json"))
  then Printf.printf "SKIP: embedding model not found\n%!"
  else (
    let model = Qwen.Model.load ~dir:embed_dir "Qwen/Qwen3-Embedding-0.6B" in
    let task = Qwen.Model.default_instruct in
    let queries =
      [ "What is the capital of China?"
      ; "Explain gravity"
      ; "a"
      ; "a considerably longer query that mixes punctuation, numbers 12345, and words"
      ]
    in
    let docs =
      [ "The capital of China is Beijing."
      ; "Gravity is a force that attracts two bodies towards each other."
      ; "x"
      ; "Beijing"
      ]
    in
    let repeat =
      Qwen.Model.embed_batch
        ~instruct:task
        model
        [ "What is the capital of China?"
        ; "What is the capital of China?"
        ; "What is the capital of China?"
        ]
    in
    let r0 = List.nth_exn repeat 0 in
    List.iteri (List.tl_exn repeat) ~f:(fun _i b ->
      let c = cos b r0 in
      check "batch embed identical" Float.(c >= 0.99999));
    let bq = Qwen.Model.embed_batch ~instruct:task model queries in
    let sq = List.map queries ~f:(fun q -> Qwen.Model.embed ~instruct:task model q) in
    List.iteri bq ~f:(fun i b ->
      let c = cos b (List.nth_exn sq i) in
      check "batch embed queries" Float.(c >= 0.999));
    let bd = Qwen.Model.embed_batch model docs in
    let sd = List.map docs ~f:(fun d -> Qwen.Model.embed model d) in
    List.iteri bd ~f:(fun i b ->
      let c = cos b (List.nth_exn sd i) in
      check "batch embed docs" Float.(c >= 0.999));
    if !failures > 0 then Stdlib.exit 1;
    Printf.printf "batch embed: all OK\n%!")
;;

let () =
  if not (Stdlib.Sys.file_exists (Filename.concat rerank_dir "config.json"))
  then Printf.printf "SKIP: reranker model not found\n%!"
  else (
    let model = Qwen.Model.load ~dir:rerank_dir "Qwen/Qwen3-Reranker-0.6B" in
    let query = "What is the capital of China?" in
    let docs =
      [ "The capital of China is Beijing."
      ; "Gravity is a force that attracts two bodies towards each other."
      ; "x"
      ; "Beijing"
      ]
    in
    let batch = Qwen.Model.rerank_batch model ~query ~documents:docs in
    let single = List.map docs ~f:(fun d -> Qwen.Model.rerank model ~query ~document:d) in
    List.iteri batch ~f:(fun i b ->
      let d = Float.abs (b -. List.nth_exn single i) in
      check "batch rerank" Float.(d <= 1e-3));
    if !failures > 0 then Stdlib.exit 1;
    Printf.printf "batch rerank: all OK\n%!")
;;
