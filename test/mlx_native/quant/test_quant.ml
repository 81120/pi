open Core

let repo_embed_4bit = "mlx-community/Qwen3-Embedding-0.6B-4bit-DWQ"
let repo_embed_bf16 = "Qwen/Qwen3-Embedding-0.6B"
let repo_rerank_4bit = "mlx-community/Qwen3-Reranker-0.6B-4bit"
let files = [ "config.json"; "tokenizer.json"; "model.safetensors" ]
let failures = ref 0

let check (name : string) (ok : bool) : unit =
  if not ok
  then (
    incr failures;
    eprintf "FAIL %s\n%!" name)
;;

let dot (a : float array) (b : float array) : float =
  Array.fold2_exn a b ~init:0.0 ~f:(fun acc x y -> acc +. (x *. y))
;;

let () =
  match Hub.locate ~repo_id:repo_embed_4bit ~files with
  | None -> Printf.printf "SKIP: 4bit embedding model not found\n%!"
  | Some dir ->
    let model = Qwen.Model.load ~dir repo_embed_4bit in
    let task = Qwen.Model.default_instruct in
    let queries = [ "What is the capital of China?"; "Explain gravity" ] in
    let documents =
      [ "The capital of China is Beijing."
      ; "Gravity is a force that attracts two bodies towards each other. It gives weight \
         to physical objects and is responsible for the movement of planets around the \
         sun."
      ]
    in
    let qv =
      Array.of_list
        (List.map queries ~f:(fun q -> Qwen.Model.embed ~instruct:task model q))
    in
    let dv = Array.of_list (List.map documents ~f:(fun d -> Qwen.Model.embed model d)) in
    let m = Array.map qv ~f:(fun q -> Array.map dv ~f:(fun d -> dot q d)) in
    let expected = [| [| 0.7646; 0.1414 |]; [| 0.1355; 0.6000 |] |] in
    Array.iteri m ~f:(fun i row ->
      Array.iteri row ~f:(fun j s ->
        let d = Float.abs (s -. expected.(i).(j)) in
        check (sprintf "4bit embed cell %d.%d" i j) Float.(d <= 0.08)));
    check "4bit embed ordering 0" Float.(m.(0).(0) > m.(0).(1));
    check "4bit embed ordering 1" Float.(m.(1).(1) > m.(1).(0));
    (match Hub.locate ~repo_id:repo_embed_bf16 ~files with
     | None ->
       Printf.printf "SKIP: bf16 embedding model not found, cosine check skipped\n%!"
     | Some bf16_dir ->
       let bf16 = Qwen.Model.load ~dir:bf16_dir repo_embed_bf16 in
       let pairs =
         List.zip_exn
           queries
           (List.map queries ~f:(fun q -> Qwen.Model.embed ~instruct:task bf16 q))
         @ List.zip_exn
             documents
             (List.map documents ~f:(fun d -> Qwen.Model.embed bf16 d))
       in
       List.iteri pairs ~f:(fun i (text, v) ->
         let q4 =
           if i < List.length queries
           then Qwen.Model.embed ~instruct:task model text
           else Qwen.Model.embed model text
         in
         let n4 = Float.sqrt (dot q4 q4) in
         let nv = Float.sqrt (dot v v) in
         let c = dot q4 v /. (n4 *. nv) in
         check (sprintf "4bit embed cosine %d" i) Float.(c >= 0.94)));
    if !failures > 0 then Stdlib.exit 1;
    Printf.printf "4bit embed: all OK\n%!"
;;

let () =
  match Hub.locate ~repo_id:repo_rerank_4bit ~files with
  | None -> Printf.printf "SKIP: 4bit reranker model not found\n%!"
  | Some dir ->
    let model = Qwen.Model.load ~dir repo_rerank_4bit in
    let query = "What is the capital of China?" in
    let relevant = "The capital of China is Beijing." in
    let irrelevant = "Gravity is a force that attracts two bodies towards each other." in
    let s_relevant = Qwen.Model.rerank model ~query ~document:relevant in
    let s_irrelevant = Qwen.Model.rerank model ~query ~document:irrelevant in
    check "4bit rerank separation" Float.(s_relevant > 10.0 * s_irrelevant);
    if !failures > 0 then Stdlib.exit 1;
    Printf.printf "4bit rerank: all OK\n%!"
;;
