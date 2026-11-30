open Core

let repo_llm = "Qwen/Qwen3-0.6B"
let files = [ "config.json"; "tokenizer.json"; "model.safetensors" ]
let failures = ref 0

let check (name : string) (ok : bool) : unit =
  if not ok
  then (
    incr failures;
    eprintf "FAIL %s\n%!" name)
;;

let () =
  match Hub.locate ~repo_id:repo_llm ~files with
  | None -> Printf.printf "SKIP: llm model not found\n%!"
  | Some dir ->
    let model = Qwen.Model.load ~dir repo_llm in
    let prompt = "The capital of China is" in
    check "generate empty prompt" String.(Qwen.Model.generate model "" = "");
    let greedy1 = Qwen.Model.generate ~max_tokens:32 model prompt in
    let greedy2 = Qwen.Model.generate ~max_tokens:32 model prompt in
    check "generate greedy determinism" String.(greedy1 = greedy2);
    check "generate greedy nonempty" String.(greedy1 <> "");
    let calls = ref 0 in
    let streamed = ref "" in
    let full =
      Qwen.Model.generate
        ~max_tokens:32
        ~on_text:(fun s ->
          incr calls;
          streamed := !streamed ^ s)
        model
        prompt
    in
    check "generate stream matches result" String.(full = !streamed);
    check "generate stream token count" (!calls <= 32);
    let s1 = Qwen.Model.generate ~max_tokens:24 ~temperature:0.8 ~seed:7 model prompt in
    let s2 = Qwen.Model.generate ~max_tokens:24 ~temperature:0.8 ~seed:7 model prompt in
    check "generate seeded determinism" String.(s1 = s2);
    if !failures > 0 then Stdlib.exit 1;
    Printf.printf "generate: all OK\n%!"
;;
