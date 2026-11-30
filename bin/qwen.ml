open Core

let repo_embed = "Qwen/Qwen3-Embedding-0.6B"
let repo_rerank = "Qwen/Qwen3-Reranker-0.6B"
let repo_embed_4bit = "mlx-community/Qwen3-Embedding-0.6B-4bit-DWQ"
let repo_rerank_4bit = "mlx-community/Qwen3-Reranker-0.6B-4bit"
let repo_llm = "Qwen/Qwen3-0.6B"
let repo_llm_4bit = "mlx-community/Qwen3-0.6B-4bit"

let usage () =
  prerr_endline
    "usage: qwen <command> [args]\n\
    \  embed  [--instruct TASK] [--4bit] TEXT...      one JSON embedding per line\n\
    \  rerank [--instruct TASK] [--4bit] QUERY DOC... one score per document\n\
    \  generate [--4bit] [--max-tokens N] [--temp T] [--seed N] PROMPT\n\
    \  demo                                        model-card example (embed + rerank)"
;;

type args =
  { instruct : string option
  ; quant : bool
  ; max_tokens : int option
  ; temp : float option
  ; seed : int option
  ; positional : string list
  }

let parse_args (args : string list) : args =
  let instruct = ref None in
  let quant = ref false in
  let max_tokens = ref None in
  let temp = ref None in
  let seed = ref None in
  let positional =
    List.filter args ~f:(fun a ->
      if String.is_prefix a ~prefix:"--instruct="
      then (
        let n = String.length "--instruct=" in
        instruct := Some (String.subo a ~pos:n ~len:(String.length a - n));
        false)
      else if String.equal a "--4bit"
      then (
        quant := true;
        false)
      else if String.is_prefix a ~prefix:"--max-tokens="
      then (
        max_tokens := Some (Int.of_string (String.drop_prefix a 13));
        false)
      else if String.is_prefix a ~prefix:"--temp="
      then (
        temp := Some (Float.of_string (String.drop_prefix a 7));
        false)
      else if String.is_prefix a ~prefix:"--seed="
      then (
        seed := Some (Int.of_string (String.drop_prefix a 7));
        false)
      else true)
  in
  { instruct = !instruct
  ; quant = !quant
  ; max_tokens = !max_tokens
  ; temp = !temp
  ; seed = !seed
  ; positional
  }
;;

let embedding_to_json (v : float array) : string =
  let buf = Buffer.create (Array.length v * 12) in
  Buffer.add_char buf '[';
  Array.iteri v ~f:(fun i x ->
    if i > 0 then Buffer.add_string buf ",";
    Buffer.add_string buf (sprintf "%.8g" x));
  Buffer.add_string buf "]";
  Buffer.contents buf
;;

let print_float_json (x : float) : unit = print_string (sprintf "%.6f" x)

let do_embed (args : string list) : unit =
  let { instruct; quant; positional; _ } = parse_args args in
  match positional with
  | [] -> usage ()
  | texts ->
    let repo = if quant then repo_embed_4bit else repo_embed in
    let model = Qwen.Model.load repo in
    let vecs = Qwen.Model.embed_batch ?instruct model texts in
    List.iter vecs ~f:(fun v -> print_endline (embedding_to_json v))
;;

let do_rerank (args : string list) : unit =
  let { instruct; quant; positional; _ } = parse_args args in
  match positional with
  | [] | [ _ ] -> usage ()
  | query :: docs ->
    let repo = if quant then repo_rerank_4bit else repo_rerank in
    let model = Qwen.Model.load repo in
    let scores = Qwen.Model.rerank_batch ?instruct model ~query ~documents:docs in
    List.iter scores ~f:(fun s -> print_endline (sprintf "%.6f" s))
;;

let do_generate (args : string list) : unit =
  let { max_tokens; temp; seed; quant; positional; _ } = parse_args args in
  match positional with
  | [] | _ :: _ :: _ -> usage ()
  | [ prompt ] ->
    let repo = if quant then repo_llm_4bit else repo_llm in
    let model = Qwen.Model.load repo in
    let _ =
      Qwen.Model.generate
        ?max_tokens
        ?temperature:temp
        ?seed
        ~on_text:print_string
        model
        prompt
    in
    print_endline ""
;;

let dot (a : float array) (b : float array) : float =
  Array.fold2_exn a b ~init:0.0 ~f:(fun acc x y -> acc +. (x *. y))
;;

let do_demo () : unit =
  let task = Qwen.Model.default_instruct in
  let queries = [ "What is the capital of China?"; "Explain gravity" ] in
  let documents =
    [ "The capital of China is Beijing."
    ; "Gravity is a force that attracts two bodies towards each other. It gives weight \
       to physical objects and is responsible for the movement of planets around the \
       sun."
    ]
  in
  print_endline "loading Qwen3-Embedding-0.6B ...";
  let embed_model = Qwen.Model.load repo_embed in
  let query_vecs =
    List.map queries ~f:(fun q -> Qwen.Model.embed ~instruct:task embed_model q)
  in
  let doc_vecs = List.map documents ~f:(fun d -> Qwen.Model.embed embed_model d) in
  print_endline "embedding similarity (queries x documents):";
  List.iter query_vecs ~f:(fun qv ->
    let sims = List.map doc_vecs ~f:(fun dv -> dot qv dv) in
    print_string "  [ ";
    List.iter sims ~f:(fun s ->
      print_float_json s;
      print_string " ");
    print_endline "]");
  print_endline "expected (model card): [[0.7646 0.1414] [0.1355 0.6000]]";
  print_endline "loading Qwen3-Reranker-0.6B ...";
  let rerank_model = Qwen.Model.load repo_rerank in
  print_endline "rerank scores (queries x documents):";
  List.iter queries ~f:(fun q ->
    List.iter documents ~f:(fun d ->
      let s = Qwen.Model.rerank rerank_model ~query:q ~document:d in
      print_string (sprintf "  %S vs %S -> " q (String.prefix d 30));
      print_endline (sprintf "%.6f" s)))
;;

let () =
  match Array.to_list Stdlib.Sys.argv with
  | _ :: "embed" :: rest -> do_embed rest
  | _ :: "rerank" :: rest -> do_rerank rest
  | _ :: "generate" :: rest -> do_generate rest
  | _ :: "demo" :: _ -> do_demo ()
  | _ -> usage ()
;;
