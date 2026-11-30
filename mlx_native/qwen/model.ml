open Core
module A = Mlx.Array
module O = Mlx.Ops
module T = Transformer

type t =
  { xf : T.t
  ; tok : Tokenizer.t
  ; eos : int list
  }

let parse_eos (dir : string) : int list =
  let j = Yojson.Safe.from_file (Filename.concat dir "config.json") in
  let top =
    match j with
    | `Assoc l -> l
    | _ -> []
  in
  match List.Assoc.find top ~equal:String.equal "eos_token_id" with
  | Some (`Int i) -> [ i ]
  | Some (`List l) ->
    List.filter_map l ~f:(function
      | `Int i -> Some i
      | _ -> None)
  | _ -> [ 151643 ]
;;

let load ?(dir : string option) (repo_id : string) : t =
  let dir =
    match dir with
    | Some d -> d
    | None ->
      Hub.ensure ~repo_id ~files:[ "config.json"; "tokenizer.json"; "model.safetensors" ]
  in
  { xf = T.load ~dir
  ; tok = Tokenizer.load ~path:(Filename.concat dir "tokenizer.json")
  ; eos = parse_eos dir
  }
;;

let head (t : t) : A.t =
  match T.lm_head t.xf with
  | Some w -> w
  | None -> T.embed_weights t.xf
;;

let pool_last (h : A.t) (lens : int array) : A.t =
  let b = Array.length lens in
  let n = List.nth_exn (A.shape h) 1 in
  let d = List.nth_exn (A.shape h) 2 in
  let flat_idx = Array.init b ~f:(fun i -> (i * n) + lens.(i) - 1) in
  let idx = A.of_int_array ~data:flat_idx ~shape:[ b ] ~dtype:Mlx.Dtype.Int32 in
  O.take_array (O.reshape h ~shape:[ b * n; d ]) ~indices:idx ~axis:0
;;

let last_logits_batch (t : t) (ids : int array array) (lens : int array)
  : float array array
  =
  let pooled = pool_last (T.hidden_states t.xf ids) lens in
  let logits = O.matmul pooled (O.matrix_transpose (head t)) in
  let v = List.nth_exn (A.shape logits) 1 in
  let f = A.to_float_array (O.astype logits ~dtype:Mlx.Dtype.Float32) in
  Array.init (Array.length lens) ~f:(fun i -> Array.sub f ~pos:(i * v) ~len:v)
;;

let l2_normalize (v : float array) : float array =
  let n2 = Array.foldi v ~init:0.0 ~f:(fun _i acc x -> acc +. (x *. x)) in
  let n = Float.sqrt n2 in
  if Float.equal n 0.0 then v else Array.map v ~f:(fun x -> x /. n)
;;

let default_instruct =
  "Given a web search query, retrieve relevant passages that answer the query"
;;

let embed_ids_batch (t : t) (ids : int array array) (lens : int array) : float array list =
  let pooled = pool_last (T.hidden_states t.xf ids) lens in
  let d = List.nth_exn (A.shape pooled) 1 in
  let f = A.to_float_array (O.astype pooled ~dtype:Mlx.Dtype.Float32) in
  List.init (Array.length lens) ~f:(fun i ->
    l2_normalize (Array.sub f ~pos:(i * d) ~len:d))
;;

let pad_batch (idss : int array list) : int array array * int array =
  let rows = Array.of_list idss in
  let lens = Array.map rows ~f:Array.length in
  let n = Array.fold lens ~init:0 ~f:Int.max in
  let padded =
    Array.init (Array.length rows) ~f:(fun i ->
      Array.init n ~f:(fun j -> if j < lens.(i) then rows.(i).(j) else 0))
  in
  padded, lens
;;

let embed_batch ?(instruct : string option) (t : t) (texts : string list)
  : float array list
  =
  match texts with
  | [] -> []
  | _ ->
    let idss =
      List.map texts ~f:(fun text ->
        let text =
          match instruct with
          | Some i -> sprintf "Instruct: %s\nQuery:%s" i text
          | None -> text
        in
        Tokenizer.encode t.tok text)
    in
    let padded, lens = pad_batch idss in
    embed_ids_batch t padded lens
;;

let embed ?(instruct : string option) (t : t) (text : string) : float array =
  match embed_batch ?instruct t [ text ] with
  | [ v ] -> v
  | _ -> failwith "Model.embed"
;;

let reranker_prefix : string =
  "<|im_start|>system\n\
   Judge whether the Document meets the requirements based on the Query and the Instruct \
   provided. Note that the answer can only be \"yes\" or \"no\".<|im_end|>\n\
   <|im_start|>user\n"
;;

let reranker_suffix : string =
  "<|im_end|>\n<|im_start|>assistant\nWebDriver\n\n WebDriver\n\n"
;;

let token_id (t : t) (token : string) : int =
  match Tokenizer.id_of_byte_level_token t.tok token with
  | Some id -> id
  | None -> failwithf "Model.token_id: %S not in vocab" token ()
;;

let rerank_batch
      ?(instruct = default_instruct)
      (t : t)
      ~(query : string)
      ~(documents : string list)
  : float list
  =
  match documents with
  | [] -> []
  | _ ->
    let idss =
      List.map documents ~f:(fun document ->
        let user =
          sprintf "<Instruct>: %s\n<Query>: %s\n<Document>: %s" instruct query document
        in
        Tokenizer.encode ~add_eos:false t.tok (reranker_prefix ^ user ^ reranker_suffix))
    in
    let padded, lens = pad_batch idss in
    let logits = last_logits_batch t padded lens in
    List.map (Array.to_list logits) ~f:(fun v ->
      let yes = v.(token_id t "yes") in
      let no = v.(token_id t "no") in
      1.0 /. (1.0 +. Float.exp (no -. yes)))
;;

let rerank ?(instruct = default_instruct) (t : t) ~(query : string) ~(document : string)
  : float
  =
  match rerank_batch ~instruct t ~query ~documents:[ document ] with
  | [ s ] -> s
  | _ -> failwith "Model.rerank"
;;

let last_logits (t : t) (h : A.t) : float array =
  let n = List.nth_exn (A.shape h) 1 in
  let idx = A.of_int_array ~data:[| n - 1 |] ~shape:[ 1 ] ~dtype:Mlx.Dtype.Int32 in
  let last = O.take_array h ~indices:idx ~axis:1 in
  let logits = O.matmul last (O.matrix_transpose (head t)) in
  A.to_float_array (O.astype logits ~dtype:Mlx.Dtype.Float32)
;;

let argmax (v : float array) : int =
  let best = ref 0 in
  for i = 1 to Array.length v - 1 do
    if Float.(v.(i) > v.(!best)) then best := i
  done;
  !best
;;

let sample_token
      (logits : float array)
      ~(temperature : float)
      ~(top_k : int)
      ~(top_p : float)
      ~(rng : Random.State.t)
  : int
  =
  let n = Array.length logits in
  let order = Array.init n ~f:Fn.id in
  Array.sort order ~compare:(fun a b ->
    let c = Float.compare logits.(b) logits.(a) in
    if c <> 0 then c else Int.compare a b);
  let k0 = if top_k > 0 then Int.min top_k n else n in
  let ws =
    Array.init k0 ~f:(fun i ->
      let id = order.(i) in
      Float.exp ((logits.(id) -. logits.(order.(0))) /. temperature))
  in
  let total = Array.fold ws ~init:0.0 ~f:(fun a b -> a +. b) in
  let cut = ref k0 in
  let cum = ref 0.0 in
  for i = 0 to k0 - 1 do
    if !cut = k0
    then (
      cum := !cum +. ws.(i);
      if Float.(!cum >= top_p *. total) then cut := i + 1)
  done;
  let cut = !cut in
  let wsum = Array.fold (Array.sub ws ~pos:0 ~len:cut) ~init:0.0 ~f:(fun a b -> a +. b) in
  let r = Random.State.float rng wsum in
  let acc = ref 0.0 in
  let rec pick i =
    if i >= cut - 1
    then order.(i)
    else (
      acc := !acc +. ws.(i);
      if Float.(!acc > r) then order.(i) else pick (i + 1))
  in
  pick 0
;;

let generate
      ?(max_tokens = 256)
      ?(temperature = 0.0)
      ?(top_k = 20)
      ?(top_p = 0.9)
      ?(seed = 0)
      ?(on_text : (string -> unit) option)
      (t : t)
      (prompt : string)
  : string
  =
  let prompt_ids = Tokenizer.encode ~add_eos:false t.tok prompt in
  if Array.is_empty prompt_ids
  then ""
  else (
    let rng = Random.State.make [| seed |] in
    let cache = T.new_cache t.xf in
    let logits = ref (last_logits t (T.forward_cached t.xf cache [| prompt_ids |])) in
    let gen = ref [] in
    let emitted = ref 0 in
    let count = ref 0 in
    let stop = ref false in
    while (not !stop) && !count < max_tokens do
      let next =
        if Float.(temperature <= 0.0)
        then argmax !logits
        else sample_token !logits ~temperature ~top_k ~top_p ~rng
      in
      if List.exists t.eos ~f:(fun e -> e = next)
      then stop := true
      else (
        gen := next :: !gen;
        incr count;
        let text = Tokenizer.decode t.tok (List.rev !gen) in
        (match on_text with
         | Some f ->
           if String.length text > !emitted
           then (
             f (String.sub text ~pos:!emitted ~len:(String.length text - !emitted));
             emitted := String.length text)
         | None -> ());
        logits := last_logits t (T.forward_cached t.xf cache [| [| next |] |]))
    done;
    Tokenizer.decode t.tok (List.rev !gen))
;;
