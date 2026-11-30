open Core
module A = Mlx.Array
module O = Mlx.Ops
module F = Mlx.Fast

type cfg =
  { n_layers : int
  ; hidden : int
  ; n_heads : int
  ; n_kv_heads : int
  ; head_dim : int
  ; intermediate : int
  ; eps : float
  ; rope_theta : float
  ; vocab : int
  ; tied : bool
  ; quant : (int * int) option
  }
[@@deriving sexp_of]

let json_member (name : string) (j : Yojson.Safe.t) : Yojson.Safe.t =
  match j with
  | `Assoc l ->
    (match List.Assoc.find l ~equal:String.equal name with
     | Some v -> v
     | None -> `Null)
  | _ -> `Null
;;

let parse_cfg (path : string) : cfg =
  let j = Yojson.Safe.from_file path in
  let int name = Yojson.Safe.Util.to_int (json_member name j) in
  let num name =
    match json_member name j with
    | `Float f -> f
    | `Int i -> Float.of_int i
    | _ -> 0.0
  in
  let boolean name =
    match json_member name j with
    | `Bool b -> b
    | _ -> false
  in
  { n_layers = int "num_hidden_layers"
  ; hidden = int "hidden_size"
  ; n_heads = int "num_attention_heads"
  ; n_kv_heads = int "num_key_value_heads"
  ; head_dim = int "head_dim"
  ; intermediate = int "intermediate_size"
  ; eps = num "rms_norm_eps"
  ; rope_theta = num "rope_theta"
  ; vocab = int "vocab_size"
  ; tied = boolean "tie_word_embeddings"
  ; quant =
      (match json_member "quantization" j with
       | `Assoc _ as q ->
         (match json_member "group_size" q, json_member "bits" q with
          | `Int gs, `Int b -> Some (gs, b)
          | _ -> None)
       | _ -> None)
  }
;;

type lin =
  { w : A.t
  ; scales : A.t option
  ; biases : A.t option
  ; group_size : int
  ; bits : int
  }

type layer =
  { ln1 : A.t
  ; ln2 : A.t
  ; q_proj : lin
  ; k_proj : lin
  ; v_proj : lin
  ; o_proj : lin
  ; q_norm : A.t
  ; k_norm : A.t
  ; gate_proj : lin
  ; up_proj : lin
  ; down_proj : lin
  }

type t =
  { cfg : cfg
  ; embed : A.t
  ; layers : layer array
  ; norm : A.t
  ; lm_head : A.t option
  }

type cache =
  { kvs : (A.t * A.t) option array
  ; mutable len : int
  }

let new_cache (t : t) : cache = { kvs = Array.create ~len:t.cfg.n_layers None; len = 0 }

let strip_model_prefix (k : string) : string =
  let p = "model." in
  let n = String.length p in
  if String.is_prefix k ~prefix:p
  then String.subo k ~pos:n ~len:(String.length k - n)
  else k
;;

let load_weight_table (dir : string) : (string, A.t) Hashtbl.t =
  let shards =
    Stdlib.Sys.readdir dir
    |> Array.to_list
    |> List.filter ~f:(fun f -> String.is_suffix f ~suffix:".safetensors")
    |> List.sort ~compare:String.compare
  in
  match shards with
  | [] -> failwithf "Transformer.load: no .safetensors file in %s" dir ()
  | _ ->
    let tbl = Hashtbl.create (module String) in
    List.iter shards ~f:(fun shard ->
      let ws = Mlx.Io.load_safetensors (Filename.concat dir shard) in
      List.iter ws ~f:(fun (k, v) -> Hashtbl.set tbl ~key:(strip_model_prefix k) ~data:v));
    tbl
;;

let weight (tbl : (string, A.t) Hashtbl.t) (name : string) : A.t =
  match Hashtbl.find tbl name with
  | Some a -> a
  | None -> failwithf "Transformer.load: missing weight %s" name ()
;;

let quant_parts (cfg : cfg) (tbl : (string, A.t) Hashtbl.t) (base : string)
  : (A.t * A.t) option
  =
  match
    cfg.quant, Hashtbl.find tbl (base ^ ".scales"), Hashtbl.find tbl (base ^ ".biases")
  with
  | Some (gs, bits), Some scales, Some biases when gs > 0 && bits > 0 ->
    Some (scales, biases)
  | _ -> None
;;

let matmul_t (x : A.t) (w : A.t) : A.t = O.matmul x (O.matrix_transpose w)

let load_lin (cfg : cfg) (tbl : (string, A.t) Hashtbl.t) (base : string) : lin =
  let w = weight tbl (base ^ ".weight") in
  match quant_parts cfg tbl base with
  | Some (scales, biases) ->
    let gs, bits = Option.value_exn cfg.quant in
    { w; scales = Some scales; biases = Some biases; group_size = gs; bits }
  | None -> { w; scales = None; biases = None; group_size = 0; bits = 0 }
;;

let load_plain (cfg : cfg) (tbl : (string, A.t) Hashtbl.t) (base : string) : A.t =
  let w = weight tbl (base ^ ".weight") in
  match quant_parts cfg tbl base with
  | Some (scales, biases) ->
    let gs, bits = Option.value_exn cfg.quant in
    O.dequantize w scales biases gs bits
  | None -> w
;;

let lin (x : A.t) (l : lin) : A.t =
  match l.scales, l.biases with
  | Some scales, Some biases -> O.quantized_matmul x l.w scales biases l.group_size l.bits
  | _ -> matmul_t x l.w
;;

let load ~(dir : string) : t =
  let cfg = parse_cfg (Filename.concat dir "config.json") in
  let tbl = load_weight_table dir in
  let layer i : layer =
    let p base = load_lin cfg tbl (sprintf "layers.%d.%s" i base) in
    { ln1 = weight tbl (sprintf "layers.%d.input_layernorm.weight" i)
    ; ln2 = weight tbl (sprintf "layers.%d.post_attention_layernorm.weight" i)
    ; q_proj = p "self_attn.q_proj"
    ; k_proj = p "self_attn.k_proj"
    ; v_proj = p "self_attn.v_proj"
    ; o_proj = p "self_attn.o_proj"
    ; q_norm = weight tbl (sprintf "layers.%d.self_attn.q_norm.weight" i)
    ; k_norm = weight tbl (sprintf "layers.%d.self_attn.k_norm.weight" i)
    ; gate_proj = p "mlp.gate_proj"
    ; up_proj = p "mlp.up_proj"
    ; down_proj = p "mlp.down_proj"
    }
  in
  let lm_head =
    if cfg.tied
    then None
    else (
      match Hashtbl.find tbl "lm_head.weight" with
      | Some _ -> Some (load_plain cfg tbl "lm_head")
      | None -> None)
  in
  { cfg
  ; embed = load_plain cfg tbl "embed_tokens"
  ; layers = Array.init cfg.n_layers ~f:layer
  ; norm = weight tbl "norm.weight"
  ; lm_head
  }
;;

let attention (cfg : cfg) (l : layer) (cache : (cache * int) option) (x : A.t) : A.t =
  let hd = cfg.head_dim in
  let b = List.hd_exn (A.shape x) in
  let n = List.nth_exn (A.shape x) 1 in
  let offset =
    match cache with
    | Some (c, _) -> c.len
    | None -> 0
  in
  let q = lin x l.q_proj in
  let k = lin x l.k_proj in
  let v = lin x l.v_proj in
  let q =
    F.rms_norm
      ~x:(O.reshape q ~shape:[ b; n; cfg.n_heads; hd ])
      ~weight:(Some l.q_norm)
      ~eps:cfg.eps
  in
  let k =
    F.rms_norm
      ~x:(O.reshape k ~shape:[ b; n; cfg.n_kv_heads; hd ])
      ~weight:(Some l.k_norm)
      ~eps:cfg.eps
  in
  let bhld a = O.transpose_axes a ~axes:[ 0; 2; 1; 3 ] in
  let q = bhld q in
  let k = bhld k in
  let v = bhld (O.reshape v ~shape:[ b; n; cfg.n_kv_heads; hd ]) in
  let q =
    F.rope ~x:q ~dims:hd ~traditional:false ~base:cfg.rope_theta ~scale:1.0 ~offset
  in
  let k =
    F.rope ~x:k ~dims:hd ~traditional:false ~base:cfg.rope_theta ~scale:1.0 ~offset
  in
  let k, v =
    match cache with
    | Some (c, i) ->
      let k' =
        match c.kvs.(i) with
        | Some (ck, _) -> O.concatenate [ ck; k ] ~axis:2
        | None -> k
      in
      let v' =
        match c.kvs.(i) with
        | Some (_, cv) -> O.concatenate [ cv; v ] ~axis:2
        | None -> v
      in
      c.kvs.(i) <- Some (k', v');
      k', v'
    | None -> k, v
  in
  let mask_mode = if n > 1 then "causal" else "" in
  let o =
    F.scaled_dot_product_attention
      ~q
      ~k
      ~v
      ~scale:(Float.of_int hd ** -0.5)
      ~mask_mode
      ~mask:None
  in
  let o =
    o
    |> O.transpose_axes ~axes:[ 0; 2; 1; 3 ]
    |> O.reshape ~shape:[ b; n; cfg.n_heads * hd ]
  in
  lin o l.o_proj
;;

let mlp (l : layer) (x : A.t) : A.t =
  let gate = lin x l.gate_proj in
  let up = lin x l.up_proj in
  lin (O.mul (O.silu gate) up) l.down_proj
;;

let block (cfg : cfg) (l : layer) (cache : (cache * int) option) (x : A.t) : A.t =
  let r = attention cfg l cache (F.rms_norm ~x ~weight:(Some l.ln1) ~eps:cfg.eps) in
  let h = O.add x r in
  let m = mlp l (F.rms_norm ~x:h ~weight:(Some l.ln2) ~eps:cfg.eps) in
  O.add h m
;;

let embed_ids (t : t) (ids : int array array) : A.t =
  let b = Array.length ids in
  let n = Array.length ids.(0) in
  let flat = Array.create ~len:(b * n) 0 in
  Array.iteri ids ~f:(fun i row ->
    Array.iteri row ~f:(fun j x -> flat.((i * n) + j) <- x));
  let idx = A.of_int_array ~data:flat ~shape:[ b; n ] ~dtype:Mlx.Dtype.Int32 in
  O.take_array t.embed ~indices:idx ~axis:0
;;

let hidden_states (t : t) (ids : int array array) : A.t =
  let x = embed_ids t ids in
  let x = Array.foldi t.layers ~init:x ~f:(fun _i acc l -> block t.cfg l None acc) in
  F.rms_norm ~x ~weight:(Some t.norm) ~eps:t.cfg.eps
;;

let forward_cached (t : t) (c : cache) (ids : int array array) : A.t =
  let x = embed_ids t ids in
  let n = Array.length ids.(0) in
  let x =
    Array.foldi t.layers ~init:x ~f:(fun i acc l -> block t.cfg l (Some (c, i)) acc)
  in
  c.len <- c.len + n;
  F.rms_norm ~x ~weight:(Some t.norm) ~eps:t.cfg.eps
;;

let embed_weights (t : t) : A.t = t.embed
let lm_head (t : t) : A.t option = t.lm_head
