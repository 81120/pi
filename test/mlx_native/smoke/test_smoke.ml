open Core

let show_floats (conv : float -> string) (a : float array) : string =
  String.concat ~sep:"," (List.map (Array.to_list a) ~f:conv)
;;

let () =
  Mlx.Device.set_default_gpu ();
  Printf.printf "gpu_available=%b\n%!" (Mlx.Device.gpu_available ());
  let a =
    Mlx.Array.of_int_array ~data:[| 1; 2; 3 |] ~shape:[ 3 ] ~dtype:Mlx.Dtype.Int32
  in
  let b =
    Mlx.Array.of_int_array ~data:[| 4; 5; 6 |] ~shape:[ 3 ] ~dtype:Mlx.Dtype.Int32
  in
  let sum_ab = Mlx.Array.to_float_array (Mlx.Ops.add a b) in
  Printf.printf "add=%s\n%!" (show_floats (Printf.sprintf "%g") sum_ab);
  let m =
    Mlx.Array.of_float_array
      ~data:[| 1.; 2.; 3.; 4. |]
      ~shape:[ 2; 2 ]
      ~dtype:Mlx.Dtype.Float32
  in
  let n =
    Mlx.Array.of_float_array
      ~data:[| 5.; 6.; 7.; 8. |]
      ~shape:[ 2; 2 ]
      ~dtype:Mlx.Dtype.Float32
  in
  let mn = Mlx.Array.to_float_array (Mlx.Ops.matmul m n) in
  Printf.printf "matmul=%s\n%!" (show_floats (Printf.sprintf "%g") mn);
  let x =
    Mlx.Array.of_float_array
      ~data:[| 1.; 2.; 3.; 4. |]
      ~shape:[ 4 ]
      ~dtype:Mlx.Dtype.Float32
  in
  let w =
    Mlx.Array.of_float_array
      ~data:[| 1.; 1.; 1.; 1. |]
      ~shape:[ 4 ]
      ~dtype:Mlx.Dtype.Float32
  in
  let rn = Mlx.Array.to_float_array (Mlx.Fast.rms_norm ~x ~weight:(Some w) ~eps:1e-6) in
  Printf.printf "rms_norm=%s\n%!" (show_floats (Printf.sprintf "%.4f") rn);
  let sm = Mlx.Array.to_float_array (Mlx.Ops.softmax x ~axes:None ~precise:false) in
  Printf.printf "softmax=%s\n%!" (show_floats (Printf.sprintf "%.4f") sm);
  let si = Mlx.Array.to_float_array (Mlx.Ops.silu x) in
  Printf.printf "silu=%s\n%!" (show_floats (Printf.sprintf "%.4f") si);
  let pos = Mlx.Ops.arange ~start:0. ~stop:4. ~step:1. ~dtype:Mlx.Dtype.Float32 in
  let inv_freq =
    Mlx.Array.of_float_array ~data:[| 1.0; 0.5 |] ~shape:[ 2 ] ~dtype:Mlx.Dtype.Float32
  in
  let angles = Mlx.Ops.mul (Mlx.Ops.reshape pos ~shape:[ 4; 1 ]) inv_freq in
  let c = Mlx.Array.to_float_array (Mlx.Ops.cos angles) in
  Printf.printf "cos=%s\n%!" (show_floats (Printf.sprintf "%.4f") c);
  let rope_in =
    Mlx.Array.of_float_array
      ~data:[| 1.; 1.; 1.; 1.; 1.; 1.; 1.; 1. |]
      ~shape:[ 1; 1; 2; 4 ]
      ~dtype:Mlx.Dtype.Float32
  in
  let roped =
    Mlx.Array.to_float_array
      (Mlx.Fast.rope
         ~x:rope_in
         ~dims:2
         ~traditional:false
         ~base:10_000.0
         ~scale:1.0
         ~offset:0)
  in
  Printf.printf "rope=%s\n%!" (show_floats (Printf.sprintf "%.4f") roped);
  let rope_ok =
    Float.(
      abs (roped.(0) -. 1.0) < 1e-5
      && abs (roped.(4) -. (cos 1. -. sin 1.)) < 1e-4
      && abs (roped.(5) -. (cos 1. +. sin 1.)) < 1e-4
      && abs (roped.(6) -. 1.0) < 1e-5)
  in
  Printf.printf "rope_ok=%b\n%!" rope_ok;
  let sdpa_mk data =
    Mlx.Array.of_float_array ~data ~shape:[ 1; 1; 2; 2 ] ~dtype:Mlx.Dtype.Float32
  in
  let q = sdpa_mk [| 1.; 0.; 0.; 1. |] in
  let k = sdpa_mk [| 1.; 0.; 0.; 1. |] in
  let v = sdpa_mk [| 1.; 2.; 3.; 4. |] in
  let att =
    Mlx.Array.to_float_array
      (Mlx.Fast.scaled_dot_product_attention
         ~q
         ~k
         ~v
         ~scale:0.5
         ~mask_mode:"causal"
         ~mask:None)
  in
  Printf.printf "sdpa=%s\n%!" (show_floats (Printf.sprintf "%.4f") att);
  let e = Float.exp 0.5 in
  let w0 = 1. /. (1. +. e) in
  let w1 = e /. (1. +. e) in
  let sdpa_ok =
    Float.(
      abs (att.(0) -. 1.0) < 1e-5
      && abs (att.(1) -. 2.0) < 1e-5
      && abs (att.(2) -. ((w0 *. 1.) +. (w1 *. 3.))) < 1e-5
      && abs (att.(3) -. ((w0 *. 2.) +. (w1 *. 4.))) < 1e-5)
  in
  Printf.printf "sdpa_ok=%b\n%!" sdpa_ok;
  let st =
    "/Users/leo/.cache/huggingface/hub/models--Qwen--Qwen3-Embedding-0.6B/snapshots/97b0c614be4d77ee51c0cef4e5f07c00f9eb65b3/model.safetensors"
  in
  let tensors = Mlx.Io.load_safetensors st in
  Printf.printf "tensors=%d\n%!" (List.length tensors);
  let find k =
    match List.Assoc.find tensors ~equal:String.equal k with
    | Some a -> a
    | None -> failwith k
  in
  let shape_str a =
    String.concat ~sep:"x" (List.map (Mlx.Array.shape a) ~f:Int.to_string)
  in
  let emb = find "embed_tokens.weight" in
  Printf.printf
    "embed shape=%s dtype=%s\n%!"
    (shape_str emb)
    (Sexp.to_string_hum ([%sexp_of: Mlx.Dtype.t] (Mlx.Array.dtype emb)));
  let q0 = find "layers.0.self_attn.q_proj.weight" in
  Printf.printf "q_proj shape=%s\n%!" (shape_str q0);
  let qn = find "layers.0.self_attn.q_norm.weight" in
  Printf.printf "q_norm shape=%s\n%!" (shape_str qn);
  let nn = find "norm.weight" in
  Printf.printf "norm shape=%s\n%!" (shape_str nn);
  (match List.Assoc.find tensors ~equal:String.equal "lm_head.weight" with
   | Some _ -> Printf.printf "lm_head present\n%!"
   | None -> Printf.printf "lm_head absent (tied)\n%!");
  let row0 = Mlx.Ops.take_int emb ~index:5 ~axis:0 in
  let row0f = Mlx.Array.to_float_array row0 in
  Printf.printf "embed[5] first=%f len=%d\n%!" row0f.(0) (Array.length row0f)
;;
