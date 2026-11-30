open Core

let tokenizer_path =
  "/Users/leo/.cache/huggingface/hub/models--Qwen--Qwen3-Embedding-0.6B/snapshots/97b0c614be4d77ee51c0cef4e5f07c00f9eb65b3/tokenizer.json"
;;

let ids_of_json (j : Yojson.Safe.t) : int list =
  match j with
  | `List l ->
    List.map l ~f:(function
      | `Int i -> i
      | _ -> failwith "bad reference ids")
  | _ -> failwith "bad reference ids"
;;

let ref_path =
  if Stdlib.Sys.file_exists "reference.json"
  then "reference.json"
  else "test/tokenizer/reference.json"
;;

let () =
  if not (Stdlib.Sys.file_exists tokenizer_path)
  then Printf.printf "SKIP: %s not found\n%!" tokenizer_path
  else
    let module T = Tokenizer in
    let tok = T.load ~path:tokenizer_path in
    let cases =
      match Yojson.Safe.from_file ref_path with
      | `Assoc l -> l
      | _ -> failwith "bad reference file"
    in
    let total = List.length cases in
    let failed = ref 0 in
    let rt_failed = ref 0 in
    List.iter cases ~f:(fun (text, json_ids) ->
      let expected = ids_of_json json_ids in
      let actual = Array.to_list (T.encode tok text) in
      if not (List.equal Int.equal actual expected)
      then (
        incr failed;
        Printf.printf
          "MISMATCH %S\n  expected: [%s]\n  actual:   [%s]\n%!"
          text
          (String.concat ~sep:";" (List.map expected ~f:Int.to_string))
          (String.concat ~sep:";" (List.map actual ~f:Int.to_string)));
      let rt = T.decode tok (Array.to_list (T.encode ~add_eos:false tok text)) in
      if not (String.equal rt (T.nfc text))
      then (
        incr rt_failed;
        Printf.printf "ROUNDTRIP MISMATCH %S -> %S\n%!" text rt));
    if !failed > 0
    then (
      Printf.printf "tokenizer reference: FAILED %d/%d\n%!" !failed total;
      Stdlib.exit 1)
    else Printf.printf "tokenizer reference: %d/%d OK\n%!" total total;
    if !rt_failed > 0
    then (
      Printf.printf "tokenizer round-trip: FAILED %d/%d\n%!" !rt_failed total;
      Stdlib.exit 1)
    else Printf.printf "tokenizer round-trip: %d/%d OK\n%!" total total
;;
