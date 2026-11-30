open Core

let failures = ref 0

let check (name : string) (ok : bool) : unit =
  if not ok
  then (
    incr failures;
    eprintf "FAIL %s\n%!" name)
;;

let string_list_eq (a : string list) (b : string list) : bool =
  List.equal String.equal a b
;;

let ids_eq (a : int array) (b : int array) : bool = Array.equal Int.equal a b

module T = Tokenizer

let tiny =
  T.make
    ~vocab:[ "a", 0; "b", 1; "c", 2; "ab", 3; "Ġ", 4; "Ġa", 5; "H", 6; "e", 7 ]
    ~merges:[ "a", "b"; "Ġ", "a" ]
    ~added:[ "<|im_start|>", 100; "<|im_end|>", 101 ]
    ~eos_id:101
;;

let () =
  check
    "byte-level mapping"
    (String.equal (T.byte_level " ") "Ġ"
     && String.equal (T.byte_level "\n") "Ċ"
     && String.equal (T.byte_level "ÿ") "Ã¿"
     && String.equal (T.byte_level "€") "âĤ¬"
     && String.equal (T.byte_level "’") "âĢĻ");
  check
    "pretokenize basics"
    (string_list_eq (T.pretokenize "Hello world") [ "Hello"; " world" ]);
  check
    "pretokenize spaces"
    (string_list_eq (T.pretokenize "Hello  world") [ "Hello"; " "; " world" ]);
  check
    "pretokenize leading spaces"
    (string_list_eq (T.pretokenize "  Hello") [ " "; " Hello" ]);
  check "pretokenize contraction" (string_list_eq (T.pretokenize "don't") [ "don"; "'t" ]);
  check
    "pretokenize digits"
    (string_list_eq (T.pretokenize "12345") [ "1"; "2"; "3"; "4"; "5" ]);
  check
    "pretokenize newlines"
    (string_list_eq (T.pretokenize "Hello\n\nworld") [ "Hello"; "\n\n"; "world" ]);
  check
    "pretokenize mixed ws"
    (string_list_eq (T.pretokenize "Hello\n \nworld") [ "Hello"; "\n \n"; "world" ]);
  check
    "pretokenize ws before number"
    (string_list_eq (T.pretokenize "x 5") [ "x"; " "; "5" ]);
  check "pretokenize cjk" (string_list_eq (T.pretokenize "世界") [ "世界" ]);
  check "bpe merges" (ids_eq (T.encode ~add_eos:false tiny "abc") [| 3; 2 |]);
  check "bpe space word" (ids_eq (T.encode ~add_eos:false tiny "a a") [| 0; 5 |]);
  check
    "special token split"
    (ids_eq (T.encode ~add_eos:false tiny "a<|im_start|>b") [| 0; 100; 1 |]);
  check "eos appended" (ids_eq (T.encode tiny "a") [| 0; 101 |]);
  check "eos truncated" (ids_eq (T.encode ~max_length:1 tiny "a") [| 0 |]);
  let precomposed = "\xC3\xA9" in
  check "nfc composes" (String.equal (T.nfc precomposed) precomposed);
  if !failures > 0 then exit 1;
  Printf.printf "tokenizer unit: %s\n" "all OK"
;;
