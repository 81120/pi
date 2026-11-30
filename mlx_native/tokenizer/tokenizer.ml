open Core

let byte_to_uchar : Stdlib.Uchar.t array =
  let t = Array.init 256 ~f:(fun _ -> Stdlib.Uchar.of_int 0) in
  let n = ref 0 in
  for b = 0 to 255 do
    let cp =
      if (b >= 33 && b <= 126) || (b >= 161 && b <= 172) || (b >= 174 && b <= 255)
      then b
      else (
        incr n;
        256 + !n - 1)
    in
    t.(b) <- Stdlib.Uchar.of_int cp
  done;
  t
;;

let is_letter (u : Stdlib.Uchar.t) : bool =
  match Uucp.Gc.general_category u with
  | `Lu | `Ll | `Lt | `Lm | `Lo -> true
  | _ -> false
;;

let is_number (u : Stdlib.Uchar.t) : bool =
  match Uucp.Gc.general_category u with
  | `Nd | `Nl | `No -> true
  | _ -> false
;;

let is_ws (u : Stdlib.Uchar.t) : bool = Uucp.White.is_white_space u

let is_cr_or_lf (u : Stdlib.Uchar.t) : bool =
  Stdlib.Uchar.equal u (Stdlib.Uchar.of_int 0x0D)
  || Stdlib.Uchar.equal u (Stdlib.Uchar.of_int 0x0A)
;;

let nfc (s : string) : string =
  let buf = Stdlib.Buffer.create (String.length s) in
  let nrm = Uunf.create `NFC in
  let push v =
    let rec loop v =
      match Uunf.add nrm v with
      | `Uchar u ->
        Stdlib.Buffer.add_utf_8_uchar buf u;
        loop `Await
      | `Await | `End -> ()
    in
    loop v
  in
  let n = String.length s in
  let rec loop i =
    if i >= n
    then push `End
    else (
      let dec = Stdlib.String.get_utf_8_uchar s i in
      push (`Uchar (Stdlib.Uchar.utf_decode_uchar dec));
      loop (i + Stdlib.Uchar.utf_decode_length dec))
  in
  loop 0;
  Stdlib.Buffer.contents buf
;;

let pretoken_len (u : Stdlib.Uchar.t array) (i : int) : int =
  let n = Array.length u in
  let is x c = Stdlib.Uchar.equal x (Stdlib.Uchar.of_int c) in
  let lower_ascii (x : Stdlib.Uchar.t) : int =
    let c = Stdlib.Uchar.to_int x in
    if c >= 65 && c <= 90 then c + 32 else if c >= 97 && c <= 122 then c else 0
  in
  let x = u.(i) in
  let contraction () =
    if is x 0x27 && i + 1 < n
    then (
      let c1 = lower_ascii u.(i + 1) in
      let two =
        match c1 with
        | 115 | 116 | 109 | 100 -> true
        | _ -> false
      in
      let three =
        i + 2 < n
        &&
        let c2 = lower_ascii u.(i + 2) in
        match c1, c2 with
        | 114, 101 | 118, 101 | 108, 108 -> true
        | _ -> false
      in
      if two then Some 2 else if three then Some 3 else None)
    else None
  in
  let letters_with_optional_prefix () =
    let has_prefix = (not (is_letter x)) && not (is x 0x0D || is x 0x0A || is_number x) in
    let start = if has_prefix && i + 1 < n then i + 1 else i in
    if ((not has_prefix) && is_letter x) || (has_prefix && is_letter u.(start))
    then (
      let j = ref start in
      while !j < n && is_letter u.(!j) do
        incr j
      done;
      Some (!j - i))
    else None
  in
  let punct_run () =
    let j = if is x 0x20 then i + 1 else i in
    let k = ref j in
    while !k < n && not (is_ws u.(!k) || is_letter u.(!k) || is_number u.(!k)) do
      incr k
    done;
    if !k > j
    then (
      let e = ref !k in
      while !e < n && is_cr_or_lf u.(!e) do
        incr e
      done;
      Some (!e - i))
    else None
  in
  let ws_newline_run () =
    let k = ref i in
    while !k < n && is_ws u.(!k) do
      incr k
    done;
    let last = ref (-1) in
    for m = i to !k - 1 do
      if is_cr_or_lf u.(m) then last := m
    done;
    if !last >= 0 then Some (!last + 1 - i) else None
  in
  let ws_run_end () =
    let k = ref i in
    while !k < n && is_ws u.(!k) do
      incr k
    done;
    !k
  in
  let ws_not_followed_by_nonspace () =
    if not (is_ws x)
    then None
    else (
      let k = ws_run_end () in
      if k >= n then Some (k - i) else if k - i >= 2 then Some (k - 1 - i) else None)
  in
  let ws_run () = if is_ws x then Some (ws_run_end () - i) else None in
  let candidates : int option list =
    [ contraction ()
    ; letters_with_optional_prefix ()
    ; (if is_number x then Some 1 else None)
    ; punct_run ()
    ; ws_newline_run ()
    ; ws_not_followed_by_nonspace ()
    ; ws_run ()
    ]
  in
  let rec first_some = function
    | [] -> None
    | None :: rest -> first_some rest
    | Some len :: _ -> Some len
  in
  match first_some candidates with
  | Some len -> len
  | None -> 1
;;

let decode_uchars (s : string) : Stdlib.Uchar.t array =
  let acc = ref [] in
  let n = String.length s in
  let i = ref 0 in
  while !i < n do
    let dec = Stdlib.String.get_utf_8_uchar s !i in
    acc := Stdlib.Uchar.utf_decode_uchar dec :: !acc;
    i := !i + Stdlib.Uchar.utf_decode_length dec
  done;
  let l = List.rev !acc in
  Array.of_list l
;;

let pretokenize (s : string) : string list =
  let u = decode_uchars s in
  let n = Array.length u in
  let acc = ref [] in
  let i = ref 0 in
  while !i < n do
    let len = pretoken_len u !i in
    let buf = Stdlib.Buffer.create (len * 3) in
    for k = !i to !i + len - 1 do
      Stdlib.Buffer.add_utf_8_uchar buf u.(k)
    done;
    acc := Stdlib.Buffer.contents buf :: !acc;
    i := !i + len
  done;
  List.rev !acc
;;

let byte_level (s : string) : string =
  let buf = Stdlib.Buffer.create (String.length s) in
  String.iter s ~f:(fun c ->
    Stdlib.Buffer.add_utf_8_uchar buf byte_to_uchar.(Char.to_int c));
  Stdlib.Buffer.contents buf
;;

let uchar_to_byte : (int, int) Hashtbl.t =
  let tbl = Hashtbl.create (module Int) in
  Array.iteri byte_to_uchar ~f:(fun b u ->
    Hashtbl.set tbl ~key:(Stdlib.Uchar.to_int u) ~data:b);
  tbl
;;

let byte_level_decode (s : string) : string =
  let buf = Stdlib.Buffer.create (String.length s) in
  let n = String.length s in
  let i = ref 0 in
  while !i < n do
    let dec = Stdlib.String.get_utf_8_uchar s !i in
    let u = Stdlib.Uchar.utf_decode_uchar dec in
    (match Hashtbl.find uchar_to_byte (Stdlib.Uchar.to_int u) with
     | Some b -> Stdlib.Buffer.add_char buf (Char.of_int_exn b)
     | None -> Stdlib.Buffer.add_utf_8_uchar buf u);
    i := !i + Stdlib.Uchar.utf_decode_length dec
  done;
  Stdlib.Buffer.contents buf
;;

let split_uchars (s : string) : string list =
  let acc = ref [] in
  let n = String.length s in
  let i = ref 0 in
  while !i < n do
    let dec = Stdlib.String.get_utf_8_uchar s !i in
    let len = Stdlib.Uchar.utf_decode_length dec in
    acc := String.sub s ~pos:!i ~len :: !acc;
    i := !i + len
  done;
  List.rev !acc
;;

type t =
  { vocab : (string, int) Hashtbl.t
  ; merges : (string, int) Hashtbl.t
  ; added : (string, int) Hashtbl.t
  ; added_sorted : string list
  ; eos_id : int
  ; id_to_token : (int, string) Hashtbl.t
  ; id_to_added : (int, string) Hashtbl.t
  }

let json_member (name : string) (j : Yojson.Safe.t) : Yojson.Safe.t =
  match j with
  | `Assoc l ->
    (match List.Assoc.find l ~equal:String.equal name with
     | Some v -> v
     | None -> `Null)
  | _ -> `Null
;;

let make
      ~(vocab : (string * int) list)
      ~(merges : (string * string) list)
      ~(added : (string * int) list)
      ~(eos_id : int)
  : t
  =
  let vocab_tbl = Hashtbl.create (module String) in
  List.iter vocab ~f:(fun (tok, id) -> Hashtbl.set vocab_tbl ~key:tok ~data:id);
  let merges_tbl = Hashtbl.create (module String) in
  List.iteri merges ~f:(fun rank (a, b) ->
    Hashtbl.set merges_tbl ~key:(String.concat [ a; "\000"; b ]) ~data:rank);
  let added_tbl = Hashtbl.create (module String) in
  List.iter added ~f:(fun (tok, id) -> Hashtbl.set added_tbl ~key:tok ~data:id);
  let id_to_token = Hashtbl.create (module Int) in
  List.iter vocab ~f:(fun (tok, id) -> Hashtbl.set id_to_token ~key:id ~data:tok);
  let id_to_added = Hashtbl.create (module Int) in
  List.iter added ~f:(fun (tok, id) -> Hashtbl.set id_to_added ~key:id ~data:tok);
  let added_sorted =
    List.sort (List.map added ~f:fst) ~compare:(fun a b ->
      Int.compare (String.length b) (String.length a))
  in
  { vocab = vocab_tbl
  ; merges = merges_tbl
  ; added = added_tbl
  ; added_sorted
  ; eos_id
  ; id_to_token
  ; id_to_added
  }
;;

let load ~(path : string) : t =
  let j = Yojson.Safe.from_file path in
  let model = json_member "model" j in
  let vocab =
    match json_member "vocab" model with
    | `Assoc l -> List.map l ~f:(fun (tok, v) -> tok, Yojson.Safe.Util.to_int v)
    | _ -> []
  in
  let merges =
    match json_member "merges" model with
    | `List items ->
      List.filter_map items ~f:(fun item ->
        match item with
        | `List [ `String a; `String b ] -> Some (a, b)
        | `String s ->
          (match String.split ~on:' ' s with
           | [ a; b ] -> Some (a, b)
           | _ -> None)
        | _ -> None)
    | _ -> []
  in
  let added =
    match json_member "added_tokens" j with
    | `List items ->
      List.filter_map items ~f:(fun item ->
        let content = json_member "content" item in
        let id = json_member "id" item in
        match content, id with
        | `String c, `Int i -> Some (c, i)
        | _ -> None)
    | _ -> []
  in
  let eos_id =
    match List.find_map added ~f:(fun (_c, i) -> if i = 151643 then Some i else None) with
    | Some i -> i
    | None -> 151643
  in
  make ~vocab ~merges ~added ~eos_id
;;

let starts_with (text : string) (pos : int) (tok : string) : bool =
  let lt = String.length tok in
  pos + lt <= String.length text
  &&
  let rec go k =
    k >= lt || (Char.equal (String.get text (pos + k)) (String.get tok k) && go (k + 1))
  in
  go 0
;;

let split_added (t : t) (text : string) : (string * bool) list =
  let n = String.length text in
  let chunks = ref [] in
  let buf = Stdlib.Buffer.create 64 in
  let flush () =
    if Stdlib.Buffer.length buf > 0
    then (
      chunks := (Stdlib.Buffer.contents buf, false) :: !chunks;
      Stdlib.Buffer.clear buf)
  in
  let i = ref 0 in
  while !i < n do
    match List.find t.added_sorted ~f:(fun tok -> starts_with text !i tok) with
    | Some tok ->
      flush ();
      chunks := (tok, true) :: !chunks;
      i := !i + String.length tok
    | None ->
      let dec = Stdlib.String.get_utf_8_uchar text !i in
      Stdlib.Buffer.add_utf_8_uchar buf (Stdlib.Uchar.utf_decode_uchar dec);
      i := !i + Stdlib.Uchar.utf_decode_length dec
  done;
  flush ();
  List.rev !chunks
;;

let bpe (t : t) (word : string list) : string list =
  let rec loop (parts : string list) : string list =
    match parts with
    | [] | [ _ ] -> parts
    | _ ->
      let arr = Array.of_list parts in
      let best_rank = ref None in
      let best_i = ref (-1) in
      for i = 0 to Array.length arr - 2 do
        let key = String.concat [ arr.(i); "\000"; arr.(i + 1) ] in
        match Hashtbl.find t.merges key with
        | Some rank ->
          if Option.is_none !best_rank || rank < Option.value_exn !best_rank
          then (
            best_rank := Some rank;
            best_i := i)
        | None -> ()
      done;
      (match !best_rank with
       | None -> parts
       | Some _ ->
         let first = arr.(!best_i) in
         let second = arr.(!best_i + 1) in
         let merged = first ^ second in
         let out = ref [] in
         let k = ref 0 in
         while !k < Array.length arr do
           if
             !k < Array.length arr - 1
             && String.equal arr.(!k) first
             && String.equal arr.(!k + 1) second
           then (
             out := merged :: !out;
             k := !k + 2)
           else (
             out := arr.(!k) :: !out;
             incr k)
         done;
         loop (List.rev !out))
  in
  loop word
;;

let id_of_byte_level_token (t : t) (tok : string) : int option = Hashtbl.find t.vocab tok

let encode_normal (t : t) (s : string) : int list =
  let s = nfc s in
  List.concat_map (pretokenize s) ~f:(fun pretok ->
    let word = byte_level pretok in
    let parts = bpe t (split_uchars word) in
    List.filter_map parts ~f:(fun p ->
      match id_of_byte_level_token t p with
      | Some id -> Some id
      | None -> if String.length p = 1 then id_of_byte_level_token t p else None))
;;

let encode ?(add_eos = true) ?(max_length = Int.max_value) (t : t) (text : string)
  : int array
  =
  let ids =
    List.concat_map (split_added t text) ~f:(fun (chunk, special) ->
      if special
      then [ Option.value_exn (Hashtbl.find t.added chunk) ]
      else encode_normal t chunk)
  in
  let ids = if add_eos then ids @ [ t.eos_id ] else ids in
  let ids = if List.length ids > max_length then List.take ids max_length else ids in
  Array.of_list ids
;;

let decode_token (t : t) (id : int) : string =
  match Hashtbl.find t.id_to_added id with
  | Some c -> c
  | None ->
    (match Hashtbl.find t.id_to_token id with
     | Some tok -> byte_level_decode tok
     | None -> "")
;;

let decode (t : t) (ids : int list) : string =
  String.concat (List.map ids ~f:(fun id -> decode_token t id))
;;
