open Core

let esc : string = "\x1b"
let default_sequence_timeout_ms : int = 50
let default_escape_timeout_ms : int = 10
let bracketed_paste_start : string = "\x1b[200~"
let bracketed_paste_end : string = "\x1b[201~"

let is_control_string (data : string) : bool =
  String.is_prefix data ~prefix:"\x1b]"
  || String.is_prefix data ~prefix:"\x1bP"
  || String.is_prefix data ~prefix:"\x1b_"
;;

type sequence_status =
  [ `Complete
  | `Incomplete
  | `Not_escape
  ]

let is_all_digits (s : string) : bool =
  (not (String.is_empty s)) && String.for_all s ~f:Char.is_digit
;;

let is_sgr_mouse_payload (payload : string) : bool =
  let n = String.length payload in
  n >= 2
  && (match String.get payload (n - 1) with
      | 'M' | 'm' -> true
      | _ -> false)
  &&
  let inner = String.sub payload ~pos:1 ~len:(n - 2) in
  let parts = String.split inner ~on:';' in
  List.length parts = 3 && List.for_all parts ~f:is_all_digits
;;

let rec is_complete_sequence (data : string) : sequence_status =
  if not (String.is_prefix data ~prefix:esc)
  then `Not_escape
  else if String.length data = 1
  then `Incomplete
  else (
    match String.get data 1 with
    | '[' ->
      if String.length data >= 3 && Char.equal (String.get data 2) 'M'
      then if String.length data >= 6 then `Complete else `Incomplete
      else is_complete_csi_sequence data
    | ']' -> is_complete_osc_sequence data
    | 'P' | '_' ->
      if String.is_suffix data ~suffix:"\x1b\\" then `Complete else `Incomplete
    | 'O' -> if String.length data >= 3 then `Complete else `Incomplete
    | _ -> `Complete)

and is_complete_csi_sequence (data : string) : sequence_status =
  let n = String.length data in
  if n < 3
  then `Incomplete
  else (
    let last_code = Char.to_int (String.get data (n - 1)) in
    if last_code >= 0x40 && last_code <= 0x7e
    then
      if Char.equal (String.get data 2) '<'
      then (
        let payload = String.sub data ~pos:2 ~len:(n - 2) in
        if is_sgr_mouse_payload payload then `Complete else `Incomplete)
      else `Complete
    else `Incomplete)

and is_complete_osc_sequence (data : string) : sequence_status =
  if String.is_suffix data ~suffix:"\x1b\\" || String.is_suffix data ~suffix:"\x07"
  then `Complete
  else `Incomplete
;;

let extract_complete_sequences (buffer : string) : string list * string =
  let sequences = ref [] in
  let push (s : string) : unit = sequences := s :: !sequences in
  let n = String.length buffer in
  let pos = ref 0 in
  let remainder = ref None in
  while !pos < n && Option.is_none !remainder do
    if not (Char.equal (String.get buffer !pos) '\x1b')
    then (
      let decode = Stdlib.String.get_utf_8_uchar buffer !pos in
      let char_len = Stdlib.Uchar.utf_decode_length decode in
      let char_len = if char_len < 1 then 1 else char_len in
      push (String.sub buffer ~pos:!pos ~len:char_len);
      pos := !pos + char_len)
    else (
      let rem_len = n - !pos in
      let rec scan (seq_end : int) : unit =
        if seq_end > rem_len
        then remainder := Some (String.sub buffer ~pos:!pos ~len:rem_len)
        else (
          let candidate = String.sub buffer ~pos:!pos ~len:seq_end in
          match is_complete_sequence candidate with
          | `Complete ->
            if
              seq_end = 2
              && Char.equal (String.get buffer (!pos + 1)) '\x1b'
              && seq_end < rem_len
              &&
              match String.get buffer (!pos + 2) with
              | '[' | ']' | 'O' | 'P' | '_' -> true
              | _ -> false
            then (
              push esc;
              pos := !pos + 1)
            else (
              push candidate;
              pos := !pos + seq_end)
          | `Incomplete -> scan (seq_end + 1)
          | `Not_escape ->
            push candidate;
            pos := !pos + seq_end)
      in
      scan 1)
  done;
  let rem =
    match !remainder with
    | Some r -> r
    | None -> ""
  in
  List.rev !sequences, rem
;;

let find_substring (s : string) ~(needle : string) ~(from : int) : int option =
  let n = String.length s in
  let m = String.length needle in
  if m = 0
  then Some from
  else (
    let matches_at (i : int) : bool =
      let rec check (j : int) : bool =
        j = m || (Char.equal (String.get s (i + j)) (String.get needle j) && check (j + 1))
      in
      check 0
    in
    let rec loop (i : int) : int option =
      if i + m > n then None else if matches_at i then Some i else loop (i + 1)
    in
    loop from)
;;

type t =
  { mutable buffer : string
  ; mutable paste_mode : bool
  ; mutable paste_buffer : string
  ; on_data : string -> unit
  ; on_paste : string -> unit
  }

let create ~(on_data : string -> unit) ~(on_paste : string -> unit) : t =
  { buffer = ""; paste_mode = false; paste_buffer = ""; on_data; on_paste }
;;

let rec process (t : t) (data : string) : unit =
  let str =
    if String.length data = 1 && Char.to_int (String.get data 0) > 127
    then "\x1b" ^ String.of_char (Char.of_int_exn (Char.to_int (String.get data 0) - 128))
    else data
  in
  if String.is_empty str && String.is_empty t.buffer
  then t.on_data ""
  else (
    t.buffer <- t.buffer ^ str;
    if t.paste_mode
    then (
      t.paste_buffer <- t.paste_buffer ^ t.buffer;
      t.buffer <- "";
      finish_paste t)
    else (
      match find_substring t.buffer ~needle:bracketed_paste_start ~from:0 with
      | Some start_index ->
        if start_index > 0
        then (
          let before_paste = String.sub t.buffer ~pos:0 ~len:start_index in
          let sequences, _ = extract_complete_sequences before_paste in
          List.iter sequences ~f:t.on_data);
        let after = start_index + String.length bracketed_paste_start in
        t.buffer <- String.sub t.buffer ~pos:after ~len:(String.length t.buffer - after);
        t.paste_mode <- true;
        t.paste_buffer <- t.buffer;
        t.buffer <- "";
        finish_paste t
      | None ->
        let sequences, remainder = extract_complete_sequences t.buffer in
        t.buffer <- remainder;
        List.iter sequences ~f:t.on_data))

and finish_paste (t : t) : unit =
  match find_substring t.paste_buffer ~needle:bracketed_paste_end ~from:0 with
  | Some end_index ->
    let end_len = String.length bracketed_paste_end in
    let pasted = String.sub t.paste_buffer ~pos:0 ~len:end_index in
    let remaining =
      String.sub
        t.paste_buffer
        ~pos:(end_index + end_len)
        ~len:(String.length t.paste_buffer - end_index - end_len)
    in
    t.paste_mode <- false;
    t.paste_buffer <- "";
    t.on_paste pasted;
    if not (String.is_empty remaining) then process t remaining
  | None -> ()
;;

let flush (t : t) : unit =
  if String.is_empty t.buffer
  then ()
  else (
    let flushed = t.buffer in
    t.buffer <- "";
    if String.length flushed > 2 && is_control_string flushed
    then (
      t.on_data (String.sub flushed ~pos:0 ~len:2);
      process t (String.sub flushed ~pos:2 ~len:(String.length flushed - 2)))
    else t.on_data flushed)
;;

type pending_kind =
  [ `None
  | `Escape
  | `Sequence
  ]

let pending (t : t) : pending_kind =
  if String.is_empty t.buffer
  then `None
  else if String.equal t.buffer esc
  then `Escape
  else `Sequence
;;

let has_pending (t : t) : bool = not (String.is_empty t.buffer)
let is_pending_escape (t : t) : bool = String.equal t.buffer esc

let clear (t : t) : unit =
  t.buffer <- "";
  t.paste_mode <- false;
  t.paste_buffer <- ""
;;

let get_buffer (t : t) : string = t.buffer
