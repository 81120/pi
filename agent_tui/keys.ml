open Core

let kitty_protocol_active : bool = false
let mod_shift : int = 1
let mod_alt : int = 2
let mod_ctrl : int = 4
let mod_super : int = 8
let lock_mask : int = 64 + 128
let cp_escape : int = 27
let cp_tab : int = 9
let cp_enter : int = 13
let cp_space : int = 32
let cp_backspace : int = 127
let cp_kp_enter : int = 57414
let cp_up : int = -1
let cp_down : int = -2
let cp_right : int = -3
let cp_left : int = -4
let cp_delete : int = -10
let cp_insert : int = -11
let cp_page_up : int = -12
let cp_page_down : int = -13
let cp_home : int = -14
let cp_end : int = -15
let cp_f1 : int = -21
let cp_f2 : int = -22
let cp_f3 : int = -23
let cp_f4 : int = -24
let cp_f5 : int = -25
let cp_f6 : int = -26
let cp_f7 : int = -27
let cp_f8 : int = -28
let cp_f9 : int = -29
let cp_f10 : int = -30
let cp_f11 : int = -31
let cp_f12 : int = -32
let symbol_keys : string = "`-=\\[];',./!@#$%^&*()_+|~{}:<>?"
let shifted_symbol_keys : string = "~!@#$%^&*()_+|{}:<>?"

let lowercase_ascii (s : string) : string =
  String.map s ~f:(fun c ->
    match c with
    | 'A' .. 'Z' -> Char.of_int_exn (Char.to_int c + 32)
    | c -> c)
;;

let is_lowercase_letter (c : char) : bool =
  match c with
  | 'a' .. 'z' -> true
  | _ -> false
;;

let normalize_shifted_letter_identity_codepoint (codepoint : int) (modifier : int) : int =
  let effective_modifier = modifier land lnot lock_mask in
  if effective_modifier land mod_shift <> 0 && codepoint >= 65 && codepoint <= 90
  then codepoint + 32
  else codepoint
;;

type shifted_symbol =
  { ss_codepoint : int
  ; ss_modifier : int
  }

let get_logical_shifted_symbol_candidate
      (codepoint : int)
      (modifier : int)
      (allowed_symbols : string)
  : shifted_symbol option
  =
  if modifier land mod_shift = 0
  then None
  else if codepoint < 0 || codepoint > 255
  then None
  else if String.contains allowed_symbols (Char.of_int_exn codepoint)
  then Some { ss_codepoint = codepoint; ss_modifier = modifier land lnot mod_shift }
  else None
;;

let raw_ctrl_char (key : string) : string option =
  match String.get key 0 with
  | ('a' .. 'z' | '[' | '\\' | ']' | '_') as c ->
    Some (String.of_char (Char.of_int_exn (Char.to_int c land 0x1f)))
  | '-' -> Some (String.of_char (Char.of_int_exn 31))
  | _ -> None
;;

let is_windows_terminal_session () : bool =
  match Sys.getenv "WT_SESSION" with
  | Some _ ->
    (match Sys.getenv "SSH_CONNECTION", Sys.getenv "SSH_CLIENT", Sys.getenv "SSH_TTY" with
     | None, None, None -> true
     | _ -> false)
  | None -> false
;;

let matches_raw_backspace (data : string) (expected_modifier : int) : bool =
  if String.equal data "\x7f"
  then expected_modifier = 0
  else if String.equal data "\x08"
  then
    if is_windows_terminal_session ()
    then expected_modifier = mod_ctrl
    else expected_modifier = 0
  else false
;;

let legacy_key_sequences (key : string) : string list =
  match key with
  | "up" -> [ "\x1b[A"; "\x1bOA" ]
  | "down" -> [ "\x1b[B"; "\x1bOB" ]
  | "right" -> [ "\x1b[C"; "\x1bOC" ]
  | "left" -> [ "\x1b[D"; "\x1bOD" ]
  | "home" -> [ "\x1b[H"; "\x1bOH"; "\x1b[1~"; "\x1b[7~" ]
  | "end" -> [ "\x1b[F"; "\x1bOF"; "\x1b[4~"; "\x1b[8~" ]
  | "insert" -> [ "\x1b[2~" ]
  | "delete" -> [ "\x1b[3~" ]
  | "pageUp" -> [ "\x1b[5~"; "\x1b[[5~" ]
  | "pageDown" -> [ "\x1b[6~"; "\x1b[[6~" ]
  | "clear" -> [ "\x1b[E"; "\x1bOE" ]
  | "f1" -> [ "\x1bOP"; "\x1b[11~"; "\x1b[[A" ]
  | "f2" -> [ "\x1bOQ"; "\x1b[12~"; "\x1b[[B" ]
  | "f3" -> [ "\x1bOR"; "\x1b[13~"; "\x1b[[C" ]
  | "f4" -> [ "\x1bOS"; "\x1b[14~"; "\x1b[[D" ]
  | "f5" -> [ "\x1b[15~"; "\x1b[[E" ]
  | "f6" -> [ "\x1b[17~" ]
  | "f7" -> [ "\x1b[18~" ]
  | "f8" -> [ "\x1b[19~" ]
  | "f9" -> [ "\x1b[20~" ]
  | "f10" -> [ "\x1b[21~" ]
  | "f11" -> [ "\x1b[23~" ]
  | "f12" -> [ "\x1b[24~" ]
  | _ -> []
;;

let legacy_shift_sequences (key : string) : string list =
  match key with
  | "up" -> [ "\x1b[a" ]
  | "down" -> [ "\x1b[b" ]
  | "right" -> [ "\x1b[c" ]
  | "left" -> [ "\x1b[d" ]
  | "clear" -> [ "\x1b[e" ]
  | "insert" -> [ "\x1b[2$" ]
  | "delete" -> [ "\x1b[3$" ]
  | "pageUp" -> [ "\x1b[5$" ]
  | "pageDown" -> [ "\x1b[6$" ]
  | "home" -> [ "\x1b[7$" ]
  | "end" -> [ "\x1b[8$" ]
  | _ -> []
;;

let legacy_ctrl_sequences (key : string) : string list =
  match key with
  | "up" -> [ "\x1bOa" ]
  | "down" -> [ "\x1bOb" ]
  | "right" -> [ "\x1bOc" ]
  | "left" -> [ "\x1bOd" ]
  | "clear" -> [ "\x1bOe" ]
  | "insert" -> [ "\x1b[2^" ]
  | "delete" -> [ "\x1b[3^" ]
  | "pageUp" -> [ "\x1b[5^" ]
  | "pageDown" -> [ "\x1b[6^" ]
  | "home" -> [ "\x1b[7^" ]
  | "end" -> [ "\x1b[8^" ]
  | _ -> []
;;

let matches_legacy_sequence (data : string) (sequences : string list) : bool =
  List.exists sequences ~f:(String.equal data)
;;

let matches_legacy_modifier_sequence (data : string) (key : string) (modifier : int)
  : bool
  =
  if modifier = mod_shift
  then matches_legacy_sequence data (legacy_shift_sequences key)
  else if modifier = mod_ctrl
  then matches_legacy_sequence data (legacy_ctrl_sequences key)
  else false
;;

let legacy_sequence_key_ids : (string * string) list =
  [ "\x1bOA", "up"
  ; "\x1bOB", "down"
  ; "\x1bOC", "right"
  ; "\x1bOD", "left"
  ; "\x1bOH", "home"
  ; "\x1bOF", "end"
  ; "\x1b[E", "clear"
  ; "\x1bOE", "clear"
  ; "\x1bOe", "ctrl+clear"
  ; "\x1b[e", "shift+clear"
  ; "\x1b[2~", "insert"
  ; "\x1b[2$", "shift+insert"
  ; "\x1b[2^", "ctrl+insert"
  ; "\x1b[3$", "shift+delete"
  ; "\x1b[3^", "ctrl+delete"
  ; "\x1b[[5~", "pageUp"
  ; "\x1b[[6~", "pageDown"
  ; "\x1b[a", "shift+up"
  ; "\x1b[b", "shift+down"
  ; "\x1b[c", "shift+right"
  ; "\x1b[d", "shift+left"
  ; "\x1bOa", "ctrl+up"
  ; "\x1bOb", "ctrl+down"
  ; "\x1bOc", "ctrl+right"
  ; "\x1bOd", "ctrl+left"
  ; "\x1b[5$", "shift+pageUp"
  ; "\x1b[6$", "shift+pageDown"
  ; "\x1b[7$", "shift+home"
  ; "\x1b[8$", "shift+end"
  ; "\x1b[5^", "ctrl+pageUp"
  ; "\x1b[6^", "ctrl+pageDown"
  ; "\x1b[7^", "ctrl+home"
  ; "\x1b[8^", "ctrl+end"
  ; "\x1bOP", "f1"
  ; "\x1bOQ", "f2"
  ; "\x1bOR", "f3"
  ; "\x1bOS", "f4"
  ; "\x1b[11~", "f1"
  ; "\x1b[12~", "f2"
  ; "\x1b[13~", "f3"
  ; "\x1b[14~", "f4"
  ; "\x1b[[A", "f1"
  ; "\x1b[[B", "f2"
  ; "\x1b[[C", "f3"
  ; "\x1b[[D", "f4"
  ; "\x1b[[E", "f5"
  ; "\x1b[15~", "f5"
  ; "\x1b[17~", "f6"
  ; "\x1b[18~", "f7"
  ; "\x1b[19~", "f8"
  ; "\x1b[20~", "f9"
  ; "\x1b[21~", "f10"
  ; "\x1b[23~", "f11"
  ; "\x1b[24~", "f12"
  ; "\x1bb", "alt+left"
  ; "\x1bf", "alt+right"
  ; "\x1bp", "alt+up"
  ; "\x1bn", "alt+down"
  ]
;;

let lookup_legacy_sequence_key_id (data : string) : string option =
  let rec loop (entries : (string * string) list) : string option =
    match entries with
    | [] -> None
    | (seq, key_id) :: rest -> if String.equal seq data then Some key_id else loop rest
  in
  loop legacy_sequence_key_ids
;;

type csi_mod_sequence =
  { codepoint : int
  ; modifier : int
  }

let parse_digit_run (s : string) (pos : int ref) : int option =
  let start = !pos in
  let value = ref 0 in
  let continue_ = ref true in
  while
    !continue_
    && !pos < String.length s
    &&
    match String.get s !pos with
    | '0' .. '9' -> true
    | _ -> false
  do
    (match String.get s !pos with
     | '0' .. '9' as c -> value := (!value * 10) + (Char.to_int c - 48)
     | _ -> continue_ := false);
    incr pos
  done;
  if !pos = start then None else Some !value
;;

let functional_codepoint_of_num (n : int) : int option =
  match n with
  | 2 -> Some cp_insert
  | 3 -> Some cp_delete
  | 5 -> Some cp_page_up
  | 6 -> Some cp_page_down
  | 7 -> Some cp_home
  | 8 -> Some cp_end
  | 11 -> Some cp_f1
  | 12 -> Some cp_f2
  | 13 -> Some cp_f3
  | 14 -> Some cp_f4
  | 15 -> Some cp_f5
  | 17 -> Some cp_f6
  | 18 -> Some cp_f7
  | 19 -> Some cp_f8
  | 20 -> Some cp_f9
  | 21 -> Some cp_f10
  | 23 -> Some cp_f11
  | 24 -> Some cp_f12
  | _ -> None
;;

let parse_1_semi_form (data : string) : csi_mod_sequence option =
  if not (String.is_prefix data ~prefix:"\x1b[1;")
  then None
  else (
    let n = String.length data in
    let pos = ref 4 in
    let finalize (mod_value : int) : csi_mod_sequence option =
      if !pos <> n - 1
      then None
      else (
        match String.get data (n - 1) with
        | 'A' -> Some { codepoint = cp_up; modifier = mod_value - 1 }
        | 'B' -> Some { codepoint = cp_down; modifier = mod_value - 1 }
        | 'C' -> Some { codepoint = cp_right; modifier = mod_value - 1 }
        | 'D' -> Some { codepoint = cp_left; modifier = mod_value - 1 }
        | 'H' -> Some { codepoint = cp_home; modifier = mod_value - 1 }
        | 'F' -> Some { codepoint = cp_end; modifier = mod_value - 1 }
        | _ -> None)
    in
    match parse_digit_run data pos with
    | None -> None
    | Some mod_value ->
      if !pos < n && Char.equal (String.get data !pos) ':'
      then (
        incr pos;
        match parse_digit_run data pos with
        | Some _ -> finalize mod_value
        | None -> None)
      else finalize mod_value)
;;

let parse_functional_form (data : string) : csi_mod_sequence option =
  let n = String.length data in
  if
    n < 6
    || (not (String.is_prefix data ~prefix:"\x1b["))
    || not (Char.equal (String.get data (n - 1)) '~')
  then None
  else (
    let pos = ref 2 in
    let parse_component (sep : char) : int option option =
      if !pos < n - 1 && Char.equal (String.get data !pos) sep
      then (
        incr pos;
        match parse_digit_run data pos with
        | Some v -> Some (Some v)
        | None -> Some None)
      else None
    in
    match parse_digit_run data pos with
    | None -> None
    | Some key_num ->
      let semi_opt = parse_component ';' in
      let colon_opt = parse_component ':' in
      let malformed =
        match semi_opt, colon_opt with
        | Some None, _ | _, Some None -> true
        | _ -> false
      in
      if malformed || !pos <> n - 1
      then None
      else (
        let mod_value =
          match semi_opt with
          | Some (Some v) -> v
          | _ -> 1
        in
        match functional_codepoint_of_num key_num with
        | Some cp -> Some { codepoint = cp; modifier = mod_value - 1 }
        | None -> None))
;;

let parse_fkey_form (data : string) : csi_mod_sequence option =
  let n = String.length data in
  if n < 3 || not (String.is_prefix data ~prefix:"\x1b[")
  then None
  else (
    match String.get data (n - 1) with
    | ('P' | 'Q' | 'S') as final_char ->
      let cp =
        match final_char with
        | 'P' -> cp_f1
        | 'Q' -> cp_f2
        | _ -> cp_f4
      in
      if n = 3
      then Some { codepoint = cp; modifier = 0 }
      else (
        let pos = ref 2 in
        let finalize (mod_value : int) : csi_mod_sequence option =
          if !pos <> n - 1
          then None
          else Some { codepoint = cp; modifier = mod_value - 1 }
        in
        if not (String.is_prefix (String.sub data ~pos:2 ~len:(n - 3)) ~prefix:"1;")
        then None
        else (
          pos := 4;
          match parse_digit_run data pos with
          | None -> None
          | Some mod_value ->
            if !pos < n && Char.equal (String.get data !pos) ':'
            then (
              incr pos;
              match parse_digit_run data pos with
              | Some _ -> finalize mod_value
              | None -> None)
            else finalize mod_value))
    | _ -> None)
;;

let parse_csi_modifier_sequence (data : string) : csi_mod_sequence option =
  match parse_1_semi_form data with
  | Some seq -> Some seq
  | None ->
    (match parse_functional_form data with
     | Some seq -> Some seq
     | None -> parse_fkey_form data)
;;

let parse_modify_other_keys_sequence (data : string) : csi_mod_sequence option =
  let n = String.length data in
  if
    n < 6
    || (not (String.is_prefix data ~prefix:"\x1b[27;"))
    || not (Char.equal (String.get data (n - 1)) '~')
  then None
  else (
    let body = String.sub data ~pos:5 ~len:(n - 6) in
    match String.split body ~on:';' with
    | [ mod_part; code_part ] ->
      (match Utils.parse_sgr_int mod_part, Utils.parse_sgr_int code_part with
       | Some mod_value, Some codepoint -> Some { codepoint; modifier = mod_value - 1 }
       | _ -> None)
    | _ -> None)
;;

let matches_csi_sequence
      (data : string)
      (expected_codepoint : int)
      (expected_modifier : int)
  : bool
  =
  match parse_csi_modifier_sequence data with
  | None -> false
  | Some parsed ->
    let actual_mod = parsed.modifier land lnot lock_mask in
    let expected_mod = expected_modifier land lnot lock_mask in
    let normalized_cp =
      normalize_shifted_letter_identity_codepoint parsed.codepoint parsed.modifier
    in
    let normalized_expected =
      normalize_shifted_letter_identity_codepoint expected_codepoint expected_modifier
    in
    actual_mod = expected_mod && normalized_cp = normalized_expected
;;

let matches_modify_other_keys
      (data : string)
      (expected_keycode : int)
      (expected_modifier : int)
  : bool
  =
  match parse_modify_other_keys_sequence data with
  | Some parsed ->
    parsed.codepoint = expected_keycode && parsed.modifier = expected_modifier
  | None -> false
;;

let matches_printable_modify_other_keys
      (data : string)
      (expected_keycode : int)
      (expected_modifier : int)
  : bool
  =
  match parse_modify_other_keys_sequence data with
  | None -> false
  | Some parsed ->
    let physical_match =
      parsed.modifier = expected_modifier
      && normalize_shifted_letter_identity_codepoint parsed.codepoint parsed.modifier
         = normalize_shifted_letter_identity_codepoint expected_keycode expected_modifier
    in
    if physical_match
    then true
    else (
      match
        get_logical_shifted_symbol_candidate
          parsed.codepoint
          parsed.modifier
          shifted_symbol_keys
      with
      | Some cand ->
        cand.ss_modifier = expected_modifier && cand.ss_codepoint = expected_keycode
      | None -> false)
;;

let format_key_name_with_modifiers (key_name : string) (modifier : int) : string option =
  let effective_mod = modifier land lnot lock_mask in
  let supported_modifier_mask = mod_shift lor mod_ctrl lor mod_alt lor mod_super in
  if effective_mod land lnot supported_modifier_mask <> 0
  then None
  else (
    let mods = Buffer.create 16 in
    if effective_mod land mod_shift <> 0 then Buffer.add_string mods "shift+";
    if effective_mod land mod_ctrl <> 0 then Buffer.add_string mods "ctrl+";
    if effective_mod land mod_alt <> 0 then Buffer.add_string mods "alt+";
    if effective_mod land mod_super <> 0 then Buffer.add_string mods "super+";
    Buffer.add_string mods key_name;
    Some (Buffer.contents mods))
;;

type parsed_key_id =
  { pk_key : string
  ; pk_ctrl : bool
  ; pk_shift : bool
  ; pk_alt : bool
  ; pk_super : bool
  }

let parse_key_id (key_id : string) : parsed_key_id option =
  let rec strip (key : string) (ctrl : bool) (shift : bool) (alt : bool) (sup : bool)
    : parsed_key_id option
    =
    if String.is_prefix key ~prefix:"shift+"
    then
      if shift
      then None
      else strip (String.drop_prefix key (String.length "shift+")) ctrl true alt sup
    else if String.is_prefix key ~prefix:"alt+"
    then
      if alt
      then None
      else strip (String.drop_prefix key (String.length "alt+")) ctrl shift true sup
    else if String.is_prefix key ~prefix:"ctrl+"
    then
      if ctrl
      then None
      else strip (String.drop_prefix key (String.length "ctrl+")) true shift alt sup
    else if String.is_prefix key ~prefix:"super+"
    then
      if sup
      then None
      else strip (String.drop_prefix key (String.length "super+")) ctrl shift alt true
    else if String.is_empty key
    then None
    else if String.contains key '+' && not (String.equal key "+")
    then None
    else
      Some
        { pk_key = key; pk_ctrl = ctrl; pk_shift = shift; pk_alt = alt; pk_super = sup }
  in
  strip (lowercase_ascii key_id) false false false false
;;

let functional_codepoint_of_key (key : string) : int =
  match key with
  | "f1" -> cp_f1
  | "f2" -> cp_f2
  | "f3" -> cp_f3
  | "f4" -> cp_f4
  | "f5" -> cp_f5
  | "f6" -> cp_f6
  | "f7" -> cp_f7
  | "f8" -> cp_f8
  | "f9" -> cp_f9
  | "f10" -> cp_f10
  | "f11" -> cp_f11
  | "f12" -> cp_f12
  | _ -> 0
;;

let matches_single_char (data : string) (key : string) (modifier : int) : bool =
  let c = String.get key 0 in
  let codepoint = Char.to_int c in
  let raw_ctrl = raw_ctrl_char key in
  let is_letter = is_lowercase_letter c in
  let is_digit = Char.is_digit c in
  let is_symbol = String.contains symbol_keys c in
  let csi_or_printable (mod_bits : int) : bool =
    matches_csi_sequence data codepoint mod_bits
    || matches_printable_modify_other_keys data codepoint mod_bits
  in
  let ctrl_alt_legacy : bool =
    if modifier = mod_ctrl + mod_alt && not kitty_protocol_active
    then (
      match raw_ctrl with
      | Some rc -> String.equal data ("\x1b" ^ rc)
      | None -> false)
    else false
  in
  if ctrl_alt_legacy
  then true
  else if
    modifier = mod_alt
    && (not kitty_protocol_active)
    && (is_letter || is_digit || is_symbol)
    && String.equal data ("\x1b" ^ key)
  then true
  else if modifier = mod_ctrl
  then (
    match raw_ctrl with
    | Some rc when String.equal data rc -> true
    | _ -> csi_or_printable mod_ctrl)
  else if modifier = mod_shift + mod_ctrl
  then csi_or_printable (mod_shift + mod_ctrl)
  else if modifier = mod_shift
  then
    if is_letter && String.equal data (String.of_char (Char.of_int_exn (codepoint - 32)))
    then true
    else csi_or_printable mod_shift
  else if modifier <> 0
  then csi_or_printable modifier
  else String.equal data key || csi_or_printable 0
;;

let matches_key (data : string) (key_id : string) : bool =
  match parse_key_id key_id with
  | None -> false
  | Some { pk_key = key; pk_ctrl; pk_shift; pk_alt; pk_super = sup } ->
    let modifier = ref 0 in
    if pk_shift then modifier := !modifier lor mod_shift;
    if pk_alt then modifier := !modifier lor mod_alt;
    if pk_ctrl then modifier := !modifier lor mod_ctrl;
    if sup then modifier := !modifier lor mod_super;
    let modifier = !modifier in
    (match key with
     | "escape" | "esc" ->
       modifier = 0
       && (String.equal data "\x1b"
           || matches_csi_sequence data cp_escape 0
           || matches_modify_other_keys data cp_escape 0)
     | "space" ->
       if (not kitty_protocol_active) && modifier = mod_ctrl && String.equal data "\x00"
       then true
       else if
         (not kitty_protocol_active) && modifier = mod_alt && String.equal data "\x1b "
       then true
       else if modifier = 0
       then
         String.equal data " "
         || matches_csi_sequence data cp_space 0
         || matches_modify_other_keys data cp_space 0
       else
         matches_csi_sequence data cp_space modifier
         || matches_modify_other_keys data cp_space modifier
     | "tab" ->
       if modifier = mod_shift
       then
         String.equal data "\x1b[Z"
         || matches_csi_sequence data cp_tab mod_shift
         || matches_modify_other_keys data cp_tab mod_shift
       else if modifier = 0
       then String.equal data "\t" || matches_csi_sequence data cp_tab 0
       else
         matches_csi_sequence data cp_tab modifier
         || matches_modify_other_keys data cp_tab modifier
     | "enter" | "return" ->
       if modifier = mod_shift
       then
         matches_csi_sequence data cp_enter mod_shift
         || matches_csi_sequence data cp_kp_enter mod_shift
         || matches_modify_other_keys data cp_enter mod_shift
         || (kitty_protocol_active
             && (String.equal data "\x1b\r" || String.equal data "\n"))
       else if modifier = mod_alt
       then
         matches_csi_sequence data cp_enter mod_alt
         || matches_csi_sequence data cp_kp_enter mod_alt
         || matches_modify_other_keys data cp_enter mod_alt
         || ((not kitty_protocol_active) && String.equal data "\x1b\r")
       else if modifier = 0
       then
         String.equal data "\r"
         || ((not kitty_protocol_active) && String.equal data "\n")
         || String.equal data "\x1bOM"
         || matches_csi_sequence data cp_enter 0
         || matches_csi_sequence data cp_kp_enter 0
       else
         matches_csi_sequence data cp_enter modifier
         || matches_csi_sequence data cp_kp_enter modifier
         || matches_modify_other_keys data cp_enter modifier
     | "backspace" ->
       if modifier = mod_alt
       then
         String.equal data "\x1b\x7f"
         || String.equal data "\x1b\b"
         || matches_csi_sequence data cp_backspace mod_alt
         || matches_modify_other_keys data cp_backspace mod_alt
       else if modifier = mod_ctrl
       then
         matches_raw_backspace data mod_ctrl
         || matches_csi_sequence data cp_backspace mod_ctrl
         || matches_modify_other_keys data cp_backspace mod_ctrl
       else if modifier = 0
       then
         matches_raw_backspace data 0
         || matches_csi_sequence data cp_backspace 0
         || matches_modify_other_keys data cp_backspace 0
       else
         matches_csi_sequence data cp_backspace modifier
         || matches_modify_other_keys data cp_backspace modifier
     | "insert" ->
       if modifier = 0
       then
         matches_legacy_sequence data (legacy_key_sequences "insert")
         || matches_csi_sequence data cp_insert 0
       else
         matches_legacy_modifier_sequence data "insert" modifier
         || matches_csi_sequence data cp_insert modifier
     | "delete" ->
       if modifier = 0
       then
         matches_legacy_sequence data (legacy_key_sequences "delete")
         || matches_csi_sequence data cp_delete 0
       else
         matches_legacy_modifier_sequence data "delete" modifier
         || matches_csi_sequence data cp_delete modifier
     | "clear" ->
       if modifier = 0
       then matches_legacy_sequence data (legacy_key_sequences "clear")
       else matches_legacy_modifier_sequence data "clear" modifier
     | "home" ->
       if modifier = 0
       then
         matches_legacy_sequence data (legacy_key_sequences "home")
         || matches_csi_sequence data cp_home 0
       else
         matches_legacy_modifier_sequence data "home" modifier
         || matches_csi_sequence data cp_home modifier
     | "end" ->
       if modifier = 0
       then
         matches_legacy_sequence data (legacy_key_sequences "end")
         || matches_csi_sequence data cp_end 0
       else
         matches_legacy_modifier_sequence data "end" modifier
         || matches_csi_sequence data cp_end modifier
     | "pageup" ->
       if modifier = 0
       then
         matches_legacy_sequence data (legacy_key_sequences "pageUp")
         || matches_csi_sequence data cp_page_up 0
       else
         matches_legacy_modifier_sequence data "pageUp" modifier
         || matches_csi_sequence data cp_page_up modifier
     | "pagedown" ->
       if modifier = 0
       then
         matches_legacy_sequence data (legacy_key_sequences "pageDown")
         || matches_csi_sequence data cp_page_down 0
       else
         matches_legacy_modifier_sequence data "pageDown" modifier
         || matches_csi_sequence data cp_page_down modifier
     | "up" ->
       if modifier = mod_alt
       then String.equal data "\x1bp" || matches_csi_sequence data cp_up mod_alt
       else if modifier = 0
       then
         matches_legacy_sequence data (legacy_key_sequences "up")
         || matches_csi_sequence data cp_up 0
       else
         matches_legacy_modifier_sequence data "up" modifier
         || matches_csi_sequence data cp_up modifier
     | "down" ->
       if modifier = mod_alt
       then String.equal data "\x1bn" || matches_csi_sequence data cp_down mod_alt
       else if modifier = 0
       then
         matches_legacy_sequence data (legacy_key_sequences "down")
         || matches_csi_sequence data cp_down 0
       else
         matches_legacy_modifier_sequence data "down" modifier
         || matches_csi_sequence data cp_down modifier
     | "left" ->
       if modifier = mod_alt
       then
         String.equal data "\x1b[1;3D"
         || ((not kitty_protocol_active) && String.equal data "\x1bB")
         || String.equal data "\x1bb"
         || matches_csi_sequence data cp_left mod_alt
       else if modifier = mod_ctrl
       then
         String.equal data "\x1b[1;5D"
         || matches_legacy_modifier_sequence data "left" mod_ctrl
         || matches_csi_sequence data cp_left mod_ctrl
       else if modifier = 0
       then
         matches_legacy_sequence data (legacy_key_sequences "left")
         || matches_csi_sequence data cp_left 0
       else
         matches_legacy_modifier_sequence data "left" modifier
         || matches_csi_sequence data cp_left modifier
     | "right" ->
       if modifier = mod_alt
       then
         String.equal data "\x1b[1;3C"
         || ((not kitty_protocol_active) && String.equal data "\x1bF")
         || String.equal data "\x1bf"
         || matches_csi_sequence data cp_right mod_alt
       else if modifier = mod_ctrl
       then
         String.equal data "\x1b[1;5C"
         || matches_legacy_modifier_sequence data "right" mod_ctrl
         || matches_csi_sequence data cp_right mod_ctrl
       else if modifier = 0
       then
         matches_legacy_sequence data (legacy_key_sequences "right")
         || matches_csi_sequence data cp_right 0
       else
         matches_legacy_modifier_sequence data "right" modifier
         || matches_csi_sequence data cp_right modifier
     | "f1"
     | "f2"
     | "f3"
     | "f4"
     | "f5"
     | "f6"
     | "f7"
     | "f8"
     | "f9"
     | "f10"
     | "f11"
     | "f12" ->
       if modifier = 0 && matches_legacy_sequence data (legacy_key_sequences key)
       then true
       else matches_csi_sequence data (functional_codepoint_of_key key) modifier
     | key ->
       String.length key = 1
       && (let c = String.get key 0 in
           is_lowercase_letter c || Char.is_digit c || String.contains symbol_keys c)
       && matches_single_char data key modifier)
;;

let format_parsed_key (codepoint : int) (modifier : int) : string option =
  let identity_cp = normalize_shifted_letter_identity_codepoint codepoint modifier in
  let is_known_symbol =
    identity_cp >= 0
    && identity_cp <= 255
    && String.contains symbol_keys (Char.of_int_exn identity_cp)
  in
  let key_name =
    if identity_cp = cp_escape
    then Some "escape"
    else if identity_cp = cp_tab
    then Some "tab"
    else if identity_cp = cp_enter || identity_cp = cp_kp_enter
    then Some "enter"
    else if identity_cp = cp_space
    then Some "space"
    else if identity_cp = cp_backspace
    then Some "backspace"
    else if identity_cp = cp_delete
    then Some "delete"
    else if identity_cp = cp_insert
    then Some "insert"
    else if identity_cp = cp_home
    then Some "home"
    else if identity_cp = cp_end
    then Some "end"
    else if identity_cp = cp_page_up
    then Some "pageUp"
    else if identity_cp = cp_page_down
    then Some "pageDown"
    else if identity_cp <= cp_f1 && identity_cp >= cp_f12
    then Some ("f" ^ Int.to_string (cp_f1 - identity_cp + 1))
    else if identity_cp = cp_up
    then Some "up"
    else if identity_cp = cp_down
    then Some "down"
    else if identity_cp = cp_left
    then Some "left"
    else if identity_cp = cp_right
    then Some "right"
    else if identity_cp >= 48 && identity_cp <= 57
    then Some (String.of_char (Char.of_int_exn identity_cp))
    else if identity_cp >= 97 && identity_cp <= 122
    then Some (String.of_char (Char.of_int_exn identity_cp))
    else if is_known_symbol
    then Some (String.of_char (Char.of_int_exn identity_cp))
    else None
  in
  match key_name with
  | None -> None
  | Some name -> format_key_name_with_modifiers name modifier
;;

let encode_utf_8 (codepoint : int) : string option =
  if codepoint < 0 || codepoint > 0x10FFFF
  then None
  else if codepoint >= 0xD800 && codepoint <= 0xDFFF
  then None
  else (
    let buf = Buffer.create 4 in
    if codepoint < 0x80
    then Buffer.add_char buf (Char.of_int_exn codepoint)
    else if codepoint < 0x800
    then (
      Buffer.add_char buf (Char.of_int_exn (0xC0 lor (codepoint lsr 6)));
      Buffer.add_char buf (Char.of_int_exn (0x80 lor (codepoint land 0x3F))))
    else if codepoint < 0x10000
    then (
      Buffer.add_char buf (Char.of_int_exn (0xE0 lor (codepoint lsr 12)));
      Buffer.add_char buf (Char.of_int_exn (0x80 lor ((codepoint lsr 6) land 0x3F)));
      Buffer.add_char buf (Char.of_int_exn (0x80 lor (codepoint land 0x3F))))
    else (
      Buffer.add_char buf (Char.of_int_exn (0xF0 lor (codepoint lsr 18)));
      Buffer.add_char buf (Char.of_int_exn (0x80 lor ((codepoint lsr 12) land 0x3F)));
      Buffer.add_char buf (Char.of_int_exn (0x80 lor ((codepoint lsr 6) land 0x3F)));
      Buffer.add_char buf (Char.of_int_exn (0x80 lor (codepoint land 0x3F))));
    Some (Buffer.contents buf))
;;

let parse_key (data : string) : string option =
  match parse_csi_modifier_sequence data with
  | Some seq -> format_parsed_key seq.codepoint seq.modifier
  | None ->
    (match parse_modify_other_keys_sequence data with
     | Some seq ->
       (match
          get_logical_shifted_symbol_candidate
            seq.codepoint
            seq.modifier
            shifted_symbol_keys
        with
        | Some cand -> format_parsed_key cand.ss_codepoint cand.ss_modifier
        | None -> format_parsed_key seq.codepoint seq.modifier)
     | None ->
       if kitty_protocol_active && (String.equal data "\x1b\r" || String.equal data "\n")
       then Some "shift+enter"
       else (
         match lookup_legacy_sequence_key_id data with
         | Some key_id -> Some key_id
         | None ->
           if String.equal data "\x1b"
           then Some "escape"
           else if String.equal data "\x1c"
           then Some "ctrl+\\"
           else if String.equal data "\x1d"
           then Some "ctrl+]"
           else if String.equal data "\x1f"
           then Some "ctrl+-"
           else if String.equal data "\x1b\x1b"
           then Some "ctrl+alt+["
           else if String.equal data "\x1b\x1c"
           then Some "ctrl+alt+\\"
           else if String.equal data "\x1b\x1d"
           then Some "ctrl+alt+]"
           else if String.equal data "\x1b\x1f"
           then Some "ctrl+alt+-"
           else if String.equal data "\t"
           then Some "tab"
           else if
             String.equal data "\r"
             || ((not kitty_protocol_active) && String.equal data "\n")
             || String.equal data "\x1bOM"
           then Some "enter"
           else if String.equal data "\x00"
           then Some "ctrl+space"
           else if String.equal data " "
           then Some "space"
           else if String.equal data "\x7f"
           then Some "backspace"
           else if String.equal data "\x08"
           then
             Some
               (if is_windows_terminal_session () then "ctrl+backspace" else "backspace")
           else if String.equal data "\x1b[Z"
           then Some "shift+tab"
           else if (not kitty_protocol_active) && String.equal data "\x1b\r"
           then Some "alt+enter"
           else if (not kitty_protocol_active) && String.equal data "\x1b "
           then Some "alt+space"
           else if String.equal data "\x1b\x7f" || String.equal data "\x1b\b"
           then Some "alt+backspace"
           else if (not kitty_protocol_active) && String.equal data "\x1bB"
           then Some "alt+left"
           else if (not kitty_protocol_active) && String.equal data "\x1bF"
           then Some "alt+right"
           else if
             (not kitty_protocol_active)
             && String.length data = 2
             && Char.equal (String.get data 0) '\x1b'
           then (
             let code = Char.to_int (String.get data 1) in
             if code >= 1 && code <= 26
             then Some ("ctrl+alt+" ^ String.of_char (Char.of_int_exn (code + 96)))
             else if
               (code >= 97 && code <= 122)
               || (code >= 48 && code <= 57)
               || String.contains symbol_keys (Char.of_int_exn code)
             then Some ("alt+" ^ String.of_char (Char.of_int_exn code))
             else None)
           else if String.equal data "\x1b[A"
           then Some "up"
           else if String.equal data "\x1b[B"
           then Some "down"
           else if String.equal data "\x1b[C"
           then Some "right"
           else if String.equal data "\x1b[D"
           then Some "left"
           else if String.equal data "\x1b[H" || String.equal data "\x1bOH"
           then Some "home"
           else if String.equal data "\x1b[F" || String.equal data "\x1bOF"
           then Some "end"
           else if String.equal data "\x1b[3~"
           then Some "delete"
           else if String.equal data "\x1b[5~"
           then Some "pageUp"
           else if String.equal data "\x1b[6~"
           then Some "pageDown"
           else if String.length data = 1
           then (
             let code = Char.to_int (String.get data 0) in
             if code >= 1 && code <= 26
             then Some ("ctrl+" ^ String.of_char (Char.of_int_exn (code + 96)))
             else if code >= 32 && code <= 126
             then Some data
             else None)
           else None))
;;

let decode_printable_key (data : string) : string option =
  match parse_modify_other_keys_sequence data with
  | None -> None
  | Some parsed ->
    let modifier = parsed.modifier land lnot lock_mask in
    if modifier land lnot mod_shift <> 0
    then None
    else if parsed.codepoint < 32
    then None
    else encode_utf_8 parsed.codepoint
;;
