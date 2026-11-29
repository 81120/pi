open Core

let esc = '\027'

let ansi_code_length (s : string) ~pos : int =
  let n = String.length s in
  if pos >= n || Char.to_int (String.get s pos) <> 0x1b
  then 0
  else if pos + 1 >= n
  then 0
  else (
    match String.get s (pos + 1) with
    | '[' ->
      let rec loop j =
        if j >= n
        then 0
        else (
          match String.get s j with
          | 'm' | 'G' | 'K' | 'H' | 'J' -> j + 1 - pos
          | _ -> loop (j + 1))
      in
      loop (pos + 2)
    | ']' | '_' ->
      let rec loop j =
        if j >= n
        then 0
        else if Char.to_int (String.get s j) = 0x07
        then j + 1 - pos
        else if
          Char.to_int (String.get s j) = 0x1b
          && j + 1 < n
          && Char.to_int (String.get s (j + 1)) = 0x5c
        then j + 2 - pos
        else loop (j + 1)
      in
      loop (pos + 2)
    | _ -> 0)
;;

let extract_ansi_code (s : string) ~pos : (string * int) option =
  let len = ansi_code_length s ~pos in
  if len > 0 then Some (String.sub s ~pos ~len, len) else None
;;

let extract_ansi_codes (s : string) : string =
  let buf = Buffer.create 16 in
  let n = String.length s in
  let i = ref 0 in
  while !i < n do
    let len = ansi_code_length s ~pos:!i in
    if len > 0
    then (
      Buffer.add_substring buf s ~pos:!i ~len;
      i := !i + len)
    else incr i
  done;
  Buffer.contents buf
;;

let strip_terminal_sequences (s : string) : string =
  if not (String.contains s esc)
  then s
  else (
    let buf = Buffer.create (String.length s) in
    let n = String.length s in
    let i = ref 0 in
    while !i < n do
      let len = ansi_code_length s ~pos:!i in
      if len > 0
      then i := !i + len
      else (
        Buffer.add_char buf (String.get s !i);
        incr i)
    done;
    Buffer.contents buf)
;;

let is_printable_ascii (s : string) : bool =
  let n = String.length s in
  let rec loop i =
    i >= n
    ||
    let c = Char.to_int (String.get s i) in
    if c >= 0x20 && c <= 0x7e then loop (i + 1) else false
  in
  loop 0
;;

let replace_control_characters (s : string) : string =
  let is_control cp = cp <= 0x1f || (cp >= 0x7f && cp <= 0x9f) in
  let buf = Buffer.create (String.length s) in
  let n = String.length s in
  let i = ref 0 in
  let last_space = ref false in
  while !i < n do
    let dec = Stdlib.String.get_utf_8_uchar s !i in
    let len = Stdlib.Uchar.utf_decode_length dec in
    if
      Stdlib.Uchar.utf_decode_is_valid dec
      && is_control (Stdlib.Uchar.to_int (Stdlib.Uchar.utf_decode_uchar dec))
    then (
      if not !last_space
      then (
        Buffer.add_char buf ' ';
        last_space := true))
    else (
      Buffer.add_substring buf s ~pos:!i ~len;
      last_space := false);
    i := !i + len
  done;
  Buffer.contents buf
;;

let utf_8_segments : [< Uuseg.boundary ] -> string -> string list =
  fun boundary s ->
  let segmenter = Uuseg.create boundary in
  let buf = Buffer.create 16 in
  let acc = ref [] in
  let flush_segment () =
    let segment = Buffer.contents buf in
    Buffer.clear buf;
    if not (String.is_empty segment) then acc := segment :: !acc
  in
  let rec add v =
    match Uuseg.add segmenter v with
    | `Uchar u ->
      Stdlib.Buffer.add_utf_8_uchar buf u;
      add `Await
    | `Boundary ->
      flush_segment ();
      add `Await
    | `Await | `End -> ()
  in
  let n = String.length s in
  let rec loop i =
    if i >= n
    then (
      add `End;
      flush_segment ())
    else (
      let dec = Stdlib.String.get_utf_8_uchar s i in
      add (`Uchar (Stdlib.Uchar.utf_decode_uchar dec));
      loop (i + Stdlib.Uchar.utf_decode_length dec))
  in
  loop 0;
  List.rev !acc
;;

let graphemes (s : string) : string list =
  if is_printable_ascii s && String.length s > 0
  then List.init (String.length s) ~f:(fun i -> String.sub s ~pos:i ~len:1)
  else utf_8_segments `Grapheme_cluster s
;;

let words (s : string) : string list = utf_8_segments `Word s

let decode_uchars (s : string) : Uchar.t list =
  let n = String.length s in
  let acc = ref [] in
  let i = ref 0 in
  while !i < n do
    let dec = Stdlib.String.get_utf_8_uchar s !i in
    acc := Stdlib.Uchar.utf_decode_uchar dec :: !acc;
    i := !i + Stdlib.Uchar.utf_decode_length dec
  done;
  List.rev !acc
;;

let codepoint_width (u : Uchar.t) : int =
  match Stdlib.Uchar.to_int u with
  | 0x09 -> 3
  | _ ->
    let w = Uucp.Break.tty_width_hint u in
    if w < 0 then 0 else w
;;

let is_emoji_ish (cp : int) : bool =
  (cp >= 0x1f000 && cp <= 0x1fbff)
  || (cp >= 0x2300 && cp <= 0x23ff)
  || (cp >= 0x2600 && cp <= 0x27bf)
  || (cp >= 0x2b50 && cp <= 0x2b55)
;;

let cluster_width (cluster : string) : int =
  let cps = decode_uchars cluster in
  let total = List.fold cps ~init:0 ~f:(fun acc u -> acc + codepoint_width u) in
  if total = 0
  then 0
  else if
    List.exists cps ~f:(fun u ->
      let cp = Stdlib.Uchar.to_int u in
      cp = 0x200d || cp = 0xfe0f || (cp >= 0x1f1e6 && cp <= 0x1f1ff))
  then 2
  else (
    match cps with
    | first :: _ :: _ when is_emoji_ish (Stdlib.Uchar.to_int first) -> 2
    | _ -> total)
;;

let ascii_visible_width (s : string) : int option =
  let n = String.length s in
  let width = ref 0 in
  let i = ref 0 in
  let ok = ref true in
  while !ok && !i < n do
    let c = Char.to_int (String.get s !i) in
    if c >= 0x20 && c <= 0x7e
    then (
      incr width;
      incr i)
    else if c = 0x09
    then (
      width := !width + 3;
      incr i)
    else if c = 0x1b
    then (
      let len = ansi_code_length s ~pos:!i in
      if len = 0 then ok := false else i := !i + len)
    else ok := false
  done;
  if !ok then Some !width else None
;;

let width_cache : (string, int) Hashtbl.t = Hashtbl.create (module String)

let visible_width (str : string) : int =
  if String.is_empty str
  then 0
  else (
    match ascii_visible_width str with
    | Some w -> w
    | None ->
      (match Hashtbl.find width_cache str with
       | Some w -> w
       | None ->
         let width =
           List.fold
             (graphemes (strip_terminal_sequences str))
             ~init:0
             ~f:(fun acc g -> acc + cluster_width g)
         in
         if Hashtbl.length width_cache >= 512 then Hashtbl.clear width_cache;
         Hashtbl.set width_cache ~key:str ~data:width;
         width))
;;

let is_cjk_uchar (u : Uchar.t) : bool =
  match Uucp.Script.script u with
  | `Hani | `Hira | `Kana | `Hang | `Bopo -> true
  | _ -> false
;;

let cjk_break (s : string) : bool =
  String.length s > 0
  && is_cjk_uchar (Stdlib.Uchar.utf_decode_uchar (Stdlib.String.get_utf_8_uchar s 0))
;;

let is_whitespace_uchar (u : Uchar.t) : bool = Uucp.White.is_white_space u

let is_whitespace_char (s : string) : bool =
  String.length s > 0
  && is_whitespace_uchar
       (Stdlib.Uchar.utf_decode_uchar (Stdlib.String.get_utf_8_uchar s 0))
;;

let is_punctuation_char (s : string) : bool =
  String.length s = 1
  && String.contains "(){}[]<>.,;:'\"!?+-=*/\\|&%^$#@~`" (String.get s 0)
;;

let parse_sgr_int (s : string) : int option =
  if String.is_empty s
  then None
  else (
    let all_digits = ref true in
    String.iter s ~f:(fun c -> if not (Char.is_digit c) then all_digits := false);
    if !all_digits then Int.of_string_opt s else None)
;;

module Ansi_tracker = struct
  type t =
    { mutable bold : bool
    ; mutable dim : bool
    ; mutable italic : bool
    ; mutable underline : bool
    ; mutable blink : bool
    ; mutable inverse : bool
    ; mutable hidden : bool
    ; mutable strikethrough : bool
    ; mutable fg_color : string option
    ; mutable bg_color : string option
    }

  let create () =
    { bold = false
    ; dim = false
    ; italic = false
    ; underline = false
    ; blink = false
    ; inverse = false
    ; hidden = false
    ; strikethrough = false
    ; fg_color = None
    ; bg_color = None
    }
  ;;

  let reset t =
    t.bold <- false;
    t.dim <- false;
    t.italic <- false;
    t.underline <- false;
    t.blink <- false;
    t.inverse <- false;
    t.hidden <- false;
    t.strikethrough <- false;
    t.fg_color <- None;
    t.bg_color <- None
  ;;

  let process (t : t) (ansi_code : string) : unit =
    let n = String.length ansi_code in
    if
      n >= 3
      && Char.to_int (String.get ansi_code 0) = 0x1b
      && Char.to_int (String.get ansi_code 1) = 0x5b
      && Char.to_int (String.get ansi_code (n - 1)) = 0x6d
    then (
      let params = String.sub ansi_code ~pos:2 ~len:(n - 3) in
      if String.is_empty params || String.equal params "0"
      then reset t
      else (
        let arr = Array.of_list (String.split params ~on:';') in
        let alen = Array.length arr in
        let rec loop i =
          if i < alen
          then (
            let advance =
              match parse_sgr_int arr.(i) with
              | Some code when code = 38 || code = 48 ->
                if i + 2 < alen && String.equal arr.(i + 1) "5"
                then (
                  let s = String.concat [ arr.(i); arr.(i + 1); arr.(i + 2) ] ~sep:";" in
                  if code = 38 then t.fg_color <- Some s else t.bg_color <- Some s;
                  3)
                else if i + 4 < alen && String.equal arr.(i + 1) "2"
                then (
                  let s =
                    String.concat
                      [ arr.(i); arr.(i + 1); arr.(i + 2); arr.(i + 3); arr.(i + 4) ]
                      ~sep:";"
                  in
                  if code = 38 then t.fg_color <- Some s else t.bg_color <- Some s;
                  5)
                else 1
              | Some code ->
                let code_str = Int.to_string code in
                (match code with
                 | 0 -> reset t
                 | 1 -> t.bold <- true
                 | 2 -> t.dim <- true
                 | 3 -> t.italic <- true
                 | 4 -> t.underline <- true
                 | 5 -> t.blink <- true
                 | 7 -> t.inverse <- true
                 | 8 -> t.hidden <- true
                 | 9 -> t.strikethrough <- true
                 | 21 -> t.bold <- false
                 | 22 ->
                   t.bold <- false;
                   t.dim <- false
                 | 23 -> t.italic <- false
                 | 24 -> t.underline <- false
                 | 25 -> t.blink <- false
                 | 27 -> t.inverse <- false
                 | 28 -> t.hidden <- false
                 | 29 -> t.strikethrough <- false
                 | 39 -> t.fg_color <- None
                 | 49 -> t.bg_color <- None
                 | c when (c >= 30 && c <= 37) || (c >= 90 && c <= 97) ->
                   t.fg_color <- Some code_str
                 | c when (c >= 40 && c <= 47) || (c >= 100 && c <= 107) ->
                   t.bg_color <- Some code_str
                 | _ -> ());
                1
              | None -> 1
            in
            loop (i + advance))
        in
        loop 0))
  ;;

  let get_active_codes (t : t) : string =
    let codes = ref [] in
    if t.bold then codes := "1" :: !codes;
    if t.dim then codes := "2" :: !codes;
    if t.italic then codes := "3" :: !codes;
    if t.underline then codes := "4" :: !codes;
    if t.blink then codes := "5" :: !codes;
    if t.inverse then codes := "7" :: !codes;
    if t.hidden then codes := "8" :: !codes;
    if t.strikethrough then codes := "9" :: !codes;
    (match t.fg_color with
     | Some c -> codes := c :: !codes
     | None -> ());
    (match t.bg_color with
     | Some c -> codes := c :: !codes
     | None -> ());
    match List.rev !codes with
    | [] -> ""
    | codes -> "\x1b[" ^ String.concat codes ~sep:";" ^ "m"
  ;;

  let get_active_background_code (t : t) : string =
    match t.bg_color with
    | Some c -> "\x1b[" ^ c ^ "m"
    | None -> ""
  ;;

  let has_active_codes (t : t) : bool =
    t.bold
    || t.dim
    || t.italic
    || t.underline
    || t.blink
    || t.inverse
    || t.hidden
    || t.strikethrough
    || Option.is_some t.fg_color
    || Option.is_some t.bg_color
  ;;

  let get_line_end_reset (t : t) : string =
    let buf = Buffer.create 12 in
    if t.underline then Buffer.add_string buf "\x1b[24m";
    if t.strikethrough then Buffer.add_string buf "\x1b[29m";
    Buffer.contents buf
  ;;
end

let update_tracker_from_text (text : string) (tracker : Ansi_tracker.t) : unit =
  let n = String.length text in
  let i = ref 0 in
  while !i < n do
    let len = ansi_code_length text ~pos:!i in
    if len > 0
    then (
      Ansi_tracker.process tracker (String.sub text ~pos:!i ~len);
      i := !i + len)
    else incr i
  done
;;

let split_lines (text : string) : string list =
  let n = String.length text in
  let acc = ref [] in
  let buf = Buffer.create ((n / 2) + 8) in
  let i = ref 0 in
  while !i < n do
    match String.get text !i with
    | '\n' ->
      acc := Buffer.contents buf :: !acc;
      Buffer.clear buf;
      incr i
    | '\r' ->
      acc := Buffer.contents buf :: !acc;
      Buffer.clear buf;
      if !i + 1 < n && Char.to_int (String.get text (!i + 1)) = 0x0a
      then i := !i + 2
      else incr i
    | c ->
      Buffer.add_char buf c;
      incr i
  done;
  acc := Buffer.contents buf :: !acc;
  List.rev !acc
;;

let trim_end (s : string) : string =
  let n = String.length s in
  let is_trailing c =
    let c = Char.to_int c in
    c = 0x20 || (c >= 0x09 && c <= 0x0d)
  in
  let rec find k =
    if k <= 0 then 0 else if is_trailing (String.get s (k - 1)) then find (k - 1) else k
  in
  let k = find n in
  if k = n then s else String.sub s ~pos:0 ~len:k
;;

let is_whitespace_token (token : string) : bool =
  let n = String.length token in
  let i = ref 0 in
  let result = ref true in
  while !result && !i < n do
    let c = Char.to_int (String.get token !i) in
    if c = 0x1b
    then (
      let len = ansi_code_length token ~pos:!i in
      if len = 0 then result := false else i := !i + len)
    else if c = 0x20 || (c >= 0x09 && c <= 0x0d)
    then incr i
    else if c < 0x80
    then result := false
    else (
      let dec = Stdlib.String.get_utf_8_uchar token !i in
      if is_whitespace_uchar (Stdlib.Uchar.utf_decode_uchar dec)
      then i := !i + Stdlib.Uchar.utf_decode_length dec
      else result := false)
  done;
  !result
;;

let split_into_tokens_with_ansi (text : string) : string list =
  let tokens = ref [] in
  let current = Buffer.create 32 in
  let pending_ansi = Buffer.create 16 in
  let current_kind : [ `None | `Space | `Word ] ref = ref `None in
  let flush_current () =
    if Buffer.length current > 0
    then (
      tokens := Buffer.contents current :: !tokens;
      Buffer.clear current;
      current_kind := `None)
  in
  let kind_differs (a : [ `None | `Space | `Word ]) (b : [ `None | `Space | `Word ])
    : bool
    =
    match a, b with
    | `Space, `Word | `Word, `Space -> true
    | _ -> false
  in
  let n = String.length text in
  let i = ref 0 in
  while !i < n do
    let len = ansi_code_length text ~pos:!i in
    if len > 0
    then (
      Buffer.add_substring pending_ansi text ~pos:!i ~len;
      i := !i + len)
    else (
      let end_ = ref !i in
      while !end_ < n && ansi_code_length text ~pos:!end_ = 0 do
        incr end_
      done;
      let chunk = String.sub text ~pos:!i ~len:(!end_ - !i) in
      let ascii = is_printable_ascii chunk in
      let segments =
        if ascii
        then List.init (String.length chunk) ~f:(fun k -> String.sub chunk ~pos:k ~len:1)
        else graphemes chunk
      in
      List.iter segments ~f:(fun segment ->
        let segment_is_space = String.equal segment " " in
        if (not ascii) && (not segment_is_space) && cjk_break segment
        then (
          flush_current ();
          Buffer.add_buffer current pending_ansi;
          Buffer.clear pending_ansi;
          Buffer.add_string current segment;
          tokens := Buffer.contents current :: !tokens;
          Buffer.clear current)
        else (
          let segment_kind : [ `None | `Space | `Word ] =
            if segment_is_space then `Space else `Word
          in
          if Buffer.length current > 0 && kind_differs !current_kind segment_kind
          then flush_current ();
          if Buffer.length pending_ansi > 0
          then (
            Buffer.add_buffer current pending_ansi;
            Buffer.clear pending_ansi);
          current_kind := segment_kind;
          Buffer.add_string current segment));
      i := !end_)
  done;
  if Buffer.length pending_ansi > 0
  then
    if Buffer.length current > 0
    then Buffer.add_buffer current pending_ansi
    else (
      match !tokens with
      | last :: rest -> tokens := (last ^ Buffer.contents pending_ansi) :: rest
      | [] -> Buffer.add_buffer current pending_ansi);
  flush_current ();
  List.rev !tokens
;;

let break_long_word (word : string) (width : int) (tracker : Ansi_tracker.t) : string list
  =
  let lines = ref [] in
  let current = Buffer.create 32 in
  let current_width = ref 0 in
  Buffer.add_string current (Ansi_tracker.get_active_codes tracker);
  let n = String.length word in
  let i = ref 0 in
  while !i < n do
    let len = ansi_code_length word ~pos:!i in
    if len > 0
    then (
      let code = String.sub word ~pos:!i ~len in
      Buffer.add_string current code;
      Ansi_tracker.process tracker code;
      i := !i + len)
    else (
      let end_ = ref !i in
      while !end_ < n && ansi_code_length word ~pos:!end_ = 0 do
        incr end_
      done;
      let portion = String.sub word ~pos:!i ~len:(!end_ - !i) in
      List.iter (graphemes portion) ~f:(fun g ->
        let gw = cluster_width g in
        if !current_width + gw > width
        then (
          let reset = Ansi_tracker.get_line_end_reset tracker in
          if not (String.is_empty reset) then Buffer.add_string current reset;
          lines := Buffer.contents current :: !lines;
          Buffer.clear current;
          Buffer.add_string current (Ansi_tracker.get_active_codes tracker);
          current_width := 0);
        Buffer.add_string current g;
        current_width := !current_width + gw);
      i := !end_)
  done;
  if Buffer.length current > 0 then lines := Buffer.contents current :: !lines;
  match List.rev !lines with
  | [] -> [ "" ]
  | ls -> ls
;;

let wrap_single_line (line : string) (width : int) : string list =
  if String.is_empty line
  then [ "" ]
  else if visible_width line <= width
  then [ line ]
  else (
    let wrapped = ref [] in
    let tracker = Ansi_tracker.create () in
    let tokens = split_into_tokens_with_ansi line in
    let current = Buffer.create 64 in
    let current_len = ref 0 in
    List.iter tokens ~f:(fun token ->
      let token_len = visible_width token in
      let is_ws = is_whitespace_token token in
      if token_len > width && not is_ws
      then (
        if Buffer.length current > 0
        then (
          let trimmed = trim_end (Buffer.contents current) in
          let reset = Ansi_tracker.get_line_end_reset tracker in
          wrapped
          := (if String.is_empty reset then trimmed else trimmed ^ reset) :: !wrapped;
          Buffer.clear current);
        let broken = break_long_word token width tracker in
        let rec push_all = function
          | [] -> ()
          | [ last ] ->
            Buffer.clear current;
            Buffer.add_string current last
          | l :: rest ->
            wrapped := l :: !wrapped;
            push_all rest
        in
        push_all broken;
        current_len := visible_width (Buffer.contents current))
      else (
        let total = !current_len + token_len in
        if total > width && !current_len > 0
        then (
          let line_to_wrap = Buffer.create 64 in
          Buffer.add_string line_to_wrap (trim_end (Buffer.contents current));
          if is_ws
          then (
            Buffer.add_string line_to_wrap (extract_ansi_codes token);
            update_tracker_from_text token tracker);
          let reset = Ansi_tracker.get_line_end_reset tracker in
          if not (String.is_empty reset) then Buffer.add_string line_to_wrap reset;
          wrapped := Buffer.contents line_to_wrap :: !wrapped;
          Buffer.clear current;
          if is_ws
          then (
            Buffer.add_string current (Ansi_tracker.get_active_codes tracker);
            current_len := 0)
          else (
            Buffer.add_string current (Ansi_tracker.get_active_codes tracker);
            Buffer.add_string current token;
            current_len := token_len))
        else if is_ws && total > width
        then Buffer.add_string current (extract_ansi_codes token)
        else (
          Buffer.add_string current token;
          current_len := !current_len + token_len);
        update_tracker_from_text token tracker));
    if Buffer.length current > 0 then wrapped := Buffer.contents current :: !wrapped;
    match List.rev !wrapped with
    | [] -> [ "" ]
    | ls -> List.map ls ~f:trim_end)
;;

let wrap_text_with_ansi (text : string) (width : int) : string list =
  if String.is_empty text
  then [ "" ]
  else (
    let result = ref [] in
    let tracker = Ansi_tracker.create () in
    List.iter (split_lines text) ~f:(fun input_line ->
      let prefix =
        if not (List.is_empty !result) then Ansi_tracker.get_active_codes tracker else ""
      in
      let wrapped = wrap_single_line (prefix ^ input_line) width in
      List.iter wrapped ~f:(fun l -> result := l :: !result);
      update_tracker_from_text input_line tracker);
    match List.rev !result with
    | [] -> [ "" ]
    | ls -> ls)
;;

let truncate_fragment_to_width (text : string) (max_width : int) : string * int =
  if max_width <= 0 || String.is_empty text
  then "", 0
  else if is_printable_ascii text
  then (
    let clipped = String.sub text ~pos:0 ~len:(Int.min (String.length text) max_width) in
    clipped, String.length clipped)
  else (
    let has_ansi = String.contains text esc in
    let has_tabs = String.contains text '\t' in
    if (not has_ansi) && not has_tabs
    then (
      let buf = Buffer.create 16 in
      let width = ref 0 in
      let stop = ref false in
      List.iter (graphemes text) ~f:(fun g ->
        if not !stop
        then (
          let w = cluster_width g in
          if !width + w > max_width
          then stop := true
          else (
            Buffer.add_string buf g;
            width := !width + w)));
      Buffer.contents buf, !width)
    else (
      let result = Buffer.create 16 in
      let pending = Buffer.create 16 in
      let width = ref 0 in
      let n = String.length text in
      let i = ref 0 in
      let stop = ref false in
      while (not !stop) && !i < n do
        let len = ansi_code_length text ~pos:!i in
        if len > 0
        then (
          Buffer.add_substring pending text ~pos:!i ~len;
          i := !i + len)
        else if Char.to_int (String.get text !i) = 0x09
        then (
          if !width + 3 > max_width
          then stop := true
          else (
            Buffer.add_buffer result pending;
            Buffer.clear pending;
            Buffer.add_char result '\t';
            width := !width + 3);
          incr i)
        else (
          let end_ = ref !i in
          while
            !end_ < n
            && Char.to_int (String.get text !end_) <> 0x09
            && ansi_code_length text ~pos:!end_ = 0
          do
            incr end_
          done;
          let portion = String.sub text ~pos:!i ~len:(!end_ - !i) in
          List.iter (graphemes portion) ~f:(fun g ->
            if not !stop
            then (
              let w = cluster_width g in
              if !width + w > max_width
              then stop := true
              else (
                Buffer.add_buffer result pending;
                Buffer.clear pending;
                Buffer.add_string result g;
                width := !width + w)));
          i := !end_)
      done;
      Buffer.contents result, !width))
;;

let finalize_truncated_result
      (prefix : string)
      (prefix_width : int)
      (ellipsis : string)
      (ellipsis_width : int)
      (max_width : int)
      (pad : bool)
  : string
  =
  let reset = "\x1b[0m" in
  let visible = prefix_width + ellipsis_width in
  let result =
    if String.is_empty ellipsis then prefix ^ reset else prefix ^ reset ^ ellipsis ^ reset
  in
  if pad then result ^ String.make (Int.max 0 (max_width - visible)) ' ' else result
;;

let truncate_to_width : ?ellipsis:string -> ?pad:bool -> string -> int -> string =
  fun ?(ellipsis = "...") ?(pad = false) text max_width ->
  if max_width <= 0
  then ""
  else if String.is_empty text
  then if pad then String.make max_width ' ' else ""
  else (
    let ellipsis_width = visible_width ellipsis in
    if ellipsis_width >= max_width
    then (
      let text_width = visible_width text in
      if text_width <= max_width
      then if pad then text ^ String.make (max_width - text_width) ' ' else text
      else (
        let clipped, clipped_width = truncate_fragment_to_width ellipsis max_width in
        if clipped_width = 0
        then if pad then String.make max_width ' ' else ""
        else finalize_truncated_result "" 0 clipped clipped_width max_width pad))
    else if is_printable_ascii text
    then
      if String.length text <= max_width
      then if pad then text ^ String.make (max_width - String.length text) ' ' else text
      else (
        let target = max_width - ellipsis_width in
        finalize_truncated_result
          (String.sub text ~pos:0 ~len:target)
          target
          ellipsis
          ellipsis_width
          max_width
          pad)
    else (
      let target_width = max_width - ellipsis_width in
      let result = Buffer.create 32 in
      let pending_ansi = Buffer.create 16 in
      let visible_so_far = ref 0 in
      let kept_width = ref 0 in
      let keep_contiguous = ref true in
      let overflowed = ref false in
      let exhausted_input = ref false in
      let has_ansi = String.contains text esc in
      let has_tabs = String.contains text '\t' in
      if (not has_ansi) && not has_tabs
      then (
        List.iter (graphemes text) ~f:(fun g ->
          if not !overflowed
          then (
            let w = cluster_width g in
            if !keep_contiguous && !kept_width + w <= target_width
            then (
              Buffer.add_string result g;
              kept_width := !kept_width + w)
            else keep_contiguous := false;
            visible_so_far := !visible_so_far + w;
            if !visible_so_far > max_width then overflowed := true));
        exhausted_input := not !overflowed)
      else (
        let n = String.length text in
        let i = ref 0 in
        let stop = ref false in
        while (not !stop) && !i < n do
          let len = ansi_code_length text ~pos:!i in
          if len > 0
          then (
            Buffer.add_substring pending_ansi text ~pos:!i ~len;
            i := !i + len)
          else if Char.to_int (String.get text !i) = 0x09
          then (
            if !keep_contiguous && !kept_width + 3 <= target_width
            then (
              Buffer.add_buffer result pending_ansi;
              Buffer.clear pending_ansi;
              Buffer.add_char result '\t';
              kept_width := !kept_width + 3)
            else (
              keep_contiguous := false;
              Buffer.clear pending_ansi);
            visible_so_far := !visible_so_far + 3;
            if !visible_so_far > max_width
            then (
              overflowed := true;
              stop := true);
            if not !stop then incr i)
          else (
            let end_ = ref !i in
            while
              !end_ < n
              && Char.to_int (String.get text !end_) <> 0x09
              && ansi_code_length text ~pos:!end_ = 0
            do
              incr end_
            done;
            let portion = String.sub text ~pos:!i ~len:(!end_ - !i) in
            List.iter (graphemes portion) ~f:(fun g ->
              if not !stop
              then (
                let w = cluster_width g in
                if !keep_contiguous && !kept_width + w <= target_width
                then (
                  Buffer.add_buffer result pending_ansi;
                  Buffer.clear pending_ansi;
                  Buffer.add_string result g;
                  kept_width := !kept_width + w)
                else (
                  keep_contiguous := false;
                  Buffer.clear pending_ansi);
                visible_so_far := !visible_so_far + w;
                if !visible_so_far > max_width
                then (
                  overflowed := true;
                  stop := true)));
            if not !stop then i := !end_)
        done;
        exhausted_input := (not !overflowed) && !i >= n);
      if (not !overflowed) && !exhausted_input
      then
        if pad
        then text ^ String.make (Int.max 0 (max_width - !visible_so_far)) ' '
        else text
      else
        finalize_truncated_result
          (Buffer.contents result)
          !kept_width
          ellipsis
          ellipsis_width
          max_width
          pad))
;;

let apply_background_to_line (line : string) (width : int) (bg_fn : string -> string)
  : string
  =
  let visible = visible_width line in
  let padding = Int.max 0 (width - visible) in
  bg_fn (line ^ String.make padding ' ')
;;

let normalize_terminal_output (s : string) : string =
  let buf = Buffer.create (String.length s) in
  let n = String.length s in
  let i = ref 0 in
  while !i < n do
    let len = ansi_code_length s ~pos:!i in
    if len > 0
    then (
      Buffer.add_substring buf s ~pos:!i ~len;
      i := !i + len)
    else (
      let dec = Stdlib.String.get_utf_8_uchar s !i in
      let dl = Stdlib.Uchar.utf_decode_length dec in
      (match Stdlib.Uchar.to_int (Stdlib.Uchar.utf_decode_uchar dec) with
       | 0x0e33 -> Buffer.add_string buf "\u{0E4D}\u{0E32}"
       | 0x0eb3 -> Buffer.add_string buf "\u{0ECD}\u{0EB2}"
       | 0x09 -> Buffer.add_string buf "   "
       | _ -> Buffer.add_substring buf s ~pos:!i ~len:dl);
      i := !i + dl)
  done;
  Buffer.contents buf
;;

let slice_with_width (line : string) (start_col : int) (length : int) ~(strict : bool)
  : string * int
  =
  if length <= 0
  then "", 0
  else (
    let end_col = start_col + length in
    let result = Buffer.create 16 in
    let result_width = ref 0 in
    let current_col = ref 0 in
    let pending_ansi = Buffer.create 16 in
    let n = String.length line in
    let i = ref 0 in
    let stop = ref false in
    while (not !stop) && !i < n do
      let len = ansi_code_length line ~pos:!i in
      if len > 0
      then (
        let code = String.sub line ~pos:!i ~len in
        if !current_col >= start_col && !current_col < end_col
        then (
          Buffer.add_buffer result pending_ansi;
          Buffer.clear pending_ansi;
          Buffer.add_string result code)
        else if !current_col < start_col && not (String.is_prefix code ~prefix:"\x1b_")
        then Buffer.add_string pending_ansi code;
        i := !i + len)
      else (
        let end_ = ref !i in
        while !end_ < n && ansi_code_length line ~pos:!end_ = 0 do
          incr end_
        done;
        let text = String.sub line ~pos:!i ~len:(!end_ - !i) in
        if is_printable_ascii text
        then (
          let from = Int.max 0 (start_col - !current_col) in
          let to_col = Int.min (String.length text) (end_col - !current_col) in
          if to_col > from
          then (
            Buffer.add_buffer result pending_ansi;
            Buffer.clear pending_ansi;
            Buffer.add_substring result text ~pos:from ~len:(to_col - from);
            result_width := !result_width + (to_col - from));
          current_col := !current_col + String.length text;
          i := !end_;
          if !current_col >= end_col then stop := true)
        else (
          List.iter (graphemes text) ~f:(fun g ->
            if not !stop
            then (
              let w = cluster_width g in
              let in_range = !current_col >= start_col && !current_col < end_col in
              let fits = (not strict) || !current_col + w <= end_col in
              if in_range && fits
              then (
                if Buffer.length pending_ansi > 0
                then (
                  Buffer.add_buffer result pending_ansi;
                  Buffer.clear pending_ansi);
                Buffer.add_string result g;
                result_width := !result_width + w);
              current_col := !current_col + w;
              if !current_col >= end_col then stop := true));
          i := !end_;
          if !current_col >= end_col then stop := true))
    done;
    Buffer.contents result, !result_width)
;;

let slice_by_column (line : string) (start_col : int) (length : int) ~(strict : bool)
  : string
  =
  fst (slice_with_width line start_col length ~strict)
;;
