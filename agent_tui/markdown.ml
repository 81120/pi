open Core

let reset : string = "\x1b[0m"
let bold_style : string = "\x1b[1m"
let italic_style : string = "\x1b[3m"
let code_span_style : string = "\x1b[90m"
let heading_style : string = "\x1b[1;97m"
let quote_prefix_style : string = "\x1b[90m"
let hr_style : string = "\x1b[90m"
let code_bg : string = "\x1b[48;5;236m"

let style_inline (text : string) : string =
  let n = String.length text in
  let buf = Buffer.create (n * 2) in
  let i = ref 0 in
  let push_span (style : string) (content : string) : unit =
    Buffer.add_string buf style;
    Buffer.add_string buf content;
    Buffer.add_string buf reset
  in
  while !i < n do
    let c = text.[!i] in
    if Char.equal c '`'
    then (
      match Tui.find_sub text "`" (!i + 1) with
      | Some close ->
        push_span code_span_style (String.sub text ~pos:(!i + 1) ~len:(close - !i - 1));
        i := close + 1
      | None ->
        Buffer.add_char buf c;
        incr i)
    else if Char.equal c '*'
    then
      if !i + 1 < n && Char.equal text.[!i + 1] '*'
      then (
        match Tui.find_sub text "**" (!i + 2) with
        | Some close ->
          push_span bold_style (String.sub text ~pos:(!i + 2) ~len:(close - !i - 2));
          i := close + 2
        | None ->
          Buffer.add_string buf "**";
          i := !i + 2)
      else (
        match Tui.find_sub text "*" (!i + 1) with
        | Some close ->
          push_span italic_style (String.sub text ~pos:(!i + 1) ~len:(close - !i - 1));
          i := close + 1
        | None ->
          Buffer.add_char buf c;
          incr i)
    else if Char.equal c '['
    then (
      match Tui.find_sub text "](" (!i + 1) with
      | Some mid ->
        (match Tui.find_sub text ")" (mid + 2) with
         | Some close ->
           Buffer.add_string buf (String.sub text ~pos:(!i + 1) ~len:(mid - !i - 1));
           i := close + 1
         | None ->
           Buffer.add_char buf c;
           incr i)
      | None ->
        Buffer.add_char buf c;
        incr i)
    else (
      Buffer.add_char buf c;
      incr i)
  done;
  Buffer.contents buf
;;

type alignment =
  | Align_left
  | Align_center
  | Align_right

type block =
  | Paragraph of string
  | Heading of int * string
  | Code of string
  | UItem of int * string
  | OItem of int * int * string
  | Quote of string
  | Hr
  | Table of
      { header : string list
      ; alignments : alignment list
      ; rows : string list list
      }

let leading_whitespace (line : string) : int =
  let n = String.length line in
  let rec go i =
    if i < n && (Char.equal line.[i] ' ' || Char.equal line.[i] '\t')
    then go (i + 1)
    else i
  in
  go 0
;;

let count_leading_hashes (line : string) : int =
  let n = String.length line in
  let rec go i = if i < n && Char.equal line.[i] '#' then go (i + 1) else i in
  go 0
;;

let is_hr (line : string) : bool =
  let stripped = String.strip line in
  String.length stripped >= 3
  && String.for_all stripped ~f:(fun c ->
    Char.equal c '-' || Char.equal c '_' || Char.equal c '*')
;;

let split_table_row (line : string) : string list =
  let stripped = String.strip line in
  let stripped =
    Option.value (String.chop_prefix stripped ~prefix:"|") ~default:stripped
  in
  let stripped =
    Option.value (String.chop_suffix stripped ~suffix:"|") ~default:stripped
  in
  let cells = ref [] in
  let buf = Buffer.create 16 in
  let in_code = ref false in
  let escaped = ref false in
  String.iter stripped ~f:(fun c ->
    if !escaped
    then (
      Buffer.add_char buf c;
      escaped := false)
    else if Char.equal c '\\'
    then escaped := true
    else if Char.equal c '`'
    then (
      in_code := not !in_code;
      Buffer.add_char buf c)
    else if Char.equal c '|' && not !in_code
    then (
      cells := String.strip (Buffer.contents buf) :: !cells;
      Buffer.clear buf)
    else Buffer.add_char buf c);
  cells := String.strip (Buffer.contents buf) :: !cells;
  List.rev !cells
;;

let is_table_delimiter_row (line : string) : bool =
  let cells = split_table_row line in
  (not (List.is_empty cells))
  && List.for_all cells ~f:(fun cell ->
    let cell = Option.value (String.chop_prefix cell ~prefix:":") ~default:cell in
    let cell = Option.value (String.chop_suffix cell ~suffix:":") ~default:cell in
    String.length cell >= 1 && String.for_all cell ~f:(fun c -> Char.equal c '-'))
;;

let alignment_of_cell (cell : string) : alignment =
  let left = String.is_prefix cell ~prefix:":" in
  let right = String.is_suffix cell ~suffix:":" in
  if left && right then Align_center else if right then Align_right else Align_left
;;

let table_column_count (line : string) : int = List.length (split_table_row line)

let is_table_start (lines : string array) (index : int) : bool =
  if index + 1 >= Array.length lines
  then false
  else (
    let header = lines.(index) in
    let delimiter = lines.(index + 1) in
    String.contains header '|'
    && is_table_delimiter_row delimiter
    && Int.equal (table_column_count header) (table_column_count delimiter))
;;

let parse_ordered_item (s : string) : (int * string) option =
  let n = String.length s in
  let rec digits i = if i < n && Char.is_digit s.[i] then digits (i + 1) else i in
  let end_of_digits = digits 0 in
  if end_of_digits = 0 || end_of_digits + 1 >= n
  then None
  else if not (Char.equal s.[end_of_digits] '.')
  then None
  else if not (Char.equal s.[end_of_digits + 1] ' ')
  then None
  else (
    let rec accumulate_number i acc =
      if i < end_of_digits
      then accumulate_number (i + 1) ((acc * 10) + (Char.to_int s.[i] - Char.to_int '0'))
      else acc
    in
    Some (accumulate_number 0 0, String.drop_prefix s (end_of_digits + 2)))
;;

let parse_blocks (text : string) : block list =
  let lines = Array.of_list (String.split_on_chars text ~on:[ '\n' ]) in
  let count = Array.length lines in
  let blocks = ref [] in
  let paragraph = ref [] in
  let flush_paragraph () =
    if not (List.is_empty !paragraph)
    then (
      blocks := Paragraph (String.concat (List.rev !paragraph) ~sep:" ") :: !blocks;
      paragraph := [])
  in
  let in_code = ref false in
  let code_lines = ref [] in
  let flush_code () =
    blocks := Code (String.concat (List.rev !code_lines) ~sep:"\n") :: !blocks;
    code_lines := []
  in
  let i = ref 0 in
  while !i < count do
    let line = lines.(!i) in
    let next = ref (!i + 1) in
    if !in_code
    then
      if String.is_prefix line ~prefix:"```"
      then (
        flush_code ();
        in_code := false)
      else code_lines := line :: !code_lines
    else if String.is_prefix line ~prefix:"```"
    then (
      flush_paragraph ();
      in_code := true)
    else if String.is_empty (String.strip line)
    then flush_paragraph ()
    else if is_table_start lines !i
    then (
      flush_paragraph ();
      let header = split_table_row line in
      let alignments = List.map (split_table_row lines.(!i + 1)) ~f:alignment_of_cell in
      let rows = ref [] in
      let j = ref (!i + 2) in
      while
        !j < count
        && (not (String.is_empty (String.strip lines.(!j))))
        && String.contains lines.(!j) '|'
      do
        rows := split_table_row lines.(!j) :: !rows;
        incr j
      done;
      blocks := Table { header; alignments; rows = List.rev !rows } :: !blocks;
      next := !j)
    else if is_hr line
    then (
      flush_paragraph ();
      blocks := Hr :: !blocks)
    else (
      let ws = leading_whitespace line in
      let stripped = String.strip line in
      let level = count_leading_hashes stripped in
      if
        level > 0
        && level <= 4
        && level < String.length stripped
        && Char.equal stripped.[level] ' '
      then (
        flush_paragraph ();
        blocks
        := Heading (level, String.strip (String.drop_prefix stripped level)) :: !blocks)
      else if String.is_prefix stripped ~prefix:"> "
      then (
        flush_paragraph ();
        blocks := Quote (String.drop_prefix stripped 2) :: !blocks)
      else if
        String.is_prefix stripped ~prefix:"- "
        || (String.is_prefix stripped ~prefix:"* "
            && Option.is_none (parse_ordered_item stripped)
            && not (is_hr line))
      then (
        flush_paragraph ();
        blocks := UItem (ws / 2, String.drop_prefix stripped 2) :: !blocks)
      else (
        match parse_ordered_item stripped with
        | Some (number, content) ->
          flush_paragraph ();
          blocks := OItem (ws / 2, number, content) :: !blocks
        | None -> paragraph := line :: !paragraph));
    i := !next
  done;
  if !in_code then flush_code ();
  flush_paragraph ();
  List.rev !blocks
;;

let table_border (s : string) : string = Theme.blue s

let pad_cell ~(width : int) ~(align : alignment) (text : string) : string =
  let text =
    if Utils.visible_width text <= width
    then text
    else Utils.truncate_to_width ~ellipsis:"…" text width
  in
  let padding = Int.max 0 (width - Utils.visible_width text) in
  match align with
  | Align_left -> text ^ String.make padding ' '
  | Align_right -> String.make padding ' ' ^ text
  | Align_center ->
    let left = padding / 2 in
    String.make left ' ' ^ text ^ String.make (padding - left) ' '
;;

let render_table
      (width : int)
      (header : string list)
      (alignments : alignment list)
      (rows : string list list)
  : string list
  =
  let ncols =
    List.fold (header :: rows) ~init:0 ~f:(fun acc row -> Int.max acc (List.length row))
  in
  if ncols = 0
  then []
  else (
    let normalize cells =
      List.init ncols ~f:(fun i -> Option.value (List.nth cells i) ~default:"")
    in
    let header =
      List.map (normalize header) ~f:(fun cell -> Theme.bold (style_inline cell))
    in
    let rows = List.map rows ~f:(fun row -> List.map (normalize row) ~f:style_inline) in
    let alignments =
      Array.init ncols ~f:(fun i ->
        Option.value (List.nth alignments i) ~default:Align_left)
    in
    let overhead = (3 * ncols) + 1 in
    if width < overhead + ncols
    then (
      let separator = Theme.dim (Tui.repeat "─" (Int.max 1 width)) in
      let render_plain_row cells =
        Utils.wrap_text_with_ansi (String.concat cells ~sep:" | ") width
      in
      render_plain_row header
      @ [ separator ]
      @ List.concat_map rows ~f:(fun row -> render_plain_row row @ [ separator ]))
    else (
      let widths = Array.create ~len:ncols 1 in
      let consider cells =
        List.iteri cells ~f:(fun i cell ->
          widths.(i) <- Int.max widths.(i) (Utils.visible_width cell))
      in
      consider header;
      List.iter rows ~f:consider;
      let available = width - overhead in
      let total () = Array.fold widths ~init:0 ~f:(fun acc w -> acc + w) in
      let rec shrink () =
        if total () > available
        then (
          let widest = ref (-1) in
          let widest_width = ref 1 in
          Array.iteri widths ~f:(fun i w ->
            if w > !widest_width
            then (
              widest := i;
              widest_width := w));
          match !widest with
          | -1 -> ()
          | index ->
            widths.(index) <- widths.(index) - 1;
            shrink ())
      in
      shrink ();
      let border_line left mid right =
        let parts =
          List.init ncols ~f:(fun i -> table_border (Tui.repeat "─" (widths.(i) + 2)))
        in
        table_border left
        ^ String.concat parts ~sep:(table_border mid)
        ^ table_border right
      in
      let bar = table_border "│" in
      let render_row cells =
        let cell_lines =
          Array.init ncols ~f:(fun i ->
            let cell = Option.value (List.nth cells i) ~default:"" in
            let lines = Utils.wrap_text_with_ansi cell (Int.max 1 widths.(i)) in
            if List.is_empty lines then [ "" ] else lines)
        in
        let height =
          Array.fold cell_lines ~init:1 ~f:(fun acc lines ->
            Int.max acc (List.length lines))
        in
        List.init height ~f:(fun line ->
          let cells =
            List.init ncols ~f:(fun i ->
              let text = Option.value (List.nth cell_lines.(i) line) ~default:"" in
              pad_cell ~width:widths.(i) ~align:alignments.(i) text)
          in
          bar ^ " " ^ String.concat cells ~sep:(" " ^ bar ^ " ") ^ " " ^ bar)
      in
      let top = border_line "┌" "┬" "┐" in
      let bottom = border_line "└" "┴" "┘" in
      let middle = border_line "├" "┼" "┤" in
      let row_lines = List.map rows ~f:render_row in
      let body =
        match row_lines with
        | [] -> []
        | first :: rest ->
          List.fold rest ~init:first ~f:(fun acc row -> acc @ [ middle ] @ row)
      in
      (top :: render_row header) @ [ middle ] @ body @ [ bottom ]))
;;

let render_block (width : int) (block : block) : string list =
  match block with
  | Paragraph text -> Utils.wrap_text_with_ansi (style_inline text) width
  | Heading (_level, text) ->
    let styled = heading_style ^ style_inline text ^ reset in
    Utils.wrap_text_with_ansi styled width
  | Code body ->
    let lines = String.split_on_chars body ~on:[ '\n' ] in
    List.map lines ~f:(fun line ->
      Utils.apply_background_to_line ("  " ^ line) width (fun t -> code_bg ^ t ^ reset))
  | UItem (indent, text) ->
    let marker = String.make (indent * 2) ' ' ^ "• " in
    let wrapped =
      Utils.wrap_text_with_ansi
        (style_inline text)
        (Int.max 1 (width - String.length marker))
    in
    (match wrapped with
     | [] -> []
     | first :: rest ->
       (marker ^ first)
       :: List.map rest ~f:(fun line -> String.make (String.length marker) ' ' ^ line))
  | OItem (indent, number, text) ->
    let marker = String.make (indent * 2) ' ' ^ Int.to_string number ^ ". " in
    let wrapped =
      Utils.wrap_text_with_ansi
        (style_inline text)
        (Int.max 1 (width - String.length marker))
    in
    (match wrapped with
     | [] -> []
     | first :: rest ->
       (marker ^ first)
       :: List.map rest ~f:(fun line -> String.make (String.length marker) ' ' ^ line))
  | Quote text ->
    let wrapped = Utils.wrap_text_with_ansi (style_inline text) (Int.max 1 (width - 2)) in
    List.map wrapped ~f:(fun line -> quote_prefix_style ^ "│" ^ reset ^ " " ^ line)
  | Hr -> [ hr_style ^ Tui.repeat "─" width ^ reset ]
  | Table { header; alignments; rows } -> render_table width header alignments rows
;;

let is_list_block (block : block) : bool =
  match block with
  | UItem _ | OItem _ -> true
  | _ -> false
;;

let render_markdown_lines (width : int) (text : string) : string list =
  let blocks = parse_blocks text in
  let rec join (blocks : block list) : string list =
    match blocks with
    | [] -> []
    | block :: rest ->
      let lines = render_block width block in
      (match rest with
       | next :: _ when is_list_block block && is_list_block next -> lines @ join rest
       | _ -> lines @ if List.is_empty rest then [] else "" :: join rest)
  in
  match blocks with
  | [] -> [ "" ]
  | _ -> join blocks
;;

let render_markdown ~(width : int) (text : string) : string array =
  Array.of_list (render_markdown_lines width text)
;;

class markdown_text ?(text_value : string = "") () =
  object
    inherit Component.component
    val mutable source : string = text_value
    val mutable cached : (int * string array) option = None

    method set_text (new_text : string) : unit =
      if not (String.equal new_text source)
      then (
        source <- new_text;
        cached <- None)

    method! invalidate : unit = cached <- None
    method get_text : string = source

    method render (width : int) : string array =
      match cached with
      | Some (cached_width, lines) when Int.equal cached_width width -> lines
      | _ ->
        let lines = render_markdown ~width source in
        cached <- Some (width, lines);
        lines
  end
