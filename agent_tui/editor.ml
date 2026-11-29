open Core

type text_chunk =
  { tc_text : string
  ; tc_start_index : int
  ; tc_end_index : int
  }

let indexed_graphemes (line : string) : (int * string) list =
  let pos = ref 0 in
  List.map (Utils.graphemes line) ~f:(fun g ->
    let i = !pos in
    pos := !pos + String.length g;
    i, g)
;;

let word_wrap_line (line : string) (max_width : int) : text_chunk list =
  if String.is_empty line || max_width <= 0
  then [ { tc_text = ""; tc_start_index = 0; tc_end_index = 0 } ]
  else (
    let line_width = Utils.visible_width line in
    if line_width <= max_width
    then [ { tc_text = line; tc_start_index = 0; tc_end_index = String.length line } ]
    else (
      let segments = Array.of_list (indexed_graphemes line) in
      let chunks = ref [] in
      let current_width = ref 0 in
      let chunk_start = ref 0 in
      let wrap_opp_index = ref (-1) in
      let wrap_opp_width = ref 0 in
      for i = 0 to Array.length segments - 1 do
        let char_index, grapheme = segments.(i) in
        let g_width = Utils.visible_width grapheme in
        let is_ws = Utils.is_whitespace_char grapheme in
        if !current_width + g_width > max_width
        then (
          if
            !wrap_opp_index >= 0
            && !current_width - !wrap_opp_width + g_width <= max_width
          then (
            chunks
            := { tc_text =
                   String.sub line ~pos:!chunk_start ~len:(!wrap_opp_index - !chunk_start)
               ; tc_start_index = !chunk_start
               ; tc_end_index = !wrap_opp_index
               }
               :: !chunks;
            chunk_start := !wrap_opp_index;
            current_width := !current_width - !wrap_opp_width)
          else if !chunk_start < char_index
          then (
            chunks
            := { tc_text =
                   String.sub line ~pos:!chunk_start ~len:(char_index - !chunk_start)
               ; tc_start_index = !chunk_start
               ; tc_end_index = char_index
               }
               :: !chunks;
            chunk_start := char_index;
            current_width := 0);
          wrap_opp_index := -1);
        current_width := !current_width + g_width;
        let next =
          if i + 1 < Array.length segments then Some segments.(i + 1) else None
        in
        match next with
        | Some (next_index, next_grapheme) ->
          if is_ws && not (Utils.is_whitespace_char next_grapheme)
          then (
            wrap_opp_index := next_index;
            wrap_opp_width := !current_width)
          else if (not is_ws) && not (Utils.is_whitespace_char next_grapheme)
          then (
            let is_cjk = Utils.cjk_break grapheme in
            let next_is_cjk = Utils.cjk_break next_grapheme in
            if is_cjk || next_is_cjk
            then (
              wrap_opp_index := next_index;
              wrap_opp_width := !current_width))
        | None -> ()
      done;
      chunks
      := { tc_text = String.drop_prefix line !chunk_start
         ; tc_start_index = !chunk_start
         ; tc_end_index = String.length line
         }
         :: !chunks;
      List.rev !chunks))
;;

let create_scroll_border (direction : string) (hidden_line_count : int) (width : int)
  : string
  =
  let available_width = Int.max 0 width in
  let label = " " ^ direction ^ " " ^ Int.to_string hidden_line_count ^ " more " in
  let label_width = Utils.visible_width label in
  if label_width + 2 <= available_width
  then (
    let left_width = (available_width - label_width) / 2 in
    Tui.repeat "─" left_width
    ^ label
    ^ Tui.repeat "─" (available_width - left_width - label_width))
  else (
    let indicator =
      "─── " ^ direction ^ " " ^ Int.to_string hidden_line_count ^ " more "
    in
    let remaining = available_width - Utils.visible_width indicator in
    if remaining >= 0
    then indicator ^ Tui.repeat "─" remaining
    else (
      let ellipsis = String.sub "..." ~pos:0 ~len:(Int.min 3 available_width) in
      let indicator_width = available_width - Utils.visible_width ellipsis in
      Utils.slice_by_column indicator 0 indicator_width ~strict:true ^ ellipsis))
;;

type editor_state =
  { mutable es_lines : string array
  ; mutable es_cursor_line : int
  ; mutable es_cursor_col : int
  }

type layout_line =
  { ll_text : string
  ; ll_has_cursor : bool
  ; ll_cursor_pos : int option
  }

type visual_line =
  { vl_logical_line : int
  ; vl_start_col : int
  ; vl_length : int
  }

type editor_theme = { et_border_color : string -> string }

let index_of_char_from (s : string) (c : char) (from : int) : int option =
  let n = String.length s in
  let i = ref (Int.max 0 from) in
  let res = ref None in
  while Option.is_none !res && !i < n do
    if Char.equal (String.get s !i) c then res := Some !i else incr i
  done;
  !res
;;

let last_index_of_char_before (s : string) (c : char) (before : int) : int option =
  let start = Int.min (String.length s - 1) before in
  let i = ref start in
  let res = ref None in
  while Option.is_none !res && !i >= 0 do
    if Char.equal (String.get s !i) c then res := Some !i else decr i
  done;
  !res
;;

class editor
  (tui : Tui.tui)
  ~(theme : editor_theme)
  ?(padding_x = 0)
  ?(show_borders = true)
  ?(placeholder = "")
  () =
  object (self)
    inherit Component.component

    val mutable state : editor_state =
      { es_lines = [| "" |]; es_cursor_line = 0; es_cursor_col = 0 }

    val mutable placeholder = placeholder
    val mutable focused = false
    val mutable padding_x = padding_x
    val mutable show_borders = show_borders
    val mutable last_width = 80
    val mutable rendered_visible_line_count = 1
    val mutable scroll_offset = 0
    val mutable border_color : string -> string = theme.et_border_color
    val mutable paste_buffer = ""
    val mutable is_in_paste = false
    val mutable jump_mode : [ `Forward | `Backward ] option = None
    val mutable preferred_visual_col : int option = None
    val mutable snapped_from_cursor_col : int option = None
    val mutable on_submit : (string -> unit) option = None
    val mutable on_change : (string -> unit) option = None
    val mutable disable_submit = false
    method get_padding_x : int = padding_x

    method set_padding_x (padding : int) : unit =
      let new_padding = Int.max 0 padding in
      if not (Int.equal padding_x new_padding)
      then (
        padding_x <- new_padding;
        tui#request_render)

    method set_on_submit (f : (string -> unit) option) : unit = on_submit <- f
    method set_on_change (f : (string -> unit) option) : unit = on_change <- f
    method set_disable_submit (disabled : bool) : unit = disable_submit <- disabled
    method! set_focused (f : bool) : unit = focused <- f

    method private get_line (i : int) : string =
      if i >= 0 && i < Array.length state.es_lines then state.es_lines.(i) else ""

    method private notify_change : unit =
      match on_change with
      | Some f -> f self#get_text
      | None -> ()

    method private is_editor_empty : bool =
      Array.length state.es_lines = 1 && String.is_empty state.es_lines.(0)

    method! handle_input (data : string) : unit =
      match self#handle_jump_mode data with
      | `Handled -> ()
      | `Continue -> self#handle_input_main data

    method private handle_jump_mode (data : string) : [ `Handled | `Continue ] =
      match jump_mode with
      | None -> `Continue
      | Some direction ->
        if
          Keybindings.matches data "tui.editor.jumpForward"
          || Keybindings.matches data "tui.editor.jumpBackward"
        then (
          jump_mode <- None;
          `Handled)
        else (
          let printable =
            match Keys.decode_printable_key data with
            | Some p -> Some p
            | None ->
              if String.length data > 0 && Char.to_int (String.get data 0) >= 32
              then Some data
              else None
          in
          match printable with
          | Some p ->
            jump_mode <- None;
            self#jump_to_char p direction;
            `Handled
          | None ->
            jump_mode <- None;
            `Continue)

    method private handle_input_main (data : string) : unit =
      let data =
        match Tui.find_sub data "\x1b[200~" 0 with
        | Some _ ->
          is_in_paste <- true;
          paste_buffer <- "";
          Tui.remove_all data "\x1b[200~"
        | None -> data
      in
      if is_in_paste
      then (
        paste_buffer <- paste_buffer ^ data;
        match Tui.find_sub paste_buffer "\x1b[201~" 0 with
        | Some end_index ->
          let paste_content = String.sub paste_buffer ~pos:0 ~len:end_index in
          if String.length paste_content > 0 then self#handle_paste paste_content;
          is_in_paste <- false;
          let remaining =
            String.drop_prefix paste_buffer (end_index + String.length "\x1b[201~")
          in
          paste_buffer <- "";
          if String.length remaining > 0 then self#handle_input remaining
        | None -> ())
      else self#handle_input_dispatch data

    method private handle_input_dispatch (data : string) : unit =
      if Keybindings.matches data "tui.input.copy"
      then ()
      else if Keybindings.matches data "tui.editor.deleteToLineEnd"
      then self#delete_to_end_of_line
      else if Keybindings.matches data "tui.editor.deleteToLineStart"
      then self#delete_to_start_of_line
      else if Keybindings.matches data "tui.editor.deleteWordBackward"
      then self#delete_word_backwards
      else if Keybindings.matches data "tui.editor.deleteWordForward"
      then self#delete_word_forward
      else if
        Keybindings.matches data "tui.editor.deleteCharBackward"
        || Keys.matches_key data "shift+backspace"
      then self#handle_backspace
      else if
        Keybindings.matches data "tui.editor.deleteCharForward"
        || Keys.matches_key data "shift+delete"
      then self#handle_forward_delete
      else if Keybindings.matches data "tui.editor.cursorLineStart"
      then self#move_to_line_start
      else if Keybindings.matches data "tui.editor.cursorLineEnd"
      then self#move_to_line_end
      else if Keybindings.matches data "tui.editor.cursorWordLeft"
      then self#move_word_backwards
      else if Keybindings.matches data "tui.editor.cursorWordRight"
      then self#move_word_forwards
      else if self#is_new_line_input data
      then self#add_new_line
      else if Keybindings.matches data "tui.input.submit"
      then (
        if not disable_submit
        then (
          let current_line = self#get_line state.es_cursor_line in
          if
            state.es_cursor_col > 0
            && Char.equal (String.get current_line (state.es_cursor_col - 1)) '\\'
          then (
            self#handle_backspace;
            self#add_new_line)
          else self#submit_value))
      else if Keybindings.matches data "tui.editor.cursorUp"
      then
        if self#is_on_first_visual_line
        then (
          if not (self#is_editor_empty || Int.equal state.es_cursor_col 0)
          then self#move_to_line_start)
        else self#move_cursor (-1) 0
      else if Keybindings.matches data "tui.editor.cursorDown"
      then
        if self#is_on_last_visual_line
        then self#move_to_line_end
        else self#move_cursor 1 0
      else if Keybindings.matches data "tui.editor.cursorRight"
      then self#move_cursor 0 1
      else if Keybindings.matches data "tui.editor.cursorLeft"
      then self#move_cursor 0 (-1)
      else if Keybindings.matches data "tui.editor.pageUp"
      then self#page_scroll (-1)
      else if Keybindings.matches data "tui.editor.pageDown"
      then self#page_scroll 1
      else if Keybindings.matches data "tui.editor.jumpForward"
      then jump_mode <- Some `Forward
      else if Keybindings.matches data "tui.editor.jumpBackward"
      then jump_mode <- Some `Backward
      else if Keys.matches_key data "shift+space"
      then self#insert_character " "
      else (
        match Keys.decode_printable_key data with
        | Some printable -> self#insert_character printable
        | None ->
          if String.length data > 0 && Char.to_int (String.get data 0) >= 32
          then self#insert_character data)

    method private is_new_line_input (data : string) : bool =
      Keybindings.matches data "tui.input.newLine"
      || (String.length data > 1 && Char.to_int (String.get data 0) = 10)
      || String.equal data "\x1b\r"
      || String.equal data "\x1b[13;2~"
      || (String.length data > 1
          && String.contains data '\x1b'
          && String.contains data '\r')
      || String.equal data "\n"

    method private insert_character (char : string) : unit =
      let line = self#get_line state.es_cursor_line in
      let before = String.sub line ~pos:0 ~len:state.es_cursor_col in
      let after = String.drop_prefix line state.es_cursor_col in
      state.es_lines.(state.es_cursor_line) <- before ^ char ^ after;
      self#set_cursor_col (state.es_cursor_col + String.length char);
      self#notify_change

    method private handle_paste (pasted_text : string) : unit =
      let clean_text = self#normalize_text pasted_text in
      let filtered_text =
        String.concat
          (List.filter (Utils.graphemes clean_text) ~f:(fun g ->
             (not (String.is_empty g))
             && (Char.equal (String.get g 0) '\n' || Char.to_int (String.get g 0) >= 32)))
          ~sep:""
      in
      let filtered_text =
        if
          String.length filtered_text > 0
          &&
          match String.get filtered_text 0 with
          | '/' | '~' | '.' -> true
          | _ -> false
        then (
          let current_line = self#get_line state.es_cursor_line in
          let char_before_cursor =
            if state.es_cursor_col > 0
            then Some (String.get current_line (state.es_cursor_col - 1))
            else None
          in
          match char_before_cursor with
          | Some c when Char.is_alphanum c -> " " ^ filtered_text
          | _ -> filtered_text)
        else filtered_text
      in
      self#insert_text_at_cursor_internal filtered_text

    method private add_new_line : unit =
      let current_line = self#get_line state.es_cursor_line in
      let before = String.sub current_line ~pos:0 ~len:state.es_cursor_col in
      let after = String.drop_prefix current_line state.es_cursor_col in
      state.es_lines.(state.es_cursor_line) <- before;
      state.es_lines
      <- Array.append
           (Array.append
              (Array.sub state.es_lines ~pos:0 ~len:(state.es_cursor_line + 1))
              [| after |])
           (Array.sub
              state.es_lines
              ~pos:(state.es_cursor_line + 1)
              ~len:(Array.length state.es_lines - state.es_cursor_line - 1));
      state.es_cursor_line <- state.es_cursor_line + 1;
      self#set_cursor_col 0;
      self#notify_change

    method private submit_value : unit =
      let result = String.strip self#get_text in
      state <- { es_lines = [| "" |]; es_cursor_line = 0; es_cursor_col = 0 };
      scroll_offset <- 0;
      self#notify_change;
      match on_submit with
      | Some f -> f result
      | None -> ()

    method private handle_backspace : unit =
      if state.es_cursor_col > 0
      then (
        let line = self#get_line state.es_cursor_line in
        let before_cursor = String.sub line ~pos:0 ~len:state.es_cursor_col in
        let grapheme_length =
          match List.rev (Utils.graphemes before_cursor) with
          | last_grapheme :: _ -> String.length last_grapheme
          | [] -> 1
        in
        let line = self#get_line state.es_cursor_line in
        let before =
          String.sub line ~pos:0 ~len:(state.es_cursor_col - grapheme_length)
        in
        let after = String.drop_prefix line state.es_cursor_col in
        state.es_lines.(state.es_cursor_line) <- before ^ after;
        self#set_cursor_col (state.es_cursor_col - grapheme_length))
      else if state.es_cursor_line > 0
      then (
        let current_line = self#get_line state.es_cursor_line in
        let previous_line = self#get_line (state.es_cursor_line - 1) in
        state.es_lines.(state.es_cursor_line - 1) <- previous_line ^ current_line;
        state.es_lines
        <- Array.filteri state.es_lines ~f:(fun i _ -> i <> state.es_cursor_line);
        state.es_cursor_line <- state.es_cursor_line - 1;
        self#set_cursor_col (String.length previous_line));
      self#notify_change

    method private handle_forward_delete : unit =
      let current_line = self#get_line state.es_cursor_line in
      if state.es_cursor_col < String.length current_line
      then (
        let after_cursor = String.drop_prefix current_line state.es_cursor_col in
        let grapheme_length =
          match Utils.graphemes after_cursor with
          | first_grapheme :: _ -> String.length first_grapheme
          | [] -> 1
        in
        let before = String.sub current_line ~pos:0 ~len:state.es_cursor_col in
        let after =
          String.drop_prefix current_line (state.es_cursor_col + grapheme_length)
        in
        state.es_lines.(state.es_cursor_line) <- before ^ after)
      else if state.es_cursor_line < Array.length state.es_lines - 1
      then (
        let next_line = self#get_line (state.es_cursor_line + 1) in
        state.es_lines.(state.es_cursor_line) <- current_line ^ next_line;
        state.es_lines
        <- Array.filteri state.es_lines ~f:(fun i _ -> i <> state.es_cursor_line + 1));
      self#notify_change

    method private set_cursor_col (col : int) : unit =
      state.es_cursor_col <- col;
      preferred_visual_col <- None;
      snapped_from_cursor_col <- None

    method private move_to_line_start : unit = self#set_cursor_col 0

    method private move_to_line_end : unit =
      let current_line = self#get_line state.es_cursor_line in
      self#set_cursor_col (String.length current_line)

    method private delete_to_start_of_line : unit =
      let current_line = self#get_line state.es_cursor_line in
      if state.es_cursor_col > 0
      then (
        state.es_lines.(state.es_cursor_line)
        <- String.drop_prefix current_line state.es_cursor_col;
        self#set_cursor_col 0)
      else if state.es_cursor_line > 0
      then (
        let previous_line = self#get_line (state.es_cursor_line - 1) in
        state.es_lines.(state.es_cursor_line - 1) <- previous_line ^ current_line;
        state.es_lines
        <- Array.filteri state.es_lines ~f:(fun i _ -> i <> state.es_cursor_line);
        state.es_cursor_line <- state.es_cursor_line - 1;
        self#set_cursor_col (String.length previous_line));
      self#notify_change

    method private delete_to_end_of_line : unit =
      let current_line = self#get_line state.es_cursor_line in
      if state.es_cursor_col < String.length current_line
      then
        state.es_lines.(state.es_cursor_line)
        <- String.sub current_line ~pos:0 ~len:state.es_cursor_col
      else if state.es_cursor_line < Array.length state.es_lines - 1
      then (
        let next_line = self#get_line (state.es_cursor_line + 1) in
        state.es_lines.(state.es_cursor_line) <- current_line ^ next_line;
        state.es_lines
        <- Array.filteri state.es_lines ~f:(fun i _ -> i <> state.es_cursor_line + 1));
      self#notify_change

    method private delete_word_backwards : unit =
      let current_line = self#get_line state.es_cursor_line in
      if state.es_cursor_col = 0
      then (
        if state.es_cursor_line > 0
        then (
          let previous_line = self#get_line (state.es_cursor_line - 1) in
          state.es_lines.(state.es_cursor_line - 1) <- previous_line ^ current_line;
          state.es_lines
          <- Array.filteri state.es_lines ~f:(fun i _ -> i <> state.es_cursor_line);
          state.es_cursor_line <- state.es_cursor_line - 1;
          self#set_cursor_col (String.length previous_line)))
      else (
        let old_cursor_col = state.es_cursor_col in
        self#move_word_backwards;
        let delete_from = state.es_cursor_col in
        self#set_cursor_col old_cursor_col;
        state.es_lines.(state.es_cursor_line)
        <- String.sub current_line ~pos:0 ~len:delete_from
           ^ String.drop_prefix current_line state.es_cursor_col;
        self#set_cursor_col delete_from);
      self#notify_change

    method private delete_word_forward : unit =
      let current_line = self#get_line state.es_cursor_line in
      if state.es_cursor_col >= String.length current_line
      then (
        if state.es_cursor_line < Array.length state.es_lines - 1
        then (
          let next_line = self#get_line (state.es_cursor_line + 1) in
          state.es_lines.(state.es_cursor_line) <- current_line ^ next_line;
          state.es_lines
          <- Array.filteri state.es_lines ~f:(fun i _ -> i <> state.es_cursor_line + 1)))
      else (
        let old_cursor_col = state.es_cursor_col in
        self#move_word_forwards;
        let delete_to = state.es_cursor_col in
        self#set_cursor_col old_cursor_col;
        state.es_lines.(state.es_cursor_line)
        <- String.sub current_line ~pos:0 ~len:state.es_cursor_col
           ^ String.drop_prefix current_line delete_to);
      self#notify_change

    method private move_word_backwards : unit =
      let current_line = self#get_line state.es_cursor_line in
      if state.es_cursor_col = 0
      then (
        if state.es_cursor_line > 0
        then (
          state.es_cursor_line <- state.es_cursor_line - 1;
          let prev_line = self#get_line state.es_cursor_line in
          self#set_cursor_col (String.length prev_line)))
      else
        self#set_cursor_col
          (Word_navigation.find_word_backward current_line state.es_cursor_col)

    method private move_word_forwards : unit =
      let current_line = self#get_line state.es_cursor_line in
      if state.es_cursor_col >= String.length current_line
      then (
        if state.es_cursor_line < Array.length state.es_lines - 1
        then (
          state.es_cursor_line <- state.es_cursor_line + 1;
          self#set_cursor_col 0))
      else
        self#set_cursor_col
          (Word_navigation.find_word_forward current_line state.es_cursor_col)

    method
      private move_to_visual_line
      (visual_lines : visual_line array)
      (current_visual_line : int)
      (target_visual_line : int)
      : unit =
      let current_vl = visual_lines.(current_visual_line) in
      let target_vl = visual_lines.(target_visual_line) in
      let current_visual_col =
        match snapped_from_cursor_col with
        | Some snapped_col ->
          let vl_index =
            self#find_visual_line_at visual_lines current_vl.vl_logical_line snapped_col
          in
          snapped_col - visual_lines.(vl_index).vl_start_col
        | None -> state.es_cursor_col - current_vl.vl_start_col
      in
      let is_last_source_segment =
        current_visual_line = Array.length visual_lines - 1
        || visual_lines.(current_visual_line + 1).vl_logical_line
           <> current_vl.vl_logical_line
      in
      let source_max_visual_col =
        if is_last_source_segment
        then current_vl.vl_length
        else Int.max 0 (current_vl.vl_length - 1)
      in
      let is_last_target_segment =
        target_visual_line = Array.length visual_lines - 1
        || visual_lines.(target_visual_line + 1).vl_logical_line
           <> target_vl.vl_logical_line
      in
      let target_max_visual_col =
        if is_last_target_segment
        then target_vl.vl_length
        else Int.max 0 (target_vl.vl_length - 1)
      in
      let move_to_visual_col =
        self#compute_vertical_move_column
          current_visual_col
          ~source_max_visual_col
          ~target_max_visual_col
      in
      state.es_cursor_line <- target_vl.vl_logical_line;
      let target_col = target_vl.vl_start_col + move_to_visual_col in
      let logical_line = self#get_line target_vl.vl_logical_line in
      state.es_cursor_col <- Int.min target_col (String.length logical_line);
      let segments = indexed_graphemes logical_line in
      let continue_ = ref true in
      List.iter segments ~f:(fun (seg_index, seg) ->
        if !continue_
        then
          if seg_index > state.es_cursor_col
          then continue_ := false
          else if String.length seg <= 1
          then ()
          else if state.es_cursor_col < seg_index + String.length seg
          then (
            let is_continuation = seg_index < target_vl.vl_start_col in
            let is_moving_down = target_visual_line > current_visual_line in
            if is_continuation && is_moving_down
            then (
              let seg_end = seg_index + String.length seg in
              let next = ref (target_visual_line + 1) in
              while
                !next < Array.length visual_lines
                && visual_lines.(!next).vl_logical_line = target_vl.vl_logical_line
                && visual_lines.(!next).vl_start_col < seg_end
              do
                incr next
              done;
              if !next < Array.length visual_lines
              then (
                continue_ := false;
                self#move_to_visual_line visual_lines current_visual_line !next))
            else (
              snapped_from_cursor_col <- Some state.es_cursor_col;
              state.es_cursor_col <- seg_index;
              continue_ := false))
          else ();
        ());
      if
        !continue_
        && List.for_all segments ~f:(fun (seg_index, seg) ->
          String.length seg <= 1
          || state.es_cursor_col >= seg_index + String.length seg
          || seg_index > state.es_cursor_col)
      then snapped_from_cursor_col <- None

    method
      private compute_vertical_move_column
      (current_visual_col : int)
      ~(source_max_visual_col : int)
      ~(target_max_visual_col : int)
      : int =
      let has_preferred = Option.is_some preferred_visual_col in
      let cursor_in_middle = current_visual_col < source_max_visual_col in
      let target_too_short = target_max_visual_col < current_visual_col in
      if (not has_preferred) || cursor_in_middle
      then
        if target_too_short
        then (
          preferred_visual_col <- Some current_visual_col;
          target_max_visual_col)
        else (
          preferred_visual_col <- None;
          current_visual_col)
      else (
        let preferred = Option.value_exn preferred_visual_col in
        let target_cant_fit_preferred = target_max_visual_col < preferred in
        if target_too_short || target_cant_fit_preferred
        then target_max_visual_col
        else (
          preferred_visual_col <- None;
          preferred))

    method private build_visual_line_map (width : int) : visual_line array =
      let visual_lines = ref [] in
      for i = 0 to Array.length state.es_lines - 1 do
        let line = self#get_line i in
        let line_vis_width = Utils.visible_width line in
        if String.is_empty line
        then
          visual_lines
          := { vl_logical_line = i; vl_start_col = 0; vl_length = 0 } :: !visual_lines
        else if line_vis_width <= width
        then
          visual_lines
          := { vl_logical_line = i; vl_start_col = 0; vl_length = String.length line }
             :: !visual_lines
        else (
          let chunks = word_wrap_line line width in
          List.iter chunks ~f:(fun chunk ->
            visual_lines
            := { vl_logical_line = i
               ; vl_start_col = chunk.tc_start_index
               ; vl_length = chunk.tc_end_index - chunk.tc_start_index
               }
               :: !visual_lines))
      done;
      Array.of_list (List.rev !visual_lines)

    method
      private find_visual_line_at
      (visual_lines : visual_line array)
      (line : int)
      (col : int)
      : int =
      let result = ref (Array.length visual_lines - 1) in
      let continue_ = ref true in
      for i = 0 to Array.length visual_lines - 1 do
        if !continue_
        then (
          let vl = visual_lines.(i) in
          if Int.equal vl.vl_logical_line line
          then (
            let offset = col - vl.vl_start_col in
            let is_last_segment_of_line =
              i = Array.length visual_lines - 1
              || not (Int.equal visual_lines.(i + 1).vl_logical_line vl.vl_logical_line)
            in
            if
              offset >= 0
              && (offset < vl.vl_length
                  || (is_last_segment_of_line && offset = vl.vl_length))
            then (
              result := i;
              continue_ := false)))
      done;
      !result

    method private find_current_visual_line (visual_lines : visual_line array) : int =
      self#find_visual_line_at visual_lines state.es_cursor_line state.es_cursor_col

    method private move_cursor (delta_line : int) (delta_col : int) : unit =
      let visual_lines = self#build_visual_line_map last_width in
      let current_visual_line = self#find_current_visual_line visual_lines in
      if delta_line <> 0
      then (
        let target_visual_line = current_visual_line + delta_line in
        if target_visual_line >= 0 && target_visual_line < Array.length visual_lines
        then self#move_to_visual_line visual_lines current_visual_line target_visual_line);
      if delta_col <> 0
      then (
        let current_line = self#get_line state.es_cursor_line in
        if delta_col > 0
        then (
          if state.es_cursor_col < String.length current_line
          then (
            let after_cursor = String.drop_prefix current_line state.es_cursor_col in
            let grapheme_length =
              match Utils.graphemes after_cursor with
              | first_grapheme :: _ -> String.length first_grapheme
              | [] -> 1
            in
            self#set_cursor_col (state.es_cursor_col + grapheme_length))
          else if state.es_cursor_line < Array.length state.es_lines - 1
          then (
            state.es_cursor_line <- state.es_cursor_line + 1;
            self#set_cursor_col 0)
          else if current_visual_line < Array.length visual_lines
          then
            preferred_visual_col
            <- Some (state.es_cursor_col - visual_lines.(current_visual_line).vl_start_col))
        else if state.es_cursor_col > 0
        then (
          let before_cursor = String.sub current_line ~pos:0 ~len:state.es_cursor_col in
          let grapheme_length =
            match List.rev (Utils.graphemes before_cursor) with
            | last_grapheme :: _ -> String.length last_grapheme
            | [] -> 1
          in
          self#set_cursor_col (state.es_cursor_col - grapheme_length))
        else if state.es_cursor_line > 0
        then (
          state.es_cursor_line <- state.es_cursor_line - 1;
          let prev_line = self#get_line state.es_cursor_line in
          self#set_cursor_col (String.length prev_line)))

    method private page_scroll (direction : int) : unit =
      let terminal_rows = tui#terminal#rows in
      let page_size = Int.max 5 (terminal_rows * 3 / 10) in
      let visual_lines = self#build_visual_line_map last_width in
      let current_visual_line = self#find_current_visual_line visual_lines in
      let target_visual_line =
        Int.max
          0
          (Int.min
             (Array.length visual_lines - 1)
             (current_visual_line + (direction * page_size)))
      in
      self#move_to_visual_line visual_lines current_visual_line target_visual_line

    method
      private jump_to_char
      (char : string)
      (direction : [ `Forward | `Backward ])
      : unit =
      let is_forward =
        match direction with
        | `Forward -> true
        | `Backward -> false
      in
      let c = String.get char 0 in
      let line_count = Array.length state.es_lines in
      let end_index = if is_forward then line_count else -1 in
      let step = if is_forward then 1 else -1 in
      let found = ref false in
      let line_idx = ref state.es_cursor_line in
      while (not !found) && not (Int.equal !line_idx end_index) do
        let line = self#get_line !line_idx in
        let is_current_line = Int.equal !line_idx state.es_cursor_line in
        let search_from =
          if is_current_line
          then if is_forward then state.es_cursor_col + 1 else state.es_cursor_col - 1
          else if is_forward
          then 0
          else String.length line - 1
        in
        let idx =
          if is_forward
          then index_of_char_from line c search_from
          else if search_from < 0
          then None
          else last_index_of_char_before line c search_from
        in
        match idx with
        | Some i ->
          found := true;
          state.es_cursor_line <- !line_idx;
          self#set_cursor_col i
        | None -> line_idx := !line_idx + step
      done

    method private is_on_first_visual_line : bool =
      let visual_lines = self#build_visual_line_map last_width in
      Int.equal (self#find_current_visual_line visual_lines) 0

    method private is_on_last_visual_line : bool =
      let visual_lines = self#build_visual_line_map last_width in
      Int.equal
        (self#find_current_visual_line visual_lines)
        (Array.length visual_lines - 1)

    method get_text : string = String.concat (Array.to_list state.es_lines) ~sep:"\n"

    method set_text (text : string) : unit =
      let normalized = self#normalize_text text in
      self#set_text_internal normalized

    method insert_text_at_cursor (text : string) : unit =
      if String.length text > 0 then self#insert_text_at_cursor_internal text

    method private normalize_text (text : string) : string =
      let text =
        String.concat (String.split_on_chars text ~on:[ '\r'; '\n' ]) ~sep:"\n"
      in
      String.concat (String.split_on_chars text ~on:[ '\t' ]) ~sep:"    "

    method private insert_text_at_cursor_internal (text : string) : unit =
      if String.length text > 0
      then (
        let normalized = self#normalize_text text in
        let inserted_lines =
          Array.of_list (String.split_on_chars normalized ~on:[ '\n' ])
        in
        let current_line = self#get_line state.es_cursor_line in
        let before_cursor = String.sub current_line ~pos:0 ~len:state.es_cursor_col in
        let after_cursor = String.drop_prefix current_line state.es_cursor_col in
        if Array.length inserted_lines = 1
        then (
          state.es_lines.(state.es_cursor_line)
          <- before_cursor ^ normalized ^ after_cursor;
          self#set_cursor_col (state.es_cursor_col + String.length normalized))
        else (
          let first_inserted = inserted_lines.(0) in
          let last_inserted = inserted_lines.(Array.length inserted_lines - 1) in
          let middle_inserted =
            Array.sub inserted_lines ~pos:1 ~len:(Array.length inserted_lines - 2)
          in
          state.es_lines
          <- Array.concat
               [ Array.sub state.es_lines ~pos:0 ~len:state.es_cursor_line
               ; [| before_cursor ^ first_inserted |]
               ; middle_inserted
               ; [| last_inserted ^ after_cursor |]
               ; Array.sub
                   state.es_lines
                   ~pos:(state.es_cursor_line + 1)
                   ~len:(Array.length state.es_lines - state.es_cursor_line - 1)
               ];
          state.es_cursor_line <- state.es_cursor_line + (Array.length inserted_lines - 1);
          self#set_cursor_col (String.length last_inserted));
        self#notify_change)

    method private set_text_internal (text : string) : unit =
      let lines = Array.of_list (String.split_on_chars text ~on:[ '\n' ]) in
      state.es_lines <- (if Array.length lines = 0 then [| "" |] else lines);
      state.es_cursor_line <- Array.length state.es_lines - 1;
      let last_line = self#get_line state.es_cursor_line in
      self#set_cursor_col (String.length last_line);
      scroll_offset <- 0;
      self#notify_change

    method private render_top_border (width : int) (hidden_line_count : int) : string =
      let border =
        if hidden_line_count > 0
        then create_scroll_border "↑" hidden_line_count width
        else Tui.repeat "─" width
      in
      border_color border

    method private render_bottom_border (width : int) (hidden_line_count : int) : string =
      let border =
        if hidden_line_count > 0
        then create_scroll_border "↓" hidden_line_count width
        else Tui.repeat "─" width
      in
      border_color border

    method private layout_text (content_width : int) : layout_line list =
      let layout_lines = ref [] in
      if
        Array.length state.es_lines = 0
        || (Array.length state.es_lines = 1 && String.is_empty state.es_lines.(0))
      then
        layout_lines := [ { ll_text = ""; ll_has_cursor = true; ll_cursor_pos = Some 0 } ]
      else
        for i = 0 to Array.length state.es_lines - 1 do
          let line = self#get_line i in
          let is_current_line = Int.equal i state.es_cursor_line in
          let line_visible_width = Utils.visible_width line in
          if line_visible_width <= content_width
          then
            if is_current_line
            then
              layout_lines
              := { ll_text = line
                 ; ll_has_cursor = true
                 ; ll_cursor_pos = Some state.es_cursor_col
                 }
                 :: !layout_lines
            else
              layout_lines
              := { ll_text = line; ll_has_cursor = false; ll_cursor_pos = None }
                 :: !layout_lines
          else (
            let chunks = word_wrap_line line content_width in
            let chunk_count = List.length chunks in
            List.iteri chunks ~f:(fun chunk_index chunk ->
              let is_last_chunk = Int.equal chunk_index (chunk_count - 1) in
              let has_cursor_in_chunk, adjusted_cursor_pos =
                if is_current_line
                then (
                  let cursor_pos = state.es_cursor_col in
                  if is_last_chunk
                  then
                    cursor_pos >= chunk.tc_start_index, cursor_pos - chunk.tc_start_index
                  else (
                    let has_cursor_in_chunk =
                      cursor_pos >= chunk.tc_start_index
                      && cursor_pos < chunk.tc_end_index
                    in
                    if has_cursor_in_chunk
                    then (
                      let adjusted = cursor_pos - chunk.tc_start_index in
                      true, Int.min adjusted (String.length chunk.tc_text))
                    else false, 0))
                else false, 0
              in
              if has_cursor_in_chunk
              then
                layout_lines
                := { ll_text = chunk.tc_text
                   ; ll_has_cursor = true
                   ; ll_cursor_pos = Some adjusted_cursor_pos
                   }
                   :: !layout_lines
              else
                layout_lines
                := { ll_text = chunk.tc_text
                   ; ll_has_cursor = false
                   ; ll_cursor_pos = None
                   }
                   :: !layout_lines))
        done;
      List.rev !layout_lines

    method render (width : int) : string array =
      if
        (not (String.is_empty placeholder))
        && String.is_empty (String.strip self#get_text)
      then (
        last_width <- Int.max 1 (width - 1);
        rendered_visible_line_count <- 1;
        let ph = Utils.truncate_to_width ~ellipsis:"" placeholder width in
        let marker = if focused then Tui.cursor_marker else "" in
        let styled =
          match Utils.graphemes ph with
          | first :: _ ->
            let rest = String.drop_prefix ph (String.length first) in
            let cursor_char = if focused then Tui.render_fake_cursor first else first in
            marker ^ cursor_char ^ "\x1b[2m" ^ rest ^ "\x1b[0m"
          | [] -> if focused then marker ^ Tui.render_fake_cursor " " else ""
        in
        let pad = String.make (Int.max 0 (width - Utils.visible_width styled)) ' ' in
        [| styled ^ pad |])
      else (
        let max_padding = Int.max 0 ((width - 1) / 2) in
        let padding_x = Int.min padding_x max_padding in
        let content_width = Int.max 1 (width - (padding_x * 2)) in
        let layout_width = Int.max 1 (content_width - if padding_x > 0 then 0 else 1) in
        last_width <- layout_width;
        let layout_lines = self#layout_text layout_width in
        let terminal_rows = tui#terminal#rows in
        let max_visible_lines = Int.max 5 (terminal_rows * 3 / 10) in
        let cursor_line_index = ref (-1) in
        List.iteri layout_lines ~f:(fun i line ->
          if !cursor_line_index < 0 && line.ll_has_cursor then cursor_line_index := i);
        let cursor_line_index =
          if !cursor_line_index < 0 then 0 else !cursor_line_index
        in
        if cursor_line_index < scroll_offset
        then scroll_offset <- cursor_line_index
        else if cursor_line_index >= scroll_offset + max_visible_lines
        then scroll_offset <- cursor_line_index - max_visible_lines + 1;
        let max_scroll_offset =
          Int.max 0 (List.length layout_lines - max_visible_lines)
        in
        scroll_offset <- Int.max 0 (Int.min scroll_offset max_scroll_offset);
        let visible_lines =
          List.filteri layout_lines ~f:(fun i _ ->
            i >= scroll_offset && i < scroll_offset + max_visible_lines)
        in
        rendered_visible_line_count <- List.length visible_lines;
        let result = ref [] in
        let left_padding = String.make padding_x ' ' in
        let right_padding = left_padding in
        if show_borders
        then result := self#render_top_border width scroll_offset :: !result;
        let emit_cursor_marker = focused in
        List.iter visible_lines ~f:(fun layout_line ->
          let display_text = ref layout_line.ll_text in
          let line_visible_width = ref (Utils.visible_width layout_line.ll_text) in
          let cursor_in_padding = ref false in
          (match layout_line.ll_has_cursor, layout_line.ll_cursor_pos with
           | true, Some cursor_pos ->
             let before = String.sub layout_line.ll_text ~pos:0 ~len:cursor_pos in
             let after = String.drop_prefix layout_line.ll_text cursor_pos in
             let marker = if emit_cursor_marker then Tui.cursor_marker else "" in
             if String.length after > 0
             then (
               let first_grapheme =
                 match Utils.graphemes after with
                 | g :: _ -> g
                 | [] -> ""
               in
               let rest_after = String.drop_prefix after (String.length first_grapheme) in
               let cursor = Tui.render_fake_cursor first_grapheme in
               display_text := before ^ marker ^ cursor ^ rest_after)
             else (
               let cursor = Tui.render_fake_cursor " " in
               display_text := before ^ marker ^ cursor;
               line_visible_width := !line_visible_width + 1;
               if !line_visible_width > content_width && padding_x > 0
               then cursor_in_padding := true)
           | _ -> ());
          let padding =
            String.make (Int.max 0 (content_width - !line_visible_width)) ' '
          in
          let line_right_padding =
            if !cursor_in_padding
            then String.drop_prefix right_padding 1
            else right_padding
          in
          result
          := (left_padding ^ !display_text ^ padding ^ line_right_padding) :: !result);
        let lines_below =
          List.length layout_lines - (scroll_offset + List.length visible_lines)
        in
        if show_borders
        then result := self#render_bottom_border width lines_below :: !result;
        Array.of_list (List.rev !result))
  end
