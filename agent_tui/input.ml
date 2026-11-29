open Core

type input_options =
  { io_prompt : string
  ; io_placeholder : string
  ; io_placeholder_style : string -> string
  }

let default_input_options : input_options =
  { io_prompt = "> "; io_placeholder = ""; io_placeholder_style = Fun.id }
;;

class input ?(options : input_options option) () =
  object (self)
    inherit Component.component
    val mutable value : string = ""
    val mutable cursor : int = 0

    val prompt =
      match options with
      | Some o -> o.io_prompt
      | None -> default_input_options.io_prompt

    val placeholder =
      match options with
      | Some o -> o.io_placeholder
      | None -> default_input_options.io_placeholder

    val placeholder_style =
      match options with
      | Some o -> o.io_placeholder_style
      | None -> default_input_options.io_placeholder_style

    val mutable focused = false
    val mutable on_submit : (string -> unit) option = None
    val mutable on_escape : (unit -> unit) option = None
    val mutable paste_buffer = ""
    val mutable is_in_paste = false
    method get_value : string = value

    method set_value (new_value : string) : unit =
      value <- new_value;
      cursor <- Int.min cursor (String.length new_value)

    method set_on_submit (f : (string -> unit) option) : unit = on_submit <- f
    method set_on_escape (f : (unit -> unit) option) : unit = on_escape <- f
    method! set_focused (f : bool) : unit = focused <- f
    method! handle_input (data : string) : unit = self#handle_input_impl data

    method private handle_input_impl (data : string) : unit =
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
          self#handle_paste paste_content;
          is_in_paste <- false;
          let remaining =
            String.drop_prefix paste_buffer (end_index + String.length "\x1b[201~")
          in
          paste_buffer <- "";
          if String.length remaining > 0 then self#handle_input_impl remaining
        | None -> ())
      else if Keybindings.matches data "tui.select.cancel"
      then (
        match on_escape with
        | Some f -> f ()
        | None -> ())
      else if Keybindings.matches data "tui.input.submit" || String.equal data "\n"
      then (
        match on_submit with
        | Some f -> f value
        | None -> ())
      else if Keybindings.matches data "tui.editor.deleteCharBackward"
      then self#handle_backspace
      else if Keybindings.matches data "tui.editor.deleteCharForward"
      then self#handle_forward_delete
      else if Keybindings.matches data "tui.editor.deleteWordBackward"
      then self#delete_word_backwards
      else if Keybindings.matches data "tui.editor.deleteWordForward"
      then self#delete_word_forward
      else if Keybindings.matches data "tui.editor.deleteToLineStart"
      then self#delete_to_line_start
      else if Keybindings.matches data "tui.editor.deleteToLineEnd"
      then self#delete_to_line_end
      else if Keybindings.matches data "tui.editor.cursorLeft"
      then (
        if cursor > 0
        then (
          let before_cursor = String.sub value ~pos:0 ~len:cursor in
          match List.rev (Utils.graphemes before_cursor) with
          | last_grapheme :: _ -> cursor <- cursor - String.length last_grapheme
          | [] -> cursor <- cursor - 1))
      else if Keybindings.matches data "tui.editor.cursorRight"
      then (
        if cursor < String.length value
        then (
          let after_cursor = String.drop_prefix value cursor in
          match Utils.graphemes after_cursor with
          | first_grapheme :: _ -> cursor <- cursor + String.length first_grapheme
          | [] -> cursor <- cursor + 1))
      else if Keybindings.matches data "tui.editor.cursorLineStart"
      then cursor <- 0
      else if Keybindings.matches data "tui.editor.cursorLineEnd"
      then cursor <- String.length value
      else if Keybindings.matches data "tui.editor.cursorWordLeft"
      then self#move_word_backwards
      else if Keybindings.matches data "tui.editor.cursorWordRight"
      then self#move_word_forwards
      else (
        let has_control_chars =
          List.exists (Utils.graphemes data) ~f:(fun ch ->
            match Utils.decode_uchars ch with
            | u :: _ ->
              let code = Stdlib.Uchar.to_int u in
              code < 32 || code = 0x7f || (code >= 0x80 && code <= 0x9f)
            | [] -> false)
        in
        if not has_control_chars then self#insert_character data)

    method private insert_character (char : string) : unit =
      value
      <- String.sub value ~pos:0 ~len:cursor ^ char ^ String.drop_prefix value cursor;
      cursor <- cursor + String.length char

    method private handle_backspace : unit =
      if cursor > 0
      then (
        let before_cursor = String.sub value ~pos:0 ~len:cursor in
        let grapheme_length =
          match List.rev (Utils.graphemes before_cursor) with
          | last_grapheme :: _ -> String.length last_grapheme
          | [] -> 1
        in
        value
        <- String.sub value ~pos:0 ~len:(cursor - grapheme_length)
           ^ String.drop_prefix value cursor;
        cursor <- cursor - grapheme_length)

    method private handle_forward_delete : unit =
      if cursor < String.length value
      then (
        let after_cursor = String.drop_prefix value cursor in
        let grapheme_length =
          match Utils.graphemes after_cursor with
          | first_grapheme :: _ -> String.length first_grapheme
          | [] -> 1
        in
        value
        <- String.sub value ~pos:0 ~len:cursor
           ^ String.drop_prefix value (cursor + grapheme_length))

    method private delete_to_line_start : unit =
      if cursor > 0
      then (
        value <- String.drop_prefix value cursor;
        cursor <- 0)

    method private delete_to_line_end : unit =
      if cursor < String.length value then value <- String.sub value ~pos:0 ~len:cursor

    method private delete_word_backwards : unit =
      if cursor > 0
      then (
        let old_cursor = cursor in
        self#move_word_backwards;
        let delete_from = cursor in
        cursor <- old_cursor;
        value
        <- String.sub value ~pos:0 ~len:delete_from ^ String.drop_prefix value cursor;
        cursor <- delete_from)

    method private delete_word_forward : unit =
      if cursor < String.length value
      then (
        let old_cursor = cursor in
        self#move_word_forwards;
        let delete_to = cursor in
        cursor <- old_cursor;
        value <- String.sub value ~pos:0 ~len:cursor ^ String.drop_prefix value delete_to)

    method private move_word_backwards : unit =
      if cursor > 0 then cursor <- Word_navigation.find_word_backward value cursor

    method private move_word_forwards : unit =
      if cursor < String.length value
      then cursor <- Word_navigation.find_word_forward value cursor

    method private handle_paste (pasted_text : string) : unit =
      let clean_text =
        String.concat
          (String.split_on_chars pasted_text ~on:[ '\r'; '\n'; '\t' ])
          ~sep:"    "
      in
      value
      <- String.sub value ~pos:0 ~len:cursor
         ^ clean_text
         ^ String.drop_prefix value cursor;
      cursor <- cursor + String.length clean_text

    method render (width : int) : string array =
      let available_width = width - Utils.visible_width prompt in
      if available_width <= 0
      then [| Utils.truncate_to_width ~ellipsis:"" prompt width |]
      else if String.is_empty value && not (String.is_empty placeholder)
      then (
        let placeholder_text =
          Utils.truncate_to_width ~ellipsis:"" placeholder available_width
        in
        match Utils.graphemes placeholder_text with
        | at_cursor :: _ ->
          let after_cursor =
            String.drop_prefix placeholder_text (String.length at_cursor)
          in
          let marker = if focused then Tui.cursor_marker else "" in
          let cursor_char = Tui.render_fake_cursor (placeholder_style at_cursor) in
          let text_with_cursor = marker ^ cursor_char ^ placeholder_style after_cursor in
          let padding =
            String.make
              (Int.max 0 (available_width - Utils.visible_width text_with_cursor))
              ' '
          in
          [| prompt ^ text_with_cursor ^ padding |]
        | [] -> [| prompt |])
      else (
        let total_width = Utils.visible_width value in
        let visible_text, cursor_display =
          if total_width < available_width
          then value, cursor
          else (
            let scroll_width =
              if cursor = String.length value
              then available_width - 1
              else available_width
            in
            let cursor_col = Utils.visible_width (String.sub value ~pos:0 ~len:cursor) in
            if scroll_width > 0
            then (
              let half_width = scroll_width / 2 in
              let start_col =
                if cursor_col < half_width
                then 0
                else if cursor_col > total_width - half_width
                then Int.max 0 (total_width - scroll_width)
                else Int.max 0 (cursor_col - half_width)
              in
              let visible_text =
                Utils.slice_by_column value start_col scroll_width ~strict:true
              in
              let before_cursor =
                Utils.slice_by_column
                  value
                  start_col
                  (Int.max 0 (cursor_col - start_col))
                  ~strict:true
              in
              visible_text, String.length before_cursor)
            else "", 0)
        in
        let at_cursor, after_cursor =
          let rest = String.drop_prefix visible_text cursor_display in
          match Utils.graphemes rest with
          | first :: _ -> first, String.drop_prefix rest (String.length first)
          | [] -> " ", ""
        in
        let before_cursor = String.sub visible_text ~pos:0 ~len:cursor_display in
        let marker = if focused then Tui.cursor_marker else "" in
        let cursor_char = Tui.render_fake_cursor at_cursor in
        let text_with_cursor = before_cursor ^ marker ^ cursor_char ^ after_cursor in
        let visual_length = Utils.visible_width text_with_cursor in
        let padding = String.make (Int.max 0 (available_width - visual_length)) ' ' in
        [| prompt ^ text_with_cursor ^ padding |])
  end
