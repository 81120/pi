open Core

class text ?(text_value = "") ?(padding_x = 1) ?(padding_y = 1) ?bg_fn () =
  object (self)
    inherit Component.component
    val mutable text : string = text_value
    val mutable padding_x : int = padding_x
    val mutable padding_y : int = padding_y
    val mutable bg_fn : (string -> string) option = bg_fn
    val mutable cached_text : string option = None
    val mutable cached_width : int option = None
    val mutable cached_lines : string array option = None

    method private drop_cache : unit =
      cached_text <- None;
      cached_width <- None;
      cached_lines <- None

    method set_text (new_text : string) : unit =
      if not (String.equal new_text text)
      then (
        text <- new_text;
        self#drop_cache)

    method set_custom_bg_fn (fn : (string -> string) option) : unit =
      bg_fn <- fn;
      self#drop_cache

    method set_padding_x (n : int) : unit =
      padding_x <- n;
      self#invalidate

    method! invalidate : unit = self#drop_cache

    method private render_impl (width : int) : string array =
      let cache_hit =
        match cached_lines, cached_text, cached_width with
        | Some lines, Some t, Some w ->
          String.equal t text && Int.equal w width && not (Array.is_empty lines)
        | _ -> false
      in
      if cache_hit
      then (
        match cached_lines with
        | Some lines -> lines
        | None -> [||])
      else if String.is_empty (String.strip text)
      then (
        cached_text <- Some text;
        cached_width <- Some width;
        let result = [||] in
        cached_lines <- Some result;
        result)
      else (
        let normalized_text =
          String.concat (String.split_on_chars text ~on:[ '\t' ]) ~sep:"   "
        in
        let padding_x = Int.min padding_x (Int.max 0 ((width - 1) / 2)) in
        let content_width = Int.max 1 (width - (padding_x * 2)) in
        let wrapped_lines = Utils.wrap_text_with_ansi normalized_text content_width in
        let left_margin = String.make padding_x ' ' in
        let right_margin = left_margin in
        let content_lines =
          List.map wrapped_lines ~f:(fun line ->
            let line_with_margins = left_margin ^ line ^ right_margin in
            match bg_fn with
            | Some fn -> Utils.apply_background_to_line line_with_margins width fn
            | None ->
              let visible_len = Utils.visible_width line_with_margins in
              let padding_needed = Int.max 0 (width - visible_len) in
              line_with_margins ^ String.make padding_needed ' ')
        in
        let empty_line = String.make width ' ' in
        let empty_lines =
          List.init padding_y ~f:(fun _ ->
            match bg_fn with
            | Some fn -> Utils.apply_background_to_line empty_line width fn
            | None -> empty_line)
        in
        let result = Array.of_list (empty_lines @ content_lines @ empty_lines) in
        cached_text <- Some text;
        cached_width <- Some width;
        cached_lines <- Some result;
        if Array.length result > 0 then result else [| "" |])

    method render (width : int) : string array = self#render_impl width
  end
