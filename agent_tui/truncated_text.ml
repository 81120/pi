open Core

class truncated_text (text : string) ?(padding_x = 0) ?(padding_y = 0) () =
  object
    inherit Component.component

    method render (width : int) : string array =
      let result = ref [] in
      let empty_line = String.make width ' ' in
      for _ = 1 to padding_y do
        result := empty_line :: !result
      done;
      let available_width = Int.max 1 (width - (padding_x * 2)) in
      let single_line_text =
        match String.index text '\n' with
        | Some newline_index -> String.sub text ~pos:0 ~len:newline_index
        | None -> text
      in
      let display_text = Utils.truncate_to_width single_line_text available_width in
      let left_padding = String.make padding_x ' ' in
      let right_padding = String.make padding_x ' ' in
      let line_with_padding = left_padding ^ display_text ^ right_padding in
      let line_visible_width = Utils.visible_width line_with_padding in
      let padding_needed = Int.max 0 (width - line_visible_width) in
      let final_line = line_with_padding ^ String.make padding_needed ' ' in
      result := final_line :: !result;
      for _ = 1 to padding_y do
        result := empty_line :: !result
      done;
      Array.of_list (List.rev !result)
  end
