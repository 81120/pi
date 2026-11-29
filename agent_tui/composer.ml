open Core

class composer
  ?child
  ?(footer_left : unit -> string = fun () -> "")
  ?(footer_right : unit -> string = fun () -> "")
  ?(padding_x : int = 1)
  ?(padding_right : int = 0)
  ?(padding_y : int = 0)
  ?(footer_gap : int = 0)
  ?(margin_bottom : int = 0)
  ?(margin_style : string = Theme.default_style)
  ?(margin_x : int = 0)
  () =
  object (self)
    inherit Component.component

    val mutable child : Component.component option =
      Option.map child ~f:(fun c -> (c :> Component.component))

    val mutable footer_left = footer_left
    val mutable footer_right = footer_right

    method set_child : 'a. (#Component.component as 'a) -> unit =
      fun c -> child <- Some (c :> Component.component)

    method set_footer ~(left : unit -> string) ~(right : unit -> string) : unit =
      footer_left <- left;
      footer_right <- right

    method! invalidate : unit =
      match child with
      | Some c -> c#invalidate
      | None -> ()

    method private fit (line : string) (width : int) : string =
      if Utils.visible_width line <= width
      then line
      else Utils.truncate_to_width ~ellipsis:"…" line width

    method private footer_text (width : int) : string =
      let right = self#fit (footer_right ()) width in
      let right_width = Utils.visible_width right in
      let left_width =
        Int.max 0 (width - right_width - if right_width > 0 then 1 else 0)
      in
      let left = self#fit (footer_left ()) left_width in
      let left_width = Utils.visible_width left in
      let gap = Int.max 0 (width - left_width - right_width) in
      left ^ String.make gap ' ' ^ right

    method render (width : int) : string array =
      let width = Int.max 1 width in
      let margin = Int.min margin_x (Int.max 0 ((width - 1) / 2)) in
      let panel_width = Int.max 1 (width - (margin * 2)) in
      let trailing = padding_x + padding_right in
      let inner_width = Int.max 1 (panel_width - (padding_x * 2) - trailing - 2) in
      let pad = String.make padding_x ' ' in
      let right_pad = String.make padding_right ' ' in
      let content_line ~(first : bool) (text : string) : string =
        let prompt = if first then Theme.accent "❯" else " " in
        let text = self#fit text inner_width in
        let padding =
          String.make (Int.max 0 (inner_width - Utils.visible_width text)) ' '
        in
        pad ^ prompt ^ " " ^ pad ^ text ^ padding ^ pad ^ right_pad
      in
      let child_lines =
        match child with
        | Some c -> c#render inner_width
        | None -> [| "" |]
      in
      let content =
        Array.to_list child_lines
        |> List.mapi ~f:(fun i line -> content_line ~first:(Int.equal i 0) line)
      in
      let footer =
        pad
        ^ "  "
        ^ self#footer_text (Int.max 1 (panel_width - padding_x - 2 - padding_right))
      in
      let blank_row = String.make panel_width ' ' in
      let blank = List.init padding_y ~f:(fun _ -> blank_row) in
      let footer_blank = List.init footer_gap ~f:(fun _ -> blank_row) in
      let left = String.make margin ' ' in
      let block_rows =
        List.map
          (blank @ content @ footer_blank @ [ footer ] @ blank)
          ~f:(fun line ->
            let line =
              Theme.paint_line ~style:Theme.panel_style ~width:panel_width line
            in
            left ^ line ^ left)
      in
      let margin_rows =
        List.init margin_bottom ~f:(fun _ ->
          let line = Theme.paint_line ~style:margin_style ~width:panel_width blank_row in
          left ^ line ^ left)
      in
      Array.of_list (block_rows @ margin_rows)
  end
