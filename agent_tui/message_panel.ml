open Core

class message_panel
  ?child
  ?(rail_color : Theme.color = Theme.accent_color)
  ?(background : Theme.color = Theme.panel_bg_color)
  ?(gap_style : string = Theme.default_style)
  ?(padding_x : int = 2)
  ?(padding_y : int = 1)
  ?(margin_bottom : int = 1)
  () =
  object (self)
    inherit Component.component

    val mutable child : Component.component option =
      Option.map child ~f:(fun c -> (c :> Component.component))

    method set_child : 'a. (#Component.component as 'a) -> unit =
      fun c -> child <- Some (c :> Component.component)

    method! invalidate : unit =
      match child with
      | Some c -> c#invalidate
      | None -> ()

    method private fit (line : string) (width : int) : string =
      if Utils.visible_width line <= width
      then line
      else Utils.truncate_to_width ~ellipsis:"…" line width

    method render (width : int) : string array =
      let width = Int.max 2 width in
      let body_width = width - 1 in
      let inner_width = Int.max 1 (body_width - (padding_x * 2)) in
      let child_lines =
        match child with
        | Some c -> Array.to_list (c#render inner_width)
        | None -> [ "" ]
      in
      let blanks = List.init padding_y ~f:(fun _ -> "") in
      let lines = blanks @ child_lines @ blanks in
      let rail = Theme.fg rail_color (Theme.bg background "▌") in
      let pad = String.make padding_x ' ' in
      let body_style = Theme.default_fg ^ Theme.bg_code background in
      let body_line (text : string) : string =
        rail
        ^ Theme.paint_line
            ~style:body_style
            ~width:body_width
            (pad ^ self#fit text inner_width)
      in
      let gap =
        List.init margin_bottom ~f:(fun _ -> Theme.paint_line ~style:gap_style ~width "")
      in
      Array.of_list (List.map lines ~f:body_line @ gap)
  end
