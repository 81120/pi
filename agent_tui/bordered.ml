open Core

let horizontal_repeat (glyph : string) (n : int) : string =
  let count = Int.max 0 n in
  let buf = Buffer.create (String.length glyph * count) in
  for _ = 1 to count do
    Buffer.add_string buf glyph
  done;
  Buffer.contents buf
;;

class bordered
  ?(border_color : string -> string = Fun.id)
  ?(padding_x : int = 1)
  ?(padding_y : int = 0)
  ?(title : string option = None)
  () =
  object (self)
    inherit Component.component
    val mutable child : Component.component option = None
    val mutable border_color : string -> string = border_color
    val mutable padding_x = padding_x
    val mutable padding_y = padding_y
    val mutable title : string option = title

    method set_child : 'a. (#Component.component as 'a) -> unit =
      fun c -> child <- Some (c :> Component.component)

    method set_title (new_title : string option) : unit =
      if not (Option.equal String.equal title new_title) then title <- new_title

    method set_border_color (color : string -> string) : unit = border_color <- color

    method! invalidate : unit =
      match child with
      | Some c -> c#invalidate
      | None -> ()

    method private render_top (width : int) : string =
      let base = "╭" ^ horizontal_repeat "─" (width - 2) ^ "╮" in
      match title with
      | Some t when not (String.is_empty (String.strip t)) ->
        let label = " " ^ String.strip t ^ " " in
        let label_width = String.length label in
        if width < label_width + 4
        then border_color base
        else
          border_color
            ("╭─" ^ label ^ horizontal_repeat "─" (width - 3 - label_width) ^ "╮")
      | _ -> border_color base

    method private render_bottom (width : int) : string =
      border_color ("╰" ^ horizontal_repeat "─" (width - 2) ^ "╯")

    method render (width : int) : string array =
      match child with
      | None -> [| self#render_top width; self#render_bottom width |]
      | Some c ->
        let inner_width = Int.max 1 (width - 2 - (padding_x * 2)) in
        let content = c#render inner_width in
        let side = border_color "│" in
        let pad = String.make padding_x ' ' in
        let render_content_line (line : string) : string =
          let padded =
            if Utils.visible_width line < inner_width
            then line ^ String.make (inner_width - Utils.visible_width line) ' '
            else Utils.slice_by_column line 0 inner_width ~strict:true
          in
          side ^ pad ^ padded ^ pad ^ side
        in
        let top_padding =
          List.init padding_y ~f:(fun _ -> side ^ String.make (width - 2) ' ' ^ side)
        in
        let bottom_padding =
          List.init padding_y ~f:(fun _ -> side ^ String.make (width - 2) ' ' ^ side)
        in
        let lines =
          [ self#render_top width ]
          @ top_padding
          @ Array.to_list (Array.map content ~f:render_content_line)
          @ bottom_padding
          @ [ self#render_bottom width ]
        in
        Array.of_list lines
  end
