open Core

type sidebar_data =
  { sd_title : string
  ; sd_context_tokens : int
  ; sd_context_window : int
  ; sd_cost_usd : float
  ; sd_tools : string list
  ; sd_session : string
  ; sd_workspace : string
  ; sd_version : string
  }

let format_tokens (n : int) : string =
  if n >= 1_000_000
  then Printf.sprintf "%.1fM" (Int.to_float n /. 1_000_000.)
  else if n >= 1_000
  then Printf.sprintf "%.1fK" (Int.to_float n /. 1_000.)
  else Int.to_string n
;;

let percent_used ~(tokens : int) ~(context_window : int) : int =
  if context_window <= 0 then 0 else tokens * 100 / context_window
;;

let format_cost (cost : float) : string = Printf.sprintf "$%.2f" cost

let pad_line (line : string) (width : int) : string =
  let visible = Utils.visible_width line in
  if visible >= width then line else line ^ String.make (width - visible) ' '
;;

let trunc_line (line : string) (width : int) : string =
  if Utils.visible_width line <= width
  then line
  else Utils.truncate_to_width ~ellipsis:"…" line width
;;

class sidebar
  (get_data : unit -> sidebar_data)
  ?(padding_x : int = 2)
  ?(padding_y : int = 1)
  () =
  object
    inherit Component.component

    method render (width : int) : string array =
      let width = Int.max 1 width in
      let content_width = Int.max 1 (width - (padding_x * 2)) in
      let data = get_data () in
      let left = String.make padding_x ' ' in
      let render_line (text : string) : string =
        pad_line (left ^ trunc_line text content_width) width
      in
      let title =
        let title =
          if String.is_empty (String.strip data.sd_title)
          then "New session"
          else String.strip data.sd_title
        in
        let wrapped = Utils.wrap_text_with_ansi (Theme.bold title) content_width in
        List.take wrapped 3
      in
      let percent =
        percent_used ~tokens:data.sd_context_tokens ~context_window:data.sd_context_window
      in
      let tools =
        let shown = List.take data.sd_tools 6 in
        let extra = List.length data.sd_tools - List.length shown in
        let rows =
          List.map shown ~f:(fun name -> Theme.green "● " ^ name)
          @ if extra > 0 then [ Theme.dim (Printf.sprintf "+%d more" extra) ] else []
        in
        if List.is_empty rows then [ Theme.dim "none" ] else rows
      in
      let session_line =
        if String.is_empty (String.strip data.sd_session)
        then []
        else [ render_line (Theme.dim data.sd_session) ]
      in
      let body =
        List.map title ~f:render_line
        @ [ render_line "" ]
        @ [ render_line (Theme.bold "Context")
          ; render_line (format_tokens data.sd_context_tokens ^ Theme.dim " tokens")
          ; render_line (Int.to_string percent ^ Theme.dim "% used")
          ; render_line (format_cost data.sd_cost_usd ^ Theme.dim " spent")
          ; render_line ""
          ; render_line (Theme.bold "Session")
          ]
        @ session_line
        @ [ render_line ""; render_line (Theme.bold "Tools") ]
        @ List.map tools ~f:render_line
        @ [ render_line ""
          ; render_line (Theme.bold "Workspace")
          ; render_line (Theme.dim data.sd_workspace)
          ; render_line ""
          ; render_line (Theme.accent "/help" ^ Theme.dim " view docs")
          ; render_line ""
          ; render_line (Theme.green "● " ^ Theme.dim ("baymax " ^ data.sd_version))
          ]
      in
      let top = List.init padding_y ~f:(fun _ -> render_line "") in
      Array.of_list (top @ body)
  end
