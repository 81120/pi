open Core

type status_data =
  { st_working : bool
  ; st_tokens : int
  ; st_context_window : int
  ; st_cost_usd : float
  ; st_hints : string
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

class status_bar ?(padding_x : int = 0) (get_data : unit -> status_data) () =
  object
    inherit Component.component

    method render (width : int) : string array =
      let width = Int.max 1 width in
      let padding = Int.min padding_x (Int.max 0 ((width - 1) / 2)) in
      let content_width = Int.max 1 (width - (padding * 2)) in
      let data = get_data () in
      let state =
        if data.st_working then Theme.accent "● Working" else Theme.green "● Ready"
      in
      let usage =
        Printf.sprintf
          "%s (%d%%)"
          (format_tokens data.st_tokens)
          (percent_used ~tokens:data.st_tokens ~context_window:data.st_context_window)
      in
      let left =
        state ^ "  " ^ Theme.dim usage ^ "  " ^ Theme.dim (format_cost data.st_cost_usd)
      in
      let right = Theme.dim data.st_hints in
      let left_width = Utils.visible_width left in
      let right_width = Utils.visible_width right in
      let line =
        if left_width + 1 + right_width <= content_width
        then left ^ String.make (content_width - left_width - right_width) ' ' ^ right
        else if right_width + 1 <= content_width
        then
          Utils.truncate_to_width ~ellipsis:"…" left (content_width - right_width - 1)
          ^ " "
          ^ right
        else Utils.truncate_to_width ~ellipsis:"…" right content_width
      in
      let margin = String.make padding ' ' in
      [| Theme.paint_line ~style:Theme.panel_alt_style ~width (margin ^ line ^ margin) |]
  end
