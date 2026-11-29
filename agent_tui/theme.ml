open Core

type color =
  { r : int
  ; g : int
  ; b : int
  }

let fg_code ({ r; g; b } : color) : string = Printf.sprintf "\x1b[38;2;%d;%d;%dm" r g b
let bg_code ({ r; g; b } : color) : string = Printf.sprintf "\x1b[48;2;%d;%d;%dm" r g b
let default_fg_color : color = { r = 192; g = 202; b = 245 }
let default_bg_color : color = { r = 26; g = 27; b = 38 }
let panel_bg_color : color = { r = 36; g = 40; b = 59 }
let panel_alt_bg_color : color = { r = 31; g = 35; b = 53 }
let dim_color : color = { r = 115; g = 122; b = 162 }
let border_color : color = { r = 59; g = 66; b = 97 }
let accent_color : color = { r = 255; g = 175; b = 135 }
let pink_color : color = { r = 215; g = 95; b = 135 }
let green_color : color = { r = 158; g = 206; b = 106 }
let red_color : color = { r = 219; g = 75; b = 75 }
let yellow_color : color = { r = 224; g = 175; b = 104 }
let blue_color : color = { r = 122; g = 162; b = 247 }
let fg (color : color) (s : string) : string = fg_code color ^ s ^ "\x1b[39m"
let bg (color : color) (s : string) : string = bg_code color ^ s ^ "\x1b[49m"
let bold (s : string) : string = "\x1b[1m" ^ s ^ "\x1b[22m"
let dim (s : string) : string = fg dim_color s
let border (s : string) : string = fg border_color s
let accent (s : string) : string = fg accent_color s
let pink (s : string) : string = fg pink_color s
let green (s : string) : string = fg green_color s
let red (s : string) : string = fg red_color s
let yellow (s : string) : string = fg yellow_color s
let blue (s : string) : string = fg blue_color s
let default_fg : string = fg_code default_fg_color
let default_bg : string = bg_code default_bg_color
let default_style : string = default_fg ^ default_bg
let panel_style : string = default_fg ^ bg_code panel_bg_color
let panel_alt_style : string = default_fg ^ bg_code panel_alt_bg_color

let reapply_style ~(style : string) (s : string) : string =
  s
  |> String.substr_replace_all ~pattern:"\x1b[0m" ~with_:("\x1b[0m" ^ style)
  |> String.substr_replace_all ~pattern:"\x1b[39m" ~with_:("\x1b[39m" ^ style)
  |> String.substr_replace_all ~pattern:"\x1b[49m" ~with_:("\x1b[49m" ^ style)
;;

let paint_line ~(style : string) ~(width : int) (line : string) : string =
  let padding = Int.max 0 (width - Utils.visible_width line) in
  style ^ reapply_style ~style (line ^ String.make padding ' ') ^ "\x1b[0m"
;;
