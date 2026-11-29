open Core

let sgr (codes : string list) : string = "\x1b[" ^ String.concat codes ~sep:";" ^ "m"

let styled ~(open_ : string) ~(close : string) (s : string) : string =
  if String.is_empty s then "" else open_ ^ s ^ close
;;

let bold (s : string) : string = styled s ~open_:(sgr [ "1" ]) ~close:(sgr [ "22" ])
let dim (s : string) : string = styled s ~open_:(sgr [ "2" ]) ~close:(sgr [ "22" ])
let italic (s : string) : string = styled s ~open_:(sgr [ "3" ]) ~close:(sgr [ "23" ])
let underline (s : string) : string = styled s ~open_:(sgr [ "4" ]) ~close:(sgr [ "24" ])
let blink (s : string) : string = styled s ~open_:(sgr [ "5" ]) ~close:(sgr [ "25" ])
let inverse (s : string) : string = styled s ~open_:(sgr [ "7" ]) ~close:(sgr [ "27" ])
let hidden (s : string) : string = styled s ~open_:(sgr [ "8" ]) ~close:(sgr [ "28" ])

let strikethrough (s : string) : string =
  styled s ~open_:(sgr [ "9" ]) ~close:(sgr [ "29" ])
;;

type basic_color =
  | Black
  | Red
  | Green
  | Yellow
  | Blue
  | Magenta
  | Cyan
  | White
  | Bright_black
  | Bright_red
  | Bright_green
  | Bright_yellow
  | Bright_blue
  | Bright_magenta
  | Bright_cyan
  | Bright_white

let fg_code = function
  | Black -> 30
  | Red -> 31
  | Green -> 32
  | Yellow -> 33
  | Blue -> 34
  | Magenta -> 35
  | Cyan -> 36
  | White -> 37
  | Bright_black -> 90
  | Bright_red -> 91
  | Bright_green -> 92
  | Bright_yellow -> 93
  | Bright_blue -> 94
  | Bright_magenta -> 95
  | Bright_cyan -> 96
  | Bright_white -> 97
;;

let fg (c : basic_color) (s : string) : string =
  styled s ~open_:(sgr [ Int.to_string (fg_code c) ]) ~close:(sgr [ "39" ])
;;

let bg (c : basic_color) (s : string) : string =
  styled s ~open_:(sgr [ Int.to_string (fg_code c + 10) ]) ~close:(sgr [ "49" ])
;;

let gray (s : string) : string = fg Bright_black s

let fg_rgb ~(r : int) ~(g : int) ~(b : int) (s : string) : string =
  styled
    s
    ~open_:(sgr [ "38"; "2"; Int.to_string r; Int.to_string g; Int.to_string b ])
    ~close:(sgr [ "39" ])
;;

let bg_rgb ~(r : int) ~(g : int) ~(b : int) (s : string) : string =
  styled
    s
    ~open_:(sgr [ "48"; "2"; Int.to_string r; Int.to_string g; Int.to_string b ])
    ~close:(sgr [ "49" ])
;;

let fg_256 (n : int) (s : string) : string =
  styled s ~open_:(sgr [ "38"; "5"; Int.to_string n ]) ~close:(sgr [ "39" ])
;;

let bg_256 (n : int) (s : string) : string =
  styled s ~open_:(sgr [ "48"; "5"; Int.to_string n ]) ~close:(sgr [ "49" ])
;;

let cyan (s : string) : string = fg Cyan s
