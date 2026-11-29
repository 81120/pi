open Core

class spacer ?(lines = 1) () =
  object
    inherit Component.component
    val mutable lines = lines
    method set_lines (n : int) : unit = lines <- n
    method render (_width : int) : string array = Array.init lines ~f:(fun _ -> "")
  end
