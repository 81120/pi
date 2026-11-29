open Core

let make_virtual_terminal ~(width : int) ~(height : int) () =
  let columns = ref width in
  let rows = ref height in
  let input_handler = ref None in
  let resize_handler = ref None in
  let output = Buffer.create 4096 in
  let write_raw (data : string) : unit = Buffer.add_string output data in
  object
    method start ~sw ~on_input ~on_resize =
      ignore (sw : Eio.Switch.t);
      input_handler := Some on_input;
      resize_handler := Some on_resize

    method stop =
      input_handler := None;
      resize_handler := None

    method write (data : string) : unit = write_raw data
    method columns : int = !columns
    method rows : int = !rows
    method kitty_protocol_active : bool = false

    method move_by (lines : int) : unit =
      if lines > 0
      then write_raw ("\x1b[" ^ Int.to_string lines ^ "B")
      else if lines < 0
      then write_raw ("\x1b[" ^ Int.to_string (-lines) ^ "A")

    method hide_cursor : unit = write_raw "\x1b[?25l"
    method show_cursor : unit = write_raw "\x1b[?25h"
    method clear_line : unit = write_raw "\x1b[K"
    method clear_from_cursor : unit = write_raw "\x1b[J"
    method clear_screen : unit = write_raw "\x1b[2J\x1b[H"

    method set_title (title : string) : unit =
      write_raw ("\x1b]0;" ^ Utils.replace_control_characters title ^ "\x07")

    method set_progress (active : bool) : unit =
      write_raw (if active then "\x1b]9;4;3\x07" else "\x1b]9;4;0\x07")

    method inject_input (data : string) : unit =
      match !input_handler with
      | Some handler -> handler data
      | None -> ()

    method resize ~width ~height =
      columns := width;
      rows := height;
      match !resize_handler with
      | Some handler -> handler ()
      | None -> ()

    method get_output : string = Buffer.contents output
    method clear_output : unit = Buffer.clear output
  end
;;
