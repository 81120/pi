module Caml_unix = Unix
open Core

let default_ssh_escape_timeout_ms : int = 100

let resolve_escape_timeout_ms () : int =
  let configured = Option.bind (Sys.getenv "PI_TUI_ESC_TIMEOUT") ~f:Int.of_string_opt in
  match configured with
  | Some timeout when timeout > 0 -> timeout
  | _ ->
    if
      Option.is_some (Sys.getenv "SSH_CONNECTION")
      || Option.is_some (Sys.getenv "SSH_TTY")
    then default_ssh_escape_timeout_ms
    else Stdin_buffer.default_escape_timeout_ms
;;

let query_terminal_size () : (int * int) option =
  match Caml_unix.open_process_in "stty size" with
  | ic ->
    let result =
      match In_channel.input_line ic with
      | Some line ->
        (match String.split (String.strip line) ~on:' ' with
         | [ rows; columns ] ->
           (match Int.of_string_opt rows, Int.of_string_opt columns with
            | Some rows, Some columns when rows > 0 && columns > 0 -> Some (columns, rows)
            | _ -> None)
         | _ -> None)
      | None -> None
    in
    ignore (Caml_unix.close_process_in ic);
    result
  | exception _ -> None
;;

let terminal_progress_active_sequence : string = "\x1b]9;4;3\x07"
let terminal_progress_clear_sequence : string = "\x1b]9;4;0\x07"

class type terminal = object
  method start :
    sw:Eio.Switch.t -> on_input:(string -> unit) -> on_resize:(unit -> unit) -> unit

  method stop : unit
  method write : string -> unit
  method columns : int
  method rows : int
  method kitty_protocol_active : bool
  method move_by : int -> unit
  method hide_cursor : unit
  method show_cursor : unit
  method clear_line : unit
  method clear_from_cursor : unit
  method clear_screen : unit
  method set_title : string -> unit
  method set_progress : bool -> unit
end

let make_process_terminal ~env : terminal =
  let mono_clock = Eio.Stdenv.mono_clock env in
  let stdin_flow = Eio.Stdenv.stdin env in
  let stdout_flow = Eio.Stdenv.stdout env in
  let escape_timeout_ms = resolve_escape_timeout_ms () in
  let running = ref false in
  let saved_tio = ref None in
  let input_handler = ref None in
  let resize_handler = ref None in
  let stdin_buffer = ref None in
  let size_cache = ref None in
  let flush_deadline_ns = ref 0L in
  let progress_active = ref false in
  let at_exit_registered = ref false in
  let saved_winch_behavior = ref None in
  let winch = ref false in
  let write_raw (data : string) : unit =
    Eio.Flow.copy (Eio.Flow.string_source data) stdout_flow
  in
  let enter_raw_mode () : unit =
    match !saved_tio with
    | Some _ -> ()
    | None ->
      (match Caml_unix.tcgetattr Caml_unix.stdin with
       | tio ->
         saved_tio := Some tio;
         let raw =
           { tio with
             Caml_unix.c_icanon = false
           ; Caml_unix.c_echo = false
           ; Caml_unix.c_isig = false
           ; Caml_unix.c_ixon = false
           ; Caml_unix.c_ixoff = false
           ; Caml_unix.c_icrnl = false
           ; Caml_unix.c_opost = true
           ; Caml_unix.c_vmin = 1
           ; Caml_unix.c_vtime = 0
           }
         in
         Caml_unix.tcsetattr Caml_unix.stdin Caml_unix.TCSANOW raw
       | exception _ -> ())
  in
  let restore_mode () : unit =
    match !saved_tio with
    | Some tio ->
      saved_tio := None;
      (try Caml_unix.tcsetattr Caml_unix.stdin Caml_unix.TCSANOW tio with
       | _ -> ())
    | None -> ()
  in
  let refresh_size () : unit =
    match query_terminal_size () with
    | Some size -> size_cache := Some size
    | None -> ()
  in
  let restore_for_exit () : unit =
    restore_mode ();
    let data = "\x1b[?2004l\x1b[?25h" ^ terminal_progress_clear_sequence in
    let bytes = Bytes.of_string data in
    try ignore (Caml_unix.single_write Caml_unix.stdout bytes 0 (String.length data)) with
    | _ -> ()
  in
  let schedule_flush_timeout (buf : Stdin_buffer.t) : unit =
    if Stdin_buffer.has_pending buf
    then (
      let timeout_ms =
        match Stdin_buffer.pending buf with
        | `Escape -> escape_timeout_ms
        | `Sequence -> Stdin_buffer.default_sequence_timeout_ms
        | `None -> Stdin_buffer.default_sequence_timeout_ms
      in
      flush_deadline_ns
      := Int64.( + )
           (Mtime.to_uint64_ns (Eio.Time.Mono.now mono_clock))
           (Int64.of_int (timeout_ms * 1000_000)))
    else flush_deadline_ns := 0L
  in
  let read_loop (buf : Stdin_buffer.t) : unit =
    let cbuf = Cstruct.create 4096 in
    let continue_ = ref true in
    while !continue_ do
      if not !running
      then continue_ := false
      else (
        let n = Eio.Flow.single_read stdin_flow cbuf in
        if n = 0
        then continue_ := false
        else (
          Stdin_buffer.process buf (Cstruct.to_string ~len:n cbuf);
          schedule_flush_timeout buf))
    done
  in
  let flush_watchdog (buf : Stdin_buffer.t) : unit =
    let continue_ = ref true in
    while !continue_ do
      Eio.Time.Mono.sleep mono_clock 0.005;
      let deadline = !flush_deadline_ns in
      if Int64.compare deadline 0L > 0
      then (
        let now = Mtime.to_uint64_ns (Eio.Time.Mono.now mono_clock) in
        if Int64.compare now deadline >= 0
        then (
          flush_deadline_ns := 0L;
          Stdin_buffer.flush buf))
    done
  in
  let resize_watchdog () : unit =
    let continue_ = ref true in
    while !continue_ do
      Eio.Time.Mono.sleep mono_clock 0.05;
      if !winch
      then (
        winch := false;
        refresh_size ();
        match !resize_handler with
        | Some handler -> handler ()
        | None -> ())
    done
  in
  let progress_keepalive () : unit =
    let continue_ = ref true in
    while !continue_ do
      Eio.Time.Mono.sleep mono_clock 1.0;
      if !progress_active then write_raw terminal_progress_active_sequence
    done
  in
  object
    method start ~sw ~on_input ~on_resize =
      input_handler := Some on_input;
      resize_handler := Some on_resize;
      running := true;
      enter_raw_mode ();
      write_raw "\x1b[?2004h";
      if not !at_exit_registered
      then (
        at_exit_registered := true;
        Stdlib.at_exit restore_for_exit);
      (match !saved_winch_behavior with
       | Some _ -> ()
       | None ->
         let behavior =
           Stdlib.Sys.signal
             Stdlib.Sys.sigwinch
             (Stdlib.Sys.Signal_handle (fun _ -> winch := true))
         in
         saved_winch_behavior := Some behavior);
      let buf =
        Stdin_buffer.create
          ~on_data:(fun sequence ->
            match !input_handler with
            | Some handler -> handler sequence
            | None -> ())
          ~on_paste:(fun content ->
            match !input_handler with
            | Some handler -> handler ("\x1b[200~" ^ content ^ "\x1b[201~")
            | None -> ())
      in
      stdin_buffer := Some buf;
      refresh_size ();
      Eio.Fiber.fork_daemon ~sw (fun () ->
        read_loop buf;
        `Stop_daemon);
      Eio.Fiber.fork_daemon ~sw (fun () ->
        flush_watchdog buf;
        `Stop_daemon);
      Eio.Fiber.fork_daemon ~sw (fun () ->
        resize_watchdog ();
        `Stop_daemon);
      Eio.Fiber.fork_daemon ~sw (fun () ->
        progress_keepalive ();
        `Stop_daemon)

    method stop =
      if !progress_active then write_raw terminal_progress_clear_sequence;
      progress_active := false;
      running := false;
      write_raw "\x1b[?2004l";
      (match !saved_winch_behavior with
       | Some behavior ->
         saved_winch_behavior := None;
         (try Stdlib.Sys.set_signal Stdlib.Sys.sigwinch behavior with
          | _ -> ())
       | None -> ());
      stdin_buffer := None;
      input_handler := None;
      resize_handler := None;
      restore_mode ()

    method write (data : string) : unit = write_raw data

    method columns =
      match !size_cache with
      | Some (columns, _) -> columns
      | None ->
        (match Option.bind (Sys.getenv "COLUMNS") ~f:Int.of_string_opt with
         | Some columns when columns > 0 -> columns
         | _ -> 80)

    method rows =
      match !size_cache with
      | Some (_, rows) -> rows
      | None ->
        (match Option.bind (Sys.getenv "LINES") ~f:Int.of_string_opt with
         | Some rows when rows > 0 -> rows
         | _ -> 24)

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
      if active
      then (
        progress_active := true;
        write_raw terminal_progress_active_sequence)
      else (
        progress_active := false;
        write_raw terminal_progress_clear_sequence)
  end
;;
