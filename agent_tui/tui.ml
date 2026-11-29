open Core

let cursor_marker : string = "\x1b_pi:c\x07"
let fake_cursor_start : string = "\x1b_pi:fc\x07"
let fake_cursor_end : string = "\x1b_pi:/fc\x07"

let render_fake_cursor (text : string) : string =
  fake_cursor_start ^ text ^ fake_cursor_end
;;

let segment_reset : string = "\x1b[0m\x1b]8;;\x07"

type input_listener_result =
  [ `Consume
  | `Rewrite of string
  | `Continue
  ]

type input_listener = string -> input_listener_result

let starts_at (s : string) (pos : int) (prefix : string) : bool =
  pos + String.length prefix <= String.length s
  && String.equal (String.sub s ~pos ~len:(String.length prefix)) prefix
;;

let find_sub (s : string) (pattern : string) (from : int) : int option =
  let n = String.length s in
  let m = String.length pattern in
  if m = 0
  then Some (Int.min (Int.max from 0) n)
  else (
    let rec loop i =
      if i + m > n then None else if starts_at s i pattern then Some i else loop (i + 1)
    in
    if from < 0 then None else loop from)
;;

let split_on (s : string) (pattern : string) : string list =
  let m = String.length pattern in
  let n = String.length s in
  if m = 0
  then [ s ]
  else (
    let parts = ref [] in
    let start = ref 0 in
    let pos = ref 0 in
    while !pos <= n - m do
      if starts_at s !pos pattern
      then (
        parts := String.sub s ~pos:!start ~len:(!pos - !start) :: !parts;
        pos := !pos + m;
        start := !pos)
      else pos := !pos + 1
    done;
    List.rev (String.sub s ~pos:!start ~len:(n - !start) :: !parts))
;;

let remove_all (s : string) (pattern : string) : string =
  String.concat (split_on s pattern) ~sep:""
;;

let repeat (s : string) (n : int) : string =
  if n <= 0 then "" else String.concat (List.init n ~f:(fun _ -> s)) ~sep:""
;;

let strip_osc133_prefix (line : string) : string =
  let n = String.length line in
  let pos = ref 0 in
  let continue_ = ref true in
  while !continue_ do
    if
      starts_at line !pos "\x1b]133;"
      && !pos + 7 < n
      &&
      match line.[!pos + 6] with
      | 'A' | 'B' | 'C' -> true
      | _ -> false
    then (
      let c = line.[!pos + 7] in
      if Char.equal c '\007'
      then pos := !pos + 8
      else if Char.equal c '\x1b' && !pos + 8 < n && Char.equal line.[!pos + 8] '\\'
      then pos := !pos + 9
      else continue_ := false)
    else continue_ := false
  done;
  if !pos = 0 then line else String.drop_prefix line !pos
;;

let drop_focused_fake_cursor (line : string) : string =
  match find_sub line (cursor_marker ^ fake_cursor_start) 0 with
  | None -> line
  | Some index ->
    let start = index + String.length cursor_marker in
    let after_start = start + String.length fake_cursor_start in
    (match find_sub line fake_cursor_end after_start with
     | Some end_index ->
       String.sub line ~pos:0 ~len:start
       ^ String.sub line ~pos:after_start ~len:(end_index - after_start)
       ^ String.drop_prefix line (end_index + String.length fake_cursor_end)
     | None -> String.sub line ~pos:0 ~len:start ^ String.drop_prefix line after_start)
;;

let resolve_fake_cursors ~(show_hardware_cursor : bool) (lines : string array)
  : string array
  =
  Array.map lines ~f:(fun line ->
    match find_sub line fake_cursor_start 0 with
    | None -> line
    | Some _ ->
      let line = if show_hardware_cursor then drop_focused_fake_cursor line else line in
      let line = String.concat (split_on line fake_cursor_start) ~sep:"\x1b[7m" in
      String.concat (split_on line fake_cursor_end) ~sep:"\x1b[27m")
;;

let extract_cursor_position (lines : string array) (height : int) : (int * int) option =
  let count = Array.length lines in
  let viewport_top = Int.max 0 (count - height) in
  let rec loop row =
    if row < viewport_top
    then None
    else (
      let line = lines.(row) in
      match find_sub line cursor_marker 0 with
      | None -> loop (row - 1)
      | Some index ->
        let before_marker = String.sub line ~pos:0 ~len:index in
        let col = Utils.visible_width before_marker in
        lines.(row) <- remove_all line cursor_marker;
        Some (row, col))
  in
  loop (count - 1)
;;

let apply_line_resets (lines : string array) : string array =
  Array.map lines ~f:(fun line ->
    remove_all (Utils.normalize_terminal_output line) cursor_marker ^ segment_reset)
;;

let max_render_write_chars : int = 1024 * 1024

class bounded_writer ~(write : string -> unit) =
  object (self)
    val mutable buffer = Buffer.create (64 * 1024)
    val mutable written_chars = 0

    method append (value : string) : unit =
      Buffer.add_string buffer value;
      if Buffer.length buffer >= max_render_write_chars then self#flush

    method flush : unit =
      if Buffer.length buffer > 0
      then (
        write (Buffer.contents buffer);
        written_chars <- written_chars + Buffer.length buffer;
        Buffer.clear buffer)
  end

let min_render_interval_ms : int = 16

class tui
  ~(terminal : Terminal.terminal)
  ~(mono_clock : [> Eio.Time.Mono.ty ] Eio.Time.Mono.t)
  ?(show_hardware_cursor : bool = false)
  () =
  object (self)
    inherit Component.container
    val mutable stopped = true
    val mutable previous_lines : string array = [||]
    val mutable previous_width = 0
    val mutable previous_height = 0
    val mutable cursor_row = 0
    val mutable hardware_cursor_row = 0
    val mutable max_lines_rendered = 0
    val mutable previous_viewport_top = 0
    val mutable show_hardware_cursor = show_hardware_cursor
    val mutable clear_on_shrink = false
    val mutable full_redraw_count = 0
    val mutable render_requested = false
    val mutable last_render_ns : int64 = 0L
    val mutable focused : Component.component option = None
    val mutable input_listeners : input_listener list = []
    val mutable on_debug : (unit -> unit) option = None
    val mutable fiber_switch : Eio.Switch.t option = None
    method terminal : Terminal.terminal = terminal
    method sleep (seconds : float) : unit = Eio.Time.Mono.sleep mono_clock seconds
    method full_redraws : int = full_redraw_count
    method get_show_hardware_cursor : bool = show_hardware_cursor

    method fork_fiber (f : unit -> unit) : unit =
      match fiber_switch with
      | Some sw ->
        Eio.Fiber.fork_daemon ~sw (fun () ->
          f ();
          `Stop_daemon)
      | None -> ()

    method set_show_hardware_cursor (enabled : bool) : unit =
      if not (Bool.equal show_hardware_cursor enabled)
      then (
        show_hardware_cursor <- enabled;
        if not enabled then terminal#hide_cursor;
        self#request_render)

    method get_clear_on_shrink : bool = clear_on_shrink
    method set_clear_on_shrink (enabled : bool) : unit = clear_on_shrink <- enabled
    method get_focused_component : Component.component option = focused

    method set_focus (component_opt : Component.component option) : unit =
      (match focused with
       | Some c -> c#set_focused false
       | None -> ());
      focused <- component_opt;
      match component_opt with
      | Some c -> c#set_focused true
      | None -> ()

    method set_on_debug (f : (unit -> unit) option) : unit = on_debug <- f

    method add_input_listener (listener : input_listener) : unit -> unit =
      input_listeners <- listener :: input_listeners;
      fun () ->
        input_listeners
        <- List.filter input_listeners ~f:(fun l -> not (phys_equal l listener))

    method before_terminal_start : unit = ()
    method after_terminal_start : unit = ()

    method before_terminal_stop : unit =
      if Array.length previous_lines > 0
      then (
        terminal#write " ";
        let target_row = Array.length previous_lines in
        let line_diff = target_row - hardware_cursor_row in
        if line_diff > 0
        then terminal#write ("\x1b[" ^ Int.to_string line_diff ^ "B")
        else if line_diff < 0
        then terminal#write ("\x1b[" ^ Int.to_string (-line_diff) ^ "A");
        terminal#write "\r\n")

    method after_terminal_stop : unit = ()

    method start ~sw : unit =
      stopped <- false;
      fiber_switch <- Some sw;
      self#before_terminal_start;
      terminal#start
        ~sw
        ~on_input:(fun data -> self#handle_terminal_input data)
        ~on_resize:(fun () -> self#request_render);
      self#after_terminal_start;
      terminal#hide_cursor;
      Eio.Fiber.fork_daemon ~sw (fun () ->
        while not stopped do
          if render_requested
          then (
            let now = Mtime.to_uint64_ns (Eio.Time.Mono.now mono_clock) in
            let elapsed_ms =
              Int64.to_int_trunc (Int64.( - ) now last_render_ns) / 1_000_000
            in
            if elapsed_ms >= min_render_interval_ms then self#do_render)
          else Eio.Time.Mono.sleep mono_clock 0.004
        done;
        `Stop_daemon);
      self#request_render

    method stop : unit =
      stopped <- true;
      self#before_terminal_stop;
      terminal#show_cursor;
      terminal#stop;
      self#after_terminal_stop

    method request_render : unit = render_requested <- true

    method render_now : unit =
      render_requested <- false;
      self#do_render

    method reset_render_state : unit =
      previous_lines <- [||];
      previous_width <- -1;
      previous_height <- -1;
      cursor_row <- 0;
      hardware_cursor_row <- 0;
      max_lines_rendered <- 0;
      previous_viewport_top <- 0

    method private handle_terminal_input (data : string) : unit =
      if not stopped
      then (
        let current = ref data in
        let consumed = ref (List.is_empty input_listeners) in
        List.iter input_listeners ~f:(fun listener ->
          if not !consumed
          then (
            match listener !current with
            | `Consume -> consumed := true
            | `Rewrite s -> current := s
            | `Continue -> ()));
        if (not !consumed) && String.length !current > 0
        then (
          match on_debug with
          | Some debug when Keys.matches_key !current "shift+ctrl+d" -> debug ()
          | _ ->
            (match focused with
             | Some c ->
               c#handle_input !current;
               self#do_render
             | None -> ())))

    method
      private position_hardware_cursor
      (cursor_pos : (int * int) option)
      (total_lines : int)
      : unit =
      match cursor_pos with
      | None -> terminal#hide_cursor
      | Some (row, col) ->
        if total_lines <= 0
        then terminal#hide_cursor
        else (
          let target_row = Int.max 0 (Int.min row (total_lines - 1)) in
          let target_col = Int.max 0 col in
          let row_delta = target_row - hardware_cursor_row in
          let buf = Buffer.create 16 in
          if row_delta > 0
          then Buffer.add_string buf ("\x1b[" ^ Int.to_string row_delta ^ "B")
          else if row_delta < 0
          then Buffer.add_string buf ("\x1b[" ^ Int.to_string (-row_delta) ^ "A");
          Buffer.add_string buf ("\x1b[" ^ Int.to_string (target_col + 1) ^ "G");
          if Buffer.length buf > 0 then terminal#write (Buffer.contents buf);
          hardware_cursor_row <- target_row;
          if show_hardware_cursor then terminal#show_cursor else terminal#hide_cursor)

    method private do_render : unit =
      if not stopped
      then (
        render_requested <- false;
        last_render_ns <- Mtime.to_uint64_ns (Eio.Time.Mono.now mono_clock);
        let module M = struct
          exception Return
        end
        in
        try
          let width = terminal#columns in
          let height = terminal#rows in
          let width_changed = previous_width <> 0 && previous_width <> width in
          let height_changed = previous_height <> 0 && previous_height <> height in
          let previous_buffer_length =
            if previous_height > 0
            then previous_viewport_top + previous_height
            else height
          in
          let prev_viewport_top =
            ref
              (if height_changed
               then Int.max 0 (previous_buffer_length - height)
               else previous_viewport_top)
          in
          let viewport_top = ref !prev_viewport_top in
          let hw_cursor = ref hardware_cursor_row in
          let compute_line_diff (target_row : int) : int =
            let current_screen_row = !hw_cursor - !prev_viewport_top in
            let target_screen_row = target_row - !viewport_top in
            target_screen_row - current_screen_row
          in
          let new_lines =
            ref
              (resolve_fake_cursors
                 ~show_hardware_cursor
                 (Array.map (self#render width) ~f:(fun line -> strip_osc133_prefix line)))
          in
          let cursor_pos = extract_cursor_position !new_lines height in
          new_lines := apply_line_resets !new_lines;
          let full_render (clear : bool) : unit =
            full_redraw_count <- full_redraw_count + 1;
            let output = new bounded_writer ~write:(fun d -> terminal#write d) in
            output#append "\x1b[?2026h";
            if clear then output#append "\x1b[2J\x1b[H\x1b[3J";
            Array.iteri !new_lines ~f:(fun i line ->
              if i > 0 then output#append "\r\n";
              output#append line);
            output#append "\x1b[?2026l";
            output#flush;
            cursor_row <- Int.max 0 (Array.length !new_lines - 1);
            hardware_cursor_row <- cursor_row;
            hw_cursor := cursor_row;
            if clear
            then max_lines_rendered <- Array.length !new_lines
            else
              max_lines_rendered <- Int.max max_lines_rendered (Array.length !new_lines);
            let buffer_length = Int.max height (Array.length !new_lines) in
            previous_viewport_top <- Int.max 0 (buffer_length - height);
            self#position_hardware_cursor cursor_pos (Array.length !new_lines);
            previous_lines <- !new_lines;
            previous_width <- width;
            previous_height <- height
          in
          if Array.length previous_lines = 0 && (not width_changed) && not height_changed
          then (
            full_render false;
            raise M.Return);
          if width_changed
          then (
            full_render true;
            raise M.Return);
          if height_changed
          then (
            full_render true;
            raise M.Return);
          if clear_on_shrink && Array.length !new_lines < max_lines_rendered
          then (
            full_render true;
            raise M.Return);
          let first_changed = ref (-1) in
          let last_changed = ref (-1) in
          let max_lines =
            Int.max (Array.length !new_lines) (Array.length previous_lines)
          in
          for i = 0 to max_lines - 1 do
            let old_line =
              if i < Array.length previous_lines then previous_lines.(i) else ""
            in
            let new_line = if i < Array.length !new_lines then !new_lines.(i) else "" in
            if not (String.equal old_line new_line)
            then (
              if !first_changed = -1 then first_changed := i;
              last_changed := i)
          done;
          let appended_lines = Array.length !new_lines > Array.length previous_lines in
          if appended_lines
          then (
            if !first_changed = -1 then first_changed := Array.length previous_lines;
            last_changed := Array.length !new_lines - 1);
          let append_start =
            appended_lines
            && !first_changed = Array.length previous_lines
            && !first_changed > 0
          in
          if !first_changed = -1
          then (
            self#position_hardware_cursor cursor_pos (Array.length !new_lines);
            previous_viewport_top <- !prev_viewport_top;
            previous_height <- height;
            raise M.Return);
          if !first_changed >= Array.length !new_lines
          then (
            if Array.length previous_lines > Array.length !new_lines
            then (
              let output = new bounded_writer ~write:(fun d -> terminal#write d) in
              output#append "\x1b[?2026h";
              let target_row = Int.max 0 (Array.length !new_lines - 1) in
              if target_row < !prev_viewport_top
              then (
                full_render true;
                raise M.Return);
              let line_diff = compute_line_diff target_row in
              if line_diff > 0
              then output#append ("\x1b[" ^ Int.to_string line_diff ^ "B")
              else if line_diff < 0
              then output#append ("\x1b[" ^ Int.to_string (-line_diff) ^ "A");
              output#append "\r";
              let extra_lines = Array.length previous_lines - Array.length !new_lines in
              if extra_lines > height
              then (
                full_render true;
                raise M.Return);
              let clear_start_offset = if Array.length !new_lines = 0 then 0 else 1 in
              if extra_lines > 0 && clear_start_offset > 0
              then output#append ("\x1b[" ^ Int.to_string clear_start_offset ^ "B");
              for i = 0 to extra_lines - 1 do
                output#append "\r\x1b[2K";
                if i < extra_lines - 1 then output#append "\x1b[1B"
              done;
              let move_back = Int.max 0 (extra_lines - 1 + clear_start_offset) in
              if move_back > 0 then output#append ("\x1b[" ^ Int.to_string move_back ^ "A");
              output#append "\x1b[?2026l";
              output#flush;
              cursor_row <- target_row;
              hardware_cursor_row <- target_row;
              hw_cursor := target_row);
            self#position_hardware_cursor cursor_pos (Array.length !new_lines);
            previous_lines <- !new_lines;
            previous_width <- width;
            previous_height <- height;
            previous_viewport_top <- !prev_viewport_top;
            raise M.Return);
          if !first_changed < !prev_viewport_top
          then (
            full_render true;
            raise M.Return);
          let output = new bounded_writer ~write:(fun d -> terminal#write d) in
          output#append "\x1b[?2026h";
          let prev_viewport_bottom = !prev_viewport_top + height - 1 in
          let move_target_row =
            if append_start then !first_changed - 1 else !first_changed
          in
          if move_target_row > prev_viewport_bottom
          then (
            let current_screen_row =
              Int.max 0 (Int.min (height - 1) (!hw_cursor - !prev_viewport_top))
            in
            let move_to_bottom = height - 1 - current_screen_row in
            if move_to_bottom > 0
            then output#append ("\x1b[" ^ Int.to_string move_to_bottom ^ "B");
            let scroll = move_target_row - prev_viewport_bottom in
            output#append (repeat "\r\n" scroll);
            prev_viewport_top := !prev_viewport_top + scroll;
            viewport_top := !viewport_top + scroll;
            hw_cursor := move_target_row);
          let line_diff = compute_line_diff move_target_row in
          if line_diff > 0
          then output#append ("\x1b[" ^ Int.to_string line_diff ^ "B")
          else if line_diff < 0
          then output#append ("\x1b[" ^ Int.to_string (-line_diff) ^ "A");
          output#append (if append_start then "\r\n" else "\r");
          let render_end = Int.min !last_changed (Array.length !new_lines - 1) in
          for i = !first_changed to render_end do
            if i > !first_changed then output#append "\r\n";
            output#append "\x1b[2K";
            if Utils.visible_width !new_lines.(i) > width
            then (
              self#stop;
              failwith
                (Printf.sprintf
                   "Rendered line %d exceeds terminal width (%d > %d)"
                   i
                   (Utils.visible_width !new_lines.(i))
                   width));
            output#append !new_lines.(i)
          done;
          let final_cursor_row = ref render_end in
          if Array.length previous_lines > Array.length !new_lines
          then (
            if render_end < Array.length !new_lines - 1
            then (
              let move_down = Array.length !new_lines - 1 - render_end in
              output#append ("\x1b[" ^ Int.to_string move_down ^ "B");
              final_cursor_row := Array.length !new_lines - 1);
            let extra_lines = Array.length previous_lines - Array.length !new_lines in
            for _ = Array.length !new_lines to Array.length previous_lines - 1 do
              output#append "\r\n\x1b[2K"
            done;
            output#append ("\x1b[" ^ Int.to_string extra_lines ^ "A"));
          output#append "\x1b[?2026l";
          output#flush;
          cursor_row <- Int.max 0 (Array.length !new_lines - 1);
          hardware_cursor_row <- !final_cursor_row;
          hw_cursor := !final_cursor_row;
          max_lines_rendered <- Int.max max_lines_rendered (Array.length !new_lines);
          previous_viewport_top
          <- Int.max !prev_viewport_top (!final_cursor_row - height + 1);
          self#position_hardware_cursor cursor_pos (Array.length !new_lines);
          previous_lines <- !new_lines;
          previous_width <- width;
          previous_height <- height
        with
        | M.Return -> ())
  end
