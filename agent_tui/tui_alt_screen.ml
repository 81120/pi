open Core

let enter_alt_screen : string = "\x1b[?1049h"
let exit_alt_screen : string = "\x1b[?1049l"
let disable_autowrap : string = "\x1b[?7l"
let enable_autowrap : string = "\x1b[?7h"
let begin_synchronized_output : string = "\x1b[?2026h"
let end_synchronized_output : string = "\x1b[?2026l"
let page_scroll_overlap : int = 4
let enable_mouse_tracking : string = "\x1b[?1000h\x1b[?1006h"
let disable_mouse_tracking : string = "\x1b[?1006l\x1b[?1000l"
let mouse_wheel_lines : int = 3

let parse_sgr_mouse (data : string) : (int * bool) option =
  if
    String.is_prefix data ~prefix:"\x1b[<"
    && (String.is_suffix data ~suffix:"M" || String.is_suffix data ~suffix:"m")
    && String.length data >= 6
  then (
    let body = String.sub data ~pos:3 ~len:(String.length data - 4) in
    let press = String.is_suffix data ~suffix:"M" in
    match String.split body ~on:';' with
    | cb :: _ -> Option.map (Int.of_string_opt cb) ~f:(fun b -> b, press)
    | [] -> None)
  else None
;;

let parse_legacy_mouse (data : string) : (int * bool) option =
  if String.is_prefix data ~prefix:"\x1b[M" && String.length data >= 6
  then (
    let button = Char.to_int (String.get data 3) - 32 in
    if button >= 0 then Some (button, true) else None)
  else None
;;

let parse_mouse (data : string) : (int * bool) option =
  match parse_sgr_mouse data with
  | Some report -> Some report
  | None -> parse_legacy_mouse data
;;

class tui_alt_screen
  ~(terminal : Terminal.terminal)
  ~(mono_clock : [> Eio.Time.Mono.ty ] Eio.Time.Mono.t)
  ?(show_hardware_cursor : bool = false)
  () =
  object (self)
    inherit Tui.tui ~terminal ~mono_clock ~show_hardware_cursor ()
    val mutable layout_tree : Layout.tree option = None
    val mutable alt_screen_active = false
    val mutable previous_screen : string array = [||]
    val mutable scroll_keys_enabled = true
    val mutable primary_scroll_view : Scroll_view.scroll_view option = None
    val mutable default_style : string option = None

    method set_layout_tree (tree : Layout.tree option) : unit =
      layout_tree <- tree;
      previous_screen <- [||];
      self#request_render

    method set_default_style (style : string option) : unit =
      default_style <- style;
      previous_screen <- [||];
      self#request_render

    method set_scroll_keys_enabled (enabled : bool) : unit =
      scroll_keys_enabled <- enabled

    method get_primary_scroll_view : Scroll_view.scroll_view option = primary_scroll_view
    method private scroll_target : Scroll_view.scroll_view option = primary_scroll_view

    method scroll_by (lines : int) : unit =
      match self#scroll_target with
      | Some sv ->
        let before = sv#scroll_top in
        ignore (sv#scroll_by lines);
        if not (Int.equal before sv#scroll_top) then self#request_render
      | None -> ()

    method scroll_to_top : unit =
      match self#scroll_target with
      | Some sv ->
        let before = sv#scroll_top in
        sv#scroll_to_start;
        if not (Int.equal before sv#scroll_top) then self#request_render
      | None -> ()

    method scroll_to_bottom : unit =
      match self#scroll_target with
      | Some sv ->
        let before = sv#scroll_top in
        sv#scroll_to_end;
        if not (Int.equal before sv#scroll_top) then self#request_render
      | None -> ()

    method! before_terminal_start : unit =
      alt_screen_active <- true;
      previous_screen <- [||];
      previous_width <- 0;
      previous_height <- 0;
      terminal#write
        (enter_alt_screen
         ^ disable_autowrap
         ^ enable_mouse_tracking
         ^ "\x1b[2J\x1b[H\x1b[?25l")

    method! before_terminal_stop : unit = ()

    method! after_terminal_stop : unit =
      if alt_screen_active
      then (
        alt_screen_active <- false;
        terminal#write
          (begin_synchronized_output
           ^ exit_alt_screen
           ^ disable_mouse_tracking
           ^ enable_autowrap
           ^ "\x1b[?25h"
           ^ end_synchronized_output))

    method! private do_render : unit =
      if (not stopped) && alt_screen_active
      then (
        render_requested <- false;
        last_render_ns <- Mtime.to_uint64_ns (Eio.Time.Mono.now mono_clock);
        match layout_tree with
        | None -> ()
        | Some tree ->
          let width = Int.max 1 terminal#columns in
          let height = Int.max 1 terminal#rows in
          let frame = Layout.render_layout_frame tree ~width ~height in
          primary_scroll_view <- frame.Layout.f_primary_scroll_view;
          let screen =
            Tui.resolve_fake_cursors ~show_hardware_cursor frame.Layout.f_lines
          in
          let cursor_pos = Tui.extract_cursor_position screen height in
          let screen = Tui.apply_line_resets screen in
          let screen =
            Array.map screen ~f:(fun line ->
              if Utils.visible_width line <= width
              then line
              else Utils.slice_by_column line 0 width ~strict:true)
          in
          let screen =
            match default_style with
            | None -> screen
            | Some style ->
              Array.map screen ~f:(fun line -> Theme.paint_line ~style ~width line)
          in
          let full_redraw =
            Array.length previous_screen = 0
            || (not (Int.equal previous_width width))
            || not (Int.equal previous_height height)
          in
          let buffer = Buffer.create (64 * 1024) in
          Buffer.add_string buffer begin_synchronized_output;
          if full_redraw
          then (
            full_redraw_count <- full_redraw_count + 1;
            Buffer.add_string buffer "\x1b[2J");
          for row = 0 to height - 1 do
            let line = screen.(row) in
            let old_line =
              if row < Array.length previous_screen then previous_screen.(row) else ""
            in
            if full_redraw || not (String.equal line old_line)
            then (
              Buffer.add_string buffer ("\x1b[" ^ Int.to_string (row + 1) ^ ";1H\x1b[2K");
              Buffer.add_string buffer line)
          done;
          (match cursor_pos with
           | Some (cursor_row, cursor_col) ->
             Buffer.add_string
               buffer
               ("\x1b["
                ^ Int.to_string (cursor_row + 1)
                ^ ";"
                ^ Int.to_string (Int.min width cursor_col + 1)
                ^ "H");
             Buffer.add_string
               buffer
               (if show_hardware_cursor then "\x1b[?25h" else "\x1b[?25l")
           | None -> Buffer.add_string buffer "\x1b[?25l");
          Buffer.add_string buffer end_synchronized_output;
          terminal#write (Buffer.contents buffer);
          previous_screen <- screen;
          previous_width <- width;
          previous_height <- height)

    initializer
      let page_amount () =
        match self#scroll_target with
        | Some sv -> Int.max 1 (sv#viewport_height - page_scroll_overlap)
        | None -> 1
      in
      let _remove_scroll_listener =
        self#add_input_listener (fun data ->
          match parse_mouse data with
          | Some (64, true) ->
            if scroll_keys_enabled then self#scroll_by (-mouse_wheel_lines);
            `Consume
          | Some (65, true) ->
            if scroll_keys_enabled then self#scroll_by mouse_wheel_lines;
            `Consume
          | Some _ -> `Consume
          | None ->
            if not scroll_keys_enabled
            then `Continue
            else (
              let handled =
                if Keybindings.matches data "tui.altScreen.pageUp"
                then (
                  self#scroll_by (-page_amount ());
                  true)
                else if Keybindings.matches data "tui.altScreen.pageDown"
                then (
                  self#scroll_by (page_amount ());
                  true)
                else if Keybindings.matches data "tui.altScreen.top"
                then (
                  self#scroll_to_top;
                  true)
                else if Keybindings.matches data "tui.altScreen.bottom"
                then (
                  self#scroll_to_bottom;
                  true)
                else false
              in
              if handled then `Consume else `Continue))
      in
      ()
  end
