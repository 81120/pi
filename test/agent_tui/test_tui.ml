module Caml_unix = Unix
open Core

let check_parse_key (data : string) (expected : string option) : unit =
  Alcotest.(check (option string))
    ("parse_key " ^ String.escaped data)
    expected
    (Keys.parse_key data)
;;

let check_matches (data : string) (key_id : string) (expected : bool) : unit =
  Alcotest.(check bool)
    ("matches_key " ^ String.escaped data ^ " " ^ key_id)
    expected
    (Keys.matches_key data key_id)
;;

let test_matches_key_basics () =
  check_matches "\x1b" "escape" true;
  check_matches "\r" "enter" true;
  check_matches "\n" "enter" true;
  check_matches "\x1bOM" "enter" true;
  check_matches "\t" "tab" true;
  check_matches "\x7f" "backspace" true;
  check_matches " " "space" true;
  check_matches "\x00" "ctrl+space" true;
  check_matches "a" "a" true;
  check_matches "A" "shift+a" true;
  check_matches "\x1b[A" "up" true;
  check_matches "\x1b[B" "down" true;
  check_matches "\x1b[C" "right" true;
  check_matches "\x1b[D" "left" true;
  check_matches "\x1bOA" "up" true;
  check_matches "\x1bOH" "home" true;
  check_matches "\x1bOF" "end" true;
  check_matches "\x1b[3~" "delete" true;
  check_matches "\x1b[5~" "pageup" true;
  check_matches "\x1b[6~" "pagedown" true;
  check_matches "\x1b[2~" "insert" true;
  check_matches "\x1bOP" "f1" true;
  check_matches "\x1b[11~" "f1" true;
  check_matches "\x1b[[A" "f1" true;
  check_matches "\x1b[24~" "f12" true;
  ()
;;

let test_matches_key_modifiers () =
  check_matches "\x03" "ctrl+c" true;
  check_matches "\x01" "ctrl+a" true;
  check_matches "\x1c" "ctrl+\\" true;
  check_matches "\x1ba" "alt+a" true;
  check_matches "\x1bb" "alt+b" true;
  check_matches "\x1b\x7f" "alt+backspace" true;
  check_matches "\x1b\r" "alt+enter" true;
  check_matches "\x1b " "alt+space" true;
  check_matches "\x1bp" "alt+up" true;
  check_matches "\x1bn" "alt+down" true;
  check_matches "\x1bb" "alt+left" true;
  check_matches "\x1bf" "alt+right" true;
  check_matches "\x1b[1;5D" "ctrl+left" true;
  check_matches "\x1b[1;5C" "ctrl+right" true;
  check_matches "\x1b[1;2A" "shift+up" true;
  check_matches "\x1b[1;3B" "alt+down" true;
  check_matches "\x1b[Z" "shift+tab" true;
  check_matches "\x1b[3;5~" "ctrl+delete" true;
  check_matches "\x1b[5;2~" "shift+pageup" true;
  check_matches "\x1b[6;3~" "alt+pagedown" true;
  check_matches "\x1b[27;5;99~" "ctrl+c" true;
  check_matches "\x1b[27;1;97~" "a" true;
  check_matches "\x1b\x03" "ctrl+alt+c" true;
  check_matches "\x1b[A" "down" false;
  check_matches "b" "a" false;
  check_matches "\x03" "ctrl+d" false;
  check_matches "\x1b[1;5D" "ctrl+right" false;
  ()
;;

let test_parse_key () =
  check_parse_key "x" (Some "x");
  check_parse_key "\x1b" (Some "escape");
  check_parse_key "\r" (Some "enter");
  check_parse_key "\t" (Some "tab");
  check_parse_key "\x7f" (Some "backspace");
  check_parse_key " " (Some "space");
  check_parse_key "\x00" (Some "ctrl+space");
  check_parse_key "\x03" (Some "ctrl+c");
  check_parse_key "\x1b[Z" (Some "shift+tab");
  check_parse_key "\x1b[A" (Some "up");
  check_parse_key "\x1b[3;5~" (Some "ctrl+delete");
  check_parse_key "\x1b[1;2D" (Some "shift+left");
  check_parse_key "\x1b[1;5A" (Some "ctrl+up");
  check_parse_key "\x1b[27;5;99~" (Some "ctrl+c");
  check_parse_key "\x1b[27;2;65~" (Some "shift+a");
  check_parse_key "\x1b\x03" (Some "ctrl+alt+c");
  check_parse_key "\x1b\x1b" (Some "ctrl+alt+[");
  check_parse_key "\x1ba" (Some "alt+a");
  check_parse_key "A" (Some "A");
  check_parse_key "\x1b[\x1b[" None;
  check_parse_key "" None;
  ()
;;

let test_decode_printable_key () =
  Alcotest.(check (option string))
    "plain a"
    (Some "a")
    (Keys.decode_printable_key "\x1b[27;1;97~");
  Alcotest.(check (option string))
    "shift A"
    (Some "A")
    (Keys.decode_printable_key "\x1b[27;2;65~");
  Alcotest.(check (option string))
    "ctrl rejected"
    None
    (Keys.decode_printable_key "\x1b[27;5;97~");
  Alcotest.(check (option string))
    "plain data rejected"
    None
    (Keys.decode_printable_key "x");
  ()
;;

let test_parse_key_id () =
  (match Keys.parse_key_id "ctrl+shift+a" with
   | Some parsed ->
     Alcotest.(check string) "key" "a" parsed.pk_key;
     Alcotest.(check bool) "ctrl" true parsed.pk_ctrl;
     Alcotest.(check bool) "shift" true parsed.pk_shift;
     Alcotest.(check bool) "alt" false parsed.pk_alt;
     Alcotest.(check bool) "super" false parsed.pk_super
   | None -> Alcotest.fail "parse_key_id returned None");
  (match Keys.parse_key_id "ALT+SPACE" with
   | Some parsed ->
     Alcotest.(check string) "key" "space" parsed.pk_key;
     Alcotest.(check bool) "alt" true parsed.pk_alt;
     Alcotest.(check bool) "ctrl" false parsed.pk_ctrl
   | None -> Alcotest.fail "parse_key_id returned None");
  Alcotest.(check bool) "empty" true (Option.is_none (Keys.parse_key_id ""));
  Alcotest.(check bool)
    "unknown modifier"
    true
    (Option.is_none (Keys.parse_key_id "hyper+a"));
  ()
;;

let make_collector () : string list ref * string list ref * Stdin_buffer.t =
  let data = ref [] in
  let paste = ref [] in
  let t =
    Stdin_buffer.create
      ~on_data:(fun s -> data := s :: !data)
      ~on_paste:(fun s -> paste := s :: !paste)
  in
  data, paste, t
;;

let received (data : string list ref) : string list = List.rev !data

let test_stdin_plain_text () =
  let data, _, t = make_collector () in
  Stdin_buffer.process t "hello";
  Alcotest.(check (list string)) "chars" [ "h"; "e"; "l"; "l"; "o" ] (received data);
  Alcotest.(check bool) "no pending" false (Stdin_buffer.has_pending t);
  ()
;;

let test_stdin_utf8_char () =
  let data, _, t = make_collector () in
  Stdin_buffer.process t "\xc3\xa9z";
  Alcotest.(check (list string)) "utf8 split" [ "\xc3\xa9"; "z" ] (received data);
  ()
;;

let test_stdin_complete_sequence () =
  let data, _, t = make_collector () in
  Stdin_buffer.process t "\x1b[Ax";
  Alcotest.(check (list string)) "sequence then char" [ "\x1b[A"; "x" ] (received data);
  ()
;;

let test_stdin_incomplete_sequence () =
  let data, _, t = make_collector () in
  Stdin_buffer.process t "\x1b[";
  Alcotest.(check (list string)) "nothing emitted" [] (received data);
  Alcotest.(check bool) "has pending" true (Stdin_buffer.has_pending t);
  (match Stdin_buffer.pending t with
   | `Sequence -> ()
   | other ->
     Alcotest.failf
       "expected Sequence, got %s"
       (Stdlib.Obj.repr other |> Stdlib.Obj.tag |> Stdlib.string_of_int));
  Alcotest.(check string) "buffer" "\x1b[" (Stdin_buffer.get_buffer t);
  Stdin_buffer.process t "1;5D";
  Alcotest.(check (list string)) "completed across chunks" [ "\x1b[1;5D" ] (received data);
  Alcotest.(check bool) "flushed" false (Stdin_buffer.has_pending t);
  ()
;;

let test_stdin_pending_escape () =
  let data, _, t = make_collector () in
  Stdin_buffer.process t "\x1b";
  Alcotest.(check (list string)) "escape buffered" [] (received data);
  Alcotest.(check bool) "is pending escape" true (Stdin_buffer.is_pending_escape t);
  (match Stdin_buffer.pending t with
   | `Escape -> ()
   | _ -> Alcotest.fail "expected Escape");
  Stdin_buffer.process t "[";
  Alcotest.(check (list string)) "still buffered" [] (received data);
  Stdin_buffer.flush t;
  Alcotest.(check (list string)) "flush emits raw" [ "\x1b[" ] (received data);
  Alcotest.(check bool) "cleared" false (Stdin_buffer.has_pending t);
  ()
;;

let test_stdin_flush_raw_csi () =
  let data, _, t = make_collector () in
  Stdin_buffer.process t "\x1b[1";
  Stdin_buffer.flush t;
  Alcotest.(check (list string)) "raw flush" [ "\x1b[1" ] (received data);
  ()
;;

let test_stdin_flush_control_string_split () =
  let data, _, t = make_collector () in
  Stdin_buffer.process t "\x1b]1;";
  Stdin_buffer.flush t;
  Alcotest.(check (list string)) "alt recovered" [ "\x1b]"; "1"; ";" ] (received data);
  ()
;;

let test_stdin_bracketed_paste () =
  let data, paste, t = make_collector () in
  Stdin_buffer.process t "ab\x1b[200~pas";
  Alcotest.(check (list string)) "before paste" [ "a"; "b" ] (received data);
  Stdin_buffer.process t "te\x1b[201~";
  Alcotest.(check (list string)) "pasted" [ "paste" ] (List.rev !paste);
  Alcotest.(check (list string)) "no extra data" [ "a"; "b" ] (received data);
  Alcotest.(check bool) "empty buffer" false (Stdin_buffer.has_pending t);
  ()
;;

let test_stdin_high_byte_meta () =
  let data, _, t = make_collector () in
  Stdin_buffer.process t "\xe1";
  Alcotest.(check (list string)) "meta converted" [ "\x1ba" ] (received data);
  ()
;;

let test_stdin_clear () =
  let _, _, t = make_collector () in
  Stdin_buffer.process t "\x1b[";
  Stdin_buffer.clear t;
  Alcotest.(check bool) "cleared" false (Stdin_buffer.has_pending t);
  Alcotest.(check string) "empty buffer" "" (Stdin_buffer.get_buffer t);
  ()
;;

let test_resolve_escape_timeout () =
  Caml_unix.putenv "PI_TUI_ESC_TIMEOUT" "250";
  Alcotest.(check int) "override" 250 (Terminal.resolve_escape_timeout_ms ());
  Caml_unix.putenv "PI_TUI_ESC_TIMEOUT" "0";
  let fallback = Terminal.resolve_escape_timeout_ms () in
  Alcotest.(check bool)
    "zero falls back"
    true
    (fallback = Stdin_buffer.default_escape_timeout_ms || fallback = 100);
  Caml_unix.putenv "PI_TUI_ESC_TIMEOUT" "abc";
  Alcotest.(check bool)
    "invalid falls back"
    true
    (Terminal.resolve_escape_timeout_ms () = fallback);
  ()
;;

let test_virtual_terminal_output () =
  let t = Virtual_terminal.make_virtual_terminal ~width:80 ~height:24 () in
  Alcotest.(check int) "columns" 80 t#columns;
  Alcotest.(check int) "rows" 24 t#rows;
  Alcotest.(check bool) "no kitty" false t#kitty_protocol_active;
  t#hide_cursor;
  t#show_cursor;
  t#move_by 2;
  t#move_by (-3);
  t#clear_line;
  t#clear_from_cursor;
  t#clear_screen;
  t#set_progress true;
  t#set_progress false;
  t#set_title "x";
  t#write "hi";
  Alcotest.(check string)
    "output"
    "\x1b[?25l\x1b[?25h\x1b[2B\x1b[3A\x1b[K\x1b[J\x1b[2J\x1b[H\x1b]9;4;3\x07\x1b]9;4;0\x07\x1b]0;x\x07hi"
    t#get_output;
  t#clear_output;
  Alcotest.(check string) "cleared" "" t#get_output;
  ()
;;

let test_virtual_terminal_handlers () =
  Eio_main.run (fun _env ->
    Eio.Switch.run (fun sw ->
      let t = Virtual_terminal.make_virtual_terminal ~width:80 ~height:24 () in
      let inputs = ref [] in
      let resizes = ref 0 in
      t#start
        ~sw
        ~on_input:(fun s -> inputs := s :: !inputs)
        ~on_resize:(fun () -> incr resizes);
      t#inject_input "k";
      t#resize ~width:100 ~height:30;
      Alcotest.(check (list string)) "input handler" [ "k" ] (List.rev !inputs);
      Alcotest.(check int) "resize handler" 1 !resizes;
      Alcotest.(check int) "new columns" 100 t#columns;
      Alcotest.(check int) "new rows" 30 t#rows;
      t#stop;
      t#inject_input "ignored";
      t#resize ~width:10 ~height:10;
      Alcotest.(check (list string)) "stopped" [ "k" ] (List.rev !inputs);
      Alcotest.(check int) "no resize after stop" 1 !resizes))
;;

let test_process_terminal_create () =
  Eio_main.run (fun env ->
    let t = Terminal.make_process_terminal ~env in
    Alcotest.(check bool) "no kitty" false t#kitty_protocol_active;
    Alcotest.(check bool) "columns positive" true (t#columns > 0);
    Alcotest.(check bool) "rows positive" true (t#rows > 0))
;;

let test_utils_visible_width () =
  Alcotest.(check int) "ascii" 5 (Utils.visible_width "hello");
  Alcotest.(check int) "latin1" 5 (Utils.visible_width "h\xc3\xa9llo");
  Alcotest.(check int) "cjk" 4 (Utils.visible_width "\xe4\xbd\xa0\xe5\xa5\xbd");
  Alcotest.(check int) "ansi" 5 (Utils.visible_width "\x1b[31mhello\x1b[0m");
  Alcotest.(check int) "empty" 0 (Utils.visible_width "");
  ()
;;

let test_utils_truncate () =
  Alcotest.(check string) "no truncation" "hello" (Utils.truncate_to_width "hello" 8);
  Alcotest.(check string) "exact fit" "hello" (Utils.truncate_to_width "hello" 5);
  Alcotest.(check string)
    "padded"
    "hello   "
    (Utils.truncate_to_width ~pad:true "hello" 8);
  Alcotest.(check string) "empty padded" "   " (Utils.truncate_to_width ~pad:true "" 3);
  Alcotest.(check string)
    "no ellipsis"
    "hello w\x1b[0m"
    (Utils.truncate_to_width ~ellipsis:"" "hello world" 7);
  Alcotest.(check string)
    "cjk"
    "\xe4\xbd\xa0\x1b[0m"
    (Utils.truncate_to_width ~ellipsis:"" "\xe4\xbd\xa0\xe5\xa5\xbd" 2);
  ()
;;

let test_utils_graphemes () =
  Alcotest.(check (list string)) "ascii" [ "a"; "b" ] (Utils.graphemes "ab");
  Alcotest.(check (list string))
    "latin1"
    [ "h"; "\xc3\xa9" ]
    (Utils.graphemes "h\xc3\xa9");
  Alcotest.(check (list string))
    "cjk"
    [ "\xe4\xbd\xa0"; "\xe5\xa5\xbd" ]
    (Utils.graphemes "\xe4\xbd\xa0\xe5\xa5\xbd");
  Alcotest.(check (list string)) "empty" [] (Utils.graphemes "");
  ()
;;

let test_word_navigation () =
  let text = "hello world" in
  Alcotest.(check int) "backward from end" 6 (Word_navigation.find_word_backward text 11);
  Alcotest.(check int) "backward twice" 0 (Word_navigation.find_word_backward text 6);
  Alcotest.(check int) "backward at start" 0 (Word_navigation.find_word_backward text 0);
  Alcotest.(check int) "forward from start" 5 (Word_navigation.find_word_forward text 0);
  Alcotest.(check int) "forward twice" 11 (Word_navigation.find_word_forward text 5);
  Alcotest.(check int) "forward at end" 11 (Word_navigation.find_word_forward text 11);
  ()
;;

let test_keybindings () =
  Alcotest.(check bool)
    "left arrow"
    true
    (Keybindings.matches "\x1b[D" "tui.editor.cursorLeft");
  Alcotest.(check bool) "ctrl+b" true (Keybindings.matches "\x02" "tui.editor.cursorLeft");
  Alcotest.(check bool) "submit" true (Keybindings.matches "\r" "tui.input.submit");
  Alcotest.(check bool)
    "cancel escape"
    true
    (Keybindings.matches "\x1b" "tui.select.cancel");
  Alcotest.(check bool)
    "copy passthrough"
    true
    (Keybindings.matches "\x03" "tui.input.copy");
  Alcotest.(check bool)
    "unknown binding"
    false
    (Keybindings.matches "\r" "no.such.binding");
  Alcotest.(check bool)
    "wrong key"
    false
    (Keybindings.matches "\x1b[A" "tui.editor.cursorDown");
  Alcotest.(check (option int))
    "page down"
    (Some 5)
    (Keybindings.get_select_page_index "\x1b[6~" 0 10 5);
  Alcotest.(check (option int))
    "page up clamps"
    (Some 2)
    (Keybindings.get_select_page_index "\x1b[5~" 7 10 5);
  Alcotest.(check (option int))
    "not a page key"
    None
    (Keybindings.get_select_page_index "x" 0 10 5);
  ()
;;

let test_spacer () =
  let s = new Spacer.spacer ~lines:2 () in
  let lines = s#render 10 in
  Alcotest.(check int) "count" 2 (Array.length lines);
  Alcotest.(check string) "empty" "" lines.(0);
  s#set_lines 3;
  Alcotest.(check int) "updated" 3 (Array.length (s#render 10));
  ()
;;

let test_text_render () =
  let t = new Text.text ~text_value:"hello world" ~padding_x:1 ~padding_y:1 () in
  let lines = t#render 10 in
  Alcotest.(check int) "count" 4 (Array.length lines);
  Alcotest.(check string) "top padding" "          " lines.(0);
  Alcotest.(check string) "first line" " hello    " lines.(1);
  Alcotest.(check string) "second line" " world    " lines.(2);
  Alcotest.(check string) "bottom padding" "          " lines.(3);
  let empty = new Text.text ~text_value:"" () in
  Alcotest.(check int) "empty text renders nothing" 0 (Array.length (empty#render 10));
  ()
;;

let test_text_cache () =
  let t = new Text.text ~text_value:"hello" () in
  let a = t#render 10 in
  let b = t#render 10 in
  Alcotest.(check bool) "cached render" true (phys_equal a b);
  t#set_text "hello";
  Alcotest.(check bool) "same text keeps cache" true (phys_equal b (t#render 10));
  t#set_text "world";
  Alcotest.(check bool) "new text drops cache" false (phys_equal b (t#render 10));
  ()
;;

let test_truncated_text () =
  let t = new Truncated_text.truncated_text "hello world" () in
  let lines = t#render 10 in
  Alcotest.(check int) "one line" 1 (Array.length lines);
  Alcotest.(check string) "truncated" "hello w\x1b[0m...\x1b[0m" lines.(0);
  let short = new Truncated_text.truncated_text "hi" () in
  Alcotest.(check string) "padded to width" "hi        " (short#render 10).(0);
  ()
;;

let test_box () =
  let b = new Box.box ~padding_x:1 ~padding_y:1 () in
  Alcotest.(check int) "starts empty" 0 (List.length b#children);
  b#add_child (new Spacer.spacer ~lines:2 ());
  let lines = b#render 10 in
  Alcotest.(check int) "count" 4 (Array.length lines);
  Array.iter lines ~f:(fun line ->
    Alcotest.(check string) "padded blank" "          " line);
  Alcotest.(check bool) "cached render" true (phys_equal lines (b#render 10));
  b#set_padding_x 2;
  Alcotest.(check bool) "padding invalidates" false (phys_equal lines (b#render 10));
  Alcotest.(check int) "one child" 1 (List.length b#children);
  ()
;;

let select_theme : Select_list.select_list_theme =
  { Select_list.sl_selected_prefix = Fun.id
  ; sl_selected_text = Fun.id
  ; sl_description = Fun.id
  ; sl_scroll_info = Fun.id
  ; sl_no_match = Fun.id
  }
;;

let make_select_items () : Select_list.select_item list =
  List.init 10 ~f:(fun i ->
    { Select_list.si_value = "item" ^ Int.to_string i
    ; si_label = ""
    ; si_description = None
    })
;;

let check_selected (name : string) (expected : string) (sl : Select_list.select_list)
  : unit
  =
  match sl#get_selected_item with
  | Some item -> Alcotest.(check string) name expected item.Select_list.si_value
  | None -> Alcotest.fail (name ^ ": no selected item")
;;

let test_select_list () =
  let sl =
    new Select_list.select_list
      (make_select_items ())
      ~max_visible:3
      ~theme:select_theme
      ()
  in
  let lines = sl#render 20 in
  Alcotest.(check int) "visible lines" 4 (Array.length lines);
  Alcotest.(check string) "selected item" "\xe2\x86\x92 item0" lines.(0);
  Alcotest.(check string) "unselected item" "  item1" lines.(1);
  Alcotest.(check string) "scroll info" "  (1/10)" lines.(3);
  sl#handle_input "\x1b[B";
  check_selected "down" "item1" sl;
  sl#handle_input "\x1b[A";
  check_selected "back up" "item0" sl;
  sl#handle_input "\x1b[A";
  check_selected "wrap to last" "item9" sl;
  sl#handle_input "\x1b[5~";
  check_selected "page up" "item6" sl;
  let chosen = ref None in
  sl#set_on_select (Some (fun item -> chosen := Some item.Select_list.si_value));
  sl#handle_input "\r";
  Alcotest.(check (option string)) "confirm" (Some "item6") !chosen;
  let cancelled = ref false in
  sl#set_on_cancel (Some (fun () -> cancelled := true));
  sl#handle_input "\x1b";
  Alcotest.(check bool) "cancel" true !cancelled;
  sl#set_filter "item1";
  check_selected "filter resets selection" "item1" sl;
  Alcotest.(check int) "filtered render" 1 (Array.length (sl#render 20));
  sl#set_filter "zzz";
  Alcotest.(check string) "no match" "  No matching commands" (sl#render 20).(0);
  ()
;;

let make_test_tui env : Tui.tui =
  new Tui.tui
    ~terminal:
      (Virtual_terminal.make_virtual_terminal ~width:80 ~height:24 ()
        :> Terminal.terminal)
    ~mono_clock:(Eio.Stdenv.mono_clock env)
    ()
;;

let test_loader_render () =
  Eio_main.run (fun env ->
    let tui = make_test_tui env in
    let l = new Loader.loader tui Fun.id Fun.id ~message:"Working" () in
    let lines = l#render 20 in
    Alcotest.(check int) "blank line plus content" 2 (Array.length lines);
    Alcotest.(check string) "leading blank" "" lines.(0);
    Alcotest.(check bool)
      "shows message"
      true
      (String.is_substring lines.(1) ~substring:"Working");
    Alcotest.(check int) "padded to width" 20 (Utils.visible_width lines.(1));
    l#set_message "Done";
    Alcotest.(check bool)
      "message updated"
      true
      (String.is_substring (l#render 20).(1) ~substring:"Done");
    l#set_indicator (Some { Loader.li_frames = [ "x" ]; li_interval_ms = 100 });
    Alcotest.(check bool)
      "custom indicator"
      true
      (String.is_substring (l#render 20).(1) ~substring:"x Done"))
;;

let test_loader_static_record () =
  Eio_main.run (fun env ->
    let tui = make_test_tui env in
    let l = new Loader.loader tui Theme.yellow Theme.dim ~message:"Thinking..." () in
    l#set_indicator (Some { Loader.li_frames = []; li_interval_ms = 0 });
    l#set_message (Theme.yellow "✻" ^ Theme.dim " Thought (2s)");
    let lines = l#render 30 in
    let plain = Utils.strip_terminal_sequences lines.(1) in
    Alcotest.(check bool)
      "record line shown"
      true
      (String.is_substring plain ~substring:"✻ Thought (2s)");
    Alcotest.(check bool)
      "no spinner frame"
      true
      (List.for_all Loader.default_frames ~f:(fun frame ->
         not (String.is_substring plain ~substring:frame)));
    Alcotest.(check int) "padded to width" 30 (Utils.visible_width lines.(1)))
;;

let test_input_typing () =
  let i = new Input.input () in
  Alcotest.(check string) "starts empty" "" i#get_value;
  i#handle_input "a";
  i#handle_input "b";
  i#handle_input "c";
  Alcotest.(check string) "typed" "abc" i#get_value;
  i#handle_input "\x7f";
  Alcotest.(check string) "backspace" "ab" i#get_value;
  i#handle_input "\x1b[D";
  i#handle_input "\x1b[D";
  i#handle_input "X";
  Alcotest.(check string) "insert in middle" "Xab" i#get_value;
  i#set_value "hello";
  i#handle_input "\x1b[F";
  i#handle_input "Y";
  Alcotest.(check string) "append at end" "helloY" i#get_value;
  let submitted = ref None in
  i#set_on_submit (Some (fun v -> submitted := Some v));
  i#handle_input "\r";
  Alcotest.(check (option string)) "submit" (Some "helloY") !submitted;
  let escaped = ref false in
  i#set_on_escape (Some (fun () -> escaped := true));
  i#handle_input "\x1b";
  Alcotest.(check bool) "escape" true !escaped;
  ()
;;

let test_input_editing () =
  let i = new Input.input () in
  i#set_value "hello world";
  i#handle_input "\x1b[F";
  i#handle_input "\x17";
  Alcotest.(check string) "ctrl+w deletes word" "hello " i#get_value;
  i#handle_input "\x15";
  Alcotest.(check string) "ctrl+u clears line" "" i#get_value;
  i#set_value "hello world";
  i#handle_input "\x01";
  i#handle_input "\x1b[3~";
  Alcotest.(check string) "forward delete at start" "ello world" i#get_value;
  i#handle_input "\x0b";
  Alcotest.(check string) "ctrl+k from start" "" i#get_value;
  ()
;;

let test_input_movement () =
  let i = new Input.input () in
  i#set_value "hello world";
  i#handle_input "\x1b[1;5C";
  i#handle_input "\x0b";
  Alcotest.(check string) "word right then delete to end" "hello" i#get_value;
  let j = new Input.input () in
  j#set_value "hello world";
  j#handle_input "\x1b[1;5C";
  j#handle_input "\x1b[1;5D";
  j#handle_input "\x0b";
  Alcotest.(check string) "word right then word left then delete" "" j#get_value;
  ()
;;

let test_input_paste () =
  let i = new Input.input () in
  i#handle_input "\x1b[200~ab\ncd\x1b[201~";
  Alcotest.(check string) "paste converts newlines" "ab    cd" i#get_value;
  i#handle_input "\x1b[200~x";
  i#handle_input "y\x1b[201~";
  Alcotest.(check string) "paste split across chunks" "ab    cdxy" i#get_value;
  ()
;;

let test_input_render () =
  let i = new Input.input () in
  i#set_value "hello";
  let line = (i#render 20).(0) in
  Alcotest.(check bool) "prompt" true (String.is_prefix ~prefix:"> " line);
  Alcotest.(check bool) "value" true (String.is_substring line ~substring:"ello");
  Alcotest.(check bool)
    "fake cursor"
    true
    (String.is_substring line ~substring:"\x1b_pi:fc\x07");
  Alcotest.(check int) "padded to width" 20 (Utils.visible_width line);
  let long = new Input.input () in
  long#set_value (Tui.repeat "1234567890" 4);
  long#handle_input "\x1b[F";
  let scrolled = (long#render 20).(0) in
  Alcotest.(check bool)
    "scrolled to end"
    true
    (String.is_prefix ~prefix:"> 45678901234567890" scrolled);
  Alcotest.(check int) "scrolled width" 20 (Utils.visible_width scrolled);
  ()
;;

let test_input_placeholder () =
  let i =
    new Input.input
      ~options:
        { Input.io_prompt = "> "
        ; io_placeholder = "type here"
        ; io_placeholder_style = Fun.id
        }
      ()
  in
  let line = (i#render 20).(0) in
  Alcotest.(check bool)
    "placeholder visible"
    true
    (String.is_substring line ~substring:"ype here");
  Alcotest.(check bool)
    "placeholder fake cursor"
    true
    (String.is_substring line ~substring:"\x1b_pi:fc\x07");
  i#handle_input "h";
  Alcotest.(check bool)
    "placeholder gone"
    false
    (String.is_substring (i#render 20).(0) ~substring:"ype here");
  ()
;;

let chunk_repr (c : Editor.text_chunk) : string =
  Printf.sprintf
    "%S@%d..%d"
    c.Editor.tc_text
    c.Editor.tc_start_index
    c.Editor.tc_end_index
;;

let check_chunks
      (name : string)
      (expected : (string * int * int) list)
      (actual : Editor.text_chunk list)
  : unit
  =
  Alcotest.(check (list string))
    name
    (List.map expected ~f:(fun (t, s, e) -> Printf.sprintf "%S@%d..%d" t s e))
    (List.map actual ~f:chunk_repr)
;;

let test_editor_word_wrap () =
  check_chunks
    "simple wrap"
    [ "hello ", 0, 6; "world", 6, 11 ]
    (Editor.word_wrap_line "hello world" 9);
  check_chunks
    "hard break"
    [ "abc", 0, 3; "def", 3, 6; "gh", 6, 8 ]
    (Editor.word_wrap_line "abcdefgh" 3);
  check_chunks
    "cjk"
    [ "\xe4\xbd\xa0\xe5\xa5\xbd", 0, 6; "\xe4\xb8\x96\xe7\x95\x8c", 6, 12 ]
    (Editor.word_wrap_line "\xe4\xbd\xa0\xe5\xa5\xbd\xe4\xb8\x96\xe7\x95\x8c" 4);
  check_chunks "empty" [ "", 0, 0 ] (Editor.word_wrap_line "" 10);
  ()
;;

let test_editor_scroll_border () =
  Alcotest.(check string)
    "centered"
    "───── ↑ 2 more ─────"
    (Editor.create_scroll_border "↑" 2 20);
  Alcotest.(check string)
    "right aligned"
    "─ ↑ 2 more ──"
    (Editor.create_scroll_border "↑" 2 13);
  Alcotest.(check string) "narrow ellipsis" "..." (Editor.create_scroll_border "↑" 2 3);
  ()
;;

let plain_editor_theme : Editor.editor_theme = { Editor.et_border_color = Fun.id }

let test_editor_typing_and_submit () =
  Eio_main.run (fun env ->
    let tui = make_test_tui env in
    let e = new Editor.editor tui ~theme:plain_editor_theme () in
    Alcotest.(check string) "starts empty" "" e#get_text;
    e#handle_input "abc";
    Alcotest.(check string) "typed" "abc" e#get_text;
    e#handle_input "\n";
    Alcotest.(check string) "newline" "abc\n" e#get_text;
    e#handle_input "de";
    let submitted = ref None in
    e#set_on_submit (Some (fun text -> submitted := Some text));
    e#handle_input "\r";
    Alcotest.(check (option string)) "submit" (Some "abc\nde") !submitted;
    Alcotest.(check string) "cleared after submit" "" e#get_text;
    e#handle_input "x";
    e#handle_input "\x7f";
    Alcotest.(check string) "backspace" "" e#get_text;
    e#handle_input "\\";
    e#handle_input "\r";
    Alcotest.(check string) "backslash enter inserts newline" "\n" e#get_text)
;;

let test_editor_cursor () =
  Eio_main.run (fun env ->
    let tui = make_test_tui env in
    let e = new Editor.editor tui ~theme:plain_editor_theme () in
    e#set_text "hello world";
    e#handle_input "\x01";
    e#handle_input "\x1b[3~";
    Alcotest.(check string) "delete forward at start" "ello world" e#get_text;
    e#handle_input "\x1b[F";
    e#handle_input "\x7f";
    Alcotest.(check string) "backspace at end" "ello worl" e#get_text;
    e#handle_input "\n";
    e#handle_input "z";
    e#handle_input "\x1b[A";
    e#handle_input "\x1b[B";
    e#handle_input "Z";
    Alcotest.(check string) "up down keeps column" "ello worl\nzZ" e#get_text;
    e#handle_input "\x1b[H";
    e#handle_input "\x7f";
    Alcotest.(check string) "backspace at line start merges" "ello worlzZ" e#get_text)
;;

let test_editor_render () =
  Eio_main.run (fun env ->
    let tui = make_test_tui env in
    let e = new Editor.editor tui ~theme:plain_editor_theme () in
    e#set_text "hello world";
    let lines = e#render 10 in
    Alcotest.(check int) "border plus two wrapped lines" 4 (Array.length lines);
    Alcotest.(check string) "top border" (Tui.repeat "─" 10) lines.(0);
    Alcotest.(check string) "bottom border" (Tui.repeat "─" 10) lines.(3);
    Alcotest.(check bool)
      "first chunk"
      true
      (String.is_substring lines.(1) ~substring:"hello");
    Alcotest.(check bool)
      "second chunk"
      true
      (String.is_substring lines.(2) ~substring:"world");
    Alcotest.(check bool)
      "fake cursor on second chunk"
      true
      (String.is_substring lines.(2) ~substring:"\x1b_pi:fc\x07");
    Alcotest.(check bool)
      "no fake cursor on first chunk"
      false
      (String.is_substring lines.(1) ~substring:"\x1b_pi:fc\x07");
    let fresh = new Editor.editor tui ~theme:plain_editor_theme () in
    Alcotest.(check int) "fresh render" 3 (Array.length (fresh#render 10)))
;;

let test_editor_placeholder () =
  Eio_main.run (fun env ->
    let tui = make_test_tui env in
    let e =
      new Editor.editor
        tui
        ~theme:plain_editor_theme
        ~show_borders:false
        ~placeholder:"Type here..."
        ()
    in
    let lines = e#render 20 in
    Alcotest.(check int) "one placeholder line" 1 (Array.length lines);
    Alcotest.(check bool)
      "placeholder shown"
      true
      (String.is_substring
         (Utils.strip_terminal_sequences lines.(0))
         ~substring:"Type here...");
    e#handle_input "h";
    let lines = e#render 20 in
    Alcotest.(check bool)
      "placeholder gone"
      false
      (String.is_substring
         (Utils.strip_terminal_sequences lines.(0))
         ~substring:"Type here...");
    Alcotest.(check bool)
      "typed text shown"
      true
      (String.is_substring lines.(0) ~substring:"h"))
;;

let test_scroll_view_follow_end () =
  let sv = new Scroll_view.scroll_view () in
  sv#update_layout ~content_height:30 ~viewport_height:10;
  Alcotest.(check int) "follows end" 20 sv#scroll_top;
  Alcotest.(check bool) "following" true sv#is_following_end;
  sv#update_layout ~content_height:40 ~viewport_height:10;
  Alcotest.(check int) "grows with content" 30 sv#scroll_top;
  sv#scroll_to 5;
  Alcotest.(check int) "manual scroll" 5 sv#scroll_top;
  Alcotest.(check bool) "no longer following" false sv#is_following_end;
  sv#update_layout ~content_height:50 ~viewport_height:10;
  Alcotest.(check int) "stays put while not following" 5 sv#scroll_top;
  sv#scroll_to_end;
  Alcotest.(check int) "to end" 40 sv#scroll_top;
  Alcotest.(check bool) "following again" true sv#is_following_end
;;

let test_scroll_view_clamping () =
  let sv = new Scroll_view.scroll_view ~follow_end:false () in
  sv#update_layout ~content_height:30 ~viewport_height:10;
  Alcotest.(check int) "no follow" 0 sv#scroll_top;
  sv#scroll_to 100;
  Alcotest.(check int) "clamped" 20 sv#scroll_top;
  Alcotest.(check bool) "follow disabled" false sv#is_following_end;
  let remainder = sv#scroll_by (-30) in
  Alcotest.(check int) "scrolled to top" 0 sv#scroll_top;
  Alcotest.(check int) "overscroll remainder" (-10) remainder;
  sv#scroll_to 10;
  sv#update_layout ~content_height:15 ~viewport_height:10;
  Alcotest.(check int) "clamped on shrink" 5 sv#scroll_top
;;

let layout_text (s : string) : Component.component =
  (new Text.text ~text_value:s ~padding_x:0 ~padding_y:0 () :> Component.component)
;;

let test_layout_allocate () =
  let grow_entry = Layout.opts ~grow:1 () in
  let fixed_entry = Layout.default_opts in
  let sizes =
    Layout.allocate_stack_sizes
      [| fixed_entry; grow_entry |]
      [| 1; 1 |]
      ~available:(Some 5)
      ~gap:0
  in
  Alcotest.(check int) "fixed keeps size" 1 sizes.(0);
  Alcotest.(check int) "grow fills" 4 sizes.(1);
  let sizes =
    Layout.allocate_stack_sizes
      [| Layout.default_opts; Layout.default_opts |]
      [| 3; 3 |]
      ~available:(Some 4)
      ~gap:0
  in
  Alcotest.(check int) "shrink evenly a" 2 sizes.(0);
  Alcotest.(check int) "shrink evenly b" 2 sizes.(1);
  let sizes =
    Layout.allocate_stack_sizes
      [| Layout.opts ~basis:3 () |]
      [| 99 |]
      ~available:None
      ~gap:0
  in
  Alcotest.(check int) "basis wins" 3 sizes.(0);
  let sizes =
    Layout.allocate_stack_sizes
      [| Layout.opts ~grow:1 ~max_size:2 () |]
      [| 1 |]
      ~available:(Some 10)
      ~gap:0
  in
  Alcotest.(check int) "max caps growth" 2 sizes.(0)
;;

let test_layout_vstack () =
  let tree =
    Layout.Vstack
      { gap = 0
      ; entries =
          [ Layout.Leaf (layout_text "AAA"), Layout.default_opts
          ; Layout.Leaf (layout_text "BBB"), Layout.opts ~grow:1 ()
          ]
      }
  in
  let frame = Layout.render_layout_frame tree ~width:10 ~height:5 in
  Alcotest.(check int) "frame height" 5 (Array.length frame.Layout.f_lines);
  Alcotest.(check string) "row 0" "AAA       " frame.Layout.f_lines.(0);
  Alcotest.(check string) "row 1" "BBB       " frame.Layout.f_lines.(1);
  Alcotest.(check string) "row 2 empty" "" frame.Layout.f_lines.(2);
  Alcotest.(check int)
    "grow child height"
    4
    (List.nth frame.Layout.f_root.Layout.b_children 1
     |> Option.map ~f:(fun b -> b.Layout.b_rect.Layout.height)
     |> Option.value ~default:0)
;;

let test_layout_hstack () =
  let tree =
    Layout.Hstack
      { gap = 1
      ; entries =
          [ Layout.Leaf (layout_text "AAAA"), Layout.opts ~grow:1 ()
          ; Layout.Leaf (layout_text "BB"), Layout.opts ~basis:2 ~shrink:0 ()
          ]
      }
  in
  let frame = Layout.render_layout_frame tree ~width:10 ~height:1 in
  Alcotest.(check int) "frame height" 1 (Array.length frame.Layout.f_lines);
  let main, sidebar =
    match frame.Layout.f_root.Layout.b_children with
    | [ main; sidebar ] -> main, sidebar
    | _ -> failwith "expected two hstack children"
  in
  Alcotest.(check int) "main x" 0 main.Layout.b_rect.Layout.x;
  Alcotest.(check int) "main width" 7 main.Layout.b_rect.Layout.width;
  Alcotest.(check int) "sidebar x" 8 sidebar.Layout.b_rect.Layout.x;
  Alcotest.(check int) "sidebar width" 2 sidebar.Layout.b_rect.Layout.width;
  (match main.Layout.b_lines, sidebar.Layout.b_lines with
   | Some main_lines, Some sidebar_lines ->
     Alcotest.(check string) "main content" "AAAA   " main_lines.(0);
     Alcotest.(check string) "sidebar content" "BB" sidebar_lines.(0)
   | _ -> failwith "expected rendered lines");
  Alcotest.(check int)
    "frame row visible width"
    10
    (Utils.visible_width frame.Layout.f_lines.(0))
;;

let test_layout_hstack_nested () =
  let tree =
    Layout.Vstack
      { gap = 0
      ; entries =
          [ Layout.Leaf (layout_text "TOP"), Layout.default_opts
          ; ( Layout.Hstack
                { gap = 1
                ; entries =
                    [ Layout.Leaf (layout_text "L"), Layout.opts ~grow:1 ()
                    ; Layout.Leaf (layout_text "R"), Layout.opts ~basis:3 ~shrink:0 ()
                    ]
                }
            , Layout.opts ~grow:1 () )
          ]
      }
  in
  let frame = Layout.render_layout_frame tree ~width:8 ~height:3 in
  Alcotest.(check string) "top row" "TOP     " frame.Layout.f_lines.(0);
  let right_x, right_width =
    match frame.Layout.f_root.Layout.b_children with
    | [ _; hstack ] ->
      (match hstack.Layout.b_children with
       | [ _; right ] -> right.Layout.b_rect.Layout.x, right.Layout.b_rect.Layout.width
       | _ -> failwith "expected two hstack children")
    | _ -> failwith "expected two vstack children"
  in
  Alcotest.(check int) "right x" 5 right_x;
  Alcotest.(check int) "right width" 3 right_width;
  Alcotest.(check int)
    "hstack height"
    2
    (match frame.Layout.f_root.Layout.b_children with
     | [ _; hstack ] -> hstack.Layout.b_rect.Layout.height
     | _ -> 0)
;;

let test_layout_visible () =
  let hidden = ref true in
  let tree =
    Layout.Vstack
      { gap = 0
      ; entries =
          [ ( Layout.Leaf (layout_text "AAA")
            , Layout.opts ~visible:(fun () -> not !hidden) () )
          ; Layout.Leaf (layout_text "BBB"), Layout.default_opts
          ]
      }
  in
  let frame = Layout.render_layout_frame tree ~width:10 ~height:4 in
  Alcotest.(check string) "hidden skips to second" "BBB       " frame.Layout.f_lines.(0);
  Alcotest.(check string) "nothing above" "" frame.Layout.f_lines.(1);
  hidden := false;
  let frame = Layout.render_layout_frame tree ~width:10 ~height:4 in
  Alcotest.(check string) "shown again" "AAA       " frame.Layout.f_lines.(0);
  Alcotest.(check string) "second below" "BBB       " frame.Layout.f_lines.(1)
;;

let test_layout_scroll () =
  let content =
    String.concat (List.init 10 ~f:(fun i -> "l" ^ Int.to_string i)) ~sep:"\n"
  in
  let sv = new Scroll_view.scroll_view () in
  let tree = Layout.Scroll { child = Layout.Leaf (layout_text content); state = sv } in
  let frame = Layout.render_layout_frame tree ~width:10 ~height:4 in
  Alcotest.(check int) "viewport rows" 4 (Array.length frame.Layout.f_lines);
  Alcotest.(check string) "follows end top" "l6        " frame.Layout.f_lines.(0);
  Alcotest.(check string) "follows end bottom" "l9        " frame.Layout.f_lines.(3);
  Alcotest.(check int) "scroll top" 6 sv#scroll_top;
  sv#scroll_to 0;
  let frame = Layout.render_layout_frame tree ~width:10 ~height:4 in
  Alcotest.(check string) "scrolled to top" "l0        " frame.Layout.f_lines.(0);
  Alcotest.(check string) "top clip bottom" "l3        " frame.Layout.f_lines.(3);
  Alcotest.(check bool)
    "primary scroll view tracked"
    true
    (Option.is_some frame.Layout.f_primary_scroll_view)
;;

let test_layout_cursor_offset () =
  let lines =
    Array.init 6 ~f:(fun i ->
      if Int.equal i 5 then "cursor" ^ Tui.cursor_marker else "plain")
  in
  let component =
    object
      inherit Component.component
      method render (_width : int) : string array = lines
    end
  in
  let frame = Layout.render_layout_frame (Layout.Leaf component) ~width:10 ~height:3 in
  Alcotest.(check string)
    "cursor line visible"
    ("cursor" ^ Tui.cursor_marker)
    frame.Layout.f_lines.(2);
  Alcotest.(check string) "scrolled above" "plain" frame.Layout.f_lines.(1)
;;

let test_layout_bg_fill () =
  let tree =
    Layout.Vstack
      { gap = 0
      ; entries =
          [ ( Layout.Leaf (layout_text "AAA")
            , Layout.opts ~basis:2 ~bg:Theme.panel_alt_style () )
          ; Layout.Leaf (layout_text "BBB"), Layout.default_opts
          ]
      }
  in
  let frame = Layout.render_layout_frame tree ~width:10 ~height:4 in
  let plain = Array.map frame.Layout.f_lines ~f:Utils.strip_terminal_sequences in
  Alcotest.(check string) "content row" "AAA       " plain.(0);
  Alcotest.(check string) "filled blank row" "          " plain.(1);
  Alcotest.(check string) "sibling row" "BBB       " plain.(2);
  Alcotest.(check string) "untouched row" "" plain.(3);
  let bg_code = Theme.bg_code Theme.panel_alt_bg_color in
  Alcotest.(check bool)
    "unrendered row inside rect carries bg"
    true
    (String.is_substring frame.Layout.f_lines.(1) ~substring:bg_code);
  Alcotest.(check bool)
    "rows outside entry have no bg"
    true
    (Array.for_all (Array.sub frame.Layout.f_lines ~pos:2 ~len:2) ~f:(fun line ->
       not (String.is_substring line ~substring:bg_code)))
;;

let count_occurrences (s : string) (sub : string) : int =
  let count = ref 0 in
  let rec loop i =
    match Tui.find_sub s sub i with
    | Some pos ->
      incr count;
      loop (pos + String.length sub)
    | None -> ()
  in
  loop 0;
  !count
;;

let test_alt_screen_enter_exit () =
  Eio_main.run (fun env ->
    let vt = Virtual_terminal.make_virtual_terminal ~width:40 ~height:12 () in
    let t =
      new Tui_alt_screen.tui_alt_screen
        ~terminal:(vt :> Terminal.terminal)
        ~mono_clock:(Eio.Stdenv.mono_clock env)
        ()
    in
    Eio.Switch.run (fun sw ->
      t#start ~sw;
      t#stop);
    let out = vt#get_output in
    let enter_pos = Tui.find_sub out "\x1b[?1049h" 0 in
    let exit_pos = Tui.find_sub out "\x1b[?1049l" 0 in
    Alcotest.(check bool) "enters alt screen" true (Option.is_some enter_pos);
    Alcotest.(check bool) "exits alt screen" true (Option.is_some exit_pos);
    (match enter_pos, exit_pos with
     | Some e, Some x -> Alcotest.(check bool) "exit after enter" true (e < x)
     | _ -> Alcotest.failf "missing alt screen sequences");
    Alcotest.(check bool)
      "autowrap restored"
      true
      (String.is_substring out ~substring:"\x1b[?7h"))
;;

let test_alt_screen_render () =
  Eio_main.run (fun env ->
    let vt = Virtual_terminal.make_virtual_terminal ~width:40 ~height:12 () in
    let t =
      new Tui_alt_screen.tui_alt_screen
        ~terminal:(vt :> Terminal.terminal)
        ~mono_clock:(Eio.Stdenv.mono_clock env)
        ()
    in
    let text = new Text.text ~text_value:"hello" ~padding_x:0 ~padding_y:0 () in
    t#set_layout_tree (Some (Layout.Leaf (text :> Component.component)));
    Eio.Switch.run (fun sw ->
      t#start ~sw;
      t#render_now;
      let out = vt#get_output in
      Alcotest.(check bool)
        "clears screen"
        true
        (String.is_substring out ~substring:"\x1b[2J");
      Alcotest.(check bool)
        "absolute row write"
        true
        (String.is_substring out ~substring:"\x1b[1;1H\x1b[2K");
      Alcotest.(check bool)
        "renders text"
        true
        (String.is_substring out ~substring:"hello");
      Alcotest.(check int)
        "all rows written on full redraw"
        12
        (count_occurrences out "\x1b[2K");
      vt#clear_output;
      text#set_text "world";
      t#render_now;
      let out = vt#get_output in
      Alcotest.(check bool)
        "renders new text"
        true
        (String.is_substring out ~substring:"world");
      Alcotest.(check int) "one changed row" 1 (count_occurrences out "\x1b[2K");
      t#stop))
;;

let test_alt_screen_default_style () =
  Eio_main.run (fun env ->
    let vt = Virtual_terminal.make_virtual_terminal ~width:20 ~height:3 () in
    let t =
      new Tui_alt_screen.tui_alt_screen
        ~terminal:(vt :> Terminal.terminal)
        ~mono_clock:(Eio.Stdenv.mono_clock env)
        ()
    in
    let text = new Text.text ~text_value:"hi" ~padding_x:0 ~padding_y:0 () in
    t#set_default_style (Some Theme.default_style);
    t#set_layout_tree (Some (Layout.Leaf (text :> Component.component)));
    Eio.Switch.run (fun sw ->
      t#start ~sw;
      t#render_now;
      let out = vt#get_output in
      Alcotest.(check bool)
        "default background"
        true
        (String.is_substring out ~substring:(Theme.bg_code Theme.default_bg_color));
      Alcotest.(check bool)
        "default foreground"
        true
        (String.is_substring out ~substring:(Theme.fg_code Theme.default_fg_color));
      Alcotest.(check int)
        "painted rows"
        6
        (count_occurrences out (Theme.bg_code Theme.default_bg_color));
      t#stop))
;;

let test_alt_screen_scroll_keys () =
  Eio_main.run (fun env ->
    let vt = Virtual_terminal.make_virtual_terminal ~width:40 ~height:12 () in
    let t =
      new Tui_alt_screen.tui_alt_screen
        ~terminal:(vt :> Terminal.terminal)
        ~mono_clock:(Eio.Stdenv.mono_clock env)
        ()
    in
    let content =
      String.concat (List.init 20 ~f:(fun i -> "line" ^ Int.to_string i)) ~sep:"\n"
    in
    let sv = new Scroll_view.scroll_view () in
    t#set_layout_tree
      (Some (Layout.Scroll { child = Layout.Leaf (layout_text content); state = sv }));
    Eio.Switch.run (fun sw ->
      t#start ~sw;
      t#render_now);
    Alcotest.(check int) "follows end" 8 sv#scroll_top;
    vt#inject_input "\x1b[5~";
    Alcotest.(check int) "page up" 0 sv#scroll_top;
    vt#inject_input "\x1b[6~";
    Alcotest.(check int) "page down" 8 sv#scroll_top;
    t#set_scroll_keys_enabled false;
    vt#inject_input "\x1b[5~";
    Alcotest.(check int) "passthrough" 8 sv#scroll_top;
    t#set_scroll_keys_enabled true;
    vt#inject_input "\x1b[1;5H";
    Alcotest.(check int) "ctrl+home top" 0 sv#scroll_top;
    vt#inject_input "\x1b[1;5F";
    Alcotest.(check int) "ctrl+end bottom" 8 sv#scroll_top)
;;

let test_alt_screen_chat_layout_scroll () =
  Eio_main.run (fun env ->
    let vt = Virtual_terminal.make_virtual_terminal ~width:60 ~height:20 () in
    let t =
      new Tui_alt_screen.tui_alt_screen
        ~terminal:(vt :> Terminal.terminal)
        ~mono_clock:(Eio.Stdenv.mono_clock env)
        ()
    in
    let content =
      String.concat (List.init 60 ~f:(fun i -> "msg" ^ Int.to_string i)) ~sep:"\n"
    in
    let sv = new Scroll_view.scroll_view () in
    let transcript_box = new Box.box ~padding_x:2 ~padding_y:1 () in
    transcript_box#add_child (layout_text content);
    let tui = (t :> Tui.tui) in
    let editor = new Editor.editor tui ~theme:plain_editor_theme ~show_borders:false () in
    let composer = new Composer.composer ~child:(editor :> Component.component) () in
    t#set_layout_tree
      (Some
         (Layout.Hstack
            { gap = 1
            ; entries =
                [ ( Layout.Vstack
                      { gap = 0
                      ; entries =
                          [ ( Layout.Scroll
                                { child =
                                    Layout.Leaf (transcript_box :> Component.component)
                                ; state = sv
                                }
                            , Layout.opts ~grow:1 ~basis:1 () )
                          ; ( Layout.Leaf (composer :> Component.component)
                            , Layout.default_opts )
                          ]
                      }
                  , Layout.opts ~grow:1 ~basis:1 () )
                ; Layout.Leaf (layout_text "sidebar"), Layout.opts ~basis:20 ~shrink:0 ()
                ]
            }));
    t#set_focus (Some (editor :> Component.component));
    Eio.Switch.run (fun sw ->
      t#start ~sw;
      t#render_now);
    Alcotest.(check bool)
      "content overflows viewport"
      true
      (sv#content_height > sv#viewport_height);
    let bottom_top = sv#content_height - sv#viewport_height in
    Alcotest.(check bool) "follows end" true (Int.equal sv#scroll_top bottom_top);
    vt#inject_input "\x1b[5~";
    Alcotest.(check int)
      "page up scrolls one page"
      (Int.max 0 (bottom_top - (sv#viewport_height - 4)))
      sv#scroll_top;
    vt#inject_input "\x1b[1;5H";
    t#render_now;
    Alcotest.(check int) "ctrl+home top" 0 sv#scroll_top;
    Alcotest.(check bool)
      "top of transcript painted"
      true
      (String.is_substring
         (Utils.strip_terminal_sequences vt#get_output)
         ~substring:"msg0");
    vt#inject_input "\x1b[1;5F";
    Alcotest.(check int) "ctrl+end bottom" bottom_top sv#scroll_top)
;;

let test_alt_screen_mouse_wheel () =
  Eio_main.run (fun env ->
    let vt = Virtual_terminal.make_virtual_terminal ~width:40 ~height:12 () in
    let t =
      new Tui_alt_screen.tui_alt_screen
        ~terminal:(vt :> Terminal.terminal)
        ~mono_clock:(Eio.Stdenv.mono_clock env)
        ()
    in
    let content =
      String.concat (List.init 20 ~f:(fun i -> "line" ^ Int.to_string i)) ~sep:"\n"
    in
    let sv = new Scroll_view.scroll_view () in
    t#set_layout_tree
      (Some (Layout.Scroll { child = Layout.Leaf (layout_text content); state = sv }));
    let received = ref "" in
    let recorder =
      object
        inherit Component.component
        method render (_width : int) : string array = [||]
        method! handle_input (data : string) : unit = received := !received ^ data
      end
    in
    t#set_focus (Some recorder);
    Eio.Switch.run (fun sw ->
      t#start ~sw;
      t#render_now);
    let out = vt#get_output in
    Alcotest.(check bool)
      "mouse tracking enabled"
      true
      (String.is_substring out ~substring:"\x1b[?1000h\x1b[?1006h");
    let bottom_top = sv#content_height - sv#viewport_height in
    vt#inject_input "\x1b[<64;5;3M";
    Alcotest.(check int) "wheel up" (Int.max 0 (bottom_top - 3)) sv#scroll_top;
    vt#inject_input "\x1b[<65;5;3M";
    Alcotest.(check int) "wheel down" bottom_top sv#scroll_top;
    vt#inject_input "\x1b[<64;5;3m";
    Alcotest.(check int) "wheel release ignored" bottom_top sv#scroll_top;
    vt#inject_input "\x1b[<0;5;3M";
    Alcotest.(check bool) "clicks consumed" true (String.is_empty !received);
    vt#inject_input "\x1b[<65;5;3M";
    Alcotest.(check int) "sgr wheel down first" bottom_top sv#scroll_top;
    vt#inject_input "\x1b[M`!!";
    Alcotest.(check int) "legacy wheel up" (Int.max 0 (bottom_top - 3)) sv#scroll_top;
    vt#inject_input "\x1b[Ma!!";
    Alcotest.(check int) "legacy wheel down" bottom_top sv#scroll_top;
    vt#inject_input "\x1b[M !!";
    Alcotest.(check bool) "legacy clicks consumed" true (String.is_empty !received);
    vt#inject_input "x";
    Alcotest.(check string) "keys pass through" "x" !received;
    t#stop;
    Alcotest.(check bool)
      "mouse tracking disabled"
      true
      (String.is_substring vt#get_output ~substring:"\x1b[?1006l\x1b[?1000l"))
;;

let test_bordered_basic () =
  let b = new Bordered.bordered () in
  let empty = b#render 6 in
  Alcotest.(check int) "empty height" 2 (Array.length empty);
  b#set_child (layout_text "hi");
  let lines = b#render 10 in
  Alcotest.(check int) "height" 3 (Array.length lines);
  Alcotest.(check string) "top" "╭────────╮" lines.(0);
  Alcotest.(check string) "content" "│ hi     │" lines.(1);
  Alcotest.(check string) "bottom" "╰────────╯" lines.(2)
;;

let test_bordered_title () =
  let b = new Bordered.bordered ~title:(Some "T") () in
  b#set_child (layout_text "x");
  let lines = b#render 10 in
  Alcotest.(check string) "titled top" "╭─ T ────╮" lines.(0);
  b#set_title None;
  Alcotest.(check string) "untitled top" "╭────────╮" (b#render 10).(0)
;;

let test_bordered_padding () =
  let b = new Bordered.bordered ~padding_y:1 () in
  b#set_child (layout_text "x");
  let lines = b#render 8 in
  Alcotest.(check int) "height" 5 (Array.length lines);
  Alcotest.(check string) "pad row" "│      │" lines.(1);
  Alcotest.(check string) "bottom pad" "│      │" lines.(3)
;;

let test_bordered_border_color () =
  let b = new Bordered.bordered ~border_color:(fun s -> "\x1b[31m" ^ s ^ "\x1b[0m") () in
  let lines = b#render 6 in
  Alcotest.(check bool)
    "colored top"
    true
    (String.is_prefix lines.(0) ~prefix:"\x1b[31m╭");
  Alcotest.(check bool)
    "colored bottom"
    true
    (String.is_prefix lines.(1) ~prefix:"\x1b[31m╰")
;;

let test_theme_paint_line () =
  let painted =
    Theme.paint_line ~style:Theme.default_style ~width:6 (Theme.accent "hi")
  in
  Alcotest.(check int) "padded width" 6 (Utils.visible_width painted);
  Alcotest.(check string) "plain text" "hi    " (Utils.strip_terminal_sequences painted);
  Alcotest.(check bool)
    "default background"
    true
    (String.is_substring painted ~substring:(Theme.bg_code Theme.default_bg_color));
  Alcotest.(check bool)
    "background restored after accent close"
    true
    (String.is_substring painted ~substring:("\x1b[39m" ^ Theme.default_style));
  let long = Theme.paint_line ~style:Theme.default_style ~width:2 "hello" in
  Alcotest.(check int) "wide lines are not clipped" 5 (Utils.visible_width long)
;;

let test_sidebar_formatting () =
  Alcotest.(check string) "hundreds" "999" (Sidebar.format_tokens 999);
  Alcotest.(check string) "thousands" "12.3K" (Sidebar.format_tokens 12_345);
  Alcotest.(check string) "millions" "1.5M" (Sidebar.format_tokens 1_500_000);
  Alcotest.(check int)
    "percent"
    25
    (Sidebar.percent_used ~tokens:32_000 ~context_window:128_000);
  Alcotest.(check int)
    "empty window"
    0
    (Sidebar.percent_used ~tokens:32_000 ~context_window:0);
  Alcotest.(check string) "cost" "$0.05" (Sidebar.format_cost 0.05)
;;

let test_sidebar_render () =
  let data =
    { Sidebar.sd_title = "Build a table"
    ; sd_context_tokens = 32_000
    ; sd_context_window = 128_000
    ; sd_cost_usd = 0.05
    ; sd_tools = [ "read_file"; "bash" ]
    ; sd_session = "1m 03s"
    ; sd_workspace = "~/code/ocaml/pi"
    ; sd_version = "0.1.0"
    }
  in
  let sidebar = new Sidebar.sidebar (fun () -> data) ~padding_y:0 () in
  let plain = Array.map (sidebar#render 34) ~f:Utils.strip_terminal_sequences in
  let has text =
    Array.exists plain ~f:(fun line -> String.equal (String.strip line) text)
  in
  Alcotest.(check bool) "title" true (has "Build a table");
  Alcotest.(check bool) "context label" true (has "Context");
  Alcotest.(check bool) "tokens" true (has "32.0K tokens");
  Alcotest.(check bool) "percent" true (has "25% used");
  Alcotest.(check bool) "cost" true (has "$0.05 spent");
  Alcotest.(check bool) "session" true (has "1m 03s");
  Alcotest.(check bool) "tool" true (has "● read_file");
  Alcotest.(check bool) "workspace" true (has "~/code/ocaml/pi");
  Alcotest.(check bool) "version" true (has "● baymax 0.1.0");
  Alcotest.(check bool)
    "padded to width"
    true
    (Array.for_all plain ~f:(fun line -> Int.equal (Utils.visible_width line) 34))
;;

let test_composer_empty () =
  let composer = new Composer.composer () in
  let raw = composer#render 20 in
  let lines = Array.map raw ~f:Utils.strip_terminal_sequences in
  Alcotest.(check int) "input row and footer row" 2 (Array.length lines);
  Alcotest.(check bool)
    "prompt after horizontal padding"
    true
    (String.is_prefix lines.(0) ~prefix:" ❯");
  Alcotest.(check bool)
    "no border chars"
    true
    (Array.for_all lines ~f:(fun line ->
       not
         (String.is_substring line ~substring:"╭"
          || String.is_substring line ~substring:"╰"
          || String.is_substring line ~substring:"│")));
  Alcotest.(check bool)
    "footer row inside block"
    true
    (String.is_substring raw.(1) ~substring:(Theme.bg_code Theme.panel_bg_color));
  Alcotest.(check bool)
    "padded to width"
    true
    (Array.for_all lines ~f:(fun line -> Int.equal (Utils.visible_width line) 20));
  let inset = new Composer.composer ~margin_x:2 () in
  let inset_lines = Array.map (inset#render 24) ~f:Utils.strip_terminal_sequences in
  Alcotest.(check bool)
    "left margin"
    true
    (String.is_prefix inset_lines.(0) ~prefix:"   ❯");
  Alcotest.(check bool)
    "inset width"
    true
    (Array.for_all inset_lines ~f:(fun line -> Int.equal (Utils.visible_width line) 24));
  let padded = new Composer.composer ~padding_x:2 ~padding_y:1 () in
  let padded_lines = Array.map (padded#render 20) ~f:Utils.strip_terminal_sequences in
  Alcotest.(check int) "vertical padding rows" 4 (Array.length padded_lines);
  Alcotest.(check bool)
    "top padding blank"
    true
    (String.equal padded_lines.(0) (String.make 20 ' '));
  Alcotest.(check bool)
    "bottom padding blank"
    true
    (String.equal padded_lines.(3) (String.make 20 ' '));
  Alcotest.(check bool)
    "prompt after padding_x"
    true
    (String.is_prefix padded_lines.(1) ~prefix:"  ❯");
  Alcotest.(check bool)
    "footer after padding_x"
    true
    (String.is_prefix padded_lines.(2) ~prefix:"    ");
  let inset_right = new Composer.composer ~padding_right:2 () in
  let inset_right_lines =
    Array.map (inset_right#render 20) ~f:Utils.strip_terminal_sequences
  in
  Alcotest.(check int) "right padding keeps row count" 2 (Array.length inset_right_lines);
  Alcotest.(check bool)
    "right padding keeps width"
    true
    (Array.for_all inset_right_lines ~f:(fun line ->
       Int.equal (Utils.visible_width line) 20));
  let margined = new Composer.composer ~margin_bottom:1 () in
  let margined_lines = Array.map (margined#render 20) ~f:Utils.strip_terminal_sequences in
  Alcotest.(check int) "margin bottom row" 3 (Array.length margined_lines);
  Alcotest.(check bool)
    "margin row blank"
    true
    (String.equal margined_lines.(2) (String.make 20 ' '));
  let gapped = new Composer.composer ~footer_gap:1 () in
  let gapped_lines = Array.map (gapped#render 20) ~f:Utils.strip_terminal_sequences in
  Alcotest.(check int) "footer gap row" 3 (Array.length gapped_lines);
  Alcotest.(check bool)
    "gap row between input and footer"
    true
    (String.equal gapped_lines.(1) (String.make 20 ' '))
;;

let test_composer_child_and_footer () =
  let composer =
    new Composer.composer
      ~child:(layout_text "hi")
      ~footer_left:(fun () -> "L")
      ~footer_right:(fun () -> "R")
      ~padding_right:2
      ()
  in
  let raw = composer#render 30 in
  let lines = Array.map raw ~f:Utils.strip_terminal_sequences in
  Alcotest.(check bool)
    "child content"
    true
    (String.is_substring lines.(0) ~substring:"hi");
  Alcotest.(check bool)
    "footer indented inside block"
    true
    (String.is_prefix lines.(1) ~prefix:"   L");
  Alcotest.(check bool)
    "footer right inset"
    true
    (String.is_suffix lines.(1) ~suffix:"R  ");
  Alcotest.(check bool)
    "footer on block background"
    true
    (String.is_substring raw.(1) ~substring:(Theme.bg_code Theme.panel_bg_color));
  composer#set_child (layout_text "yo");
  let updated = Array.map (composer#render 30) ~f:Utils.strip_terminal_sequences in
  Alcotest.(check bool)
    "updated child"
    true
    (String.is_substring updated.(0) ~substring:"yo")
;;

let test_message_panel_render () =
  let panel =
    new Message_panel.message_panel
      ~child:(layout_text "hello")
      ~rail_color:Theme.blue_color
      ~padding_x:1
      ()
  in
  let raw = panel#render 20 in
  let plain = Array.map raw ~f:Utils.strip_terminal_sequences in
  Alcotest.(check int) "padding, content, padding, gap" 4 (Array.length raw);
  Alcotest.(check bool)
    "no border"
    true
    (Array.for_all plain ~f:(fun line ->
       not
         (String.is_prefix line ~prefix:"╭"
          || String.is_prefix line ~prefix:"╰"
          || String.is_suffix line ~suffix:"│")));
  Alcotest.(check bool) "rail spans padding" true (String.is_prefix plain.(0) ~prefix:"▌");
  Alcotest.(check bool) "rail on content" true (String.is_prefix plain.(1) ~prefix:"▌");
  Alcotest.(check bool) "content" true (String.is_substring plain.(1) ~substring:"hello");
  Alcotest.(check bool)
    "padded to width"
    true
    (Array.for_all plain ~f:(fun line -> Int.equal (Utils.visible_width line) 20));
  Alcotest.(check bool)
    "panel background"
    true
    (Array.exists raw ~f:(fun line ->
       String.is_substring line ~substring:(Theme.bg_code Theme.panel_bg_color)))
;;

let test_message_panel_gap_style () =
  let panel =
    new Message_panel.message_panel
      ~child:(layout_text "hi")
      ~gap_style:Theme.panel_alt_style
      ()
  in
  let raw = panel#render 20 in
  Alcotest.(check int) "block plus one gap row" 4 (Array.length raw);
  Alcotest.(check bool)
    "gap row carries gap style"
    true
    (String.is_substring raw.(3) ~substring:(Theme.bg_code Theme.panel_alt_bg_color));
  Alcotest.(check bool)
    "gap row has no default bg"
    true
    (not (String.is_substring raw.(3) ~substring:(Theme.bg_code Theme.default_bg_color)))
;;

let test_message_panel_markdown_table () =
  let md = new Markdown.markdown_text () in
  md#set_text "| A | B |\n| --- | --- |\n| x | y |";
  let panel = new Message_panel.message_panel ~child:(md :> Component.component) () in
  let plain = Array.map (panel#render 40) ~f:Utils.strip_terminal_sequences in
  Alcotest.(check bool)
    "table top border"
    true
    (Array.exists plain ~f:(String.is_substring ~substring:"┌"));
  Alcotest.(check bool)
    "table cell"
    true
    (Array.exists plain ~f:(String.is_substring ~substring:"A"));
  Alcotest.(check bool)
    "padded to width"
    true
    (Array.for_all plain ~f:(fun line -> Int.equal (Utils.visible_width line) 40))
;;

let test_status_bar_render () =
  let data =
    { Status_bar.st_working = true
    ; st_tokens = 12_345
    ; st_context_window = 128_000
    ; st_cost_usd = 0.12
    ; st_hints = "ctrl+p commands"
    }
  in
  let bar = new Status_bar.status_bar (fun () -> data) () in
  let line = (bar#render 60).(0) in
  let plain = Utils.strip_terminal_sequences line in
  Alcotest.(check int) "padded to width" 60 (Utils.visible_width line);
  Alcotest.(check bool) "working state" true (String.is_prefix plain ~prefix:"● Working");
  Alcotest.(check bool) "usage" true (String.is_substring plain ~substring:"12.3K (9%)");
  Alcotest.(check bool) "cost" true (String.is_substring plain ~substring:"$0.12");
  Alcotest.(check bool)
    "hints"
    true
    (String.is_substring plain ~substring:"ctrl+p commands");
  let idle_bar =
    new Status_bar.status_bar (fun () -> { data with st_working = false }) ()
  in
  let idle = Utils.strip_terminal_sequences (idle_bar#render 60).(0) in
  Alcotest.(check bool) "ready state" true (String.is_prefix idle ~prefix:"● Ready");
  let narrow_bar = new Status_bar.status_bar (fun () -> data) () in
  let narrow = narrow_bar#render 20 in
  Alcotest.(check int) "narrow width" 20 (Utils.visible_width narrow.(0));
  let padded_bar = new Status_bar.status_bar ~padding_x:2 (fun () -> data) () in
  let padded = padded_bar#render 64 in
  let padded_plain = Utils.strip_terminal_sequences padded.(0) in
  Alcotest.(check int) "padded width" 64 (Utils.visible_width padded.(0));
  Alcotest.(check bool)
    "left padding"
    true
    (String.is_prefix padded_plain ~prefix:"  ● Working")
;;

let md_lines (text : string) ~(width : int) : string list =
  Array.to_list (Markdown.render_markdown ~width text)
;;

let md_plain (text : string) ~(width : int) : string list =
  List.map (md_lines text ~width) ~f:Utils.strip_terminal_sequences
;;

let test_markdown_headings () =
  let plain = md_plain "# Title" ~width:40 in
  Alcotest.(check string) "heading text" "Title" (List.hd_exn plain);
  let styled = List.hd_exn (md_lines "# Title" ~width:40) in
  Alcotest.(check bool)
    "heading style"
    true
    (String.is_substring styled ~substring:"\x1b[1;97m")
;;

let test_markdown_code_block () =
  let plain = md_plain "```\nlet x = 1\n```" ~width:20 in
  Alcotest.(check int) "code lines" 1 (List.length plain);
  Alcotest.(check bool)
    "code text"
    true
    (String.is_substring (List.hd_exn plain) ~substring:"let x = 1");
  let styled = List.hd_exn (md_lines "```\nlet x = 1\n```" ~width:20) in
  Alcotest.(check bool)
    "code bg"
    true
    (String.is_substring styled ~substring:"\x1b[48;5;236m")
;;

let test_markdown_inline () =
  let styled = List.hd_exn (md_lines "use `foo` here" ~width:40) in
  Alcotest.(check bool)
    "code span"
    true
    (String.is_substring styled ~substring:"\x1b[90mfoo\x1b[0m");
  let bold = List.hd_exn (md_lines "**bold**" ~width:40) in
  Alcotest.(check bool)
    "bold"
    true
    (String.is_substring bold ~substring:"\x1b[1mbold\x1b[0m");
  let link = List.hd_exn (md_plain "[text](http://x)" ~width:40) in
  Alcotest.(check string) "link text" "text" link
;;

let test_markdown_lists () =
  let plain = md_plain "- a\n- b" ~width:20 in
  Alcotest.(check string) "ul first" "• a" (List.nth_exn plain 0);
  Alcotest.(check string) "ul second" "• b" (List.nth_exn plain 1);
  let ordered = md_plain "1. first" ~width:20 in
  Alcotest.(check string) "ol" "1. first" (List.nth_exn ordered 0)
;;

let test_markdown_blocks () =
  let plain = md_plain "a\n\nb" ~width:20 in
  Alcotest.(check int) "blank between blocks" 3 (List.length plain);
  let quote = List.hd_exn (md_plain "> quoted" ~width:20) in
  Alcotest.(check string) "quote" "│ quoted" quote
;;

let test_markdown_wrap () =
  let long = String.make 100 'a' in
  let lines = md_plain long ~width:20 in
  Alcotest.(check int) "wrapped lines" 5 (List.length lines);
  List.iter lines ~f:(fun line ->
    Alcotest.(check bool) "within width" true (Utils.visible_width line <= 20))
;;

let test_markdown_component () =
  let m = new Markdown.markdown_text () in
  m#set_text "# Hi";
  let first = m#render 20 in
  let second = m#render 20 in
  Alcotest.(check bool) "cache hit" true (Stdlib.( == ) first second);
  m#set_text "# Bye";
  let third = m#render 20 in
  Alcotest.(check bool) "cache dropped" true (not (Stdlib.( == ) first third))
;;

let test_markdown_split_table_row () =
  Alcotest.(check (list string))
    "basic"
    [ "a"; "b" ]
    (Markdown.split_table_row "| a | b |");
  Alcotest.(check (list string))
    "code span"
    [ "`a|b`"; "c" ]
    (Markdown.split_table_row "| `a|b` | c |");
  Alcotest.(check (list string))
    "escaped pipe"
    [ "a | b"; "c" ]
    (Markdown.split_table_row "| a \\| b | c |");
  Alcotest.(check bool)
    "delimiter"
    true
    (Markdown.is_table_delimiter_row "| :--- | ---: | :---: |");
  Alcotest.(check bool)
    "not a delimiter"
    false
    (Markdown.is_table_delimiter_row "| text | --- |")
;;

let test_markdown_table () =
  let text =
    String.concat
      ~sep:"\n"
      [ "| Name | Value |"; "| :--- | ---: |"; "| a | `b|c` |"; "| longer | 2 |" ]
  in
  let plain = md_plain text ~width:40 in
  Alcotest.(check int) "line count" 7 (List.length plain);
  Alcotest.(check string) "top" "┌────────┬───────┐" (List.nth_exn plain 0);
  Alcotest.(check string) "header" "│ Name   │ Value │" (List.nth_exn plain 1);
  Alcotest.(check string) "header rule" "├────────┼───────┤" (List.nth_exn plain 2);
  Alcotest.(check bool)
    "inline code cell"
    true
    (String.is_substring (List.nth_exn plain 3) ~substring:"b|c");
  Alcotest.(check bool)
    "right aligned number"
    true
    (String.is_substring (List.nth_exn plain 5) ~substring:"    2 │");
  Alcotest.(check string) "bottom" "└────────┴───────┘" (List.nth_exn plain 6);
  let styled = md_lines text ~width:40 in
  Alcotest.(check bool)
    "blue border"
    true
    (String.is_substring (List.hd_exn styled) ~substring:(Theme.fg_code Theme.blue_color));
  List.iter plain ~f:(fun line ->
    Alcotest.(check bool) "within width" true (Utils.visible_width line <= 40))
;;

let test_markdown_table_narrow () =
  let text = String.concat ~sep:"\n" [ "| A | B |"; "| --- | --- |"; "| x | y |" ] in
  let plain = md_plain text ~width:6 in
  Alcotest.(check bool)
    "plain separator"
    true
    (List.exists plain ~f:(String.is_substring ~substring:" | "));
  List.iter plain ~f:(fun line ->
    Alcotest.(check bool) "within width" true (Utils.visible_width line <= 6))
;;

let () =
  Alcotest.run
    "agent_tui"
    [ ( "keys"
      , [ Alcotest.test_case "matches basics" `Quick test_matches_key_basics
        ; Alcotest.test_case "matches modifiers" `Quick test_matches_key_modifiers
        ; Alcotest.test_case "parse_key" `Quick test_parse_key
        ; Alcotest.test_case "decode_printable_key" `Quick test_decode_printable_key
        ; Alcotest.test_case "parse_key_id" `Quick test_parse_key_id
        ] )
    ; ( "stdin_buffer"
      , [ Alcotest.test_case "plain text" `Quick test_stdin_plain_text
        ; Alcotest.test_case "utf8 char" `Quick test_stdin_utf8_char
        ; Alcotest.test_case "complete sequence" `Quick test_stdin_complete_sequence
        ; Alcotest.test_case "incomplete sequence" `Quick test_stdin_incomplete_sequence
        ; Alcotest.test_case "pending escape" `Quick test_stdin_pending_escape
        ; Alcotest.test_case "flush raw csi" `Quick test_stdin_flush_raw_csi
        ; Alcotest.test_case
            "flush control string split"
            `Quick
            test_stdin_flush_control_string_split
        ; Alcotest.test_case "bracketed paste" `Quick test_stdin_bracketed_paste
        ; Alcotest.test_case "high byte meta" `Quick test_stdin_high_byte_meta
        ; Alcotest.test_case "clear" `Quick test_stdin_clear
        ] )
    ; ( "terminal"
      , [ Alcotest.test_case "escape timeout override" `Quick test_resolve_escape_timeout
        ; Alcotest.test_case "virtual output" `Quick test_virtual_terminal_output
        ; Alcotest.test_case "virtual handlers" `Quick test_virtual_terminal_handlers
        ; Alcotest.test_case "process terminal create" `Quick test_process_terminal_create
        ] )
    ; ( "utils"
      , [ Alcotest.test_case "visible_width" `Quick test_utils_visible_width
        ; Alcotest.test_case "truncate_to_width" `Quick test_utils_truncate
        ; Alcotest.test_case "graphemes" `Quick test_utils_graphemes
        ] )
    ; "word_navigation", [ Alcotest.test_case "find word" `Quick test_word_navigation ]
    ; "keybindings", [ Alcotest.test_case "matches" `Quick test_keybindings ]
    ; ( "components"
      , [ Alcotest.test_case "spacer" `Quick test_spacer
        ; Alcotest.test_case "text render" `Quick test_text_render
        ; Alcotest.test_case "text cache" `Quick test_text_cache
        ; Alcotest.test_case "truncated text" `Quick test_truncated_text
        ; Alcotest.test_case "box" `Quick test_box
        ; Alcotest.test_case "select list" `Quick test_select_list
        ; Alcotest.test_case "loader render" `Quick test_loader_render
        ; Alcotest.test_case "loader static record" `Quick test_loader_static_record
        ] )
    ; ( "input"
      , [ Alcotest.test_case "typing" `Quick test_input_typing
        ; Alcotest.test_case "editing" `Quick test_input_editing
        ; Alcotest.test_case "movement" `Quick test_input_movement
        ; Alcotest.test_case "paste" `Quick test_input_paste
        ; Alcotest.test_case "render" `Quick test_input_render
        ; Alcotest.test_case "placeholder" `Quick test_input_placeholder
        ] )
    ; ( "editor"
      , [ Alcotest.test_case "word wrap" `Quick test_editor_word_wrap
        ; Alcotest.test_case "scroll border" `Quick test_editor_scroll_border
        ; Alcotest.test_case "typing and submit" `Quick test_editor_typing_and_submit
        ; Alcotest.test_case "cursor" `Quick test_editor_cursor
        ; Alcotest.test_case "render" `Quick test_editor_render
        ; Alcotest.test_case "placeholder" `Quick test_editor_placeholder
        ] )
    ; ( "scroll_view"
      , [ Alcotest.test_case "follow end" `Quick test_scroll_view_follow_end
        ; Alcotest.test_case "clamping" `Quick test_scroll_view_clamping
        ] )
    ; ( "layout"
      , [ Alcotest.test_case "allocate" `Quick test_layout_allocate
        ; Alcotest.test_case "vstack" `Quick test_layout_vstack
        ; Alcotest.test_case "hstack" `Quick test_layout_hstack
        ; Alcotest.test_case "hstack nested in vstack" `Quick test_layout_hstack_nested
        ; Alcotest.test_case "visible entries" `Quick test_layout_visible
        ; Alcotest.test_case "scroll viewport" `Quick test_layout_scroll
        ; Alcotest.test_case "cursor line offset" `Quick test_layout_cursor_offset
        ; Alcotest.test_case "background fill" `Quick test_layout_bg_fill
        ] )
    ; ( "tui_alt_screen"
      , [ Alcotest.test_case "enter exit" `Quick test_alt_screen_enter_exit
        ; Alcotest.test_case "render" `Quick test_alt_screen_render
        ; Alcotest.test_case "default style" `Quick test_alt_screen_default_style
        ; Alcotest.test_case "scroll keys" `Quick test_alt_screen_scroll_keys
        ; Alcotest.test_case
            "chat layout scroll"
            `Quick
            test_alt_screen_chat_layout_scroll
        ; Alcotest.test_case "mouse wheel" `Quick test_alt_screen_mouse_wheel
        ] )
    ; ( "bordered"
      , [ Alcotest.test_case "basic" `Quick test_bordered_basic
        ; Alcotest.test_case "title" `Quick test_bordered_title
        ; Alcotest.test_case "padding" `Quick test_bordered_padding
        ; Alcotest.test_case "border color" `Quick test_bordered_border_color
        ] )
    ; "theme", [ Alcotest.test_case "paint line" `Quick test_theme_paint_line ]
    ; ( "sidebar"
      , [ Alcotest.test_case "formatting" `Quick test_sidebar_formatting
        ; Alcotest.test_case "render" `Quick test_sidebar_render
        ] )
    ; ( "composer"
      , [ Alcotest.test_case "empty" `Quick test_composer_empty
        ; Alcotest.test_case "child and footer" `Quick test_composer_child_and_footer
        ] )
    ; ( "message_panel"
      , [ Alcotest.test_case "render" `Quick test_message_panel_render
        ; Alcotest.test_case "gap style" `Quick test_message_panel_gap_style
        ; Alcotest.test_case "markdown table" `Quick test_message_panel_markdown_table
        ] )
    ; "status_bar", [ Alcotest.test_case "render" `Quick test_status_bar_render ]
    ; ( "markdown"
      , [ Alcotest.test_case "headings" `Quick test_markdown_headings
        ; Alcotest.test_case "code block" `Quick test_markdown_code_block
        ; Alcotest.test_case "inline" `Quick test_markdown_inline
        ; Alcotest.test_case "lists" `Quick test_markdown_lists
        ; Alcotest.test_case "blocks" `Quick test_markdown_blocks
        ; Alcotest.test_case "wrap" `Quick test_markdown_wrap
        ; Alcotest.test_case "component" `Quick test_markdown_component
        ; Alcotest.test_case "table row" `Quick test_markdown_split_table_row
        ; Alcotest.test_case "table" `Quick test_markdown_table
        ; Alcotest.test_case "table narrow" `Quick test_markdown_table_narrow
        ] )
    ]
;;
