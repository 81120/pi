open Core
open Baymax
open Agent_core
open Types

let test_format_duration () =
  Alcotest.(check string) "zero" "0s" (Fmt.format_duration 0.);
  Alcotest.(check string) "seconds" "5s" (Fmt.format_duration 5.);
  Alcotest.(check string) "rounds" "59s" (Fmt.format_duration 59.4);
  Alcotest.(check string) "minutes" "2m 05s" (Fmt.format_duration 125.);
  Alcotest.(check string) "almost an hour" "59m 59s" (Fmt.format_duration 3599.4)
;;

let test_format_short_duration () =
  Alcotest.(check string) "fractional" "1.2s" (Fmt.format_short_duration 1.23);
  Alcotest.(check string) "under ten" "9.9s" (Fmt.format_short_duration 9.94);
  Alcotest.(check string) "switches at ten" "12s" (Fmt.format_short_duration 12.)
;;

let test_abbreviate_home () =
  Alcotest.(check string)
    "outside home"
    "/usr/local/bin"
    (Fmt.abbreviate_home "/usr/local/bin");
  match Sys.getenv "HOME" with
  | None -> ()
  | Some home ->
    Alcotest.(check string) "home itself" "~" (Fmt.abbreviate_home home);
    Alcotest.(check string) "under home" "~/code" (Fmt.abbreviate_home (home ^ "/code"))
;;

let test_get_config_missing () =
  Alcotest.(check (option string))
    "unset variable is None"
    None
    (Config.get_config [ "BAYMAX_TEST_UNSET_VARIABLE" ])
;;

let palette_theme : Select_list.select_list_theme =
  { Select_list.sl_selected_prefix = Fun.id
  ; sl_selected_text = Fun.id
  ; sl_description = Fun.id
  ; sl_scroll_info = Fun.id
  ; sl_no_match = Fun.id
  }
;;

let make_palette () : Input.input * Select_list.select_list * Palette_view.palette_view =
  let filter = new Input.input () in
  let list =
    new Select_list.select_list
      [ { Select_list.si_value = "/help"
        ; si_label = "/help"
        ; si_description = Some "show keyboard and command help"
        }
      ; { Select_list.si_value = "/clear"
        ; si_label = "/clear"
        ; si_description = Some "clear the conversation"
        }
      ; { Select_list.si_value = "/quit"
        ; si_label = "/quit"
        ; si_description = Some "quit baymax"
        }
      ]
      ~max_visible:5
      ~theme:palette_theme
      ()
  in
  let palette = new Palette_view.palette_view filter list () in
  filter, list, palette
;;

let selected_value (list : Select_list.select_list) : string option =
  Option.map list#get_selected_item ~f:(fun item -> item.Select_list.si_value)
;;

let test_palette_view () =
  let filter, list, palette = make_palette () in
  let lines = palette#render 60 in
  Alcotest.(check int) "filter row + one row per item" 4 (Array.length lines);
  Alcotest.(check bool)
    "first item selected"
    true
    (String.is_prefix lines.(1) ~prefix:"→ /help");
  palette#handle_input "\x1b[B";
  Alcotest.(check (option string))
    "down moves selection"
    (Some "/clear")
    (selected_value list);
  palette#handle_input "/";
  palette#handle_input "h";
  palette#handle_input "e";
  Alcotest.(check string) "filter value" "/he" filter#get_value;
  Alcotest.(check (option string))
    "filtered selection"
    (Some "/help")
    (selected_value list)
;;

let test_escape_stops_agent () =
  let aborts = App.escape_stops_agent ~responding:true ~palette_open:false in
  let idle = App.escape_stops_agent ~responding:false ~palette_open:false in
  let palette = App.escape_stops_agent ~responding:true ~palette_open:true in
  Alcotest.(check bool) "esc while responding" true (aborts "\x1b");
  Alcotest.(check bool) "other key while responding" false (aborts "a");
  Alcotest.(check bool) "esc while idle" false (idle "\x1b");
  Alcotest.(check bool) "esc while palette open" false (palette "\x1b")
;;

let make_test_tui env : Tui.tui =
  new Tui.tui
    ~terminal:
      (Virtual_terminal.make_virtual_terminal ~width:80 ~height:24 ()
        :> Terminal.terminal)
    ~mono_clock:(Eio.Stdenv.mono_clock env)
    ()
;;

let test_transcript_thought_margin () =
  Eio_main.run (fun env ->
    let tui = make_test_tui env in
    let scroll = new Scroll_view.scroll_view () in
    let t = Transcript.create ~tui ~scroll_state:scroll () in
    let partial : Types.assistant_message =
      { assistant_content = []
      ; api = "unknown"
      ; provider = "unknown"
      ; model = "unknown"
      ; usage = Types.empty_usage
      ; stop_reason = Stop
      ; error_message = None
      ; assistant_timestamp = 0.
      }
    in
    let fire (event : Types.agent_event) = Transcript.handle_event t event in
    fire
      (Message_update
         { message = Assistant partial
         ; assistant_event = Thinking_start { content_index = 0; partial }
         });
    fire
      (Message_update
         { message = Assistant partial
         ; assistant_event = Thinking_delta { content_index = 0; delta = "hmm"; partial }
         });
    fire
      (Message_update
         { message = Assistant partial
         ; assistant_event = Thinking_end { content_index = 0; content = "hmm"; partial }
         });
    fire
      (Message_update
         { message = Assistant partial
         ; assistant_event = Text_delta { content_index = 0; delta = "hello"; partial }
         });
    let children = t.container#children in
    let plain (index : int) : string array =
      let lines = (List.nth_exn children index)#render 60 in
      Array.map lines ~f:Utils.strip_terminal_sequences
    in
    let thought = plain 2 in
    let body = plain 3 in
    let margin = plain 4 in
    let block = plain 5 in
    Alcotest.(check int) "welcome, thought, body, margin, block" 6 (List.length children);
    Alcotest.(check bool)
      "thought header row"
      true
      (Array.exists thought ~f:(String.is_substring ~substring:"Thought"));
    Alcotest.(check bool)
      "reasoning body kept after Thinking_end"
      true
      (Array.exists body ~f:(String.is_substring ~substring:"hmm"));
    Alcotest.(check bool)
      "margin row after thought"
      true
      (Array.for_all margin ~f:String.is_empty);
    Alcotest.(check bool)
      "block starts with rail"
      true
      (Array.exists block ~f:(fun line -> String.is_prefix line ~prefix:"▌"));
    Alcotest.(check bool)
      "block content"
      true
      (Array.exists block ~f:(String.is_substring ~substring:"hello")))
;;

let test_transcript_add_aborted () =
  Eio_main.run (fun env ->
    let tui = make_test_tui env in
    let scroll = new Scroll_view.scroll_view () in
    let t = Transcript.create ~tui ~scroll_state:scroll () in
    Transcript.add_aborted t;
    let children = t.container#children in
    Alcotest.(check int) "welcome plus aborted panel" 3 (List.length children);
    let lines = (List.nth_exn children 2)#render 60 in
    let plain = Array.map lines ~f:Utils.strip_terminal_sequences in
    Alcotest.(check bool)
      "aborted panel starts with rail"
      true
      (Array.exists plain ~f:(fun line -> String.is_prefix line ~prefix:"▌"));
    Alcotest.(check bool)
      "aborted marker"
      true
      (Array.exists plain ~f:(String.is_substring ~substring:"aborted")))
;;

let test_web_search_formatting () =
  let response : json =
    `Assoc
      [ "query", `String "ocaml"
      ; "answer", `String "OCaml is a functional programming language."
      ; ( "results"
        , `List
            [ `Assoc
                [ "title", `String "OCaml.org"
                ; "url", `String "https://ocaml.org"
                ; "content", `String "The official OCaml website."
                ]
            ; `Assoc
                [ "title", `String "Reference manual"
                ; "url", `String "https://v2.ocaml.org/manual/"
                ; "content", `String "The OCaml reference manual."
                ]
            ] )
      ]
  in
  let text = Option.value_exn (Web_search.format_response response) in
  Alcotest.(check bool)
    "answer summary"
    true
    (String.is_substring
       text
       ~substring:"Answer: OCaml is a functional programming language.");
  Alcotest.(check bool)
    "result title"
    true
    (String.is_substring text ~substring:"1. OCaml.org");
  Alcotest.(check bool)
    "result url"
    true
    (String.is_substring text ~substring:"https://ocaml.org");
  Alcotest.(check bool)
    "second result"
    true
    (String.is_substring text ~substring:"2. Reference manual");
  Alcotest.(check bool)
    "non-object payload"
    false
    (Option.is_some (Web_search.format_response (`String "oops")));
  let empty =
    Option.value_exn (Web_search.format_response (`Assoc [ "results", `List [] ]))
  in
  Alcotest.(check string) "empty response" "(no results)" empty;
  let long = String.make 2000 'x' in
  let with_long : json =
    `Assoc
      [ ( "results"
        , `List
            [ `Assoc [ "title", `String "t"; "url", `String "u"; "content", `String long ]
            ] )
      ]
  in
  let truncated = Option.value_exn (Web_search.format_response with_long) in
  Alcotest.(check bool)
    "content truncated"
    true
    (String.is_substring truncated ~substring:"...")
;;

let test_web_search_create () =
  Eio_main.run (fun env ->
    let tool = Web_search.create ~env ~api_key:"tvly-test" () in
    Alcotest.(check string) "tool name" "web_search" tool.name)
;;

let () =
  Alcotest.run
    "baymax"
    [ ( "fmt"
      , [ Alcotest.test_case "format duration" `Quick test_format_duration
        ; Alcotest.test_case "format short duration" `Quick test_format_short_duration
        ; Alcotest.test_case "abbreviate home" `Quick test_abbreviate_home
        ] )
    ; "config", [ Alcotest.test_case "missing env var" `Quick test_get_config_missing ]
    ; ( "palette"
      , [ Alcotest.test_case "render and input routing" `Quick test_palette_view ] )
    ; "input", [ Alcotest.test_case "escape stops agent" `Quick test_escape_stops_agent ]
    ; ( "web_search"
      , [ Alcotest.test_case
            "tavily response formatting"
            `Quick
            test_web_search_formatting
        ; Alcotest.test_case "create registers tool" `Quick test_web_search_create
        ] )
    ; ( "transcript"
      , [ Alcotest.test_case
            "thought row has margin to block"
            `Quick
            test_transcript_thought_margin
        ; Alcotest.test_case "add aborted panel" `Quick test_transcript_add_aborted
        ] )
    ]
;;
