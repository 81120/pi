open Core
open Agent_core
open Types

let version = "0.1.0"

let escape_stops_agent ~(responding : bool) ~(palette_open : bool) (data : string) : bool =
  responding && (not palette_open) && Keys.matches_key data "escape"
;;

type session_stats =
  { ss_tokens : int
  ; ss_cost_usd : float
  ; ss_elapsed : float
  ; ss_working : bool
  }

let run () : unit =
  Eio_main.run
  @@ fun env ->
  let model, stream_fn = Config.make_provider ~env () in
  let session_start = ref (now ()) in
  let session_title = ref "New session" in
  let agent =
    Agent.create
      ~system_prompt:
        "You are Baymax, the user's smart personal agent running in a terminal. You help \
         with questions, planning, files, and shell tasks using your tools. Keep answers \
         concise and use markdown. When asked who you are, say you are Baymax."
      ~model
      ~stream_fn
      ~tools:
        (let tools = Builtin_tools.create ~env () in
         match Config.get_config [ "TAVILY_API_KEY" ] with
         | Some api_key when not (String.is_empty api_key) ->
           tools @ [ Web_search.create ~env ~api_key () ]
         | _ -> tools)
      ()
  in
  let terminal = Terminal.make_process_terminal ~env in
  let mono_clock = Eio.Stdenv.mono_clock env in
  let tui_alt = new Tui_alt_screen.tui_alt_screen ~terminal ~mono_clock () in
  let tui = (tui_alt :> Tui.tui) in
  let quit_promise, quit_resolver = Eio.Promise.create () in
  let quit () = Eio.Promise.resolve quit_resolver () in
  let is_responding = ref false in
  let show_thought_record = ref false in
  let turn_start = ref 0.0 in
  let palette_open = ref false in
  let turn_id = ref 0 in
  let abort_muted = ref false in
  let workspace = Fmt.abbreviate_home (Stdlib.Sys.getcwd ()) in
  let tool_names = List.map agent.Agent.tools ~f:(fun tool -> tool.name) in
  let get_stats () : session_stats =
    let tokens, cost =
      List.fold agent.Agent.messages ~init:(0, 0.) ~f:(fun (tokens, cost) -> function
        | Assistant message ->
          let tokens =
            if message.usage.total_tokens > 0 then message.usage.total_tokens else tokens
          in
          tokens, cost +. message.usage.cost_usd
        | _ -> tokens, cost)
    in
    { ss_tokens = tokens
    ; ss_cost_usd = cost
    ; ss_elapsed = now () -. !session_start
    ; ss_working = !is_responding
    }
  in
  let left_bg (line : string) : string =
    Theme.paint_line ~style:Theme.panel_alt_style ~width:(Utils.visible_width line) line
  in
  let scroll_state = new Scroll_view.scroll_view () in
  let transcript = Transcript.create ~tui ~scroll_state () in
  let transcript_box = new Box.box ~padding_x:2 ~padding_y:1 ~bg_fn:left_bg () in
  transcript_box#add_child (transcript.container :> Component.component);
  let loader =
    new Loader.loader
      tui
      (fun s -> Fmt.accent s)
      (fun s -> Fmt.dim s)
      ~message:"Thinking..."
      ()
  in
  let loader_box = new Box.box ~padding_x:1 ~padding_y:0 ~bg_fn:left_bg () in
  loader_box#add_child (loader :> Component.component);
  loader_box#add_child (new Spacer.spacer ~lines:1 () :> Component.component);
  let editor =
    new Editor.editor
      tui
      ~theme:{ Editor.et_border_color = (fun b -> Fmt.accent b) }
      ~show_borders:false
      ~placeholder:"Type a message..."
      ()
  in
  let composer =
    new Composer.composer
      ~child:(editor :> Component.component)
      ~padding_x:2
      ~padding_right:2
      ~padding_y:1
      ~footer_gap:1
      ~footer_left:(fun () -> Fmt.accent "BUILD" ^ Fmt.dim " · enter send")
      ~footer_right:(fun () -> Fmt.dim model.model_id)
      ()
  in
  let sidebar =
    new Sidebar.sidebar
      (fun () ->
         let stats = get_stats () in
         { Sidebar.sd_title = !session_title
         ; sd_context_tokens = stats.ss_tokens
         ; sd_context_window = model.context_window
         ; sd_cost_usd = stats.ss_cost_usd
         ; sd_tools = tool_names
         ; sd_session = Fmt.format_duration stats.ss_elapsed
         ; sd_workspace = workspace
         ; sd_version = version
         })
      ()
  in
  let palette_filter = new Input.input () in
  let palette_list =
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
      ~theme:
        { Select_list.sl_selected_prefix = Fmt.accent
        ; sl_selected_text = Fmt.accent
        ; sl_description = Fmt.dim
        ; sl_scroll_info = Fmt.dim
        ; sl_no_match = Fmt.dim
        }
      ()
  in
  let palette = new Palette_view.palette_view palette_filter palette_list () in
  let palette_box = new Box.box ~padding_x:0 ~padding_y:0 ~bg_fn:left_bg () in
  palette_box#add_child (palette :> Component.component);
  tui_alt#set_default_style (Some Theme.default_style);
  tui_alt#set_layout_tree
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
                              ; state = scroll_state
                              }
                          , Layout.opts ~grow:1 ~basis:1 () )
                        ; ( Layout.Leaf (loader_box :> Component.component)
                          , Layout.opts
                              ~visible:(fun () -> !is_responding || !show_thought_record)
                              () )
                        ; ( Layout.Leaf (palette_box :> Component.component)
                          , Layout.opts ~visible:(fun () -> !palette_open) () )
                        ; ( Layout.Leaf (composer :> Component.component)
                          , Layout.default_opts )
                        ]
                    }
                , Layout.opts ~grow:1 ~basis:1 ~bg:Theme.panel_alt_style () )
              ; ( Layout.Leaf (sidebar :> Component.component)
                , Layout.opts ~basis:42 ~shrink:0 () )
              ]
          }));
  let _unsubscribe_events : unit -> unit =
    Agent.subscribe agent (fun event ->
      (match event with
       | Agent_start -> abort_muted := false
       | _ -> ());
      if not !abort_muted then Transcript.handle_event transcript event)
  in
  let clear_conversation () =
    Transcript.reset transcript;
    Agent.reset agent;
    session_title := "New session";
    session_start := now ();
    show_thought_record := false
  in
  let set_session_title (prompt : string) : unit =
    if String.equal !session_title "New session"
    then (
      let first_line =
        Option.value (List.hd (String.split ~on:'\n' prompt)) ~default:""
      in
      let first_line = String.strip first_line in
      if not (String.is_empty first_line)
      then session_title := Utils.truncate_to_width ~ellipsis:"…" first_line 80)
  in
  let finish_turn_ui ?(aborted = false) () =
    loader#stop;
    loader#set_indicator (Some { Loader.li_frames = []; li_interval_ms = 0 });
    loader#set_message
      (Fmt.yellow "✻"
       ^ Fmt.dim
           (Printf.sprintf
              " Thought (%s)"
              (Fmt.format_short_duration (now () -. !turn_start)))
       ^ if aborted then Fmt.red " · aborted" else "");
    show_thought_record := true;
    Transcript.reset_streaming transcript;
    is_responding := false;
    editor#set_disable_submit false;
    tui#request_render
  in
  let editor_submit (value : string) : unit =
    if not !is_responding
    then (
      let trimmed = String.strip value in
      if String.equal trimmed "/clear"
      then clear_conversation ()
      else if String.equal trimmed "/help"
      then Transcript.show_help transcript
      else if String.equal trimmed "/quit"
      then quit ()
      else if not (String.is_empty trimmed)
      then (
        is_responding := true;
        show_thought_record := false;
        editor#set_disable_submit true;
        set_session_title trimmed;
        Transcript.reset_streaming transcript;
        Transcript.add_user_message transcript trimmed;
        loader#set_message "Thinking...";
        loader#set_indicator None;
        turn_start := now ();
        tui#request_render;
        turn_id := !turn_id + 1;
        let my_turn = !turn_id in
        tui#fork_fiber (fun () ->
          (try
             while agent.Agent.is_streaming do
               Eio.Time.Mono.sleep mono_clock 0.01
             done;
             Agent.prompt agent trimmed
           with
           | exn ->
             Transcript.add_error
               transcript
               (Fmt.red (Printf.sprintf "⚠ %s" (Exn.to_string exn))));
          if Int.equal !turn_id my_turn then finish_turn_ui ())))
  in
  editor#set_on_submit (Some editor_submit);
  let open_palette ?(filter = "") () =
    palette_open := true;
    tui_alt#set_scroll_keys_enabled false;
    palette_filter#set_value filter;
    palette_list#set_filter filter;
    tui#set_focus (Some (palette :> Component.component));
    tui#request_render
  in
  let close_palette () =
    palette_open := false;
    tui_alt#set_scroll_keys_enabled true;
    tui#set_focus (Some (editor :> Component.component));
    tui#request_render
  in
  palette_list#set_on_select
    (Some
       (fun item ->
         let value = item.Select_list.si_value in
         close_palette ();
         if String.equal value "/help"
         then Transcript.show_help transcript
         else if String.equal value "/clear"
         then clear_conversation ()
         else if String.equal value "/quit"
         then quit ()));
  palette_list#set_on_cancel (Some close_palette);
  let _unsubscribe_keys =
    tui#add_input_listener (fun data ->
      if Keys.matches_key data "ctrl+p"
      then (
        if !palette_open then close_palette () else open_palette ();
        `Consume)
      else if Keys.matches_key data "ctrl+c"
      then (
        quit ();
        `Consume)
      else if
        escape_stops_agent ~responding:!is_responding ~palette_open:!palette_open data
      then (
        Agent.abort agent;
        abort_muted := true;
        turn_id := !turn_id + 1;
        Transcript.add_aborted transcript;
        finish_turn_ui ~aborted:true ();
        `Consume)
      else `Continue)
  in
  let _input_log_listener =
    match Stdlib.Sys.getenv_opt "BAYMAX_INPUT_LOG" with
    | Some path ->
      let log_path = Eio.Path.(Eio.Stdenv.fs env / path) in
      Some
        (tui#add_input_listener (fun (data : string) ->
           Eio.Path.save
             log_path
             ~append:true
             ~create:(`If_missing 0o644)
             (Printf.sprintf "%S\n" data);
           `Continue))
    | None -> None
  in
  tui#set_focus (Some (editor :> Component.component));
  Eio.Switch.run (fun sw ->
    tui#start ~sw;
    tui#fork_fiber (fun () ->
      while true do
        Eio.Time.Mono.sleep mono_clock 1.0;
        tui#request_render
      done);
    Eio.Promise.await quit_promise);
  tui#stop
;;
