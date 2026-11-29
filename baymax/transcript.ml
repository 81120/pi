open Core
open Agent_core
open Types

type t =
  { container : Component.container
  ; scroll_state : Scroll_view.scroll_view
  ; tui : Tui.tui
  ; mutable current : (Buffer.t * Markdown.markdown_text) option
  ; mutable thought_buf : Buffer.t option
  ; mutable thought_line : Text.text option
  ; mutable thought_body : Text.text option
  ; mutable thought_start : float
  ; tool_components : (string, Text.text) Hashtbl.t
  }

let welcome_text () : string =
  String.concat
    ~sep:"\n"
    [ "Hi, I am **Baymax**, your personal agent."
    ; ""
    ; "Ask me anything; I can read/write files and run shell commands."
    ; ""
    ; "`Ctrl+P` command palette  ·  `Ctrl+C` exit"
    ]
;;

let help_text () : string =
  String.concat
    ~sep:"\n"
    [ "**Baymax help**"
    ; ""
    ; "- `Enter` sends; `Ctrl+J` inserts a newline"
    ; "- `Ctrl+P` opens the command palette"
    ; "- `/clear` resets the conversation"
    ; "- `Esc` stops the agent while it is working"
    ; "- `/quit` exits"
    ; "- Mouse wheel / `PageUp` / `PageDown` scroll; `Ctrl+Home` / `Ctrl+End` jump"
    ; "- `Ctrl+C` exits"
    ]
;;

let add_markdown (t : t) (text : string) : unit =
  let md = new Markdown.markdown_text () in
  md#set_text text;
  t.container#add_child (md :> Component.component)
;;

let add_welcome (t : t) : unit =
  add_markdown t (welcome_text ());
  t.container#add_child (new Spacer.spacer ~lines:1 () :> Component.component)
;;

let create ~(tui : Tui.tui) ~(scroll_state : Scroll_view.scroll_view) () : t =
  let t =
    { container = new Component.container
    ; scroll_state
    ; tui
    ; current = None
    ; thought_buf = None
    ; thought_line = None
    ; thought_body = None
    ; thought_start = 0.
    ; tool_components = Hashtbl.create (module String)
    }
  in
  add_welcome t;
  t
;;

let scroll_to_end (t : t) : unit =
  t.scroll_state#scroll_to_end;
  t.tui#request_render
;;

let ensure_text_component (t : t) : Buffer.t * Markdown.markdown_text =
  match t.current with
  | Some (buf, md) -> buf, md
  | None ->
    let buf = Buffer.create 128 in
    let md = new Markdown.markdown_text () in
    let panel =
      new Message_panel.message_panel
        ~child:(md :> Component.component)
        ~rail_color:Theme.accent_color
        ~gap_style:Theme.panel_alt_style
        ()
    in
    t.container#add_child (panel :> Component.component);
    t.current <- Some (buf, md);
    buf, md
;;

let reset_streaming (t : t) : unit =
  t.current <- None;
  t.thought_line <- None;
  t.thought_buf <- None;
  t.thought_body <- None
;;

let show_help (t : t) : unit =
  t.container#add_child (new Spacer.spacer ~lines:1 () :> Component.component);
  add_markdown t (help_text ());
  scroll_to_end t
;;

let reset (t : t) : unit =
  t.container#clear;
  reset_streaming t;
  add_welcome t;
  scroll_to_end t
;;

let add_user_message (t : t) (prompt : string) : unit =
  let line =
    new Text.text ~text_value:(Fmt.blue "› " ^ prompt) ~padding_x:0 ~padding_y:0 ()
  in
  let panel =
    new Message_panel.message_panel
      ~child:(line :> Component.component)
      ~rail_color:Theme.blue_color
      ~gap_style:Theme.panel_alt_style
      ()
  in
  t.container#add_child (panel :> Component.component);
  scroll_to_end t
;;

let add_error (t : t) (message : string) : unit =
  let line = new Text.text ~text_value:message ~padding_x:0 ~padding_y:0 () in
  let panel =
    new Message_panel.message_panel
      ~child:(line :> Component.component)
      ~rail_color:Theme.red_color
      ~gap_style:Theme.panel_alt_style
      ()
  in
  t.container#add_child (panel :> Component.component)
;;

let add_aborted (t : t) : unit = add_error t (Fmt.red "⚠ aborted")

let handle_event (t : t) (event : agent_event) : unit =
  match event with
  | Message_update { assistant_event = Text_delta { delta; _ }; _ } ->
    let buf, md = ensure_text_component t in
    Buffer.add_string buf delta;
    md#set_text (Buffer.contents buf);
    t.tui#request_render
  | Message_update { assistant_event = Thinking_start _; _ } ->
    if Option.is_none t.thought_line
    then (
      let line = new Text.text ~padding_x:0 ~padding_y:0 () in
      line#set_text (Fmt.yellow "✻" ^ Fmt.dim " Thinking…");
      let body = new Text.text ~padding_x:0 ~padding_y:0 () in
      t.thought_buf <- Some (Buffer.create 256);
      t.thought_line <- Some line;
      t.thought_body <- Some body;
      t.thought_start <- now ();
      t.container#add_child (line :> Component.component);
      t.container#add_child (body :> Component.component);
      t.container#add_child (new Spacer.spacer ~lines:1 () :> Component.component);
      t.tui#request_render)
  | Message_update { assistant_event = Thinking_delta { delta; _ }; _ } ->
    (match t.thought_buf, t.thought_body with
     | Some buf, Some body ->
       Buffer.add_string buf delta;
       body#set_text (Fmt.dim (Buffer.contents buf));
       t.tui#request_render
     | None, _ | _, None -> ())
  | Message_update { assistant_event = Thinking_end _; _ } ->
    (match t.thought_line with
     | Some line ->
       let duration = now () -. t.thought_start in
       line#set_text
         (Fmt.yellow "✻"
          ^ Fmt.dim (Printf.sprintf " Thought (%s)" (Fmt.format_short_duration duration))
         );
       t.thought_buf <- None;
       t.thought_line <- None;
       t.thought_body <- None;
       t.tui#request_render
     | None -> ())
  | Tool_execution_start { tool_call_id; tool_name; _ } ->
    t.current <- None;
    let line = new Text.text ~padding_x:0 ~padding_y:0 () in
    line#set_text (Fmt.accent ("⏺ " ^ tool_name) ^ Fmt.dim " running…");
    Hashtbl.set t.tool_components ~key:tool_call_id ~data:line;
    t.container#add_child (line :> Component.component);
    t.tui#request_render
  | Tool_execution_end { tool_call_id; tool_name; is_error; duration_ms; _ } ->
    (match Hashtbl.find t.tool_components tool_call_id with
     | Some line ->
       let ms_text =
         match duration_ms with
         | Some ms -> Printf.sprintf " (%.0fms)" ms
         | None -> ""
       in
       line#set_text
         ((if is_error then Fmt.red ("✗ " ^ tool_name) else Fmt.green ("✓ " ^ tool_name))
          ^ Fmt.dim ms_text);
       Hashtbl.remove t.tool_components tool_call_id;
       t.tui#request_render
     | None -> ())
  | Message_end (Assistant message) ->
    (match message.stop_reason with
     | Error | Aborted ->
       let label =
         if equal_stop_reason message.stop_reason Aborted then "aborted" else "error"
       in
       let text =
         Printf.sprintf "⚠ %s" (Option.value message.error_message ~default:label)
       in
       (match t.current with
        | Some (_, md) -> md#set_text (Fmt.red text)
        | None -> add_error t (Fmt.red text));
       reset_streaming t;
       t.tui#request_render
     | _ -> reset_streaming t)
  | _ -> ()
;;
