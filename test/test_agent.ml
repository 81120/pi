open Core
open Agent_core
open Types
open Agent_llm

let model =
  { default_model with
    model_id = "test-model"
  ; model_name = "Test Model"
  ; provider = "test"
  ; api = "test"
  }
;;

module Scripted = struct
  type step =
    | Say of string
    | Call_tools of (string * json) list
    | Fail of string
    | Cancel

  let assistant ~model ?(stop_reason = Stop) ?error_message content =
    { assistant_content = content
    ; api = model.api
    ; provider = model.provider
    ; model = model.model_id
    ; usage = empty_usage
    ; stop_reason
    ; error_message
    ; assistant_timestamp = now ()
    }
  ;;

  let create ?(chunk_size = 8) steps : stream_fn =
    let remaining = ref steps in
    let next_id = ref 0 in
    fun model _context options emit ->
      let aborted reason message =
        let message = assistant ~model ~stop_reason:reason ~error_message:message [] in
        emit (Assistant_error { reason; error = message });
        message
      in
      if Option.value_map options.signal ~default:false ~f:is_aborted
      then aborted Aborted "Operation aborted"
      else (
        match !remaining with
        | [] -> aborted Error "Scripted provider script exhausted"
        | step :: rest ->
          remaining := rest;
          (match step with
           | Cancel -> aborted Aborted "Operation aborted"
           | Fail message ->
             let message =
               assistant ~model ~stop_reason:Error ~error_message:message []
             in
             emit (Assistant_error { reason = Error; error = message });
             message
           | Say text ->
             emit (Assistant_start (assistant ~model [ Text "" ]));
             let buffer = Buffer.create (String.length text) in
             let length = String.length text in
             let rec loop offset first =
               if offset >= length
               then (
                 let partial = assistant ~model [ Text (Buffer.contents buffer) ] in
                 emit
                   (Text_end
                      { content_index = 0; content = Buffer.contents buffer; partial }))
               else (
                 let count = min chunk_size (length - offset) in
                 let delta = String.sub text ~pos:offset ~len:count in
                 let before = assistant ~model [ Text (Buffer.contents buffer) ] in
                 Buffer.add_string buffer delta;
                 let partial = assistant ~model [ Text (Buffer.contents buffer) ] in
                 if first
                 then (
                   emit (Text_start { content_index = 0; partial = before });
                   emit (Text_delta { content_index = 0; delta; partial }))
                 else emit (Text_delta { content_index = 0; delta; partial });
                 loop (offset + count) false)
             in
             loop 0 true;
             let final = assistant ~model [ Text text ] in
             emit (Assistant_done { reason = Stop; message = final });
             final
           | Call_tools calls ->
             emit (Assistant_start (assistant ~model []));
             let content = ref [] in
             List.iter calls ~f:(fun (name, arguments) ->
               incr next_id;
               let call =
                 { call_id = Printf.sprintf "call_%d" !next_id
                 ; name
                 ; arguments
                 ; arguments_error = None
                 }
               in
               let index = List.length !content in
               let placeholder =
                 assistant
                   ~model
                   (!content @ [ Tool_call { call with arguments = `Assoc [] } ])
               in
               emit (Toolcall_start { content_index = index; partial = placeholder });
               content := !content @ [ Tool_call call ];
               let partial = assistant ~model !content in
               emit (Toolcall_end { content_index = index; tool_call = call; partial }));
             let final = assistant ~model ~stop_reason:Tool_use !content in
             emit (Assistant_done { reason = Tool_use; message = final });
             final))
  ;;
end

let contains haystack needle = String.is_substring haystack ~substring:needle

let check_stop_reason message expected =
  Alcotest.(check bool)
    "stop reason"
    true
    (equal_stop_reason message.stop_reason expected)
;;

let last_assistant agent =
  agent.Agent.messages
  |> List.rev
  |> List.find_map ~f:(function
    | Assistant message -> Some message
    | _ -> None)
;;

let event_names events =
  List.map
    ~f:(function
      | Agent_start -> "agent_start"
      | Agent_end _ -> "agent_end"
      | Turn_start -> "turn_start"
      | Turn_end _ -> "turn_end"
      | Message_start _ -> "message_start"
      | Message_update _ -> "message_update"
      | Message_end _ -> "message_end"
      | Tool_execution_start _ -> "tool_execution_start"
      | Tool_execution_update _ -> "tool_execution_update"
      | Tool_execution_end _ -> "tool_execution_end")
    events
;;

let has_event name events = List.mem (event_names events) name ~equal:String.equal

let echo_tool ?execution_mode () =
  make_tool
    ?execution_mode
    ~name:"echo"
    ~description:"Echo the provided text back"
    ~parameters:
      (Schema.obj
         ~required:[ "text" ]
         [ "text", Schema.str ~description:"Text to echo" () ])
    (fun context ->
       let text =
         match context.args with
         | `Assoc fields ->
           (match List.Assoc.find ~equal:String.equal fields "text" with
            | Some (`String text) -> text
            | _ -> "missing")
         | _ -> "missing"
       in
       tool_text text)
;;

let test_text_response () =
  Eio_main.run
  @@ fun _env ->
  let agent =
    Agent.create
      ~system_prompt:"You are helpful."
      ~model
      ~stream_fn:(Scripted.create [ Scripted.Say "Hello, world!" ])
      ()
  in
  let events = ref [] in
  let unsubscribe = Agent.subscribe agent (fun event -> events := event :: !events) in
  Agent.prompt agent "Hi";
  unsubscribe ();
  let events = List.rev !events in
  Alcotest.(check bool) "agent_start" true (has_event "agent_start" events);
  Alcotest.(check bool) "agent_end" true (has_event "agent_end" events);
  Alcotest.(check bool) "turn_start" true (has_event "turn_start" events);
  Alcotest.(check bool) "turn_end" true (has_event "turn_end" events);
  Alcotest.(check bool) "message_update" true (has_event "message_update" events);
  Alcotest.(check int) "three messages" 3 (List.length agent.Agent.messages);
  let assistant = Option.value_exn (last_assistant agent) in
  Alcotest.(check string)
    "assistant text"
    "Hello, world!"
    (assistant_text_of_content assistant.assistant_content);
  check_stop_reason assistant Stop;
  Alcotest.(check bool) "not streaming" false agent.Agent.is_streaming
;;

let test_tool_call_flow () =
  Eio_main.run
  @@ fun _env ->
  let agent =
    Agent.create
      ~model
      ~tools:[ echo_tool () ]
      ~stream_fn:
        (Scripted.create
           [ Scripted.Call_tools [ "echo", `Assoc [ "text", `String "hi" ] ]
           ; Scripted.Say "Tool said hi"
           ])
      ()
  in
  let events = ref [] in
  let unsubscribe = Agent.subscribe agent (fun event -> events := event :: !events) in
  Agent.prompt agent "Echo hi";
  unsubscribe ();
  let events = List.rev !events in
  Alcotest.(check bool)
    "tool_execution_start"
    true
    (has_event "tool_execution_start" events);
  Alcotest.(check bool) "tool_execution_end" true (has_event "tool_execution_end" events);
  Alcotest.(check int) "four messages" 4 (List.length agent.Agent.messages);
  let tool_result =
    agent.Agent.messages
    |> List.filter_map ~f:(function
      | Tool_result result -> Some result
      | _ -> None)
    |> List.hd_exn
  in
  Alcotest.(check bool) "tool result ok" false tool_result.is_error;
  Alcotest.(check string)
    "tool result content"
    "hi"
    (tool_result.result_content
     |> List.map ~f:(function
       | Text_part { text } -> text
       | Image_part _ -> "")
     |> String.concat ~sep:"");
  check_stop_reason (Option.value_exn (last_assistant agent)) Stop
;;

let test_unknown_tool_is_error () =
  Eio_main.run
  @@ fun _env ->
  let agent =
    Agent.create
      ~model
      ~stream_fn:
        (Scripted.create
           [ Scripted.Call_tools [ "does_not_exist", `Assoc [] ]
           ; Scripted.Say "recovered"
           ])
      ()
  in
  Agent.prompt agent "Use a tool";
  let result =
    agent.Agent.messages
    |> List.filter_map ~f:(function
      | Tool_result result -> Some result
      | _ -> None)
    |> List.hd_exn
  in
  Alcotest.(check bool) "is error" true result.is_error;
  Alcotest.(check bool)
    "mentions not found"
    true
    (contains (message_text (Tool_result result)) "not found")
;;

let test_schema_validation () =
  Eio_main.run
  @@ fun _env ->
  let agent =
    Agent.create
      ~model
      ~tools:[ echo_tool () ]
      ~stream_fn:
        (Scripted.create
           [ Scripted.Call_tools [ "echo", `Assoc [] ]; Scripted.Say "fixed" ])
      ()
  in
  Agent.prompt agent "Echo nothing";
  let result =
    agent.Agent.messages
    |> List.filter_map ~f:(function
      | Tool_result result -> Some result
      | _ -> None)
    |> List.hd_exn
  in
  Alcotest.(check bool) "is error" true result.is_error;
  Alcotest.(check bool)
    "missing required"
    true
    (contains (message_text (Tool_result result)) "missing required property")
;;

let test_before_tool_call_block () =
  Eio_main.run
  @@ fun _env ->
  let executed = ref false in
  let dangerous =
    make_tool
      ~name:"dangerous"
      ~description:"Must not run"
      ~parameters:(Schema.obj [])
      (fun _context ->
         executed := true;
         tool_text "ran")
  in
  let before_tool_call _context _signal =
    Some
      { block = true; block_reason = Some "blocked by policy"; block_terminate = false }
  in
  let agent =
    Agent.create
      ~model
      ~tools:[ dangerous ]
      ~before_tool_call
      ~stream_fn:
        (Scripted.create
           [ Scripted.Call_tools [ "dangerous", `Assoc [] ]; Scripted.Say "ok" ])
      ()
  in
  Agent.prompt agent "Do not run it";
  Alcotest.(check bool) "tool did not run" false !executed;
  let result =
    agent.Agent.messages
    |> List.filter_map ~f:(function
      | Tool_result result -> Some result
      | _ -> None)
    |> List.hd_exn
  in
  Alcotest.(check bool) "is error" true result.is_error;
  Alcotest.(check string)
    "block reason"
    "blocked by policy"
    (message_text (Tool_result result))
;;

let test_parallel_tools () =
  Eio_main.run
  @@ fun _env ->
  let log = ref [] in
  let parallel_tool =
    make_tool
      ~name:"concurrent"
      ~description:"Test concurrency"
      ~parameters:(Schema.obj [])
      (fun _context ->
         log := !log @ [ "start" ];
         Eio.Fiber.yield ();
         log := !log @ [ "end" ];
         tool_text "done")
  in
  let agent =
    Agent.create
      ~model
      ~tools:[ parallel_tool ]
      ~stream_fn:
        (Scripted.create
           [ Scripted.Call_tools [ "concurrent", `Assoc []; "concurrent", `Assoc [] ]
           ; Scripted.Say "both done"
           ])
      ()
  in
  Agent.prompt agent "Run twice";
  Alcotest.(check (list string))
    "both started before either ended"
    [ "start"; "start"; "end"; "end" ]
    !log
;;

let test_sequential_tool_override () =
  Eio_main.run
  @@ fun _env ->
  let log = ref [] in
  let sequential_tool =
    make_tool
      ~execution_mode:Sequential
      ~name:"serial"
      ~description:"Forces sequential execution"
      ~parameters:(Schema.obj [])
      (fun _context ->
         log := !log @ [ "start" ];
         Eio.Fiber.yield ();
         log := !log @ [ "end" ];
         tool_text "done")
  in
  let agent =
    Agent.create
      ~model
      ~tools:[ sequential_tool ]
      ~stream_fn:
        (Scripted.create
           [ Scripted.Call_tools [ "serial", `Assoc []; "serial", `Assoc [] ]
           ; Scripted.Say "done"
           ])
      ()
  in
  Agent.prompt agent "Run twice";
  Alcotest.(check (list string)) "one at a time" [ "start"; "end"; "start"; "end" ] !log
;;

let test_steering () =
  Eio_main.run
  @@ fun _env ->
  let agent_ref = ref None in
  let before_tool_call _context _signal =
    (match !agent_ref with
     | Some agent -> Agent.steer agent (user "steer from hook")
     | None -> ());
    None
  in
  let agent =
    Agent.create
      ~model
      ~tools:[ echo_tool () ]
      ~before_tool_call
      ~steering_mode:One_at_a_time
      ~stream_fn:
        (Scripted.create
           [ Scripted.Call_tools [ "echo", `Assoc [ "text", `String "x" ] ]
           ; Scripted.Say "after steering"
           ])
      ()
  in
  agent_ref := Some agent;
  Agent.prompt agent "start";
  let roles_and_text =
    agent.Agent.messages
    |> List.filter_map ~f:(function
      | User message -> Some ("user:" ^ message_text (User message))
      | Assistant message ->
        Some ("assistant:" ^ assistant_text_of_content message.assistant_content)
      | _ -> None)
  in
  Alcotest.(check bool)
    "steering message was injected before the next assistant response"
    true
    (List.mem roles_and_text "user:steer from hook" ~equal:String.equal)
;;

let test_finish_turn_end () =
  Eio_main.run
  @@ fun _env ->
  let agent =
    Agent.create
      ~model
      ~tools:[ echo_tool () ]
      ~finish_turn:(fun _turn _signal -> Some End)
      ~stream_fn:
        (Scripted.create
           [ Scripted.Call_tools [ "echo", `Assoc [ "text", `String "x" ] ]
           ; Scripted.Say "should not run"
           ])
      ()
  in
  Agent.prompt agent "start";
  let assistant_texts =
    agent.Agent.messages
    |> List.filter_map ~f:(function
      | Assistant message -> Some (assistant_text_of_content message.assistant_content)
      | _ -> None)
  in
  Alcotest.(check bool)
    "no follow-up assistant turn"
    false
    (List.mem assistant_texts "should not run" ~equal:String.equal)
;;

let test_error_and_abort () =
  Eio_main.run
  @@ fun _env ->
  let agent =
    Agent.create
      ~model
      ~stream_fn:(Scripted.create [ Scripted.Fail "provider exploded" ])
      ()
  in
  Agent.prompt agent "fail";
  let assistant = Option.value_exn (last_assistant agent) in
  check_stop_reason assistant Error;
  Alcotest.(check bool)
    "error message recorded"
    true
    (Option.is_some agent.Agent.error_message);
  let aborted = Agent.create ~model ~stream_fn:(Scripted.create [ Scripted.Cancel ]) () in
  Agent.prompt aborted "cancel";
  check_stop_reason (Option.value_exn (last_assistant aborted)) Aborted
;;

let test_continue_with_queued_message () =
  Eio_main.run
  @@ fun _env ->
  let agent =
    Agent.create
      ~model
      ~messages:[ assistant_text "partial" ]
      ~stream_fn:(Scripted.create [ Scripted.Say "continued" ])
      ()
  in
  Agent.steer agent (user "please continue");
  Agent.continue_ agent;
  Alcotest.(check string)
    "continued response"
    "continued"
    (assistant_text_of_content
       (Option.value_exn (last_assistant agent)).assistant_content)
;;

let test_transform_and_convert () =
  Eio_main.run
  @@ fun _env ->
  let seen = ref [] in
  let base = Scripted.create [ Scripted.Say "ok" ] in
  let stream_fn (model : model) (context : llm_context) options emit =
    seen := context.messages;
    base model context options emit
  in
  let convert_to_llm messages =
    List.filter
      ~f:(function
        | Custom _ -> false
        | _ -> true)
      messages
  in
  let agent =
    Agent.create
      ~model
      ~stream_fn
      ~convert_to_llm
      ~messages:
        [ Custom
            { kind = "notification"; payload = `String "hello"; custom_timestamp = 0. }
        ; User { user_content = [ Text_part { text = "hi" } ]; user_timestamp = 0. }
        ]
      ()
  in
  Agent.prompt agent "there";
  let roles = List.map ~f:message_role !seen in
  Alcotest.(check bool)
    "custom message was filtered"
    false
    (List.mem roles "notification" ~equal:String.equal)
;;

let test_openai_sse_parsing () =
  Eio_main.run
  @@ fun _env ->
  let sse =
    String.concat
      ~sep:"\n"
      [ {|data: {"choices":[{"delta":{"role":"assistant"}}]}|}
      ; ""
      ; {|data: {"choices":[{"delta":{"content":"Hel"}}]}|}
      ; ""
      ; {|data: {"choices":[{"delta":{"content":"lo"}}]}|}
      ; ""
      ; {|data: {"choices":[{"delta":{"tool_calls":[{"index":0,"id":"call_1","type":"function","function":{"name":"echo","arguments":"{\"text\":"}}]}}]}|}
      ; ""
      ; {|data: {"choices":[{"delta":{"tool_calls":[{"index":0,"function":{"arguments":"\"hi\"}"}}]}}]}|}
      ; ""
      ; {|data: {"choices":[{"delta":{},"finish_reason":"tool_calls"}]}|}
      ; ""
      ; {|data: {"choices":[],"usage":{"prompt_tokens":10,"completion_tokens":5,"total_tokens":15}}|}
      ; ""
      ; "data: [DONE]"
      ; ""
      ]
  in
  let reader =
    Eio.Buf_read.of_flow ~max_size:(1024 * 1024) (Eio.Flow.string_source sse)
  in
  let events = ref [] in
  let final =
    Openai.stream_response
      ~model
      ~emit:(fun event -> events := event :: !events)
      ~signal:(create_abort ())
      reader
  in
  let deltas =
    List.rev !events
    |> List.filter_map ~f:(function
      | Text_delta { delta; _ } -> Some delta
      | _ -> None)
    |> String.concat ~sep:""
  in
  Alcotest.(check string) "text deltas" "Hello" deltas;
  Alcotest.(check string)
    "assistant text"
    "Hello"
    (assistant_text_of_content final.assistant_content);
  check_stop_reason final Tool_use;
  Alcotest.(check int) "input tokens" 10 final.usage.input_tokens;
  Alcotest.(check int) "output tokens" 5 final.usage.output_tokens;
  Alcotest.(check int) "total tokens" 15 final.usage.total_tokens;
  let call = assistant_tool_calls final.assistant_content |> List.hd_exn in
  Alcotest.(check string) "tool name" "echo" call.name;
  Alcotest.(check string)
    "tool args"
    {|{"text":"hi"}|}
    (Yojson.Safe.to_string call.arguments)
;;

let test_dotenv_parsing () =
  let content =
    String.concat
      ~sep:"\n"
      [ "# comment line"
      ; "API_KEY=abc123"
      ; "BASE_URL = https://example.com/v1/chat/completions "
      ; "MODEL=\"glm-4.7-flash\""
      ; "export TOKEN='quoted'"
      ; "EMPTY="
      ; "not_a_pair"
      ]
  in
  let values = Dotenv.parse content in
  let find name = List.Assoc.find ~equal:String.equal values name in
  Alcotest.(check string) "api key" "abc123" (Option.value_exn (find "API_KEY"));
  Alcotest.(check string)
    "base url trimmed"
    "https://example.com/v1/chat/completions"
    (Option.value_exn (find "BASE_URL"));
  Alcotest.(check string)
    "double quotes stripped"
    "glm-4.7-flash"
    (Option.value_exn (find "MODEL"));
  Alcotest.(check string)
    "export and single quotes"
    "quoted"
    (Option.value_exn (find "TOKEN"));
  Alcotest.(check string) "empty value" "" (Option.value_exn (find "EMPTY"));
  Alcotest.(check bool) "line without = skipped" true (Option.is_none (find "not_a_pair"));
  Alcotest.(check bool)
    "base url stays intact"
    true
    (String.is_suffix (Option.value_exn (find "BASE_URL")) ~suffix:"/chat/completions");
  Alcotest.(check (list (pair string string)))
    "missing file is empty"
    []
    (Dotenv.load ~path:"/nonexistent/.env" ())
;;

let test_builtin_tools_set () =
  Eio_main.run (fun env ->
    let names = List.map (Builtin_tools.create ~env ()) ~f:(fun tool -> tool.name) in
    Alcotest.(check (list string))
      "default set"
      [ "read_file"; "write_file"; "bash" ]
      names)
;;

let () =
  Alcotest.run
    "agent_core"
    [ ( "agent"
      , [ Alcotest.test_case "text response" `Quick test_text_response
        ; Alcotest.test_case "tool call flow" `Quick test_tool_call_flow
        ; Alcotest.test_case "unknown tool" `Quick test_unknown_tool_is_error
        ; Alcotest.test_case "schema validation" `Quick test_schema_validation
        ; Alcotest.test_case "before hook block" `Quick test_before_tool_call_block
        ; Alcotest.test_case "parallel tools" `Quick test_parallel_tools
        ; Alcotest.test_case "sequential override" `Quick test_sequential_tool_override
        ; Alcotest.test_case "steering" `Quick test_steering
        ; Alcotest.test_case "finish turn end" `Quick test_finish_turn_end
        ; Alcotest.test_case "error and abort" `Quick test_error_and_abort
        ; Alcotest.test_case
            "continue with queue"
            `Quick
            test_continue_with_queued_message
        ; Alcotest.test_case "transform and convert" `Quick test_transform_and_convert
        ; Alcotest.test_case "openai sse parsing" `Quick test_openai_sse_parsing
        ; Alcotest.test_case "dotenv parsing" `Quick test_dotenv_parsing
        ] )
    ; "builtin tools", [ Alcotest.test_case "default set" `Quick test_builtin_tools_set ]
    ]
;;
