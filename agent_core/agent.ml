open Core
open Types

let replace_head cell value =
  match !cell with
  | _ :: rest -> cell := value :: rest
  | [] -> cell := [ value ]
;;

let add_message cell msg = cell := msg :: !cell
let snapshot cell = List.rev !cell

let error_assistant_message ~model ~reason ~message =
  { assistant_content = []
  ; api = model.api
  ; provider = model.provider
  ; model = model.model_id
  ; usage = empty_usage
  ; stop_reason = reason
  ; error_message = Some message
  ; assistant_timestamp = now ()
  }
;;

let partial_of_event = function
  | Assistant_start m -> Some m
  | Text_start { partial; _ } -> Some partial
  | Text_delta { partial; _ } -> Some partial
  | Text_end { partial; _ } -> Some partial
  | Thinking_start { partial; _ } -> Some partial
  | Thinking_delta { partial; _ } -> Some partial
  | Thinking_end { partial; _ } -> Some partial
  | Toolcall_start { partial; _ } -> Some partial
  | Toolcall_delta { partial; _ } -> Some partial
  | Toolcall_end { partial; _ } -> Some partial
  | Assistant_done { message; _ } -> Some message
  | Assistant_error { error; _ } -> Some error
;;

let stream_assistant_response ~config ~context_messages ~signal ~emit ~tools =
  if is_aborted signal
  then (
    let message =
      error_assistant_message
        ~model:config.model
        ~reason:Aborted
        ~message:"Operation aborted"
    in
    add_message context_messages (Assistant message);
    emit (Message_start (Assistant message));
    emit (Message_end (Assistant message));
    message)
  else (
    let transcript = snapshot context_messages in
    let transcript =
      match config.transform_context with
      | Some transform -> transform transcript signal
      | None -> transcript
    in
    let llm_messages = config.convert_to_llm transcript in
    let partial = ref None in
    let on_event event =
      match event with
      | Assistant_done _ | Assistant_error _ -> ()
      | _ ->
        (match partial_of_event event with
         | None -> ()
         | Some message ->
           (match !partial with
            | None ->
              add_message context_messages (Assistant message);
              emit (Message_start (Assistant message))
            | Some _ ->
              replace_head context_messages (Assistant message);
              emit
                (Message_update { message = Assistant message; assistant_event = event }));
           partial := Some message)
    in
    let final =
      try
        config.stream_fn
          config.model
          { messages = llm_messages; tools }
          { config.stream_options with signal = Some signal }
          on_event
      with
      | exn ->
        let reason = if is_aborted signal then Aborted else Error in
        error_assistant_message ~model:config.model ~reason ~message:(Exn.to_string exn)
    in
    (match !partial with
     | None ->
       add_message context_messages (Assistant final);
       emit (Message_start (Assistant final))
     | Some _ -> replace_head context_messages (Assistant final));
    emit (Message_end (Assistant final));
    final)
;;

type prepared_call =
  { pc_call : tool_call
  ; pc_tool : tool option
  ; pc_error : string option
  ; pc_blocked : bool
  ; pc_terminate : bool
  }

type tool_outcome =
  { oc_call : tool_call
  ; oc_result : tool_result
  ; oc_is_error : bool
  ; oc_duration : float option
  }

let prepare_tool_call ~config ~assistant_message ~context ~signal call =
  let error message =
    { pc_call = call
    ; pc_tool = None
    ; pc_error = Some message
    ; pc_blocked = false
    ; pc_terminate = false
    }
  in
  match call.arguments_error with
  | Some message -> error ("Invalid tool call arguments: " ^ message)
  | None ->
    (match List.find ~f:(fun tool -> String.equal tool.name call.name) context.tools with
     | None -> error (Printf.sprintf "Tool %S not found" call.name)
     | Some tool ->
       (match Json_schema.validate_arguments tool call.arguments with
        | Result.Error message -> error message
        | Result.Ok () ->
          (match config.before_tool_call with
           | None ->
             { pc_call = call
             ; pc_tool = Some tool
             ; pc_error = None
             ; pc_blocked = false
             ; pc_terminate = false
             }
           | Some hook ->
             let result =
               hook
                 { bt_assistant = assistant_message
                 ; bt_call = call
                 ; bt_args = call.arguments
                 ; bt_context = context
                 }
                 signal
             in
             if is_aborted signal
             then error "Operation aborted"
             else (
               match result with
               | Some blocked when blocked.block ->
                 { pc_call = call
                 ; pc_tool = Some tool
                 ; pc_error =
                     Some
                       (Option.value
                          blocked.block_reason
                          ~default:"Tool execution was blocked")
                 ; pc_blocked = true
                 ; pc_terminate = blocked.block_terminate
                 }
               | _ ->
                 { pc_call = call
                 ; pc_tool = Some tool
                 ; pc_error = None
                 ; pc_blocked = false
                 ; pc_terminate = false
                 }))))
;;

let apply_after_tool_call ~config ~assistant_message ~context ~signal call result is_error
  =
  match config.after_tool_call with
  | None -> result
  | Some hook ->
    (match
       hook
         { at_assistant = assistant_message
         ; at_call = call
         ; at_args = call.arguments
         ; at_result = result
         ; at_is_error = is_error
         ; at_context = context
         }
         signal
     with
     | None -> result
     | Some update ->
       let result_parts = Option.value update.u_content ~default:result.result_parts in
       let structured_content =
         match update.u_structured_content, update.u_content with
         | Some value, _ -> Some value
         | None, Some _ -> None
         | None, None -> result.structured_content
       in
       { result_parts
       ; result_details =
           (match update.u_details with
            | Some value -> Some value
            | None -> result.result_details)
       ; structured_content
       ; result_is_error = Option.value update.u_is_error ~default:result.result_is_error
       ; terminate = Option.value update.u_terminate ~default:result.terminate
       })
;;

let blocked_reason prepared =
  match prepared.pc_error, prepared.pc_blocked with
  | Some message, _ -> message
  | None, true -> "Tool execution was blocked"
  | None, false -> "Tool execution failed"
;;

let execute_prepared ~config ~assistant_message ~context ~signal ~emit prepared =
  let call = prepared.pc_call in
  emit
    (Tool_execution_start
       { tool_call_id = call.call_id; tool_name = call.name; args = call.arguments });
  let finish ~result ~duration =
    let is_error = result.result_is_error in
    emit
      (Tool_execution_end
         { tool_call_id = call.call_id
         ; tool_name = call.name
         ; result
         ; is_error
         ; duration_ms = duration
         });
    { oc_call = call; oc_result = result; oc_is_error = is_error; oc_duration = duration }
  in
  if Option.is_some prepared.pc_error || prepared.pc_blocked
  then (
    let reason = blocked_reason prepared in
    let result =
      { result_parts = [ Text_part { text = reason } ]
      ; result_details = None
      ; structured_content = None
      ; result_is_error = true
      ; terminate = prepared.pc_terminate
      }
    in
    finish ~result ~duration:None)
  else if is_aborted signal
  then (
    let result = tool_text ~is_error:true "Operation aborted" in
    finish ~result ~duration:None)
  else (
    match prepared.pc_tool with
    | None ->
      let result = tool_text ~is_error:true (blocked_reason prepared) in
      finish ~result ~duration:None
    | Some tool ->
      let partial = ref None in
      let on_update result =
        partial := Some result;
        emit
          (Tool_execution_update
             { tool_call_id = call.call_id
             ; tool_name = call.name
             ; args = call.arguments
             ; partial_result = result
             })
      in
      let started = now () in
      let executed =
        try
          tool.execute
            { tool_call_id = call.call_id
            ; args = call.arguments
            ; signal
            ; on_update = Some on_update
            }
        with
        | Eio.Cancel.Cancelled _ as exn -> raise exn
        | exn -> tool_text ~is_error:true (Exn.to_string exn)
      in
      let duration = now () -. started in
      let executed =
        apply_after_tool_call
          ~config
          ~assistant_message
          ~context
          ~signal
          call
          executed
          executed.result_is_error
      in
      finish ~result:executed ~duration:(Some duration))
;;

let tool_result_message_of_outcome outcome =
  { tool_call_id = outcome.oc_call.call_id
  ; tool_name = outcome.oc_call.name
  ; result_content = outcome.oc_result.result_parts
  ; details = outcome.oc_result.result_details
  ; is_error = outcome.oc_is_error
  ; result_timestamp = now ()
  ; duration_ms = outcome.oc_duration
  }
;;

let execute_tool_calls ~config ~assistant_message ~context ~signal ~emit tool_calls =
  let context_snapshot = context in
  let preps =
    List.map
      ~f:(fun call ->
        prepare_tool_call
          ~config
          ~assistant_message
          ~context:context_snapshot
          ~signal
          call)
      tool_calls
  in
  let force_sequential =
    List.exists
      ~f:(fun prepared ->
        match prepared.pc_tool with
        | Some tool ->
          (match tool.execution_mode with
           | Some Sequential -> true
           | _ -> false)
        | None -> false)
      preps
  in
  let run prepared =
    execute_prepared
      ~config
      ~assistant_message
      ~context:context_snapshot
      ~signal
      ~emit
      prepared
  in
  match config.tool_execution with
  | Sequential -> List.map ~f:run preps
  | Parallel when force_sequential -> List.map ~f:run preps
  | Parallel ->
    let promises =
      List.map
        ~f:(fun prepared ->
          let promise, resolver = Eio.Promise.create () in
          promise, resolver, prepared)
        preps
    in
    Eio.Fiber.all
      (List.map
         ~f:(fun (_, resolver, prepared) ->
           fun () -> Eio.Promise.resolve resolver (run prepared))
         promises);
    List.map ~f:(fun (promise, _, _) -> Eio.Promise.await promise) promises
;;

let fail_truncated_tool_calls ~emit tool_calls =
  List.map
    ~f:(fun call ->
      emit
        (Tool_execution_start
           { tool_call_id = call.call_id; tool_name = call.name; args = call.arguments });
      let result =
        tool_text
          ~is_error:true
          (Printf.sprintf
             "Tool call %S was not executed: the response hit the output token limit, so \
              its arguments may be truncated. Re-issue the tool call with complete \
              arguments."
             call.name)
      in
      emit
        (Tool_execution_end
           { tool_call_id = call.call_id
           ; tool_name = call.name
           ; result
           ; is_error = true
           ; duration_ms = None
           });
      { oc_call = call; oc_result = result; oc_is_error = true; oc_duration = None })
    tool_calls
;;

let emit_message emit message =
  emit (Message_start message);
  emit (Message_end message)
;;

let run_loop ~config ~context_messages ~new_messages ~tools ~signal ~emit =
  let pending = ref [] in
  let explicit_continuation = ref false in
  let turns = ref 0 in
  let stop = ref false in
  (pending
   := match config.get_steering_messages with
      | Some get -> get ()
      | None -> []);
  let append message =
    add_message context_messages message;
    add_message new_messages message
  in
  let current_context () = { messages = snapshot context_messages; tools } in
  let first = ref true in
  let rec outer () =
    if not !stop
    then (
      let has_more = ref false in
      while (not !stop) && (!first || !has_more || not (List.is_empty !pending)) do
        let is_first = !first in
        first := false;
        if not is_first then emit Turn_start;
        if !turns >= config.max_turns
        then (
          let message =
            error_assistant_message
              ~model:config.model
              ~reason:Error
              ~message:
                (Printf.sprintf "Maximum number of turns (%d) exceeded" config.max_turns)
          in
          append (Assistant message);
          emit_message emit (Assistant message);
          emit (Turn_end { message; tool_results = [] });
          stop := true)
        else (
          incr turns;
          let queued = List.rev !pending in
          pending := [];
          List.iter
            ~f:(fun message ->
              append message;
              emit_message emit message)
            queued;
          let assistant =
            stream_assistant_response ~config ~context_messages ~signal ~emit ~tools
          in
          add_message new_messages (Assistant assistant);
          let failed =
            match assistant.stop_reason with
            | Error | Aborted -> true
            | _ -> false
          in
          if failed
          then (
            let turn =
              { turn_message = assistant
              ; turn_tool_results = []
              ; turn_context = current_context ()
              ; turn_new_messages = snapshot new_messages
              }
            in
            (match config.finish_turn with
             | Some finish -> ignore (finish turn (Some signal))
             | None -> ());
            emit (Turn_end { message = assistant; tool_results = [] });
            stop := true)
          else (
            let tool_calls = assistant_tool_calls assistant.assistant_content in
            let outcomes =
              if List.is_empty tool_calls
              then []
              else if equal_stop_reason assistant.stop_reason Length
              then fail_truncated_tool_calls ~emit tool_calls
              else
                execute_tool_calls
                  ~config
                  ~assistant_message:assistant
                  ~context:(current_context ())
                  ~signal
                  ~emit
                  tool_calls
            in
            let batch_terminate =
              (not (List.is_empty outcomes))
              && List.for_all ~f:(fun outcome -> outcome.oc_result.terminate) outcomes
            in
            let tool_results = List.map ~f:tool_result_message_of_outcome outcomes in
            List.iter
              ~f:(fun result ->
                let message = Tool_result result in
                append message;
                emit_message emit message)
              tool_results;
            let turn =
              { turn_message = assistant
              ; turn_tool_results = tool_results
              ; turn_context = current_context ()
              ; turn_new_messages = snapshot new_messages
              }
            in
            let decision =
              match config.finish_turn with
              | Some finish -> finish turn (Some signal)
              | None -> None
            in
            emit (Turn_end { message = assistant; tool_results });
            match decision with
            | Some End -> stop := true
            | _ ->
              explicit_continuation
              := Option.value_map
                   decision
                   ~default:false
                   ~f:(equal_turn_decision Continue);
              let next_pending =
                match config.get_steering_messages with
                | Some get -> get ()
                | None -> []
              in
              pending := next_pending;
              let more = (not batch_terminate) && not (List.is_empty outcomes) in
              if more || not (List.is_empty !pending) then explicit_continuation := false;
              has_more := more))
      done;
      if not !stop
      then (
        let follow_ups =
          match config.get_follow_up_messages with
          | Some get -> get ()
          | None -> []
        in
        if not (List.is_empty follow_ups)
        then (
          explicit_continuation := false;
          pending := follow_ups;
          outer ())
        else if !explicit_continuation
        then (
          explicit_continuation := false;
          outer ())))
  in
  outer ()
;;

let run_agent_loop ~config ~context ~signal ~emit prompts =
  let context_messages = ref (List.rev context.messages) in
  let new_messages = ref [] in
  emit Agent_start;
  emit Turn_start;
  List.iter
    ~f:(fun message ->
      add_message context_messages message;
      add_message new_messages message;
      emit_message emit message)
    prompts;
  run_loop ~config ~context_messages ~new_messages ~tools:context.tools ~signal ~emit;
  let result = snapshot new_messages in
  emit (Agent_end { new_messages = result });
  result
;;

let run_agent_loop_continue ~config ~context ~signal ~emit =
  match context.messages with
  | [] -> invalid_arg "Cannot continue: no messages in context"
  | messages ->
    (match List.rev messages with
     | Assistant _ :: _ -> invalid_arg "Cannot continue from an assistant message"
     | _ ->
       let context_messages = ref (List.rev messages) in
       let new_messages = ref [] in
       emit Agent_start;
       emit Turn_start;
       run_loop ~config ~context_messages ~new_messages ~tools:context.tools ~signal ~emit;
       let result = snapshot new_messages in
       emit (Agent_end { new_messages = result });
       result)
;;

type queue =
  { mutable items : message list
  ; mutable mode : queue_mode
  }

let make_queue mode = { items = []; mode }

let queue_peek queue =
  match queue.mode with
  | All -> queue.items
  | One_at_a_time ->
    (match queue.items with
     | [] -> []
     | first :: _ -> [ first ])
;;

let queue_drain queue =
  let drained = queue_peek queue in
  let count = List.length drained in
  queue.items <- List.drop queue.items count;
  drained
;;

let queue_clear queue = queue.items <- []

type t =
  { mutable model : model
  ; mutable thinking_level : string
  ; mutable tools : tool list
  ; mutable messages : message list
  ; mutable system_prompt : string
  ; mutable is_streaming : bool
  ; mutable streaming_message : message option
  ; mutable error_message : string option
  ; mutable convert_to_llm : message list -> message list
  ; mutable transform_context : (message list -> abort -> message list) option
  ; mutable stream_fn : stream_fn
  ; mutable get_api_key : (string -> string option) option
  ; mutable api_key : string option
  ; mutable temperature : float option
  ; mutable session_id : string option
  ; mutable before_tool_call :
      (before_tool_call_context -> abort -> before_tool_call_result option) option
  ; mutable after_tool_call :
      (after_tool_call_context -> abort -> tool_result_update option) option
  ; mutable finish_turn : finish_turn option
  ; mutable tool_execution : tool_execution_mode
  ; mutable max_turns : int
  ; mutable listeners : (int * (agent_event -> unit)) list
  ; mutable next_listener_id : int
  ; steering : queue
  ; follow_up : queue
  ; mutable active_signal : abort option
  }

let create
      ?(system_prompt = "")
      ?(model = default_model)
      ?(thinking_level = "off")
      ?(tools = [])
      ?(messages = [])
      ?(convert_to_llm = default_convert_to_llm)
      ?transform_context
      ?before_tool_call
      ?after_tool_call
      ?finish_turn
      ?(steering_mode = One_at_a_time)
      ?(follow_up_mode = One_at_a_time)
      ?(tool_execution = Parallel)
      ?(max_turns = 100)
      ?get_api_key
      ?api_key
      ?temperature
      ?session_id
      ~stream_fn
      ()
  =
  let initial_messages =
    match messages with
    | System _ :: _ -> messages
    | _ when not (String.is_empty system_prompt) ->
      System { sys_content = system_prompt; sys_timestamp = now () } :: messages
    | _ -> messages
  in
  { model
  ; thinking_level
  ; tools
  ; messages = initial_messages
  ; system_prompt
  ; is_streaming = false
  ; streaming_message = None
  ; error_message = None
  ; convert_to_llm
  ; transform_context
  ; stream_fn
  ; get_api_key
  ; api_key
  ; temperature
  ; session_id
  ; before_tool_call
  ; after_tool_call
  ; finish_turn
  ; tool_execution
  ; max_turns
  ; listeners = []
  ; next_listener_id = 0
  ; steering = make_queue steering_mode
  ; follow_up = make_queue follow_up_mode
  ; active_signal = None
  }
;;

let subscribe agent listener =
  let id = agent.next_listener_id in
  agent.next_listener_id <- id + 1;
  agent.listeners <- agent.listeners @ [ id, listener ];
  fun () ->
    agent.listeners
    <- List.filter
         ~f:(fun (listener_id, _) -> not (Int.equal listener_id id))
         agent.listeners
;;

let steer agent message = agent.steering.items <- agent.steering.items @ [ message ]
let follow_up agent message = agent.follow_up.items <- agent.follow_up.items @ [ message ]
let clear_steering_queue agent = queue_clear agent.steering
let clear_follow_up_queue agent = queue_clear agent.follow_up

let clear_all_queues agent =
  clear_steering_queue agent;
  clear_follow_up_queue agent
;;

let peek_queued_messages agent = queue_peek agent.steering @ queue_peek agent.follow_up

let abort agent =
  match agent.active_signal with
  | Some signal -> abort signal
  | None -> ()
;;

let set_steering_mode agent mode = agent.steering.mode <- mode
let set_follow_up_mode agent mode = agent.follow_up.mode <- mode

let update_state_from_event agent = function
  | Message_start (Assistant message) ->
    agent.streaming_message <- Some (Assistant message)
  | Message_update { message = Assistant message; _ } ->
    agent.streaming_message <- Some (Assistant message)
  | Message_end (Assistant message) ->
    agent.streaming_message <- None;
    (match message.stop_reason with
     | Error | Aborted ->
       agent.error_message
       <- Some
            (Option.value
               message.error_message
               ~default:
                 (if equal_stop_reason message.stop_reason Aborted
                  then "Operation aborted"
                  else "Model request failed"))
     | _ -> ());
    agent.messages <- agent.messages @ [ Assistant message ]
  | Message_end message -> agent.messages <- agent.messages @ [ message ]
  | Agent_start -> agent.error_message <- None
  | _ -> ()
;;

let emit agent event =
  update_state_from_event agent event;
  List.iter ~f:(fun (_, listener) -> listener event) agent.listeners
;;

let config_of_agent agent =
  { model = agent.model
  ; stream_fn = agent.stream_fn
  ; stream_options = default_stream_options
  ; convert_to_llm = agent.convert_to_llm
  ; transform_context = agent.transform_context
  ; before_tool_call = agent.before_tool_call
  ; after_tool_call = agent.after_tool_call
  ; finish_turn = agent.finish_turn
  ; get_steering_messages = Some (fun () -> queue_drain agent.steering)
  ; get_follow_up_messages = Some (fun () -> queue_drain agent.follow_up)
  ; tool_execution = agent.tool_execution
  ; max_turns = agent.max_turns
  }
;;

let run_internal agent ~prompts ~continue =
  if agent.is_streaming then invalid_arg "Agent is already streaming";
  agent.is_streaming <- true;
  let signal = create_abort () in
  agent.active_signal <- Some signal;
  let finish () =
    agent.is_streaming <- false;
    agent.active_signal <- None;
    agent.streaming_message <- None
  in
  let api_key =
    match agent.get_api_key with
    | Some get -> get agent.model.provider
    | None -> agent.api_key
  in
  let stream_options =
    { api_key
    ; temperature = agent.temperature
    ; max_tokens_override =
        (if agent.model.max_tokens > 0 then Some agent.model.max_tokens else None)
    ; session_id = agent.session_id
    ; signal = Some signal
    }
  in
  let config = { (config_of_agent agent) with stream_options } in
  let context = { messages = agent.messages; tools = agent.tools } in
  (try
     if continue
     then ignore (run_agent_loop_continue ~config ~context ~signal ~emit:(emit agent))
     else ignore (run_agent_loop ~config ~context ~signal ~emit:(emit agent) prompts)
   with
   | exn ->
     finish ();
     raise exn);
  finish ()
;;

let prompt_message agent message = run_internal agent ~prompts:[ message ] ~continue:false
let prompt agent text = prompt_message agent (user text)
let prompt_parts agent parts = prompt_message agent (user_parts parts)
let prompt_messages agent messages = run_internal agent ~prompts:messages ~continue:false

let continue_ agent =
  match List.rev agent.messages with
  | [] -> invalid_arg "Cannot continue: no messages in context"
  | Assistant _ :: _ ->
    let batch =
      if not (List.is_empty (queue_peek agent.steering))
      then queue_drain agent.steering
      else queue_drain agent.follow_up
    in
    if List.is_empty batch
    then invalid_arg "Cannot continue from an assistant message"
    else run_internal agent ~prompts:batch ~continue:false
  | _ -> run_internal agent ~prompts:[] ~continue:true
;;

let reset agent =
  agent.messages
  <- (if String.is_empty agent.system_prompt
      then []
      else [ System { sys_content = agent.system_prompt; sys_timestamp = now () } ]);
  agent.streaming_message <- None;
  agent.error_message <- None;
  clear_all_queues agent
;;
