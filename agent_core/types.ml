open Core

type json = Yojson.Safe.t
type abort = { mutable aborted : bool }

let create_abort () = { aborted = false }
let abort signal = signal.aborted <- true
let is_aborted signal = signal.aborted

type text_content = { text : string }

type image_content =
  { data : string
  ; mime_type : string
  }

type thinking_content =
  { thinking : string
  ; thinking_signature : string option
  }

type tool_call =
  { call_id : string
  ; name : string
  ; arguments : json
  ; arguments_error : string option
  }

type content_part =
  | Text_part of text_content
  | Image_part of image_content

type assistant_content =
  | Text of string
  | Thinking of thinking_content
  | Tool_call of tool_call

type usage =
  { input_tokens : int
  ; output_tokens : int
  ; cache_read_tokens : int
  ; cache_write_tokens : int
  ; reasoning_tokens : int option
  ; total_tokens : int
  ; cost_usd : float
  }

let empty_usage =
  { input_tokens = 0
  ; output_tokens = 0
  ; cache_read_tokens = 0
  ; cache_write_tokens = 0
  ; reasoning_tokens = None
  ; total_tokens = 0
  ; cost_usd = 0.
  }
;;

type stop_reason =
  | Pending
  | Stop
  | Length
  | Tool_use
  | Error
  | Aborted
[@@deriving equal]

type system_message =
  { sys_content : string
  ; sys_timestamp : float
  }

type user_message =
  { user_content : content_part list
  ; user_timestamp : float
  }

type assistant_message =
  { assistant_content : assistant_content list
  ; api : string
  ; provider : string
  ; model : string
  ; usage : usage
  ; stop_reason : stop_reason
  ; error_message : string option
  ; assistant_timestamp : float
  }

type tool_result_message =
  { tool_call_id : string
  ; tool_name : string
  ; result_content : content_part list
  ; details : json option
  ; is_error : bool
  ; result_timestamp : float
  ; duration_ms : float option
  }

type custom_message =
  { kind : string
  ; payload : json
  ; custom_timestamp : float
  }

type message =
  | System of system_message
  | User of user_message
  | Assistant of assistant_message
  | Tool_result of tool_result_message
  | Custom of custom_message

let message_role = function
  | System _ -> "system"
  | User _ -> "user"
  | Assistant _ -> "assistant"
  | Tool_result _ -> "toolResult"
  | Custom m -> m.kind
;;

let message_timestamp = function
  | System m -> m.sys_timestamp
  | User m -> m.user_timestamp
  | Assistant m -> m.assistant_timestamp
  | Tool_result m -> m.result_timestamp
  | Custom m -> m.custom_timestamp
;;

type assistant_event =
  | Assistant_start of assistant_message
  | Text_start of
      { content_index : int
      ; partial : assistant_message
      }
  | Text_delta of
      { content_index : int
      ; delta : string
      ; partial : assistant_message
      }
  | Text_end of
      { content_index : int
      ; content : string
      ; partial : assistant_message
      }
  | Thinking_start of
      { content_index : int
      ; partial : assistant_message
      }
  | Thinking_delta of
      { content_index : int
      ; delta : string
      ; partial : assistant_message
      }
  | Thinking_end of
      { content_index : int
      ; content : string
      ; partial : assistant_message
      }
  | Toolcall_start of
      { content_index : int
      ; partial : assistant_message
      }
  | Toolcall_delta of
      { content_index : int
      ; delta : string
      ; partial : assistant_message
      }
  | Toolcall_end of
      { content_index : int
      ; tool_call : tool_call
      ; partial : assistant_message
      }
  | Assistant_done of
      { reason : stop_reason
      ; message : assistant_message
      }
  | Assistant_error of
      { reason : stop_reason
      ; error : assistant_message
      }

type tool_execution_mode =
  | Sequential
  | Parallel
[@@deriving equal]

type tool_result =
  { result_parts : content_part list
  ; result_details : json option
  ; structured_content : json option
  ; result_is_error : bool
  ; terminate : bool
  }

let tool_text ?details ?structured_content ?(is_error = false) ?(terminate = false) text =
  { result_parts = [ Text_part { text } ]
  ; result_details = details
  ; structured_content
  ; result_is_error = is_error
  ; terminate
  }
;;

let tool_textf ?details ?structured_content ?is_error ?terminate fmt =
  Printf.ksprintf
    (fun text -> tool_text ?details ?structured_content ?is_error ?terminate text)
    fmt
;;

type tool_context =
  { tool_call_id : string
  ; args : json
  ; signal : abort
  ; on_update : (tool_result -> unit) option
  }

type tool =
  { name : string
  ; label : string
  ; description : string
  ; parameters : json
  ; execute : tool_context -> tool_result
  ; execution_mode : tool_execution_mode option
  }

let make_tool ?execution_mode ~name ?label ~description ~parameters execute =
  let label = Option.value label ~default:name in
  { name; label; description; parameters; execute; execution_mode }
;;

type model =
  { model_id : string
  ; model_name : string
  ; provider : string
  ; api : string
  ; base_url : string
  ; context_window : int
  ; max_tokens : int
  }

let default_model =
  { model_id = "unknown"
  ; model_name = "unknown"
  ; provider = "unknown"
  ; api = "unknown"
  ; base_url = ""
  ; context_window = 0
  ; max_tokens = 0
  }
;;

type stream_options =
  { api_key : string option
  ; temperature : float option
  ; max_tokens_override : int option
  ; session_id : string option
  ; signal : abort option
  }

let default_stream_options =
  { api_key = None
  ; temperature = None
  ; max_tokens_override = None
  ; session_id = None
  ; signal = None
  }
;;

type llm_context =
  { messages : message list
  ; tools : tool list
  }

type stream_fn =
  model -> llm_context -> stream_options -> (assistant_event -> unit) -> assistant_message

type agent_context =
  { messages : message list
  ; tools : tool list
  }

type before_tool_call_context =
  { bt_assistant : assistant_message
  ; bt_call : tool_call
  ; bt_args : json
  ; bt_context : agent_context
  }

type before_tool_call_result =
  { block : bool
  ; block_reason : string option
  ; block_terminate : bool
  }

type after_tool_call_context =
  { at_assistant : assistant_message
  ; at_call : tool_call
  ; at_args : json
  ; at_result : tool_result
  ; at_is_error : bool
  ; at_context : agent_context
  }

type tool_result_update =
  { u_content : content_part list option
  ; u_details : json option
  ; u_structured_content : json option
  ; u_is_error : bool option
  ; u_terminate : bool option
  }

type turn_context =
  { turn_message : assistant_message
  ; turn_tool_results : tool_result_message list
  ; turn_context : agent_context
  ; turn_new_messages : message list
  }

type turn_decision =
  | Continue
  | End
[@@deriving equal]

type finish_turn = turn_context -> abort option -> turn_decision option

type queue_mode =
  | All
  | One_at_a_time
[@@deriving equal]

type loop_config =
  { model : model
  ; stream_fn : stream_fn
  ; stream_options : stream_options
  ; convert_to_llm : message list -> message list
  ; transform_context : (message list -> abort -> message list) option
  ; before_tool_call :
      (before_tool_call_context -> abort -> before_tool_call_result option) option
  ; after_tool_call :
      (after_tool_call_context -> abort -> tool_result_update option) option
  ; finish_turn : finish_turn option
  ; get_steering_messages : (unit -> message list) option
  ; get_follow_up_messages : (unit -> message list) option
  ; tool_execution : tool_execution_mode
  ; max_turns : int
  }

type agent_event =
  | Agent_start
  | Agent_end of { new_messages : message list }
  | Turn_start
  | Turn_end of
      { message : assistant_message
      ; tool_results : tool_result_message list
      }
  | Message_start of message
  | Message_update of
      { message : message
      ; assistant_event : assistant_event
      }
  | Message_end of message
  | Tool_execution_start of
      { tool_call_id : string
      ; tool_name : string
      ; args : json
      }
  | Tool_execution_update of
      { tool_call_id : string
      ; tool_name : string
      ; args : json
      ; partial_result : tool_result
      }
  | Tool_execution_end of
      { tool_call_id : string
      ; tool_name : string
      ; result : tool_result
      ; is_error : bool
      ; duration_ms : float option
      }

let now () =
  Time_float_unix.now () |> Time_float_unix.to_span_since_epoch |> Time_float.Span.to_sec
;;

let system ?(timestamp = now ()) content : message =
  System { sys_content = content; sys_timestamp = timestamp }
;;

let user ?(timestamp = now ()) text : message =
  User { user_content = [ Text_part { text } ]; user_timestamp = timestamp }
;;

let user_parts ?(timestamp = now ()) parts : message =
  User { user_content = parts; user_timestamp = timestamp }
;;

let assistant
      ?(usage = empty_usage)
      ?(error_message = None)
      ?(stop_reason = Stop)
      ?(timestamp = now ())
      ?(provider = "unknown")
      ?(model = "unknown")
      ?(api = "unknown")
      content
  : message
  =
  Assistant
    { assistant_content = content
    ; api
    ; provider
    ; model
    ; usage
    ; stop_reason
    ; error_message
    ; assistant_timestamp = timestamp
    }
;;

let assistant_text
      ?(usage = empty_usage)
      ?(stop_reason = Stop)
      ?(timestamp = now ())
      ?(provider = "unknown")
      ?(model = "unknown")
      ?(api = "unknown")
      text
  : message
  =
  assistant ~usage ~stop_reason ~timestamp ~provider ~model ~api [ Text text ]
;;

let tool_result
      ?details
      ?(is_error = false)
      ?(timestamp = now ())
      ?(duration_ms = None)
      ~tool_call_id
      ~tool_name
      content
  : message
  =
  Tool_result
    { tool_call_id
    ; tool_name
    ; result_content = content
    ; details
    ; is_error
    ; result_timestamp = timestamp
    ; duration_ms
    }
;;

let custom ?(timestamp = now ()) ~kind payload : message =
  Custom { kind; payload; custom_timestamp = timestamp }
;;

let assistant_text_of_content content =
  content
  |> List.filter_map ~f:(function
    | Text t -> Some t
    | Thinking _ | Tool_call _ -> None)
  |> String.concat ~sep:""
;;

let assistant_tool_calls content =
  List.filter_map
    ~f:(function
      | Tool_call c -> Some c
      | Text _ | Thinking _ -> None)
    content
;;

let message_text = function
  | User { user_content; _ } ->
    user_content
    |> List.filter_map ~f:(function
      | Text_part t -> Some t.text
      | Image_part _ -> None)
    |> String.concat ~sep:""
  | Assistant a -> assistant_text_of_content a.assistant_content
  | Tool_result r ->
    r.result_content
    |> List.filter_map ~f:(function
      | Text_part t -> Some t.text
      | Image_part _ -> None)
    |> String.concat ~sep:""
  | System s -> s.sys_content
  | Custom c -> Yojson.Safe.to_string c.payload
;;

let default_convert_to_llm messages =
  List.filter
    ~f:(function
      | Custom _ -> false
      | System _ | User _ | Assistant _ | Tool_result _ -> true)
    messages
;;
