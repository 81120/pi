open Core
open Agent_core
open Types

let member key = function
  | `Assoc fields -> List.Assoc.find ~equal:String.equal fields key
  | _ -> None
;;

let to_string = function
  | `String value -> Some value
  | _ -> None
;;

let to_int = function
  | `Int value -> Some value
  | _ -> None
;;

let to_float = function
  | `Int value -> Some (Int.to_float value)
  | `Float value -> Some value
  | _ -> None
;;

let assoc items = `Assoc items

let parts_text parts =
  parts
  |> List.filter_map ~f:(function
    | Text_part { text } -> Some text
    | Image_part _ -> None)
  |> String.concat ~sep:""
;;

let part_to_openai = function
  | Text_part { text } -> assoc [ "type", `String "text"; "text", `String text ]
  | Image_part { data; mime_type } ->
    assoc
      [ "type", `String "image_url"
      ; "image_url", assoc [ "url", `String ("data:" ^ mime_type ^ ";base64," ^ data) ]
      ]
;;

let user_content parts =
  if
    List.for_all parts ~f:(function
      | Text_part _ -> true
      | Image_part _ -> false)
  then `String (parts_text parts)
  else `List (List.map ~f:part_to_openai parts)
;;

let tool_call_to_openai call =
  assoc
    [ "id", `String call.call_id
    ; "type", `String "function"
    ; ( "function"
      , assoc
          [ "name", `String call.name
          ; "arguments", `String (Yojson.Safe.to_string call.arguments)
          ] )
    ]
;;

let message_to_openai = function
  | System { sys_content; _ } ->
    assoc [ "role", `String "system"; "content", `String sys_content ]
  | User { user_content = parts; _ } ->
    assoc [ "role", `String "user"; "content", user_content parts ]
  | Assistant message ->
    let text = assistant_text_of_content message.assistant_content in
    let calls = assistant_tool_calls message.assistant_content in
    let fields =
      [ "role", `String "assistant" ]
      @ [ ("content", if String.is_empty text then `Null else `String text) ]
      @
      if List.is_empty calls
      then []
      else [ "tool_calls", `List (List.map ~f:tool_call_to_openai calls) ]
    in
    assoc fields
  | Tool_result message ->
    let text = parts_text message.result_content in
    assoc
      [ "role", `String "tool"
      ; "tool_call_id", `String message.tool_call_id
      ; "content", `String text
      ]
  | Custom message ->
    assoc [ "role", `String "user"; "content", `String (message_text (Custom message)) ]
;;

let tool_to_openai tool =
  assoc
    [ "type", `String "function"
    ; ( "function"
      , assoc
          [ "name", `String tool.name
          ; "description", `String tool.description
          ; "parameters", tool.parameters
          ] )
    ]
;;

let usage_of_json = function
  | `Assoc _ as json ->
    let get_int key =
      match member key json with
      | Some value -> Option.value (to_int value) ~default:0
      | None -> 0
    in
    let input = get_int "prompt_tokens" in
    let output = get_int "completion_tokens" in
    let total =
      match get_int "total_tokens" with
      | 0 -> input + output
      | n -> n
    in
    let cache_read =
      match member "prompt_tokens_details" json with
      | Some details ->
        (match member "cached_tokens" details with
         | Some value -> Option.value (to_int value) ~default:0
         | None -> 0)
      | None -> 0
    in
    let reasoning =
      match member "completion_tokens_details" json with
      | Some details ->
        (match member "reasoning_tokens" details with
         | Some value -> to_int value
         | None -> None)
      | None -> None
    in
    { empty_usage with
      input_tokens = input
    ; output_tokens = output
    ; cache_read_tokens = cache_read
    ; reasoning_tokens = reasoning
    ; total_tokens = total
    }
  | _ -> empty_usage
;;

let error_message ~model ~reason ~message =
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

type tool_acc =
  { mutable t_id : string
  ; t_index : int
  ; mutable t_name : string
  ; mutable t_args : string
  ; mutable t_started : bool
  }

let parse_arguments text =
  if String.is_empty text
  then `Assoc [], None
  else (
    match Yojson.Safe.from_string text with
    | `Assoc _ as json -> json, None
    | _ -> `Assoc [], Some "tool arguments were not a JSON object"
    | exception Yojson.Json_error message ->
      `Assoc [], Some ("invalid tool arguments JSON: " ^ message))
;;

let stream_response ~model ~emit ~signal reader =
  let text = Buffer.create 256 in
  let thinking = Buffer.create 256 in
  let has_text = ref false in
  let has_thinking = ref false in
  let text_index = ref 0 in
  let thinking_index = ref 0 in
  let tools : (int, tool_acc) Hashtbl.t = Hashtbl.create (module Int) in
  let finish_reason = ref None in
  let usage = ref empty_usage in
  let started = ref false in
  let partial_content () =
    let blocks = ref [] in
    if !has_thinking
    then
      blocks
      := !blocks
         @ [ Thinking { thinking = Buffer.contents thinking; thinking_signature = None } ];
    if !has_text then blocks := !blocks @ [ Text (Buffer.contents text) ];
    let tool_blocks =
      Hashtbl.to_alist tools
      |> List.sort ~compare:(fun (a, _) (b, _) -> Int.compare a b)
      |> List.map ~f:(fun (_, tool) ->
        let arguments, arguments_error =
          if tool.t_started then parse_arguments tool.t_args else `Assoc [], None
        in
        Tool_call
          { call_id =
              (if String.is_empty tool.t_id
               then Printf.sprintf "call_%d" tool.t_index
               else tool.t_id)
          ; name = tool.t_name
          ; arguments
          ; arguments_error
          })
    in
    !blocks @ tool_blocks
  in
  let partial () =
    { assistant_content = partial_content ()
    ; api = model.api
    ; provider = model.provider
    ; model = model.model_id
    ; usage = !usage
    ; stop_reason = Pending
    ; error_message = None
    ; assistant_timestamp = now ()
    }
  in
  let ensure_started () =
    if not !started
    then (
      started := true;
      emit (Assistant_start (partial ())))
  in
  let add_text delta =
    ensure_started ();
    if not !has_text
    then (
      has_text := true;
      text_index := if !has_thinking then 1 else 0;
      emit (Text_start { content_index = !text_index; partial = partial () });
      Buffer.add_string text delta;
      emit (Text_delta { content_index = !text_index; delta; partial = partial () }))
    else (
      Buffer.add_string text delta;
      emit (Text_delta { content_index = !text_index; delta; partial = partial () }))
  in
  let add_thinking delta =
    ensure_started ();
    if not !has_thinking
    then (
      has_thinking := true;
      thinking_index := 0;
      emit (Thinking_start { content_index = !thinking_index; partial = partial () });
      Buffer.add_string thinking delta;
      emit
        (Thinking_delta { content_index = !thinking_index; delta; partial = partial () }))
    else (
      Buffer.add_string thinking delta;
      emit
        (Thinking_delta { content_index = !thinking_index; delta; partial = partial () }))
  in
  let handle_tool_delta json =
    let index =
      match member "index" json with
      | Some value -> Option.value (to_int value) ~default:0
      | None -> 0
    in
    let tool =
      match Hashtbl.find tools index with
      | Some tool -> tool
      | None ->
        let tool =
          { t_id = ""; t_index = index; t_name = ""; t_args = ""; t_started = false }
        in
        Hashtbl.set tools ~key:index ~data:tool;
        tool
    in
    (match member "id" json with
     | Some value ->
       (match to_string value with
        | Some id -> tool.t_id <- id
        | None -> ())
     | None -> ());
    let delta =
      match member "function" json with
      | Some function_json ->
        (match member "name" function_json with
         | Some value ->
           (match to_string value with
            | Some name when not (String.is_empty name) -> tool.t_name <- name
            | _ -> ())
         | None -> ());
        (match member "arguments" function_json with
         | Some value ->
           (match to_string value with
            | Some args -> Some args
            | None -> None)
         | None -> None)
      | None -> None
    in
    if not tool.t_started
    then (
      tool.t_started <- true;
      ensure_started ();
      emit (Toolcall_start { content_index = index; partial = partial () }));
    match delta with
    | None -> ()
    | Some delta ->
      tool.t_args <- tool.t_args ^ delta;
      emit (Toolcall_delta { content_index = index; delta; partial = partial () })
  in
  let handle_chunk json =
    (match member "usage" json with
     | Some value -> usage := usage_of_json value
     | None -> ());
    match member "choices" json with
    | Some (`List (choice :: _)) ->
      (match member "delta" choice with
       | Some delta ->
         ensure_started ();
         (match member "reasoning_content" delta with
          | Some (`String delta) when not (String.is_empty delta) -> add_thinking delta
          | _ -> ());
         (match member "content" delta with
          | Some (`String delta) when not (String.is_empty delta) -> add_text delta
          | _ -> ());
         (match member "tool_calls" delta with
          | Some (`List calls) -> List.iter ~f:handle_tool_delta calls
          | _ -> ())
       | None -> ());
      (match member "finish_reason" choice with
       | Some (`String reason) -> finish_reason := Some reason
       | _ -> ())
    | _ -> ()
  in
  let rec read_lines () =
    if is_aborted signal
    then ()
    else (
      match Eio.Buf_read.line reader with
      | line ->
        let line = String.strip line in
        if String.is_prefix line ~prefix:"data:"
        then (
          let payload = String.drop_prefix line (String.length "data:") |> String.strip in
          if not (String.equal payload "[DONE]")
          then (
            match Yojson.Safe.from_string payload with
            | json -> handle_chunk json
            | exception Yojson.Json_error _ -> ()));
        read_lines ()
      | exception End_of_file -> ())
  in
  read_lines ();
  if is_aborted signal
  then (
    let message = error_message ~model ~reason:Aborted ~message:"Operation aborted" in
    emit (Assistant_error { reason = Aborted; error = message });
    message)
  else (
    ensure_started ();
    if !has_thinking
    then
      emit
        (Thinking_end
           { content_index = !thinking_index
           ; content = Buffer.contents thinking
           ; partial = partial ()
           });
    if !has_text
    then
      emit
        (Text_end
           { content_index = !text_index
           ; content = Buffer.contents text
           ; partial = partial ()
           });
    let ordered_tools =
      Hashtbl.to_alist tools |> List.sort ~compare:(fun (a, _) (b, _) -> Int.compare a b)
    in
    List.iter
      ~f:(fun (_, tool) ->
        let arguments, arguments_error = parse_arguments tool.t_args in
        let call =
          { call_id =
              (if String.is_empty tool.t_id
               then Printf.sprintf "call_%d" tool.t_index
               else tool.t_id)
          ; name = tool.t_name
          ; arguments
          ; arguments_error
          }
        in
        emit
          (Toolcall_end
             { content_index = tool.t_index; tool_call = call; partial = partial () }))
      ordered_tools;
    let reason =
      match !finish_reason with
      | Some "tool_calls" | Some "function_call" -> Tool_use
      | Some "length" -> Length
      | Some "content_filter" -> Error
      | _ -> if List.is_empty ordered_tools then Stop else Tool_use
    in
    let final =
      { assistant_content = partial_content ()
      ; api = model.api
      ; provider = model.provider
      ; model = model.model_id
      ; usage = !usage
      ; stop_reason = reason
      ; error_message =
          (match reason with
           | Error -> Some "Response was blocked by the provider's content filter"
           | _ -> None)
      ; assistant_timestamp = now ()
      }
    in
    emit (Assistant_done { reason; message = final });
    final)
;;

let strip_trailing_slash url =
  let rec trim index =
    if index > 0 && Char.equal url.[index - 1] '/' then trim (index - 1) else index
  in
  String.prefix url (trim (String.length url))
;;

let chat_completions_url base =
  let base = strip_trailing_slash base in
  if String.is_suffix base ~suffix:"/chat/completions"
  then base
  else base ^ "/chat/completions"
;;

let create
      ?(base_url = "https://api.openai.com/v1")
      ?(api_key = Sys.getenv "OPENAI_API_KEY")
      ~env
      ()
  : stream_fn
  =
  Mirage_crypto_rng_unix.use_default ();
  let tls_config =
    lazy
      (let authenticator =
         match Ca_certs.authenticator () with
         | Result.Ok authenticator -> authenticator
         | Result.Error (`Msg message) ->
           raise_s [%message "Failed to load CA certificates" (message : string)]
       in
       match Tls.Config.client ~authenticator () with
       | Result.Ok config -> config
       | Result.Error (`Msg message) ->
         raise_s [%message "Failed to create TLS client config" (message : string)])
  in
  let https uri flow =
    let hostname = Uri.host_with_default ~default:"localhost" uri in
    let host = Domain_name.(host_exn (of_string_exn hostname)) in
    Tls_eio.client_of_flow (Lazy.force tls_config) ~host flow
  in
  let net = Eio.Stdenv.net env in
  fun model context options emit ->
    let key =
      match options.api_key with
      | Some key -> Some key
      | None -> api_key
    in
    match key with
    | None ->
      let message =
        error_message
          ~model
          ~reason:Error
          ~message:
            "Missing API key. Set API_KEY (or OPENAI_API_KEY) in the environment or .env \
             file, or pass ~api_key to the provider."
      in
      emit (Assistant_error { reason = Error; error = message });
      message
    | Some key ->
      if Option.value_map options.signal ~default:false ~f:is_aborted
      then (
        let message = error_message ~model ~reason:Aborted ~message:"Operation aborted" in
        emit (Assistant_error { reason = Aborted; error = message });
        message)
      else (
        try
          let base =
            if String.is_empty model.base_url then base_url else model.base_url
          in
          let uri = Uri.of_string (chat_completions_url base) in
          let payload =
            let fields =
              [ "model", `String model.model_id
              ; "messages", `List (List.map ~f:message_to_openai context.messages)
              ; "stream", `Bool true
              ; "stream_options", assoc [ "include_usage", `Bool true ]
              ]
              @ (if List.is_empty context.tools
                 then []
                 else [ "tools", `List (List.map ~f:tool_to_openai context.tools) ])
              @ (match options.temperature with
                 | Some temperature -> [ "temperature", `Float temperature ]
                 | None -> [])
              @
              match options.max_tokens_override with
              | Some tokens -> [ "max_tokens", `Int tokens ]
              | None -> []
            in
            assoc fields
          in
          Eio.Switch.run
          @@ fun sw ->
          let client = Cohttp_eio.Client.make ~https:(Some https) net in
          let headers =
            Cohttp.Header.init_with "authorization" ("Bearer " ^ key)
            |> fun headers ->
            Cohttp.Header.add headers "content-type" "application/json"
            |> fun headers -> Cohttp.Header.add headers "accept" "text/event-stream"
          in
          let response, body =
            Cohttp_eio.Client.call
              client
              ~sw
              ~headers
              ~body:(Cohttp_eio.Body.of_string (Yojson.Safe.to_string payload))
              `POST
              uri
          in
          let status = Cohttp.Code.code_of_status (Cohttp.Response.status response) in
          if not (Cohttp.Code.is_success status)
          then (
            let body_text =
              Eio.Buf_read.(of_flow ~max_size:(1024 * 1024) body |> take_all)
            in
            let message =
              error_message
                ~model
                ~reason:Error
                ~message:
                  (Printf.sprintf
                     "HTTP %d from provider: %s"
                     status
                     (String.strip body_text))
            in
            emit (Assistant_error { reason = Error; error = message });
            message)
          else (
            let reader = Eio.Buf_read.of_flow ~max_size:(64 * 1024 * 1024) body in
            let signal = Option.value options.signal ~default:(create_abort ()) in
            stream_response ~model ~emit ~signal reader)
        with
        | exn ->
          let reason =
            if Option.value_map options.signal ~default:false ~f:is_aborted
            then Aborted
            else Error
          in
          let message = error_message ~model ~reason ~message:(Exn.to_string exn) in
          emit (Assistant_error { reason; error = message });
          message)
;;
