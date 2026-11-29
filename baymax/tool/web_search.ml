open Core
open Agent_core
open Types

let search_url = "https://api.tavily.com/search"
let max_content_chars = 800

let member key = function
  | `Assoc fields -> List.Assoc.find ~equal:String.equal fields key
  | _ -> None
;;

let to_string = function
  | `String value -> Some value
  | _ -> None
;;

let format_response (json : json) : string option =
  match json with
  | `Assoc _ ->
    let answer = Option.bind (member "answer" json) ~f:to_string in
    let results =
      match member "results" json with
      | Some (`List items) ->
        List.filter_map items ~f:(function
          | `Assoc _ as item -> Some item
          | _ -> None)
      | _ -> []
    in
    let format_result index item =
      let title =
        Option.value
          (Option.bind (member "title" item) ~f:to_string)
          ~default:"(untitled)"
      in
      let url = Option.value (Option.bind (member "url" item) ~f:to_string) ~default:"" in
      let content =
        Option.value (Option.bind (member "content" item) ~f:to_string) ~default:""
      in
      let content =
        if String.length content > max_content_chars
        then String.prefix content max_content_chars ^ "..."
        else content
      in
      if String.is_empty content
      then Printf.sprintf "%d. %s\n   %s" (index + 1) title url
      else Printf.sprintf "%d. %s\n   %s\n   %s" (index + 1) title url content
    in
    let body = List.mapi results ~f:format_result |> String.concat ~sep:"\n\n" in
    let text =
      match answer with
      | Some answer when not (String.is_empty answer) ->
        "Answer: " ^ answer ^ "\n\n" ^ body
      | _ -> body
    in
    Some (if String.is_empty text then "(no results)" else text)
  | _ -> None
;;

let create ~env ~api_key () : tool =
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
  make_tool
    ~name:"web_search"
    ~label:"Search the web"
    ~description:
      "Search the web using the Tavily API. Returns an answer summary (when available) \
       and the top results with title, URL, and a content snippet. Use this for current \
       information beyond your training data."
    ~parameters:
      (Schema.obj
         ~required:[ "query" ]
         [ "query", Schema.str ~description:"The search query" ()
         ; ( "max_results"
           , Schema.int ~description:"Maximum number of results to return (default 5)" ()
           )
         ])
    (fun context ->
       if is_aborted context.signal
       then tool_text ~is_error:true "Operation aborted"
       else (
         let query = Tool_helpers.string_arg context.args "query" in
         let max_results =
           Tool_helpers.int_arg context.args "max_results" 5 |> fun n -> min 10 (max 1 n)
         in
         match
           Eio.Switch.run
           @@ fun sw ->
           let payload =
             `Assoc
               [ "query", `String query
               ; "max_results", `Int max_results
               ; "include_answer", `Bool true
               ]
           in
           let client = Cohttp_eio.Client.make ~https:(Some https) net in
           let headers =
             Cohttp.Header.init_with "authorization" ("Bearer " ^ api_key)
             |> fun headers -> Cohttp.Header.add headers "content-type" "application/json"
           in
           let response, body =
             Cohttp_eio.Client.call
               client
               ~sw
               ~headers
               ~body:(Cohttp_eio.Body.of_string (Yojson.Safe.to_string payload))
               `POST
               (Uri.of_string search_url)
           in
           let status = Cohttp.Code.code_of_status (Cohttp.Response.status response) in
           let body_text =
             Eio.Buf_read.(of_flow ~max_size:(4 * 1024 * 1024) body |> take_all)
           in
           status, String.strip body_text
         with
         | exception exn -> tool_text ~is_error:true (Exn.to_string exn)
         | status, body_text ->
           if not (Cohttp.Code.is_success status)
           then
             tool_text
               ~is_error:true
               (Printf.sprintf "Tavily search failed with HTTP %d: %s" status body_text)
           else (
             match Yojson.Safe.from_string body_text with
             | exception Yojson.Json_error message ->
               tool_text ~is_error:true ("Tavily returned invalid JSON: " ^ message)
             | json ->
               (match format_response json with
                | Some text ->
                  tool_text
                    ~details:
                      (`Assoc [ "query", `String query; "result_status", `Int status ])
                    text
                | None ->
                  tool_text ~is_error:true "Tavily returned an unexpected response format"))))
;;
