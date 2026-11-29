open Core
open Agent_core
open Types
open Agent_llm

let dotenv = Dotenv.load ()

let get_config (names : string list) : string option =
  let rec loop = function
    | [] -> None
    | name :: rest ->
      (match Sys.getenv name with
       | Some value -> Some value
       | None ->
         (match List.Assoc.find ~equal:String.equal dotenv name with
          | Some value -> Some value
          | None -> loop rest))
  in
  loop names
;;

let make_provider ~env () : Types.model * Types.stream_fn =
  let model_id =
    match get_config [ "MODEL"; "PI_MODEL" ] with
    | Some m -> m
    | None -> "gpt-4.1-mini"
  in
  let base_url =
    match get_config [ "BASE_URL"; "OPENAI_BASE_URL" ] with
    | Some u -> u
    | None -> "https://api.openai.com/v1"
  in
  let model =
    { model_id
    ; model_name = model_id
    ; provider = "openai"
    ; api = "openai"
    ; base_url
    ; context_window = 128_000
    ; max_tokens = 8192
    }
  in
  ( model
  , Openai.create
      ~base_url:model.base_url
      ~api_key:(get_config [ "API_KEY"; "OPENAI_API_KEY" ])
      ~env
      () )
;;
