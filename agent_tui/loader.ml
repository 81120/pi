open Core

type loader_indicator =
  { li_frames : string list
  ; li_interval_ms : int
  }

let default_frames = [ "⠋"; "⠙"; "⠹"; "⠸"; "⠼"; "⠴"; "⠦"; "⠧"; "⠇"; "⠏" ]

let default_interval_ms = 80

class loader
  (ui : Tui.tui)
  (spinner_color_fn : string -> string)
  (message_color_fn : string -> string)
  ?(message = "Loading...")
  ?indicator
  () =
  object (self)
    inherit Text.text ~text_value:"" ~padding_x:1 ~padding_y:0 ()
    val mutable frames : string list = default_frames
    val mutable interval_ms : int = default_interval_ms
    val mutable current_frame = 0
    val mutable animation_running = false
    val mutable render_indicator_verbatim = false
    val mutable message : string = message
    initializer self#set_indicator indicator

    method start : unit =
      self#update_display;
      self#restart_animation

    method stop : unit = animation_running <- false

    method set_message (new_message : string) : unit =
      message <- new_message;
      self#update_display

    method! invalidate : unit =
      self#drop_cache;
      self#update_display

    method set_indicator (new_indicator : loader_indicator option) : unit =
      (match new_indicator with
       | Some indicator ->
         render_indicator_verbatim <- true;
         frames <- indicator.li_frames;
         interval_ms
         <- (if indicator.li_interval_ms > 0
             then indicator.li_interval_ms
             else default_interval_ms)
       | None ->
         render_indicator_verbatim <- false;
         frames <- default_frames;
         interval_ms <- default_interval_ms);
      current_frame <- 0;
      self#start

    method! render (width : int) : string array =
      Array.append [| "" |] (self#render_impl width)

    method private restart_animation : unit =
      self#stop;
      if List.length frames > 1
      then (
        animation_running <- true;
        ui#fork_fiber (fun () ->
          while animation_running do
            ui#sleep (Int.to_float interval_ms /. 1000.0);
            if animation_running
            then (
              current_frame <- (current_frame + 1) mod List.length frames;
              self#update_display)
          done))

    method private get_rendered_indicator : string =
      let frame = List.nth frames current_frame in
      let frame =
        match frame with
        | Some f -> f
        | None -> ""
      in
      if render_indicator_verbatim then frame else spinner_color_fn frame

    method private update_display : unit =
      let rendered_frame = self#get_rendered_indicator in
      let indicator =
        if String.length rendered_frame > 0 then rendered_frame ^ " " else ""
      in
      self#set_text (indicator ^ message_color_fn message);
      ui#request_render
  end
