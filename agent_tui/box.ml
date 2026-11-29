open Core

type box_cache =
  { bc_child_lines : Component.child_lines
  ; bc_width : int
  ; bc_bg_sample : string option
  ; bc_lines : string array
  }

class box ?(padding_x = 1) ?(padding_y = 1) ?bg_fn () =
  object (self)
    inherit Component.component
    val mutable children : Component.component list = []
    val mutable padding_x : int = padding_x
    val mutable padding_y : int = padding_y
    val mutable bg_fn : (string -> string) option = bg_fn
    val mutable cache : box_cache option = None
    val mutable child_lines : Component.child_lines option = None
    method children : Component.component list = children

    method add_child : 'a. (#Component.component as 'a) -> unit =
      fun child ->
        children <- children @ [ (child :> Component.component) ];
        self#invalidate_cache

    method remove_child : 'a. (#Component.component as 'a) -> unit =
      fun child ->
        children
        <- List.filter children ~f:(fun c ->
             not (phys_equal (c :> Component.component) (child :> Component.component)));
        self#invalidate_cache

    method clear : unit =
      children <- [];
      self#invalidate_cache

    method set_bg_fn (fn : (string -> string) option) : unit = bg_fn <- fn

    method set_padding_x (n : int) : unit =
      padding_x <- n;
      self#invalidate_cache

    method private invalidate_cache : unit =
      cache <- None;
      child_lines <- None

    method! invalidate : unit =
      self#invalidate_cache;
      List.iter children ~f:(fun child -> child#invalidate)

    method private apply_bg (line : string) (width : int) : string =
      let vis_len = Utils.visible_width line in
      let pad_needed = Int.max 0 (width - vis_len) in
      let padded = line ^ String.make pad_needed ' ' in
      match bg_fn with
      | Some fn -> fn padded
      | None -> padded

    method render (width : int) : string array =
      match children with
      | [] -> [||]
      | _ ->
        let content_width = Int.max 1 (width - (padding_x * 2)) in
        let left_pad = String.make padding_x ' ' in
        let cl =
          Component.render_child_lines (Array.of_list children) content_width child_lines
        in
        child_lines <- Some cl;
        let cl_lines = cl.Component.cl_lines in
        if Array.length cl_lines = 0
        then [||]
        else (
          let bg_sample =
            match bg_fn with
            | Some fn -> Some (fn "test")
            | None -> None
          in
          let cache_hit =
            match cache with
            | Some c ->
              phys_equal c.bc_child_lines cl
              && Int.equal c.bc_width width
              &&
                (match c.bc_bg_sample, bg_sample with
                | Some a, Some b -> String.equal a b
                | None, None -> true
                | _ -> false)
            | None -> false
          in
          if cache_hit
          then (
            match cache with
            | Some c -> c.bc_lines
            | None -> [||])
          else (
            let top_padding = List.init padding_y ~f:(fun _ -> self#apply_bg "" width) in
            let content =
              Array.to_list cl_lines
              |> List.map ~f:(fun line -> self#apply_bg (left_pad ^ line) width)
            in
            let bottom_padding =
              List.init padding_y ~f:(fun _ -> self#apply_bg "" width)
            in
            let result = Array.of_list (top_padding @ content @ bottom_padding) in
            cache
            <- Some
                 { bc_child_lines = cl
                 ; bc_width = width
                 ; bc_bg_sample = bg_sample
                 ; bc_lines = result
                 };
            result))
  end
