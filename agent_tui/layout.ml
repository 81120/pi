open Core

type rect =
  { x : int
  ; y : int
  ; width : int
  ; height : int
  }

type stack_opts =
  { so_basis : int option
  ; so_grow : int
  ; so_shrink : int
  ; so_min : int
  ; so_max : int
  ; so_visible : (unit -> bool) option
  ; so_bg : string option
  }

let default_opts : stack_opts =
  { so_basis = None
  ; so_grow = 0
  ; so_shrink = 1
  ; so_min = 0
  ; so_max = Int.max_value
  ; so_visible = None
  ; so_bg = None
  }
;;

let opts
      ?basis
      ?(grow = 0)
      ?(shrink = 1)
      ?(min_size = 0)
      ?(max_size = Int.max_value)
      ?visible
      ?bg
      ()
  : stack_opts
  =
  { so_basis = basis
  ; so_grow = grow
  ; so_shrink = shrink
  ; so_min = min_size
  ; so_max = max_size
  ; so_visible = visible
  ; so_bg = bg
  }
;;

type tree =
  | Leaf of Component.component
  | Vstack of
      { gap : int
      ; entries : (tree * stack_opts) list
      }
  | Hstack of
      { gap : int
      ; entries : (tree * stack_opts) list
      }
  | Scroll of
      { child : tree
      ; state : Scroll_view.scroll_view
      }

type box =
  { b_component : Component.component option
  ; b_rect : rect
  ; b_clip : rect
  ; b_children : box list
  ; b_lines : string array option
  ; b_line_offset : int
  ; b_scroll_view : Scroll_view.scroll_view option
  ; b_bg : string option
  }

type frame =
  { f_lines : string array
  ; f_root : box
  ; f_primary_scroll_view : Scroll_view.scroll_view option
  }

let intersect_rect (a : rect) (b : rect) : rect =
  let x = Int.max a.x b.x in
  let y = Int.max a.y b.y in
  let right = Int.min (a.x + a.width) (b.x + b.width) in
  let bottom = Int.min (a.y + a.height) (b.y + b.height) in
  { x; y; width = Int.max 0 (right - x); height = Int.max 0 (bottom - y) }
;;

let clamp_size (size : int) (o : stack_opts) : int =
  Int.max o.so_min (Int.min o.so_max (Int.max 0 size))
;;

let distribute
      (sizes : int array)
      (opts : stack_opts array)
      (amount : int)
      (mode : [ `Grow | `Shrink ])
  : unit
  =
  let remaining = ref amount in
  let keep_going = ref true in
  while !remaining > 0 && !keep_going do
    let candidates = ref [] in
    Array.iteri sizes ~f:(fun i _ ->
      let o = opts.(i) in
      let eligible =
        match mode with
        | `Grow -> o.so_grow > 0 && sizes.(i) < o.so_max
        | `Shrink -> o.so_shrink > 0 && sizes.(i) > o.so_min
      in
      if eligible then candidates := i :: !candidates);
    let candidates = List.rev !candidates in
    match candidates with
    | [] -> keep_going := false
    | candidates ->
      let weight i =
        match mode with
        | `Grow -> opts.(i).so_grow
        | `Shrink -> opts.(i).so_shrink * Int.max 1 sizes.(i)
      in
      let total_weight = List.fold candidates ~init:0 ~f:(fun acc i -> acc + weight i) in
      let distributed = ref 0 in
      if total_weight > 0
      then
        List.iter candidates ~f:(fun i ->
          if !remaining > 0
          then (
            let proposed = Int.max 1 (!remaining * weight i / total_weight) in
            let capacity =
              match mode with
              | `Grow -> opts.(i).so_max - sizes.(i)
              | `Shrink -> sizes.(i) - opts.(i).so_min
            in
            let delta = Int.min !remaining (Int.min proposed capacity) in
            if delta > 0
            then (
              (match mode with
               | `Grow -> sizes.(i) <- sizes.(i) + delta
               | `Shrink -> sizes.(i) <- sizes.(i) - delta);
              remaining := !remaining - delta;
              distributed := !distributed + delta)));
      if Int.equal !distributed 0 then keep_going := false
  done
;;

let allocate_stack_sizes
      (opts : stack_opts array)
      (intrinsic : int array)
      ~(available : int option)
      ~(gap : int)
  : int array
  =
  let sizes =
    Array.mapi intrinsic ~f:(fun i v ->
      clamp_size
        (match opts.(i).so_basis with
         | Some b -> b
         | None -> v)
        opts.(i))
  in
  (match available with
   | None -> ()
   | Some available ->
     let gap_total = Int.max 0 (Array.length opts - 1) * gap in
     let content = Int.max 0 (available - gap_total) in
     let total = Array.fold sizes ~init:0 ~f:(fun acc s -> acc + s) in
     if total < content
     then distribute sizes opts (content - total) `Grow
     else if total > content
     then distribute sizes opts (total - content) `Shrink);
  sizes
;;

let visible_entries (entries : (tree * stack_opts) list) : (tree * stack_opts) list =
  List.filter entries ~f:(fun (_, o) ->
    match o.so_visible with
    | Some visible -> visible ()
    | None -> true)
;;

let allocate_hstack_widths (opts : stack_opts array) ~(available : int) ~(gap : int)
  : int array
  =
  let intrinsic = Array.map opts ~f:(fun o -> Option.value o.so_basis ~default:0) in
  allocate_stack_sizes opts intrinsic ~available:(Some available) ~gap
;;

let rec measure_height (t : tree) (width : int) : int =
  match t with
  | Leaf component -> Array.length (component#render (Int.max 1 width))
  | Vstack { gap; entries } ->
    let visible = visible_entries entries in
    let opts = Array.of_list (List.map visible ~f:snd) in
    let trees = Array.of_list (List.map visible ~f:fst) in
    let intrinsic =
      Array.mapi trees ~f:(fun i child ->
        match opts.(i).so_basis with
        | Some b -> b
        | None -> measure_height child width)
    in
    let sizes = allocate_stack_sizes opts intrinsic ~available:None ~gap in
    Array.fold sizes ~init:0 ~f:(fun acc s -> acc + s)
    + (Int.max 0 (Array.length opts - 1) * gap)
  | Hstack { gap; entries } ->
    let visible = visible_entries entries in
    let opts = Array.of_list (List.map visible ~f:snd) in
    let trees = Array.of_list (List.map visible ~f:fst) in
    if Array.length trees = 0
    then 0
    else (
      let widths = allocate_hstack_widths opts ~available:width ~gap in
      Array.foldi widths ~init:0 ~f:(fun i acc w ->
        Int.max acc (measure_height trees.(i) (Int.max 1 w))))
  | Scroll { child; _ } -> measure_height child width
;;

let rec translate_box (b : box) (delta_y : int) : box =
  let rect = { b.b_rect with y = b.b_rect.y + delta_y } in
  { b with
    b_rect = rect
  ; b_children = List.map b.b_children ~f:(fun c -> translate_box c delta_y)
  }
;;

let rec update_clips (b : box) (parent_clip : rect) : box =
  let clip = intersect_rect b.b_rect parent_clip in
  { b with
    b_clip = clip
  ; b_children = List.map b.b_children ~f:(fun c -> update_clips c clip)
  }
;;

let rec layout_tree
          (primary : Scroll_view.scroll_view option ref)
          (t : tree)
          ~(x : int)
          ~(y : int)
          ~(width : int)
          ~(height : int option)
          ~(clip : rect)
          ~(bg : string option)
  : box
  =
  let safe_width = Int.max 1 width in
  match t with
  | Leaf component ->
    let lines = component#render safe_width in
    let allocated =
      match height with
      | None -> Array.length lines
      | Some h -> Int.max 0 h
    in
    let line_offset =
      if Array.length lines > allocated && allocated > 0
      then (
        let rec find_cursor_line i =
          if i >= Array.length lines
          then None
          else (
            match Tui.find_sub lines.(i) Tui.cursor_marker 0 with
            | Some _ -> Some i
            | None -> find_cursor_line (i + 1))
        in
        match find_cursor_line 0 with
        | Some cursor_line when cursor_line >= allocated -> cursor_line - allocated + 1
        | _ -> 0)
      else 0
    in
    let rect = { x; y; width = safe_width; height = allocated } in
    { b_component = Some component
    ; b_rect = rect
    ; b_clip = intersect_rect clip rect
    ; b_children = []
    ; b_lines = Some lines
    ; b_line_offset = line_offset
    ; b_scroll_view = None
    ; b_bg = bg
    }
  | Vstack { gap; entries } ->
    let visible = visible_entries entries in
    let opts = Array.of_list (List.map visible ~f:snd) in
    let trees = Array.of_list (List.map visible ~f:fst) in
    let intrinsic =
      Array.mapi trees ~f:(fun i child ->
        match opts.(i).so_basis with
        | Some b -> b
        | None -> measure_height child safe_width)
    in
    let sizes = allocate_stack_sizes opts intrinsic ~available:height ~gap in
    let natural_height =
      Array.fold sizes ~init:0 ~f:(fun acc s -> acc + s)
      + (Int.max 0 (Array.length opts - 1) * gap)
    in
    let allocated =
      match height with
      | None -> natural_height
      | Some h -> Int.max 0 h
    in
    let rect = { x; y; width = safe_width; height = allocated } in
    let box_clip = intersect_rect clip rect in
    let children = ref [] in
    let child_y = ref y in
    Array.iteri sizes ~f:(fun i size ->
      let child_box =
        layout_tree
          primary
          trees.(i)
          ~x
          ~y:!child_y
          ~width:safe_width
          ~height:(Some size)
          ~clip:box_clip
          ~bg:opts.(i).so_bg
      in
      children := child_box :: !children;
      child_y := !child_y + size + gap);
    { b_component = None
    ; b_rect = rect
    ; b_clip = box_clip
    ; b_children = List.rev !children
    ; b_lines = None
    ; b_line_offset = 0
    ; b_scroll_view = None
    ; b_bg = bg
    }
  | Hstack { gap; entries } ->
    let visible = visible_entries entries in
    let opts = Array.of_list (List.map visible ~f:snd) in
    let trees = Array.of_list (List.map visible ~f:fst) in
    let widths = allocate_hstack_widths opts ~available:safe_width ~gap in
    let rect_height =
      match height with
      | None -> 0
      | Some h -> Int.max 0 h
    in
    let rect = { x; y; width = safe_width; height = rect_height } in
    let box_clip = intersect_rect clip rect in
    let children = ref [] in
    let child_x = ref x in
    Array.iteri widths ~f:(fun i child_width ->
      let child_box =
        layout_tree
          primary
          trees.(i)
          ~x:!child_x
          ~y
          ~width:(Int.max 0 child_width)
          ~height
          ~clip:box_clip
          ~bg:opts.(i).so_bg
      in
      children := child_box :: !children;
      child_x := !child_x + child_width + gap);
    let children = List.rev !children in
    let natural_height =
      List.fold children ~init:0 ~f:(fun acc child -> Int.max acc child.b_rect.height)
    in
    let allocated =
      match height with
      | None -> natural_height
      | Some h -> Int.max 0 h
    in
    let rect = { rect with height = allocated } in
    let box_clip = intersect_rect clip rect in
    let children = List.map children ~f:(fun child -> update_clips child box_clip) in
    { b_component = None
    ; b_rect = rect
    ; b_clip = box_clip
    ; b_children = children
    ; b_lines = None
    ; b_line_offset = 0
    ; b_scroll_view = None
    ; b_bg = bg
    }
  | Scroll { child; state } ->
    let previous_scroll_top = state#scroll_top in
    let child_box =
      layout_tree
        primary
        child
        ~x
        ~y:(y - previous_scroll_top)
        ~width:safe_width
        ~height:None
        ~clip
        ~bg:None
    in
    let content_height = child_box.b_rect.height in
    let viewport_height =
      match height with
      | None -> content_height
      | Some h -> Int.max 0 h
    in
    state#update_layout ~content_height ~viewport_height;
    let child_box = translate_box child_box (previous_scroll_top - state#scroll_top) in
    if Option.is_none !primary then primary := Some state;
    let rect = { x; y; width = safe_width; height = viewport_height } in
    let child_clip = intersect_rect clip rect in
    let child_box = update_clips child_box child_clip in
    { b_component = None
    ; b_rect = rect
    ; b_clip = child_clip
    ; b_children = [ child_box ]
    ; b_lines = None
    ; b_line_offset = 0
    ; b_scroll_view = Some state
    ; b_bg = bg
    }
;;

let segment_reset : string = "\x1b[0m\x1b]8;;\x07"

let composite_line
      (base : string)
      (overlay : string)
      ~(start_col : int)
      ~(overlay_width : int)
      ~(total_width : int)
  : string
  =
  let overlay_text, overlay_w =
    Utils.slice_with_width overlay 0 overlay_width ~strict:true
  in
  let before_text = Utils.slice_by_column base 0 start_col ~strict:true in
  let after_col = start_col + overlay_width in
  let after_text =
    if after_col < total_width
    then Utils.slice_by_column base after_col (total_width - after_col) ~strict:true
    else ""
  in
  let before_pad = Int.max 0 (start_col - Utils.visible_width before_text) in
  let overlay_pad = Int.max 0 (overlay_width - overlay_w) in
  let result =
    before_text
    ^ String.make before_pad ' '
    ^ segment_reset
    ^ overlay_text
    ^ String.make overlay_pad ' '
    ^ segment_reset
    ^ after_text
  in
  if Utils.visible_width result <= total_width
  then result
  else Utils.slice_by_column result 0 total_width ~strict:true
;;

let rec paint_box (b : box) (screen : string array) (total_width : int) : unit =
  (match b.b_bg with
   | None -> ()
   | Some bg_style ->
     let first_row = Int.max (Int.max b.b_rect.y b.b_clip.y) 0 in
     let last_row =
       Int.min
         (Int.min (b.b_rect.y + b.b_rect.height) (b.b_clip.y + b.b_clip.height))
         (Array.length screen)
     in
     if last_row > first_row
     then (
       let fill = Theme.paint_line ~style:bg_style ~width:b.b_rect.width "" in
       for row = first_row to last_row - 1 do
         screen.(row)
         <- composite_line
              screen.(row)
              fill
              ~start_col:b.b_rect.x
              ~overlay_width:b.b_rect.width
              ~total_width
       done));
  (match b.b_lines with
   | None -> ()
   | Some lines ->
     let offset = b.b_line_offset in
     let first_row = Int.max (Int.max b.b_rect.y b.b_clip.y) 0 in
     let last_row =
       Int.min
         (Int.min (b.b_rect.y + b.b_rect.height) (b.b_clip.y + b.b_clip.height))
         (Array.length screen)
     in
     if last_row > first_row
     then
       for row = first_row to last_row - 1 do
         let source_index = offset + row - b.b_rect.y in
         if source_index >= 0 && source_index < Array.length lines
         then (
           let line = lines.(source_index) in
           if
             Int.equal b.b_rect.x 0
             && b.b_rect.width >= total_width
             && String.is_empty screen.(row)
           then screen.(row) <- line
           else
             screen.(row)
             <- composite_line
                  screen.(row)
                  line
                  ~start_col:b.b_rect.x
                  ~overlay_width:b.b_rect.width
                  ~total_width)
       done);
  List.iter b.b_children ~f:(fun child -> paint_box child screen total_width)
;;

let render_layout_frame (t : tree) ~(width : int) ~(height : int) : frame =
  let safe_width = Int.max 1 width in
  let safe_height = Int.max 1 height in
  let primary = ref None in
  let root =
    layout_tree
      primary
      t
      ~x:0
      ~y:0
      ~width:safe_width
      ~height:(Some safe_height)
      ~clip:{ x = 0; y = 0; width = safe_width; height = safe_height }
      ~bg:None
  in
  let lines = Array.init safe_height ~f:(fun _ -> "") in
  paint_box root lines safe_width;
  { f_lines = lines; f_root = root; f_primary_scroll_view = !primary }
;;
