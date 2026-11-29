open Core

let default_primary_column_width = 32
let primary_column_gap = 2
let min_description_width = 10

type select_item =
  { si_value : string
  ; si_label : string
  ; si_description : string option
  }

type select_list_theme =
  { sl_selected_prefix : string -> string
  ; sl_selected_text : string -> string
  ; sl_description : string -> string
  ; sl_scroll_info : string -> string
  ; sl_no_match : string -> string
  }

let normalize_to_single_line (text : string) : string =
  String.strip
    (String.map text ~f:(fun c ->
       if Char.equal c '\n' || Char.equal c '\r' then ' ' else c))
;;

class select_list
  (initial_items : select_item list)
  ~(max_visible : int)
  ~(theme : select_list_theme)
  () =
  object (self)
    inherit Component.component
    val mutable items : select_item list = initial_items
    val mutable filtered_items : select_item list = initial_items
    val mutable selected_index : int = 0
    val mutable max_visible : int = max_visible
    val mutable on_select : (select_item -> unit) option = None
    val mutable on_cancel : (unit -> unit) option = None
    val mutable on_selection_change : (select_item -> unit) option = None

    method set_items (new_items : select_item list) : unit =
      items <- new_items;
      self#set_filter ""

    method set_filter (filter : string) : unit =
      let filter_lower = String.lowercase filter in
      filtered_items
      <- List.filter items ~f:(fun item ->
           String.is_prefix ~prefix:filter_lower (String.lowercase item.si_value));
      selected_index <- 0

    method set_selected_index (index : int) : unit =
      selected_index <- Int.max 0 (Int.min index (List.length filtered_items - 1))

    method set_on_select (f : (select_item -> unit) option) : unit = on_select <- f
    method set_on_cancel (f : (unit -> unit) option) : unit = on_cancel <- f

    method set_on_selection_change (f : (select_item -> unit) option) : unit =
      on_selection_change <- f

    method! handle_input (key_data : string) : unit =
      let page_index =
        Keybindings.get_select_page_index
          key_data
          selected_index
          (List.length filtered_items)
          max_visible
      in
      let item_count = List.length filtered_items in
      if Keybindings.matches key_data "tui.select.up"
      then (
        selected_index
        <- (if selected_index = 0 then item_count - 1 else selected_index - 1);
        self#notify_selection_change)
      else if Keybindings.matches key_data "tui.select.down"
      then (
        selected_index
        <- (if selected_index = item_count - 1 then 0 else selected_index + 1);
        self#notify_selection_change)
      else (
        match page_index with
        | Some index ->
          if item_count = 0 || Int.equal index selected_index
          then ()
          else (
            selected_index <- index;
            self#notify_selection_change)
        | None ->
          if Keybindings.matches key_data "tui.select.confirm"
          then (
            match List.nth filtered_items selected_index with
            | Some item ->
              (match on_select with
               | Some f -> f item
               | None -> ())
            | None -> ())
          else if Keybindings.matches key_data "tui.select.cancel"
          then (
            match on_cancel with
            | Some f -> f ()
            | None -> ())
          else ())

    method render (width : int) : string array =
      if List.is_empty filtered_items
      then [| theme.sl_no_match "  No matching commands" |]
      else (
        let lines = ref [] in
        let primary_column_width = self#get_primary_column_width in
        let start_index, end_index = self#get_visible_range in
        for i = start_index to end_index - 1 do
          match List.nth filtered_items i with
          | Some item ->
            let is_selected = Int.equal i selected_index in
            let description_single_line =
              match item.si_description with
              | Some d -> Some (normalize_to_single_line d)
              | None -> None
            in
            lines
            := self#render_item
                 item
                 ~is_selected
                 ~width
                 ~description_single_line
                 ~primary_column_width
               :: !lines
          | None -> ()
        done;
        if start_index > 0 || end_index < List.length filtered_items
        then (
          let scroll_text =
            "  ("
            ^ Int.to_string (selected_index + 1)
            ^ "/"
            ^ Int.to_string (List.length filtered_items)
            ^ ")"
          in
          lines
          := theme.sl_scroll_info
               (Utils.truncate_to_width ~ellipsis:"" scroll_text (width - 2))
             :: !lines);
        Array.of_list (List.rev !lines))

    method get_selected_item : select_item option = List.nth filtered_items selected_index

    method private get_visible_range : int * int =
      let item_count = List.length filtered_items in
      let start_index =
        Int.max
          0
          (Int.min (selected_index - (max_visible / 2)) (item_count - max_visible))
      in
      let end_index = Int.min (start_index + max_visible) item_count in
      start_index, end_index

    method
      private render_item
      (item : select_item)
      ~(is_selected : bool)
      ~(width : int)
      ~(description_single_line : string option)
      ~(primary_column_width : int)
      : string =
      let prefix = if is_selected then "→ " else "  " in
      let prefix_width = Utils.visible_width prefix in
      let with_description () : string option =
        match description_single_line with
        | None -> None
        | Some _ when width <= 40 -> None
        | Some description ->
          let effective_primary_column_width =
            Int.max 1 (Int.min primary_column_width (width - prefix_width - 4))
          in
          let max_primary_width =
            Int.max 1 (effective_primary_column_width - primary_column_gap)
          in
          let truncated_value = self#truncate_primary item ~max_width:max_primary_width in
          let truncated_value_width = Utils.visible_width truncated_value in
          let spacing =
            String.make
              (Int.max 1 (effective_primary_column_width - truncated_value_width))
              ' '
          in
          let description_start =
            prefix_width + truncated_value_width + String.length spacing
          in
          let remaining_width = width - description_start - 2 in
          if remaining_width <= min_description_width
          then None
          else (
            let truncated_desc =
              Utils.truncate_to_width ~ellipsis:"" description remaining_width
            in
            if is_selected
            then
              Some
                (theme.sl_selected_text
                   (prefix ^ truncated_value ^ spacing ^ truncated_desc))
            else (
              let desc_text = theme.sl_description (spacing ^ truncated_desc) in
              Some (prefix ^ truncated_value ^ desc_text)))
      in
      match with_description () with
      | Some line -> line
      | None ->
        let max_width = width - prefix_width - 2 in
        let truncated_value = self#truncate_primary item ~max_width in
        if is_selected
        then theme.sl_selected_text (prefix ^ truncated_value)
        else prefix ^ truncated_value

    method private get_primary_column_width : int = default_primary_column_width

    method private truncate_primary (item : select_item) ~(max_width : int) : string =
      let display_value = self#get_display_value item in
      Utils.truncate_to_width ~ellipsis:"" display_value max_width

    method private get_display_value (item : select_item) : string =
      if String.is_empty item.si_label then item.si_value else item.si_label

    method private notify_selection_change : unit =
      match List.nth filtered_items selected_index with
      | Some item ->
        (match on_selection_change with
         | Some f -> f item
         | None -> ())
      | None -> ()
  end
