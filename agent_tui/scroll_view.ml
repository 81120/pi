open Core

class scroll_view ?(follow_end = true) () =
  object (self)
    val mutable internal_scroll_top = 0
    val mutable internal_content_height = 0
    val mutable internal_viewport_height = 0
    val mutable following_end = follow_end
    method scroll_top : int = internal_scroll_top
    method content_height : int = internal_content_height
    method viewport_height : int = internal_viewport_height
    method is_following_end : bool = following_end
    method follow_end : bool = follow_end

    method private max_scroll_top : int =
      Int.max 0 (internal_content_height - internal_viewport_height)

    method scroll_to (requested : int) : unit =
      let max_top = self#max_scroll_top in
      let next = Int.max 0 (Int.min max_top requested) in
      internal_scroll_top <- next;
      following_end <- follow_end && Int.equal next max_top

    method scroll_by (lines : int) : int =
      if Int.equal lines 0
      then 0
      else (
        let max_top = self#max_scroll_top in
        let start = if following_end then max_top else internal_scroll_top in
        let next = Int.max 0 (Int.min max_top (start + lines)) in
        let moved = next - start in
        internal_scroll_top <- next;
        following_end <- follow_end && Int.equal next max_top;
        lines - moved)

    method scroll_to_start : unit =
      internal_scroll_top <- 0;
      following_end <- follow_end && internal_content_height <= internal_viewport_height

    method scroll_to_end : unit =
      internal_scroll_top <- self#max_scroll_top;
      following_end <- follow_end

    method update_layout ~(content_height : int) ~(viewport_height : int) : unit =
      internal_content_height <- Int.max 0 content_height;
      internal_viewport_height <- Int.max 0 viewport_height;
      let max_top = self#max_scroll_top in
      if following_end
      then internal_scroll_top <- max_top
      else internal_scroll_top <- Int.max 0 (Int.min internal_scroll_top max_top);
      if follow_end && Int.equal internal_scroll_top max_top then following_end <- true
  end
