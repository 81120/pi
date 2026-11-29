open Core

let is_word_like_segment (segment : string) : bool =
  List.exists (Utils.decode_uchars segment) ~f:(fun u ->
    Uucp.Alpha.is_alphabetic u
    ||
    match Uucp.Num.numeric_type u with
    | `None -> false
    | _ -> true)
;;

let last_punctuation_index (segment : string) : int option =
  let n = String.length segment in
  let rec loop i best =
    if i >= n
    then best
    else (
      let ch = String.sub segment ~pos:i ~len:1 in
      let best = if Utils.is_punctuation_char ch then Some i else best in
      loop (i + 1) best)
  in
  loop 0 None
;;

let first_punctuation_index (segment : string) : int option =
  let n = String.length segment in
  let rec loop i =
    if i >= n
    then None
    else if Utils.is_punctuation_char (String.sub segment ~pos:i ~len:1)
    then Some i
    else loop (i + 1)
  in
  loop 0
;;

let find_word_backward (text : string) (cursor : int) : int =
  if cursor <= 0
  then 0
  else (
    let text_before_cursor = String.sub text ~pos:0 ~len:cursor in
    let segments = ref (List.rev (Utils.words text_before_cursor)) in
    let new_cursor = ref cursor in
    let continue_ = ref true in
    while !continue_ do
      match !segments with
      | last :: rest when Utils.is_whitespace_char last ->
        new_cursor := !new_cursor - String.length last;
        segments := rest
      | _ -> continue_ := false
    done;
    match !segments with
    | [] -> !new_cursor
    | last :: _ ->
      if is_word_like_segment last
      then (
        match last_punctuation_index last with
        | None -> !new_cursor - String.length last
        | Some i -> !new_cursor - (String.length last - (i + 1)))
      else (
        let continue_ = ref true in
        while !continue_ do
          match !segments with
          | last :: rest
            when (not (is_word_like_segment last)) && not (Utils.is_whitespace_char last)
            ->
            new_cursor := !new_cursor - String.length last;
            segments := rest
          | _ -> continue_ := false
        done;
        !new_cursor))
;;

let find_word_forward (text : string) (cursor : int) : int =
  let n = String.length text in
  if cursor >= n
  then n
  else (
    let text_after_cursor = String.sub text ~pos:cursor ~len:(n - cursor) in
    let segments = ref (Utils.words text_after_cursor) in
    let new_cursor = ref cursor in
    let continue_ = ref true in
    while !continue_ do
      match !segments with
      | next :: rest when Utils.is_whitespace_char next ->
        new_cursor := !new_cursor + String.length next;
        segments := rest
      | _ -> continue_ := false
    done;
    match !segments with
    | [] -> !new_cursor
    | next :: _ ->
      if is_word_like_segment next
      then (
        match first_punctuation_index next with
        | None -> !new_cursor + String.length next
        | Some i -> !new_cursor + i)
      else (
        let continue_ = ref true in
        while !continue_ do
          match !segments with
          | next :: rest
            when (not (is_word_like_segment next)) && not (Utils.is_whitespace_char next)
            ->
            new_cursor := !new_cursor + String.length next;
            segments := rest
          | _ -> continue_ := false
        done;
        !new_cursor))
;;
