open Core

let bindings : (string * string list) list =
  [ "tui.editor.cursorUp", [ "up" ]
  ; "tui.editor.cursorDown", [ "down" ]
  ; "tui.editor.cursorLeft", [ "left"; "ctrl+b" ]
  ; "tui.editor.cursorRight", [ "right"; "ctrl+f" ]
  ; "tui.editor.cursorWordLeft", [ "alt+left"; "ctrl+left"; "alt+b" ]
  ; "tui.editor.cursorWordRight", [ "alt+right"; "ctrl+right"; "alt+f" ]
  ; "tui.editor.cursorLineStart", [ "home"; "ctrl+a" ]
  ; "tui.editor.cursorLineEnd", [ "end"; "ctrl+e" ]
  ; "tui.editor.jumpForward", [ "ctrl+]" ]
  ; "tui.editor.jumpBackward", [ "ctrl+alt+]" ]
  ; "tui.editor.pageUp", [ "pageup"; "ctrl+pageup" ]
  ; "tui.editor.pageDown", [ "pagedown"; "ctrl+pagedown" ]
  ; "tui.editor.deleteCharBackward", [ "backspace" ]
  ; "tui.editor.deleteCharForward", [ "delete"; "ctrl+d" ]
  ; "tui.editor.deleteWordBackward", [ "ctrl+w"; "alt+backspace" ]
  ; "tui.editor.deleteWordForward", [ "alt+d"; "alt+delete" ]
  ; "tui.editor.deleteToLineStart", [ "ctrl+u" ]
  ; "tui.editor.deleteToLineEnd", [ "ctrl+k" ]
  ; "tui.input.newLine", [ "shift+enter"; "ctrl+j" ]
  ; "tui.input.submit", [ "enter" ]
  ; "tui.input.copy", [ "ctrl+c" ]
  ; "tui.select.up", [ "up" ]
  ; "tui.select.down", [ "down" ]
  ; "tui.select.pageUp", [ "pageup" ]
  ; "tui.select.pageDown", [ "pagedown" ]
  ; "tui.select.confirm", [ "enter" ]
  ; "tui.select.cancel", [ "escape"; "ctrl+c" ]
  ; "tui.altScreen.pageUp", [ "pageup" ]
  ; "tui.altScreen.pageDown", [ "pagedown" ]
  ; "tui.altScreen.top", [ "ctrl+home" ]
  ; "tui.altScreen.bottom", [ "ctrl+end" ]
  ]
;;

let matches (data : string) (keybinding : string) : bool =
  match List.Assoc.find bindings ~equal:String.equal keybinding with
  | Some keys -> List.exists keys ~f:(fun key -> Keys.matches_key data key)
  | None -> false
;;

let get_select_page_index
      (data : string)
      (selected_index : int)
      (item_count : int)
      (page_size : int)
  : int option
  =
  let direction =
    if matches data "tui.select.pageUp"
    then Some (-1)
    else if matches data "tui.select.pageDown"
    then Some 1
    else None
  in
  match direction with
  | None -> None
  | Some dir ->
    Some (Int.max 0 (Int.min (item_count - 1) (selected_index + (dir * page_size))))
;;
