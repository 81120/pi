open Core

class palette_view (filter : Input.input) (list : Select_list.select_list) () =
  object
    inherit Component.component

    method! handle_input (data : string) : unit =
      if
        Keybindings.matches data "tui.select.up"
        || Keybindings.matches data "tui.select.down"
        || Keybindings.matches data "tui.select.confirm"
        || Keybindings.matches data "tui.select.cancel"
        || Keys.matches_key data "pageup"
        || Keys.matches_key data "pagedown"
      then list#handle_input data
      else (
        filter#handle_input data;
        list#set_filter filter#get_value)

    method render (width : int) : string array =
      Array.append (filter#render width) (list#render width)
  end
