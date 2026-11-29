open Core

class virtual component =
  object
    method virtual render : int -> string array
    method handle_input : string -> unit = fun _ -> ()
    method set_focused : bool -> unit = fun _ -> ()
    method invalidate : unit = ()
  end

type child_lines =
  { cl_width : int
  ; cl_children : component array
  ; cl_parts : string array array
  ; cl_lines : string array
  }

let same_lines (a : string array) (b : string array) : bool =
  phys_equal a b || Array.equal String.equal a b
;;

let render_child_lines
      (children : component array)
      (width : int)
      (previous : child_lines option)
  : child_lines
  =
  let parts = Array.map children ~f:(fun child -> child#render width) in
  let unchanged =
    match previous with
    | Some prev
      when prev.cl_width = width && Array.length prev.cl_children = Array.length children
      ->
      let ok = ref true in
      for i = 0 to Array.length children - 1 do
        if !ok
        then
          ok
          := phys_equal children.(i) prev.cl_children.(i)
             && same_lines parts.(i) prev.cl_parts.(i)
      done;
      !ok
    | _ -> false
  in
  if unchanged
  then Option.value_exn previous
  else (
    let lines = Array.concat (Array.to_list parts) in
    { cl_width = width; cl_children = children; cl_parts = parts; cl_lines = lines })
;;

class container =
  object
    inherit component
    val mutable children : component list = []
    val mutable child_lines : child_lines option = None
    method children : component list = children

    method add_child : 'a. (#component as 'a) -> unit =
      fun child -> children <- children @ [ (child :> component) ]

    method remove_child : 'a. (#component as 'a) -> unit =
      fun child ->
        children
        <- List.filter children ~f:(fun c ->
             not (phys_equal (c :> component) (child :> component)))

    method clear : unit = children <- []
    method! invalidate : unit = List.iter children ~f:(fun child -> child#invalidate)

    method render (width : int) : string array =
      let cl = render_child_lines (Array.of_list children) width child_lines in
      child_lines <- Some cl;
      cl.cl_lines
  end
