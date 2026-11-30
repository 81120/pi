open Core

let hf_hub_root () : string =
  match Sys.getenv "HF_HOME" with
  | Some home -> Filename.concat home "hub"
  | None ->
    (match Sys.getenv "XDG_CACHE_HOME" with
     | Some cache -> Filename.concat cache "huggingface/hub"
     | None ->
       (match Sys.getenv "HOME" with
        | Some home -> Filename.concat home ".cache/huggingface/hub"
        | None -> ".cache/huggingface/hub"))
;;

let download_root () : string =
  match Sys.getenv "MLX_NATIVE_CACHE" with
  | Some d -> d
  | None ->
    (match Sys.getenv "HOME" with
     | Some home -> Filename.concat home ".cache/mlx-native"
     | None -> ".cache/mlx-native")
;;

let cache_dirname (repo_id : string) : string =
  "models--" ^ String.concat ~sep:"--" (String.split repo_id ~on:'/')
;;

let is_dir (p : string) : bool = Stdlib.Sys.file_exists p && Stdlib.Sys.is_directory p

let hf_snapshot (repo_id : string) : string option =
  let dir = Filename.concat (hf_hub_root ()) (cache_dirname repo_id) in
  let snaps = Filename.concat dir "snapshots" in
  if not (is_dir snaps)
  then None
  else (
    let ref_commit =
      let refs = Filename.concat dir "refs/main" in
      if Stdlib.Sys.file_exists refs
      then Some (String.strip (In_channel.read_all refs))
      else None
    in
    let existing = function
      | Some p when is_dir p -> Some p
      | _ -> None
    in
    match existing (Option.map ref_commit ~f:(fun c -> Filename.concat snaps c)) with
    | Some p -> Some p
    | None ->
      (match
         Stdlib.Sys.readdir snaps
         |> Array.to_list
         |> List.filter ~f:(fun s -> not (String.is_prefix s ~prefix:"."))
         |> List.sort ~compare:String.compare
         |> List.find ~f:(fun s -> is_dir (Filename.concat snaps s))
       with
       | Some s -> Some (Filename.concat snaps s)
       | None -> None))
;;

let download_file ~(repo_id : string) ~(filename : string) ~(dest : string) : bool =
  let dir = Filename.dirname dest in
  let _ = Stdlib.Sys.command (sprintf "mkdir -p '%s'" dir) in
  let url = sprintf "https://huggingface.co/%s/resolve/main/%s" repo_id filename in
  let tmp = dest ^ ".part" in
  let ok =
    Stdlib.Sys.command (sprintf "curl -L --fail --show-error -o '%s' '%s'" tmp url) = 0
  in
  if ok then Stdlib.Sys.command (sprintf "mv '%s' '%s'" tmp dest) = 0 else false
;;

let locate ~(repo_id : string) ~(files : string list) : string option =
  let has_all d =
    List.for_all files ~f:(fun f -> Stdlib.Sys.file_exists (Filename.concat d f))
  in
  match hf_snapshot repo_id with
  | Some d when has_all d -> Some d
  | _ ->
    let d = Filename.concat (download_root ()) (cache_dirname repo_id) in
    if has_all d then Some d else None
;;

let ensure ~(repo_id : string) ~(files : string list) : string =
  match locate ~repo_id ~files with
  | Some d -> d
  | None ->
    let d = Filename.concat (download_root ()) (cache_dirname repo_id) in
    List.iter files ~f:(fun f ->
      let dest = Filename.concat d f in
      if
        (not (Stdlib.Sys.file_exists dest))
        && not (download_file ~repo_id ~filename:f ~dest)
      then failwithf "Hub.ensure: failed to download %s/%s" repo_id f ());
    d
;;
