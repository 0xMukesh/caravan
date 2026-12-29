open Base
open Core
open Stdio
open Caravan_error

type page =
  { url : string
  ; path : string
  ; content : string
  ; frontmatter : (string, Caravan_sexp.value_desc, String.comparator_witness) Map.t
  ; template : Template.node list option
  }

type site =
  { title : string
  ; description : string
  }

type config =
  { output_dir : string
  ; content_dir : string
  ; templates_dir : string
  ; site : site
  ; pages : page list
  }

let ( let* ) r f = Result.bind r ~f
let ( let+ ) r f = Result.map r ~f
let string_field = Caravan_sexp.decode_string_field
let section = Caravan_sexp.decode_section
let pp_error = Caravan_error.pp

let local_directory name ~config_path ~tree ~parent_loc =
  let* value, loc = string_field ~path:config_path name ~tree ~parent_loc in
  let* value =
    match Fpath.of_string value with
    | Ok value ->
      let parent_dir = Fpath.(parent @@ v config_path) in
      Ok Fpath.(append parent_dir value |> normalize |> to_string)
    | Error (`Msg msg) ->
      Error (make_error ~reason:msg ~source:(Some { path = config_path; loc }))
  in
  match Sys_unix.is_directory value with
  | `Yes -> Ok value
  | `No ->
    Error
      (make_error
         ~reason:"expected a directory"
         ~source:(Some { path = config_path; loc })
      )
  | `Unknown ->
    Error
      (make_error ~reason:"unable to access" ~source:(Some { path = config_path; loc }))
;;

let parse_page ~path ~url =
  let lines = In_channel.read_lines path in
  let has_frontmatter =
    match lines with
    | "+++" :: _ -> true
    | _ -> false
  in
  let lines =
    if has_frontmatter
    then (
      match lines with
      | _ :: rest -> rest
      | _ -> []
    )
    else lines
  in
  let rec extract_frontmatter lines fm =
    match lines with
    | "+++" :: content ->
      let concat = String.concat ~sep:"\n" in
      Ok (concat fm, concat content)
    | sexp :: lines -> extract_frontmatter lines (sexp :: fm)
    | _ ->
      Error
        (make_error
           ~reason:"missing frontmatter delimiter"
           ~source:(Some { path; loc = make_loc ~start:0 ~stop:0 })
        )
  in
  let validate_frontmatter fm =
    let rec check_frontmatter_value (value_desc : Caravan_sexp.value_desc) loc =
      match value_desc with
      | String _ -> Ok ()
      | List [ { desc = Atom _ }; { desc = value_desc; loc } ] ->
        check_frontmatter_value value_desc loc
      | _ -> Error (make_error ~reason:"invalid field value" ~source:(Some { path; loc }))
    in
    List.fold_result fm ~init:() ~f:(fun _ (value : Caravan_sexp.value) ->
      match value.desc with
      | List [ { desc = Atom _ }; { desc = value_desc; loc } ] ->
        check_frontmatter_value value_desc loc
      | _ ->
        Error
          (make_error
             ~reason:"expected key-value form"
             ~source:(Some { path; loc = value.loc })
          )
    )
  in
  let frontmatter_to_map fm =
    let rec resolve_key_and_value key (value_desc : Caravan_sexp.value_desc) =
      match value_desc with
      | List [ { desc = Atom child }; { desc = value_desc } ] ->
        resolve_key_and_value (key ^ "." ^ child) value_desc
      | _ -> (key, value_desc)
    in
    let entry_to_pair (value : Caravan_sexp.value) =
      match value.desc with
      | List [ { desc = Atom key }; { desc = value_desc } ] ->
        let key, value = resolve_key_and_value key value_desc in
        Some (key, value)
      | _ -> None
    in
    List.fold
      fm
      ~init:(Map.empty (module String))
      ~f:(fun map (value : Caravan_sexp.value) ->
        match entry_to_pair value with
        | Some (key, value) -> Map.set map ~key ~data:value
        | None -> map
      )
  in
  let parse_frontmatter raw_fm =
    let* fm = Caravan_sexp.parse ~path raw_fm in
    let* _ = validate_frontmatter fm in
    let fm = frontmatter_to_map fm in
    Ok fm
  in
  let+ fm, content =
    if has_frontmatter
    then
      let* raw_fm, content = extract_frontmatter lines [] in
      let+ fm = parse_frontmatter raw_fm in
      (fm, content)
    else Ok (Map.empty (module String), String.concat ~sep:"\n" lines)
  in
  (* TODO: Need to parse template here, if it exists as one of the frontmatter fields *)
  { url; path; content; frontmatter = fm; template = None }
;;

let parse_pages ~content_dir =
  let rec aux ~dir ~rel_dir ~acc =
    let entries = Core_unix.ls_dir_detailed dir in
    List.fold entries ~init:acc ~f:(fun acc v ->
      let path = Filename.concat dir v.name in
      match v.kind with
      | Some Core_unix.S_REG ->
        ( match Filename.split_extension v.name with
          | source, Some "md" ->
            let source =
              if String.is_empty rel_dir then source else Filename.concat rel_dir source
            in
            let url = source ^ ".html" in
            let page = parse_page ~path ~url in
            page :: acc
          | _ -> acc
        )
      | Some Core_unix.S_DIR ->
        let rel_dir =
          if String.is_empty rel_dir then v.name else Filename.concat rel_dir v.name
        in
        aux ~dir:path ~rel_dir ~acc
      | Some _ | None -> acc
    )
  in
  aux ~dir:content_dir ~rel_dir:"" ~acc:[] |> Result.all
;;

let parse_site ~path tree ~root =
  let* site, site_loc = section ~path "site" ~tree ~parent_loc:root in
  let string_field = string_field ~path ~tree:site ~parent_loc:site_loc in
  let* title, _ = string_field "title" in
  let* description, _ = string_field "description" in
  Ok { title; description }
;;

let parse_config ~path =
  let content = In_channel.read_all path in
  let* tree = Caravan_sexp.parse ~path content in
  let root = make_loc ~start:0 ~stop:0 in
  let local_directory = local_directory ~tree ~config_path:path ~parent_loc:root in
  let* output_dir = local_directory "output-dir" in
  let* content_dir = local_directory "content-dir" in
  let* templates_dir = local_directory "templates-dir" in
  let* site = parse_site ~path tree ~root in
  let* pages = parse_pages ~content_dir in
  Ok { output_dir; content_dir; templates_dir; site; pages }
;;

let build config =
  let rec recursively_delete_dir dir =
    List.iter (Sys_unix.ls_dir dir) ~f:(fun entry ->
      let path = Filename_base.concat dir entry in
      if Sys_unix.is_directory_exn ~follow_symlinks:false path
      then recursively_delete_dir path
      else Sys_unix.remove path
    );
    Core_unix.rmdir dir
  in
  let clean_output_dir dir =
    match Sys_unix.is_directory dir with
    | `Yes -> recursively_delete_dir dir
    | `No -> ()
    | `Unknown -> failwith (Printf.sprintf "Could not access path: %s" dir)
  in
  clean_output_dir config.output_dir;
  Core_unix.mkdir config.output_dir;
  List.iter config.pages ~f:(fun page ->
    Option.iter (String.rsplit2 page.url ~on:'/') ~f:(fun (dir, _) ->
      Core_unix.mkdir_p (Filename.concat config.output_dir dir)
    );
    let doc = Cmarkit.Doc.of_string page.content ~strict:true in
    let html = Cmarkit_html.of_doc doc ~safe:true in
    let path = Filename.concat config.output_dir page.url in
    Out_channel.write_all path ~data:html
  )
;;
