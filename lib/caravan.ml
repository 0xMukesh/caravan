open Base
open Core
open Stdio
open Caravan_error

type page =
  { url : string
  ; path : string
  ; content : string
  ; frontmatter : Caravan_sexp.map
  ; template : (string * Template.node list) option
  }

type directories =
  { content : string
  ; templates : string
  ; partials : string
  ; public : string
  ; output : string
  }

type config =
  { path : string
  ; directories : directories
  ; site : Caravan_sexp.map
  ; pages : page list
  }

let ( let* ) r f = Result.bind r ~f
let pp_error = Caravan_error.pp

let parse_page ~path ~url ~dirs =
  let lines = In_channel.read_lines path in
  let root_loc = make_loc ~start:0 ~stop:0 in
  let is_delimiter line = String.equal line "+++" in
  let rec extract_frontmatter lines fm =
    match lines with
    | line :: rest when is_delimiter line ->
      let raw_fm = String.concat ~sep:"\n" (List.rev fm) in
      let content = String.concat ~sep:"\n" rest in
      Ok (raw_fm, content)
    | line :: rest -> extract_frontmatter rest (line :: fm)
    | [] ->
      Error
        (make_error
           "missing frontmatter delimiter"
           ~source:(make_source ~path ~loc:root_loc)
        )
  in
  let parse_frontmatter raw_fm ~offset =
    let* tree = Caravan_sexp.parse raw_fm ~path ~offset in
    let* fm = Caravan_sexp.decode_map tree ~loc:root_loc ~path in
    Ok fm
  in
  let parse_template (fm : Caravan_sexp.map) =
    match Map.find fm "template" with
    | Some { desc = String path } ->
      let path = Filename.concat dirs.templates path in
      let* tmpl = Template.parse_template path in
      Ok (Some (path, tmpl))
    | Some { desc; loc } ->
      Error (make_error "expected a string value" ~source:(make_source ~path ~loc))
    | None -> Ok None
  in
  let* fm, content, tmpl =
    match lines with
    | opening :: rest when is_delimiter opening ->
      let frontmatter_start = String.length opening + 1 in
      let* raw_fm, content = extract_frontmatter rest [] in
      let* fm = parse_frontmatter ~offset:frontmatter_start raw_fm in
      let* tmpl = parse_template fm in
      Ok (fm, content, tmpl)
    | _ ->
      let content = String.concat ~sep:"\n" lines in
      Ok (Map.empty (module String), content, None)
  in
  Ok { url; path; content; frontmatter = fm; template = tmpl }
;;

let parse_pages ~dirs =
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
            let url =
              if String.equal source "index"
              then "index.html"
              else Filename.concat source "index.html"
            in
            let page = parse_page ~path ~url ~dirs in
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
  aux ~dir:dirs.content ~rel_dir:"" ~acc:[] |> Result.all
;;

let local_directory ?(must_exist = true) name ~tree ~config_path ~parent =
  let* raw_path, loc =
    Caravan_sexp.decode_field
      name
      ~tree
      ~f:Caravan_sexp.decode_string
      ~path:config_path
      ~parent
  in
  let source = make_source ~path:config_path ~loc in
  let* relative_path =
    match Fpath.of_string raw_path with
    | Ok path -> Ok path
    | Error (`Msg msg) -> Error (make_error msg ~source)
  in
  let parent_dir = Fpath.(parent @@ v config_path) in
  let path = Fpath.(append parent_dir relative_path |> normalize |> to_string) in
  if not must_exist
  then Ok path
  else (
    match Sys_unix.is_directory path with
    | `Yes -> Ok path
    | `No -> Error (make_error "expected a directory" ~source)
    | `Unknown -> Error (make_error "unable to access" ~source)
  )
;;

let parse_directories tree ~config_path ~parent =
  let* directories, loc =
    Caravan_sexp.decode_field
      "directories"
      ~tree
      ~f:Caravan_sexp.decode_section
      ~path:config_path
      ~parent
  in
  let local_directory = local_directory ~tree:directories ~config_path ~parent in
  let* content = local_directory "content" in
  let* templates = local_directory "templates" in
  let* partials = local_directory "partials" in
  let* public = local_directory "public" in
  let* output = local_directory "output" in
  Ok { content; templates; partials; public; output }
;;

let parse_config ~path =
  let content = In_channel.read_all path in
  let* tree = Caravan_sexp.parse ~path content in
  let root = make_loc ~start:0 ~stop:0 in
  let* directories = parse_directories tree ~config_path:path ~parent:root in
  let* site =
    Caravan_sexp.decode_field "site" ~tree ~f:Caravan_sexp.decode_map ~path ~parent:root
  in
  let* pages = parse_pages ~dirs:directories in
  Ok { path; directories; site; pages }
;;

let build config =
  let clean_output_dir dir =
    match Sys_unix.is_directory dir with
    | `Yes ->
      Utils.recursively_process_dir dir ~f:Sys_unix.remove ~cleanup:Core_unix.rmdir
    | `No -> ()
    | `Unknown -> failwith (Printf.sprintf "could not access directory: %s" dir)
  in

  let copy_public_dir dir =
    let dst =
      Filename.concat
        config.directories.output
        (Filename.basename config.directories.public)
    in
    Core_unix.mkdir_p dst;
    let rec copy_file in_path =
      let filename = Filename.basename in_path in
      let out_path = Filename.concat dst filename in
      let content = In_channel.read_all in_path in
      Out_channel.write_all out_path ~data:content
    in
    Utils.recursively_process_dir dir ~f:copy_file
  in

  let sexp_to_template (value : Caravan_sexp.value) ~path =
    match value.desc with
    | Caravan_sexp.String s -> Ok (Template.String s)
    | _ ->
      Error
        (make_error
           "can't render value in template"
           ~source:(make_source ~path ~loc:value.loc)
        )
  in

  let fold_sexp_map ?(prefix = "") ?(init = Map.empty (module String)) map ~path =
    Map.fold map ~init:(Ok init) ~f:(fun ~key ~data acc ->
      match acc with
      | Error _ as err -> err
      | Ok map ->
        let* value = sexp_to_template data ~path in
        let key = prefix ^ key in
        Ok (Map.set map ~key ~data:value)
    )
  in

  clean_output_dir config.directories.output;
  Core_unix.mkdir config.directories.output;
  copy_public_dir config.directories.public;

  let* values = fold_sexp_map config.site ~prefix:"site." ~path:config.path in
  List.fold_result config.pages ~init:() ~f:(fun acc page ->
    Option.iter (String.rsplit2 page.url ~on:'/') ~f:(fun (dir, _) ->
      Core_unix.mkdir_p (Filename.concat config.directories.output dir)
    );
    let doc = Cmarkit.Doc.of_string page.content ~strict:true in
    let html = Cmarkit_html.of_doc doc ~safe:true in
    let path = Filename.concat config.directories.output page.url in
    let* output =
      match page.template with
      | Some (path, tmpl) ->
        let* values = fold_sexp_map page.frontmatter ~init:values ~path:page.path in
        let values = Map.set values ~key:"content" ~data:(Template.String html) in
        Template.render_template tmpl values ~source:path
      | None -> Ok html
    in
    Out_channel.write_all path ~data:output;
    Ok ()
  )
;;
