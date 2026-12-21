open Base
open Stdio
open Config

(* Utility functions *)
let ( let* ) r f = Result.bind r ~f
let bind f v = Result.bind ~f v

let add_context ?reason err_msg parent =
  match parent with
  | Some p ->
    ( match reason with
      | Some r -> Error (Printf.sprintf "%s at %s: %s" err_msg p r)
      | None -> Error (err_msg ^ " at " ^ p)
    )
  | None -> Error err_msg
;;

(* Validators *)
let validate_path path =
  match Fpath.of_string path with
  | Ok v -> Ok v
  | Error (`Msg msg) -> Error msg
;;

let validate_navigation_url url =
  if String.is_empty url
  then Error "url must not be empty"
  else if not (Char.equal url.[0] '/')
  then Error "url must start with '/'"
  else if String.is_substring url ~substring:"//"
  then Error "url must not contain '//'"
  else if
    String.exists url ~f:(fun c ->
      let is_in_bounds ~lower ~upper =
        Char.to_int c >= Char.to_int lower && Char.to_int c <= Char.to_int upper
      in
      let is_equals ~char = Char.to_int c = Char.to_int char in
      not
        (is_in_bounds ~lower:'a' ~upper:'z'
         || is_in_bounds ~lower:'A' ~upper:'Z'
         || is_in_bounds ~lower:'0' ~upper:'9'
         || is_equals ~char:'-'
         || is_equals ~char:'_'
         || is_equals ~char:'/'
        )
    )
  then Error "url contains invalid characters"
  else Ok url
;;

let validate_navigation_source path ~content_dir =
  let full_path = Fpath.(content_dir // path |> normalize) in
  let raw_path = Fpath.to_string full_path in
  if not (Fpath.has_ext ".md" path)
  then Error (Printf.sprintf "expected a markdown file for source: %s" raw_path)
  else (
    match Sys_unix.file_exists raw_path with
    | `Yes -> Ok full_path
    | `No | `Unknown ->
      Error (Printf.sprintf "could not find source file %s in content directory" raw_path)
  )
;;

(* Extracting values from Yaml.value *)
let expect_mapping ?parent value ~name =
  match value with
  | `O fields -> Ok fields
  | _ -> add_context ("expected a mapping for " ^ name) parent
;;

let expect_sequence ?parent value ~name =
  match value with
  | `A entries -> Ok entries
  | _ -> add_context ("expected a sequence for " ^ name) parent
;;

let expect_field ?parent fields ~key =
  match List.Assoc.find fields ~equal:String.equal key with
  | Some v -> Ok v
  | None -> add_context ("missing key " ^ key) parent
;;

let expect_string_field ?parent fields ~key =
  let* value = expect_field ?parent fields ~key in
  match value with
  | `String s -> Ok s
  | _ -> add_context ("expected a string value for " ^ key) parent
;;

let expect_path ?parent fields ~key =
  let* str = expect_string_field ?parent fields ~key in
  match validate_path str with
  | Ok path -> Ok path
  | Error msg -> add_context ("expected a file path for " ^ key) parent ~reason:msg
;;

let expect_navigation_url ?parent fields ~key =
  let* str = expect_string_field ?parent fields ~key in
  match validate_navigation_url str with
  | Ok url -> Ok url
  | Error msg ->
    add_context ("expected a valid relative url for " ^ key) parent ~reason:msg
;;

(* Parsers *)
let parse_markdown_file source =
  let lines = In_channel.read_lines source in
  let has_frontmatter =
    match lines with
    | "---" :: _ -> true
    | _ -> false
  in
  let lines =
    if has_frontmatter
    then (
      match lines with
      | _ :: rest -> rest
      | [] -> []
    )
    else lines
  in
  let fail_at ~msg ~line = Error (Printf.sprintf "%s at line %d: %s" msg line source) in
  let rec parse_frontmatter line_no acc remaining =
    match remaining with
    | [] -> fail_at ~msg:"missing closing delimiter for frontmatter" ~line:line_no
    | "---" :: rest -> Ok (List.rev acc, rest)
    | line :: rest ->
      ( match String.split line ~on:':' with
        | [ key; value ] ->
          let value = String.strip value ~drop:(Char.equal ' ') in
          if String.is_empty value
          then fail_at ~msg:"missing frontmatter value" ~line:line_no
          else
            parse_frontmatter
              (line_no + 1)
              ((key, Frontmatter.of_string value) :: acc)
              rest
        | _ -> fail_at ~msg:"invalid frontmatter entry" ~line:line_no
      )
  in
  if not has_frontmatter
  then Ok (String.concat ~sep:"\n" lines, Map.empty (module String))
  else
    Result.map (parse_frontmatter 2 [] lines) ~f:(fun (fm, remaining) ->
      let fm =
        List.fold
          fm
          ~init:(Map.empty (module String))
          ~f:(fun map (key, value) -> Map.set map ~key ~data:value)
      in
      (String.concat ~sep:"\n" remaining, fm)
    )
;;

let parse_navigation_config field ~content_dir ~templates_dir =
  let* entries = expect_sequence field ~name:"navigation" ~parent:"site" in
  let load_template fm list templates =
    match Map.find fm "template" with
    | Some (Frontmatter.String path) ->
      let path = Fpath.(templates_dir // v path |> to_string) in
      ( match Map.find templates path with
        | Some tmpl -> Ok (Some tmpl, templates)
        | None ->
          let* tmpl = Template.parse_template ~path in
          let templates = Map.set templates ~key:path ~data:tmpl in
          Ok (Some tmpl, templates)
      )
    | Some _ | None -> Ok (None, templates)
  in
  List.fold_result
    entries
    ~init:([], Map.empty (module String), 0)
    ~f:(fun (list, templates, i) entry ->
      let name = "navigation." ^ Int.to_string i in
      let* fields = expect_mapping entry ~name ~parent:"site" in
      let* url = expect_navigation_url fields ~key:"url" ~parent:name in
      let* source = expect_path fields ~key:"source" ~parent:name in
      let* source = validate_navigation_source source ~content_dir in
      let* content, fm = parse_markdown_file (Fpath.to_string source) in
      let partial_page = make_page ~url ~source ~content ~frontmatter:fm in
      let* template, templates = load_template fm list templates in
      let page = partial_page ?template () in
      Ok (page :: list, templates, i + 1)
    )
  |> Result.map ~f:(fun (list, _, _) -> list)
;;

let parse_site_config field =
  let* site_config = expect_mapping field ~name:"site" in
  List.fold_result
    site_config
    ~init:(Map.empty (module String))
    ~f:(fun map v ->
      let key, value = v in
      let partial = Map.set map ~key in
      match value with
      | `String s -> Ok (partial ~data:(Frontmatter.String s))
      | `Float f -> Ok (partial ~data:(Frontmatter.Number f))
      | `Bool b -> Ok (partial ~data:(Frontmatter.Bool b))
      | _ -> Error (Printf.sprintf "unsupported value for key %s for site" key)
    )
;;

let config_of_yaml value ~config_dir =
  let* config = expect_mapping value ~name:"config" in
  let resolve_abs path =
    if Fpath.is_abs path then Ok path else Ok Fpath.(config_dir // path |> normalize)
  in
  let* output_dir = expect_path config ~key:"output_dir" |> bind resolve_abs in
  let* content_dir = expect_path config ~key:"content_dir" |> bind resolve_abs in
  let* templates_dir = expect_path config ~key:"templates_dir" |> bind resolve_abs in
  let* site_field = expect_field config ~key:"site" in
  let* site = parse_site_config site_field in
  let* navigation_field = expect_field config ~key:"navigation" in
  let* navigation =
    parse_navigation_config navigation_field ~content_dir ~templates_dir
  in
  let config : Config.config =
    { output_dir; content_dir; templates_dir; site; navigation }
  in
  Ok config
;;

let parse_config path =
  let config_dir = Fpath.(parent @@ v path) in
  let add_context reason =
    Printf.sprintf "Failed to parse config file at %s: %s" path reason
  in
  let* yaml =
    Yaml_unix.of_file (Fpath.v path)
    |> Result.map_error ~f:(function `Msg msg -> add_context msg)
  in
  config_of_yaml yaml ~config_dir |> Result.map_error ~f:(fun msg -> add_context msg)
;;
