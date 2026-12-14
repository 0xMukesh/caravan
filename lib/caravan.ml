open Base
open Stdio

type page =
  { url : string
  ; source : Fpath.t
  }

type site =
  { title : string
  ; description : string
  ; base_url : string
  ; navigation : page list
  }

type config =
  { output_dir : Fpath.t
  ; content_dir : Fpath.t
  ; templates_dir : Fpath.t
  ; site : site
  }

(* Utility functions *)
let ( let* ) result f = Result.bind result ~f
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
  let raw_path = Fpath.to_string path in
  if not (Fpath.has_ext ".md" path)
  then Error (Printf.sprintf "expected a markdown file for source: %s" raw_path)
  else (
    let file_path = Fpath.(append content_dir path |> to_string) in
    match Sys_unix.file_exists file_path with
    | `Yes -> Ok path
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
let parse_navigation field ~content_dir =
  let* entries = expect_sequence field ~name:"navigation" ~parent:"site" in
  List.mapi entries ~f:(fun i entry ->
    let name = "navigation." ^ Int.to_string i in
    let* fields = expect_mapping entry ~name ~parent:"site" in
    let* url = expect_navigation_url fields ~key:"url" ~parent:name in
    let* source = expect_path fields ~key:"source" ~parent:name in
    let* source = validate_navigation_source source ~content_dir in
    Ok { url; source }
  )
  |> Result.all
;;

let parse_site_config field ~content_dir =
  let parent = "site" in
  let* site_config = expect_mapping field ~name:"site" in
  let* title = expect_string_field site_config ~key:"title" ~parent in
  let* description = expect_string_field site_config ~key:"description" ~parent in
  let* base_url = expect_string_field site_config ~key:"base_url" ~parent in
  let* navigation_field = expect_field site_config ~key:"navigation" ~parent in
  let* navigation = parse_navigation navigation_field ~content_dir in
  Ok { title; description; base_url; navigation }
;;

let config_of_yaml value ~config_dir =
  let* config = expect_mapping value ~name:"config" in
  let resolve_abs path =
    if Fpath.is_abs path then Ok path else Ok (Fpath.append config_dir path)
  in
  let* output_dir = expect_path config ~key:"output_dir" |> bind resolve_abs in
  let* content_dir = expect_path config ~key:"content_dir" |> bind resolve_abs in
  let* templates_dir = expect_path config ~key:"templates_dir" |> bind resolve_abs in
  let* site_field = expect_field config ~key:"site" in
  let* site = parse_site_config site_field ~content_dir in
  Ok { output_dir; content_dir; templates_dir; site }
;;

let parse_config path =
  let config_dir = Fpath.(parent @@ v path) in
  match Yaml_unix.of_file (Fpath.v path) with
  | Ok v -> config_of_yaml v ~config_dir
  | Error err -> Error ("Failed to parse config file: " ^ path)
;;
