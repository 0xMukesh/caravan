open Base
open Stdio
open Config

let rec recursively_delete_dir dir =
  List.iter (Sys_unix.ls_dir dir) ~f:(fun entry ->
    let path = Filename_base.concat dir entry in
    if Sys_unix.is_directory_exn ~follow_symlinks:false path
    then recursively_delete_dir path
    else Sys_unix.remove path
  );
  Core_unix.rmdir dir
;;

let clean_output_dir dir =
  match Sys_unix.is_directory dir with
  | `Yes -> recursively_delete_dir dir
  | `No -> ()
  | `Unknown -> failwith (Printf.sprintf "Could not access path: %s" dir)
;;

let to_html (page : Config.page) (config : Config.config) =
  let doc = Cmarkit.Doc.of_string page.content ~strict:true in
  Cmarkit_html.of_doc doc ~safe:true
;;

let build (config : Config.config) =
  let output_dir = Fpath.to_string config.output_dir in
  clean_output_dir output_dir;
  Core_unix.mkdir output_dir;
  let values = Map.map_keys_exn (module String) config.site ~f:(fun k -> "site." ^ k) in
  List.iter config.navigation ~f:(fun page ->
    let dir = output_dir ^ page.url in
    let raw_source = Fpath.to_string page.source in
    Core_unix.mkdir_p dir;
    let values =
      Map.fold page.frontmatter ~init:values ~f:(fun ~key ~data acc ->
        Map.set acc ~key ~data
      )
    in
    let content = to_html page config in
    let values = Map.set values ~key:"content" ~data:(Frontmatter.String content) in
    let content =
      match page.template with
      | Some ast ->
        ( match Template.render_template ast values with
          | Ok v -> v
          | Error msg ->
            failwith (Printf.sprintf "Failed to render template for %s: %s" raw_source msg)
        )
      | None -> content
    in
    Out_channel.write_all (dir ^ "/index.html") ~data:content
  )
;;
