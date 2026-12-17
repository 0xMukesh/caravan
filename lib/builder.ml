open Base
open Stdio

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
  | `Unknown -> eprintf "could not check path: %s" dir
;;

let to_html (page : Config.page) (config : Config.config) =
  let esc s =
    let b = Buffer.create (String.length s) in
    Cmarkit_html.buffer_add_html_escaped_string b s;
    Buffer.contents b
  in
  let fm = page.frontmatter in
  let title =
    match fm.title with
    | Some t -> Printf.sprintf "%s | %s" t config.site.title
    | None -> config.site.title
  in
  let description =
    match fm.description with
    | Some d -> Printf.sprintf {|<meta name="description" content="%s"></meta>|} (esc d)
    | None -> ""
  in
  let doc = Cmarkit.Doc.of_string page.content ~strict:true in
  let body = Cmarkit_html.of_doc doc ~safe:true in
  Printf.sprintf
    {|<!doctype html>
<html lang="en">
  <head>
    <meta charset="utf-8">
    <meta name="viewport" content="width=device-width, initial-scale=1">
    <title>%s</title>
    %s
  </head>
  <body>
    %s
  </body>
</html>|}
    (esc title)
    description
    body
;;

let build (config : Config.config) =
  let output_dir = Fpath.to_string config.output_dir in
  clean_output_dir output_dir;
  Core_unix.mkdir output_dir;
  List.iter config.site.navigation ~f:(fun page ->
    let dir = output_dir ^ page.url in
    Core_unix.mkdir_p dir;
    Out_channel.write_all (dir ^ "/index.html") ~data:(to_html page config)
  )
;;
