open Base
open Stdio
open Core_unix

let build_command =
  Command.basic
    ~summary:"Generate static site"
    (let open Command.Let_syntax in
     let%map_open config =
       flag
         "--config"
         (optional_with_default "caravan.yaml" string)
         ~doc:"FILE config file (default: caravan.yaml)"
     in
     fun () ->
       match Caravan.parse_config ~path:config with
       | Ok config ->
         ( match Caravan.build config with
           | Error err -> Caravan.pp_error err
           | Ok _ -> ()
         )
       | Error err -> Caravan.pp_error err
    )
;;

let command =
  Command.group
    ~summary:"Caravan :: A SSG to carry your Markdown files to the web"
    [ ("build", build_command) ]
;;

let () = Command_unix.run command
