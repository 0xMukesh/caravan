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
       let config = Caravan.parse_config config in
       match config with
       | Ok v -> print_endline "yay"
       | Error msg -> eprintf "%s\n" msg
    )
;;

let command =
  Command.group
    ~summary:"Caravan :: A SSG to carry your Markdown files to the web"
    [ ("build", build_command) ]
;;

let () = Command_unix.run command
