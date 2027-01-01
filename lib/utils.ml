open Base
open Core

let rec recursively_process_dir ?cleanup dir ~f =
  let entries = Core_unix.ls_dir_detailed dir in
  List.iter entries ~f:(fun entry ->
    let path = Filename.concat dir entry.name in
    match entry.kind with
    | Some Core_unix.S_REG -> f path
    | Some Core_unix.S_DIR -> recursively_process_dir ?cleanup path ~f
    | Some _ | None -> ()
  );
  match cleanup with
  | Some f -> f dir
  | None -> ()
;;
