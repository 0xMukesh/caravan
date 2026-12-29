open Base

type loc =
  { start : int
  ; stop : int
  }
[@@deriving make]

type source =
  { path : string
  ; loc : loc
  }
[@@deriving make]

type t =
  { reason : string
  ; source : source option
  }

let make_error ?source reason = { reason; source }

let pp error =
  let ppf = Stdlib.Format.std_formatter in
  Stdlib.Format.fprintf ppf "error: %s@\n" error.reason;
  Option.iter error.source ~f:(fun { path; loc } ->
    Stdlib.Format.fprintf ppf "source: %s@\n" path;
    try
      let input = Pp_loc.Input.file path in
      let loc =
        (Pp_loc.Position.of_offset loc.start, Pp_loc.Position.of_offset loc.stop)
      in
      Pp_loc.pp ~max_lines:5 ~input ppf [ loc ]
    with
    | Sys_error msg -> Stdlib.Format.fprintf ppf "unable to read source: %s@." msg
  );
  Stdlib.Format.pp_print_flush ppf ()
;;
