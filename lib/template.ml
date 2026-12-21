open Base
open Stdio
open Config

let ( let* ) r f = Result.bind r ~f

let is_ident_start = function
  | 'a' .. 'z' -> true
  | 'A' .. 'Z' -> true
  | _ -> false
;;

let is_ident_char c =
  is_ident_start c || Char.((c >= '0' && c <= '9') || c = '_' || c = '.')
;;

let is_identifier s =
  (not (String.is_empty s)) && is_ident_start s.[0] && String.for_all s ~f:is_ident_char
;;

let parse_template ~path =
  let tmpl = In_channel.read_all path in
  let n = String.length tmpl in

  let fail_at ~line ~col ~msg =
    Error
      (Printf.sprintf
         "failed to parse template %s at line %d col %d: %s"
         path
         line
         col
         msg
      )
  in
  let check condition ~line ~col ~msg =
    if condition then Ok () else fail_at ~line ~col ~msg
  in
  let flush start stop acc =
    if stop > start
    then Template_Node.Text (String.sub tmpl ~pos:start ~len:(stop - start)) :: acc
    else acc
  in
  let has_at i str =
    let len = String.length str in
    i + len <= n && String.equal (String.sub tmpl ~pos:i ~len) str
  in
  let rec skip_spaces i =
    if i < n && Char.equal tmpl.[i] ' ' then skip_spaces (i + 1) else i
  in
  let rec ident_end i =
    if i < n && is_ident_char tmpl.[i] then ident_end (i + 1) else i
  in

  let rec parse i start (line, bol) acc =
    if i >= n
    then Ok (List.rev (flush start i acc))
    else if Char.equal tmpl.[i] '\n'
    then parse (i + 1) start (line + 1, i + 1) acc
    else if has_at i "{{"
    then parse_tag i start (line, bol) acc
    else parse (i + 1) start (line, bol) acc
  and parse_tag i start (line, bol) acc =
    let acc = flush start i acc in
    let is_raw = has_at i "{{{" in
    let length = if is_raw then 3 else 2 in
    let closer = if is_raw then "}}}" else "}}" in
    let name_start = skip_spaces (i + length) in
    let col = i - bol + length + 1 in

    let* () =
      check
        (name_start < n && is_ident_char tmpl.[name_start])
        ~line
        ~col
        ~msg:"expected identifier"
    in

    let name_end = ident_end name_start in
    let name = String.sub tmpl ~pos:name_start ~len:(name_end - name_start) in

    let* () =
      check
        (List.for_all (String.split ~on:'.' name) ~f:is_identifier)
        ~line
        ~col:(col + String.length name)
        ~msg:("invalid syntax: " ^ name)
    in

    let closer_start = skip_spaces name_end in

    let* () =
      check
        (has_at closer_start closer)
        ~line
        ~col:(col + String.length name)
        ~msg:("expected" ^ closer)
    in

    let next = closer_start + length in
    let node = if is_raw then Template_Node.Raw name else Template_Node.Escaped name in
    parse next next (line, bol) (node :: acc)
  in

  parse 0 0 (1, 0) []
;;

let render_template ast values =
  let rec lookup_value name values =
    match String.lsplit2 name ~on:'.' with
    | Some (name, rest) ->
      ( match Map.find values name with
        | Some (`O values) -> lookup_value rest (Map.of_alist_exn (module String) values)
        | _ -> Error (Printf.sprintf "expected an object for %s" name)
      )
    | None ->
      ( match Map.find values name with
        | Some (`String s) -> Ok s
        | Some (`Bool b) -> Ok (Bool.to_string b)
        | Some (`Float f) -> Ok (Float.to_string f)
        | Some _ -> Error (Printf.sprintf "unsupported value: %s" name)
        | None -> Error (Printf.sprintf "missing value for %s identifier" name)
      )
  in
  let* acc =
    List.fold_result ast ~init:[] ~f:(fun acc node ->
      match node with
      | Template_Node.Text v -> Ok (v :: acc)
      | Template_Node.Escaped name ->
        Result.map (lookup_value name values) ~f:(fun value ->
          Utils.escape_html value :: acc
        )
      | Template_Node.Raw name ->
        Result.map (lookup_value name values) ~f:(fun value -> value :: acc)
    )
  in
  Ok (List.rev acc |> String.concat ~sep:"")
;;
