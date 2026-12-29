open Caravan_error
open Base

type node =
  { desc : node_desc
  ; loc : loc
  }
[@@deriving make]

and node_desc =
  | Text of string
  | Raw of string
  | Escaped of string

type value =
  | String of string
  | Number of float
  | Boolean of bool

let ( let* ) r f = Result.bind r ~f

let value_to_string = function
  | String s -> s
  | Number n -> Float.to_string n
  | Boolean b -> Bool.to_string b
;;

let is_ident_start = function
  | 'a' .. 'z' | 'A' .. 'Z' -> true
  | _ -> false
;;

let is_ident_char c = is_ident_start c || Char.((c >= '0' && c <= '9') || c = '_')

let is_identifier_part s =
  (not (String.is_empty s)) && is_ident_start s.[0] && String.for_all s ~f:is_ident_char
;;

let is_identifier s =
  String.split_on_chars s ~on:[ '.' ] |> List.for_all ~f:is_identifier_part
;;

let parse_template ~path tmpl =
  let n = String.length tmpl in

  let check condition ~start ~stop ~msg =
    if condition
    then Ok ()
    else
      Error (make_error ~reason:msg ~source:(Some { path; loc = make_loc ~start ~stop }))
  in

  let flush start stop acc =
    if stop > start
    then (
      let desc = Text (String.sub tmpl ~pos:start ~len:(stop - start)) in
      let loc = make_loc ~start ~stop in
      make_node ~desc ~loc :: acc
    )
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
    if i < n && (is_ident_char tmpl.[i] || Char.equal tmpl.[i] '.')
    then ident_end (i + 1)
    else i
  in

  let rec parse i start acc =
    if i >= n
    then Ok (List.rev (flush start i acc))
    else if has_at i "{{"
    then parse_tag i start acc
    else parse (i + 1) start acc
  and parse_tag i start acc =
    let acc = flush start i acc in
    let is_raw_tag = has_at i "{{{" in
    let tag_length = if is_raw_tag then 3 else 2 in
    let tag_exp_closer = if is_raw_tag then "}}}" else "}}" in
    let name_start = skip_spaces (i + tag_length) in

    let* () =
      check
        (name_start < n && is_ident_start tmpl.[name_start])
        ~msg:"expected identifier"
        ~start:name_start
        ~stop:(min n (name_start + 1))
    in

    let name_end = ident_end name_start in
    let name = String.sub tmpl ~pos:name_start ~len:(name_end - name_start) in

    let* () =
      check
        (is_identifier name)
        ~msg:"invalid identifier"
        ~start:name_start
        ~stop:name_end
    in

    let tag_closer_start = skip_spaces name_end in

    let* () =
      check
        (has_at tag_closer_start tag_exp_closer)
        ~msg:("expected " ^ tag_exp_closer)
        ~start:tag_closer_start
        ~stop:(min n (tag_closer_start + 1))
    in

    let next = tag_closer_start + tag_length in
    let desc = if is_raw_tag then Raw name else Escaped name in
    let loc = make_loc ~start:i ~stop:next in
    let node = make_node ~desc ~loc in
    parse next next (node :: acc)
  in
  parse 0 0 []
;;

let render_template ~source ast values =
  let escape_html s =
    let buf = Buffer.create (String.length s) in
    Cmarkit_html.buffer_add_html_escaped_string buf s;
    Buffer.contents buf
  in
  let lookup_value name node =
    match Map.find values name with
    | Some value -> Ok (value_to_string value)
    | None ->
      Error
        (make_error
           ~reason:"missing value"
           ~source:(Some { path = source; loc = node.loc })
        )
  in
  let* acc =
    List.fold_result ast ~init:[] ~f:(fun acc node ->
      match node with
      | { desc = Text v; _ } -> Ok (v :: acc)
      | { desc = Escaped name; _ } ->
        Result.map (lookup_value name node) ~f:(fun value -> escape_html value :: acc)
      | { desc = Raw name; _ } ->
        Result.map (lookup_value name node) ~f:(fun value -> value :: acc)
    )
  in
  Ok (List.rev acc |> String.concat ~sep:"")
;;
