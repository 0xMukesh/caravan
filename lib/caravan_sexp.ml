open Caravan_error
open Base

type value =
  { desc : value_desc
  ; loc : loc
  }
[@@deriving make]

and value_desc =
  | Atom of string
  | String of string
  | List of value list

type map = (string, value, String.comparator_witness) Map.t

let ( let* ) r f = Result.bind r ~f

let is_whitespace = function
  | ' ' | '\t' | '\r' | '\n' -> true
  | _ -> false
;;

let is_atom_char ch =
  match ch with
  | '(' | ')' | '"' | ';' -> false
  | _ -> not (is_whitespace ch)
;;

let parse ?(offset = 0) source ~path =
  let n = String.length source in
  let make_loc ~start ~stop = make_loc ~start:(start + offset) ~stop:(stop + offset) in

  let has_at i s =
    let len = String.length s in
    i + len <= n && String.equal (String.sub source ~pos:i ~len) s
  in

  let rec skip_until i ~f = if i < n && f source.[i] then skip_until (i + 1) ~f else i in

  let rec skip_whitespace_and_comments i =
    let i = skip_until i ~f:is_whitespace in
    if has_at i ";"
    then
      skip_until (i + 2) ~f:(fun ch -> not (Char.equal ch '\n'))
      |> skip_whitespace_and_comments
    else i
  in

  let rec parse_value i =
    let i = skip_whitespace_and_comments i in
    if i >= n
    then
      Error
        (make_error
           "expected a value"
           ~source:(make_source ~path ~loc:(make_loc ~start:n ~stop:n))
        )
    else (
      match source.[i] with
      | '(' -> parse_list ~start:i (i + 1) []
      | ')' ->
        Error
          (make_error
             "unexpected ')'"
             ~source:(make_source ~path ~loc:(make_loc ~start:i ~stop:(i + 1)))
          )
      | ('\'' | '"') as closing -> parse_string (i + 1) ~closing
      | _ -> parse_atom i
    )
  and parse_list ~start i acc =
    let i = skip_whitespace_and_comments i in
    if i >= n
    then
      Error
        (make_error
           "unclosed list"
           ~source:(make_source ~path ~loc:(make_loc ~start ~stop:(start + 1)))
        )
    else if Char.equal source.[i] ')'
    then (
      let stop = i + 1 in
      let value = make_value ~desc:(List (List.rev acc)) ~loc:(make_loc ~start ~stop) in
      Ok (value, stop)
    )
    else
      let* value, stop = parse_value i in
      parse_list ~start stop (value :: acc)
  and parse_string i ~closing =
    let start = i - 1 in
    let stop =
      skip_until i ~f:(fun ch -> not (Char.equal ch closing || Char.equal ch '\n'))
    in
    if stop >= n || Char.equal source.[stop] '\n'
    then
      Error
        (make_error
           "unclosed string"
           ~source:(make_source ~path ~loc:(make_loc ~start ~stop))
        )
    else (
      let string = String.sub source ~pos:i ~len:(stop - i) in
      let stop = stop + 1 in
      let value = make_value ~desc:(String string) ~loc:(make_loc ~start ~stop) in
      Ok (value, stop)
    )
  and parse_atom i =
    let stop = skip_until i ~f:is_atom_char in
    let atom = String.sub source ~pos:i ~len:(stop - i) in
    let value = make_value ~desc:(Atom atom) ~loc:(make_loc ~start:i ~stop) in
    Ok (value, stop)
  in

  let rec aux i acc =
    let i = skip_whitespace_and_comments i in
    if i >= n
    then Ok (List.rev acc)
    else
      let* value, stop = parse_value i in
      aux stop (value :: acc)
  in

  aux 0 []
;;

let find_field name tree ~path =
  let rec aux tree acc =
    match tree with
    | { desc = List ({ desc = Atom key; loc } :: values) } :: rest ->
      if String.equal key name
      then (
        match acc with
        | Some _ -> Error (make_error "duplicate field" ~source:(make_source ~path ~loc))
        | None -> aux rest (Some (values, loc))
      )
      else aux rest acc
    | _ :: rest -> aux rest acc
    | [] -> Ok acc
  in
  aux tree None
;;

let decode_field name ~tree ~f ~path ~parent =
  let* result = find_field name tree ~path in
  match result with
  | Some (values, loc) -> f values ~loc ~path
  | None ->
    Error (make_error ("missing field: " ^ name) ~source:(make_source ~path ~loc:parent))
;;

let decode_section values ~loc ~path = Ok (values, loc)

let decode_string values ~loc ~path =
  match values with
  | [ { desc = String value; loc } ] -> Ok (value, loc)
  | _ -> Error (make_error "expected a string value" ~source:(make_source ~path ~loc))
;;

let decode_map values ~loc ~path =
  let rec resolve_key_and_value parent value =
    match value with
    | { desc = List [ { desc = Atom key }; value ] } ->
      resolve_key_and_value (parent ^ "." ^ key) value
    | { desc = String _ } as value -> Ok (parent, value)
    | _ ->
      Error
        (make_error "expected a key-value form" ~source:(make_source ~path ~loc:value.loc))
  in
  List.fold_result
    values
    ~init:(Map.empty (module String))
    ~f:(fun acc value ->
      match value.desc with
      | List [ { desc = Atom key }; value ] ->
        let* key, value = resolve_key_and_value key value in
        Ok (Map.set acc ~key ~data:value)
      | _ -> Ok acc
    )
;;
