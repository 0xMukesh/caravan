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

let parse ?(offset = 0) ~path source =
  let n = String.length source in
  let make_loc ~start ~stop =
    Caravan_error.make_loc ~start:(start + offset) ~stop:(stop + offset)
  in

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

let find_field name tree : value option =
  List.find tree ~f:(function
    | { desc = List ({ desc = Atom key } :: _) } -> String.equal key name
    | _ -> false
  )
;;

let decode_string_field ~path name ~tree ~parent_loc =
  match find_field name tree with
  | Some { desc = List [ _; { desc = String value; loc } ] } -> Ok (value, loc)
  | Some field ->
    Error
      (make_error "expected one string value" ~source:(make_source ~path ~loc:field.loc))
  | None ->
    Error
      (make_error
         (Printf.sprintf "missing %s field" name)
         ~source:(make_source ~path ~loc:parent_loc)
      )
;;

let decode_section ~path name ~tree ~parent_loc =
  match find_field name tree with
  | Some { desc = List (_ :: fields); loc } -> Ok (fields, loc)
  | Some _ | None ->
    Error
      (make_error
         (Printf.sprintf "missing %s section" name)
         ~source:(make_source ~path ~loc:parent_loc)
      )
;;
