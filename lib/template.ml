open Base
open Stdio

type node =
  | Text of string
  | Escaped of string
  | Raw of string

type parse_error =
  { line : int
  ; col : int
  ; msg : string
  }

let is_ident_start = function
  | 'a' .. 'z' -> true
  | 'A' .. 'Z' -> true
  | _ -> false
;;

let is_ident_char c = is_ident_start c || Char.(c >= '0' && c <= '9') || Char.(c = '_')
let fail_at ~line ~col ~msg = Error { line; col; msg }

let parse_template tmpl =
  let n = String.length tmpl in

  let flush start stop acc =
    if stop > start
    then Text (String.sub tmpl ~pos:start ~len:(stop - start)) :: acc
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

    if name_start >= n || not (is_ident_start tmpl.[name_start])
    then fail_at ~line ~col:(i - bol) ~msg:"expected identifier"
    else (
      let name_end = ident_end name_start in
      let name = String.sub tmpl ~pos:name_start ~len:(name_end - name_start) in
      let closer_start = skip_spaces name_end in

      if not (has_at closer_start closer)
      then fail_at ~line ~col:(i - bol) ~msg:("expected " ^ closer)
      else (
        let next = closer_start + length in
        let node = if is_raw then Raw name else Escaped name in
        parse next next (line, bol) (node :: acc)
      )
    )
  in

  parse 0 0 (1, 0) []
;;
