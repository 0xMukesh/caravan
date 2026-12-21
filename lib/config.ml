open Base

module Template_Node = struct
  type t =
    | Text of string
    | Escaped of string
    | Raw of string
end

module Frontmatter = struct
  type t =
    | String of string
    | Number of float
    | Bool of bool

  let of_string s =
    match s with
    | "true" -> Bool true
    | "false" -> Bool false
    | _ ->
      ( match Float.of_string_opt s with
        | Some n -> Number n
        | None -> String s
      )
  ;;

  let to_string fm_value =
    match fm_value with
    | String s -> s
    | Number n -> Float.to_string n
    | Bool b -> Bool.to_string b
  ;;
end

type page =
  { url : string
  ; source : Fpath.t
  ; content : string
  ; frontmatter : (string, Frontmatter.t, String.comparator_witness) Map.t
  ; template : Template_Node.t list option
  }
[@@deriving make]

type site =
  { title : string
  ; description : string
  }

type config =
  { output_dir : Fpath.t
  ; content_dir : Fpath.t
  ; templates_dir : Fpath.t
  ; site : (string, Frontmatter.t, String.comparator_witness) Map.t
  ; navigation : page list
  }
