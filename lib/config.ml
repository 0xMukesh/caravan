open Base

module Template_Node = struct
  type t =
    | Text of string
    | Escaped of string
    | Raw of string
end

type page =
  { url : string
  ; source : Fpath.t
  ; content : string
  ; frontmatter : (string, Yaml.value, String.comparator_witness) Map.t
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
  ; site : (string * Yaml.value) list
  ; navigation : page list
  }
