type frontmatter =
  { title : string option
  ; description : string option
  ; date : string option
  ; template : string option
  }
[@@deriving make]

type page =
  { url : string
  ; source : Fpath.t
  ; content : string
  ; frontmatter : frontmatter
  }

type site =
  { title : string
  ; description : string
  ; navigation : page list
  }

type config =
  { output_dir : Fpath.t
  ; content_dir : Fpath.t
  ; templates_dir : Fpath.t
  ; site : site
  }

let set_frontmatter_field (fm : frontmatter) key value =
  match key with
  | "title" -> { fm with title = value }
  | "description" -> { fm with description = value }
  | "date" -> { fm with date = value }
  | "template" -> { fm with template = value }
  | _ -> fm
;;
