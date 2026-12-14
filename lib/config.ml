open Base

type frontmatter =
  { title : string option
  ; description : string option
  ; pub_date : string option
  }
[@@deriving make]

let set_frontmatter_field fm key value =
  match key with
  | "title" -> { fm with title = value }
  | "description" -> { fm with description = value }
  | "pub_date" -> { fm with pub_date = value }
  | _ -> fm
;;

type page =
  { url : string
  ; source : Fpath.t
  ; content : string list
  ; frontmatter : frontmatter
  }

type site =
  { title : string
  ; description : string
  ; base_url : string
  ; navigation : page list
  }

type config =
  { output_dir : Fpath.t
  ; content_dir : Fpath.t
  ; templates_dir : Fpath.t
  ; site : site
  }
