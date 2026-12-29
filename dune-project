(lang dune 3.23)

(name caravan)

(generate_opam_files true)

(source
 (github 0xmukesh/caravan))

(authors "Mukesh <mukesh@0xc84.fyi>")

(maintainers "Mukesh <mukesh@0xc84.fyi>")

(documentation https://github.com/0xmukesh/caravan)

(package
 (name caravan)
 (synopsis "A SSG to carry your Markdown files to the web")
 (depends
  ocaml
  base
  core
  core_unix
  fpath
  cmarkit
  pp_loc
  ppx_deriving

  ;; dev setup
  (ocaml-lsp-server :with-dev-setup)
  (ocamlformat :with-dev-setup)
  (utop :with-dev-setup))
 (tags
  ("ssg" "site-generator")))
