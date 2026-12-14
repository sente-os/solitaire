(lang dune 3.19)
(name solitaire)

(implicit_transitive_deps false)

(generate_opam_files true)

(maintainers "Sente")

(authors "Sente")

(license MIT)

(package
 (name solitaire)
 (allow_empty)
 (synopsis "Solitaire games, for Haiku and air/OS")
 (depends
  (ocaml
   (>= 5.5))
  (alcotest
   (and
    :with-test
    (>= 1.9.1)))
  (ocaml-lsp-server
   (and
    :with-dev-setup
    (>= 1.25.0)))
  (ocamlformat
   (and
    :with-dev-setup
    (= 0.29.0)))
  (hypha-litany
   (and
    :with-dev-setup
    (>= 1.6.0)
    (< 2.0.0)))))
