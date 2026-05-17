(lang dune 3.22)

(name new_yaks)

(using menhir 3.0)

(generate_opam_files true)

(source
 (github riichi/new_yaks))

(authors "Author Name <author@example.com>")

(maintainers "Maintainer Name <maintainer@example.com>")

(license LICENSE)

(documentation https://url/to/documentation)

(package
 (name new_yaks)
 (synopsis "A short synopsis")
 (description "A longer description")
 (depends ocaml dune menhir sedlex ppx_deriving)
 (tags ("lol" your project)))



