(lang dune 3.7)

(name aoc2026)

(generate_opam_files true)

(source
 (github ElectreAAS/AOC2026))

(authors "Ambre Austen Suhamy")

(maintainers "Ambre Austen Suhamy")

(license GPL-3.0-only)

(package
 (name aoc2026)
 (synopsis "Advent of Code 2026")
 (depends
  (eio
   (>= 0.8.1))
  (eio_main
   (>= 0.8.1))
  (mtime
   (>= 2.0.0))
  (notty-community
   (>= 0.2.3))
  (ocaml
   (>= 5.0.0))
  (ocamlformat
   (and
    (= 0.30.0)
    :with-test))
  (ocaml-lsp-server :with-test)
  (alcotest
   (and
    (>= 1.0.0)
    :with-test))))
