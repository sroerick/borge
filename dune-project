(lang dune 3.17)

(name borge)

(version 2.0.0-dev)

(using menhir 3.0)

(generate_opam_files true)

(package
 (name borge)
 (synopsis "A fact store over code and specs, with rules as queries")
 (description
  "Borge 2 keeps the borge 1.0 spec language and drops the orchestration layer. One pipeline: adapters emit facts, the store holds them, every check is a query over spec facts and code facts.")
 (depends
  (ocaml (>= 5.2))
  (dune (>= 3.17))
  (cmdliner (>= 1.3))
  (sedlex (>= 3.0))
  menhir
  menhirLib
  yojson
  (alcotest :with-test)))
