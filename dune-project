(lang dune 3.24)

(name caml2lama)

(generate_opam_files true)

(package
 (name caml2lama)
 (synopsis "Translate OCaml source code to Lama")
 (depends
  (ocaml (= 5.5.2))
  (cmdliner (>= 2.0.0))))
