(lang dune 3.24)

(name shaders_of_ocaml)

(generate_opam_files true)

(package
 (name shaders_of_ocaml)
 (synopsis "Shader library for OCaml")
 (depends
  (alcotest :with-test)
  (qcheck :with-test)))
