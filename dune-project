(lang dune 3.24)

(dialect
 (name mlx)
 (implementation
  (extension mlx)
  (merlin_reader mlx)
  (preprocess
   (run mlx-pp %{input-file}))))

(using melange 1.0)

(name shaders_of_ocaml)

(generate_opam_files true)

(license MIT) ; or whichever applies
(authors "argha")
(maintainers "argha")
(source (github or-gho/shaders))
(package
 (name shaders_of_ocaml)
 (synopsis "Shader library for OCaml")
 (depends
  (alcotest :with-test)
  (qcheck :with-test)
  ppxlib
  (melange :with-dev-setup)
  (mlx :with-dev-setup)
  (reason-react :with-dev-setup)
  (reason-react-ppx :with-dev-setup)
  (melange-webapi :with-dev-setup)))
