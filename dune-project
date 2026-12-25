(lang dune 3.0)
(name prism_chroma)
(generate_opam_files true)

(package
 (name prism_chroma)
 (synopsis "PRISM chromas in OCaml / Hardcaml, compiled to the STEW table")
 (depends ocaml dune hardcaml core stdio ppx_jane))
