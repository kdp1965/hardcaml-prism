(lang dune 3.0)
(name prism_chroma)
(generate_opam_files true)
(maintainers "Ken Pettit (https://github.com/kdp1965)")
(authors "Ken Pettit")
(source (github kdp1965/hardcaml-prism))
(license Apache-2.0)

(package
 (name prism_chroma)
 (synopsis "PRISM chromas in OCaml / Hardcaml, compiled to the STEW table")
 (depends ocaml dune hardcaml core stdio ppx_jane))
