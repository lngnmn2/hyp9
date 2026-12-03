(lang dune 3.0)
(name hl_assistant)
(generate_opam_files true)
(source (github user/hl_assistant))
(package
 (name hl_assistant)
 (synopsis "Hyperliquid Trading Assistant CLI")
 (description "Pure-functional OCaml 5 CLI and REPL for Hyperliquid leveraged futures trading")
 (depends
  (ocaml (>= 5.5.1))
  core
  core_unix
  ppx_let
  yojson
  msgpck
  zarith
  uunf
  uutf
  uucp
  (alcotest :with-test)
  (qcheck :with-test)
  (qcheck-alcotest :with-test)
 )
)
