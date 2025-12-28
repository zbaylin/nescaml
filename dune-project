(lang dune 3.20)

(generate_opam_files true)

(maintainers "Zach Baylin <zbaylin@gmail.com>")

(package
  (name ocamlnes)
  (synopsis "An NES emulator in OCaml")
  (depends
    (dune (and (>= 3.20) (< 4.0)))
    (tgls (and (>= 0.9.1) (< 1.0.0)))
    (tsdl (and (>= 1.2.0) (< 2.0.0)))
    (eio (and (>= 1.3) (< 1.4)))
    (eio_main (and (>= 1.3) (< 1.4)))
    (fmt (and (>= 0.11.0) (< 0.12.0)))
    (logs (and (>= 0.9.0) (< 0.10.0)))
  )
)
