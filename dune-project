(lang dune 3.11)

(name hardcaml_rv32im)

(generate_opam_files true)

(license MIT)

(package
 (name hardcaml_rv32im)
 (allow_empty)
 (synopsis "An RV32IM RISC-V core in Hardcaml, verified against QEMU and the architecture tests; it runs Doom on the Nexys A7-100T")
 (depends
  (ocaml
   (>= 5.3.0))
  (hardcaml
   (and
    (>= v0.17)
    (< v0.18~)))
  (ppx_hardcaml
   (and
    (>= v0.17)
    (< v0.18~)))
  (ppx_jane
   (and
    (>= v0.17)
    (< v0.18~)))
  (stdio
   (and
    (>= v0.17)
    (< v0.18~)))
  (ppx_expect
   (and
    (>= v0.17)
    (< v0.18~)
    :with-test))))
