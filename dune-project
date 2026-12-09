(lang dune 3.11)

(name doom_fpga)

(generate_opam_files true)

(license ISC)

(package
 (name doom_fpga)
 (allow_empty)
 (synopsis "A RISC-V (RV32IM) CPU in Hardcaml running Doom on the Nexys A7-100T")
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
