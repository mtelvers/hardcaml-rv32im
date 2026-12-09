(* Each program runs on the simulated system in lockstep with QEMU's trace:
   the pc and all 32 registers must match before every instruction, and the
   program must exit where QEMU's trace ends, with the same output. *)

open! Base
open Doom_sim

let run name =
  let t =
    Lockstep.run
      ~elf:("programs/out/" ^ name ^ ".elf")
      ~trace:("programs/out/" ^ name ^ ".trace")
      ()
  in
  let expected = Stdio.In_channel.read_all ("programs/out/" ^ name ^ ".expected") in
  Stdio.print_s
    [%sexp
      (t.outcome : Lockstep.outcome)
    , ~~(t.cycles : int)
    , ("output as QEMU's" : string)
    , (String.equal t.output expected : bool)];
  Stdio.print_string t.output
;;

let%expect_test "hello" =
  run "hello";
  [%expect {|
    ((Exited (steps 81) (value 21845) (trace_ends_here true)) (t.cycles 179)
     "output as QEMU's" true)
    Hello, RISC-V!
    |}]
;;

let%expect_test "alu: every ALU and M operation over awkward values" =
  run "alu";
  [%expect {|
    ((Exited (steps 42658) (value 21845) (trace_ends_here true))
     (t.cycles 117825) "output as QEMU's" true)
    98a69810 2f54dda0 ef6316d1 d1c4884e 5b8201b5 6454a0e2 5a3ad86e cf222c6f 1586b7e7 2599dfaf 10a77dd6 a1ea1183 4331212a a0d520ea
    |}]
;;

let%expect_test "mem: loads and stores of every width and signedness" =
  run "mem";
  [%expect {|
    ((Exited (steps 2505) (value 21845) (trace_ends_here true)) (t.cycles 5283)
     "output as QEMU's" true)
    2367e484 d4a9af74
    |}]
;;

let%expect_test "sort: recursion and the stack" =
  run "sort";
  [%expect {|
    ((Exited (steps 19068) (value 21845) (trace_ends_here true)) (t.cycles 47528)
     "output as QEMU's" true)
    fffffe19 0000000e 000001f1 sorted
    |}]
;;
