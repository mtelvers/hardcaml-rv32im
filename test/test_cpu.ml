(* Each program runs on the simulated system in lockstep with QEMU's trace:
   the pc and all 32 registers must match before every instruction, and the
   program must exit where QEMU's trace ends, with the same output. *)

open! Base
open Rv32im_sim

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
    ((Exited (steps 128) (value 21845) (trace_ends_here true)) (t.cycles 180)
     "output as QEMU's" true)
    Hello, RISC-V!
    |}]
;;

let%expect_test "alu: every ALU and M operation over awkward values" =
  run "alu";
  [%expect {|
    ((Exited (steps 43111) (value 21845) (trace_ends_here true)) (t.cycles 79602)
     "output as QEMU's" true)
    98a69810 2f54dda0 ef6316d1 d1c4884e 5b8201b5 6454a0e2 5a3ad86e cf222c6f 1586b7e7 2599dfaf 10a77dd6 a1ea1183 4331212a a0d520ea
    |}]
;;

let%expect_test "mem: loads and stores of every width and signedness" =
  run "mem";
  [%expect {|
    ((Exited (steps 2574) (value 21845) (trace_ends_here true)) (t.cycles 2979)
     "output as QEMU's" true)
    2367e484 d4a9af74
    |}]
;;

let%expect_test "sort: recursion and the stack" =
  run "sort";
  [%expect {|
    ((Exited (steps 19187) (value 21845) (trace_ends_here true)) (t.cycles 29203)
     "output as QEMU's" true)
    fffffe19 0000000e 000001f1 sorted
    |}]
;;

(* Where QEMU (our reference) legitimately differs from this core, the
   test's own verdict decides; and two tests are for features this core
   doesn't have (both optional). *)
let differs_from_qemu =
  [ "rv32mi-breakpoint", "QEMU has debug triggers; this core has none"
  ; "rv32mi-instret_overflow", "counter values"
  ; "rv32mi-lh-misaligned", "QEMU does misaligned accesses; this core traps them"
  ; "rv32mi-lw-misaligned", "the same"
  ; "rv32mi-sh-misaligned", "the same"
  ; "rv32mi-sw-misaligned", "the same"
  ; "rv32mi-ma_addr", "the same"
  ]
;;

let not_applicable =
  [ "rv32mi-pmpaddr", "needs PMP"; "rv32ui-ma_data", "needs misaligned accesses in hardware" ]
;;

let%expect_test "the official riscv-tests: rv32ui, rv32um, rv32mi (standard environment)" =
  (* Built by test/riscv-tests/build.sh from a riscv-tests checkout. *)
  let names =
    Stdlib.Sys.readdir "programs/out"
    |> Array.to_list
    |> List.filter_map ~f:(String.chop_suffix ~suffix:".elf")
    |> List.filter ~f:(fun n -> String.is_prefix n ~prefix:"rv32u" || String.is_prefix n ~prefix:"rv32mi")
    |> List.sort ~compare:String.compare
  in
  let run ~lockstep name =
    (Lockstep.run
       ~lockstep
       ~elf:("programs/out/" ^ name ^ ".elf")
       ~trace:("programs/out/" ^ name ^ ".trace")
       ())
      .outcome
  in
  let in_lockstep = ref 0
  and own_verdict = ref 0 in
  List.iter names ~f:(fun name ->
    let listed l = List.Assoc.mem l name ~equal:String.equal in
    if listed not_applicable
    then ()
    else if listed differs_from_qemu
    then (
      match run ~lockstep:false name with
      | Exited { value = 0x5555; _ } -> Int.incr own_verdict
      | outcome -> Stdio.print_s [%sexp (name : string), (outcome : Lockstep.outcome)])
    else (
      match run ~lockstep:true name with
      | Exited { value = 0x5555; trace_ends_here = true; _ } -> Int.incr in_lockstep
      | outcome -> Stdio.print_s [%sexp (name : string), (outcome : Lockstep.outcome)]));
  Stdio.printf
    "%d tests: %d pass in lockstep with QEMU, %d pass where QEMU differs, %d not applicable\n"
    (List.length names)
    !in_lockstep
    !own_verdict
    (List.length not_applicable);
  [%expect {| 67 tests: 58 pass in lockstep with QEMU, 7 pass where QEMU differs, 2 not applicable |}]
;;

let%expect_test "libc_test: picolibc (printf, soft-float, malloc, qsort, setjmp)" =
  (* Built by test/picolibc/build.sh. *)
  run "libc_test";
  [%expect {|
    ((Exited (steps 44396) (value 21845) (trace_ends_here true)) (t.cycles 80162)
     "output as QEMU's" true)
    hello from picolibc: -42 42 beef str z     7|7    |00007
    long long: -1234567890123 123456789abc
    float: 3.142 1.234568e+04 0.0001
    snprintf: abc-123 (7) strlen 7 strcmp 0
    qsort: 1 495 990
    malloc'd string string
    longjmp returned 17
    |}]
;;
