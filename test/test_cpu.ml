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

let%expect_test "the official riscv-tests: rv32ui and rv32um" =
  (* Built by test/riscv-tests/build.sh from a riscv-tests checkout. *)
  let names =
    Stdlib.Sys.readdir "programs/out"
    |> Array.to_list
    |> List.filter_map ~f:(String.chop_suffix ~suffix:".elf")
    |> List.filter ~f:(String.is_prefix ~prefix:"rv32u")
    |> List.sort ~compare:String.compare
  in
  let passed = ref 0 in
  List.iter names ~f:(fun name ->
    let t =
      Lockstep.run
        ~elf:("programs/out/" ^ name ^ ".elf")
        ~trace:("programs/out/" ^ name ^ ".trace")
        ()
    in
    match t.outcome with
    | Exited { value = 0x5555; trace_ends_here = true; _ } -> Int.incr passed
    | outcome -> Stdio.print_s [%sexp (name : string), (outcome : Lockstep.outcome)]);
  Stdio.printf "%d of %d pass\n" !passed (List.length names);
  [%expect {| 50 of 50 pass |}]
;;

let%expect_test "libc_test: picolibc (printf, soft-float, malloc, qsort, setjmp)" =
  (* Built by test/picolibc/build.sh. *)
  run "libc_test";
  [%expect {|
    ((Exited (steps 43251) (value 21845) (trace_ends_here true))
     (t.cycles 116314) "output as QEMU's" true)
    hello from picolibc: -42 42 beef str z     7|7    |00007
    long long: -1234567890123 123456789abc
    float: 3.142 1.234568e+04 0.0001
    snprintf: abc-123 (7) strlen 7 strcmp 0
    qsort: 1 495 990
    malloc'd string string
    longjmp returned 17
    |}]
;;
