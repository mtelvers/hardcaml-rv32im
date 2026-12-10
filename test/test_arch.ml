(* riscv-arch-test (ACT4): the self-checking tests generated for this core's
   configuration (test/arch-test/build.sh), each run on the simulated system
   to its own verdict (passing writes 0x5555 to the test device; failing
   prints what went wrong and writes 0x13333). *)

open! Base
open Rv32im_sim

let%expect_test "riscv-arch-test" =
  let names =
    Stdlib.Sys.readdir "programs/out"
    |> Array.to_list
    |> List.filter ~f:(fun n -> String.is_prefix n ~prefix:"arch-" && String.is_suffix n ~suffix:".elf")
    |> List.sort ~compare:String.compare
  in
  let by_suite = Hashtbl.create (module String) in
  List.iter names ~f:(fun name ->
    let suite = List.nth_exn (String.split name ~on:'-') 1 in
    let t = Lockstep.run ~lockstep:false ~max_cycles:5_000_000 ~elf:("programs/out/" ^ name) () in
    let passed =
      match t.outcome with
      | Exited { value = 0x5555; _ } -> true
      | outcome ->
        Stdio.print_s [%sexp (name : string), (outcome : Lockstep.outcome)];
        let output = String.strip t.output in
        if not (String.is_empty output) then Stdio.print_endline output;
        false
    in
    Hashtbl.update by_suite suite ~f:(fun c ->
      let p, n = Option.value c ~default:(0, 0) in
      (if passed then p + 1 else p), n + 1));
  Hashtbl.to_alist by_suite
  |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b)
  |> List.iter ~f:(fun (suite, (p, n)) -> Stdio.printf "%s: %d of %d\n" suite p n);
  [%expect {|
    Exceptions: 4 of 4
    I: 39 of 39
    Interrupts: 12 of 12
    M: 8 of 8
    Sm: 29 of 29
    Zicntr: 2 of 2
    Zicsr: 6 of 6
    Zifencei: 1 of 1
    Zihpm: 2 of 2
    Zmmul: 4 of 4
    |}]
;;
