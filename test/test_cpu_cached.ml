(* The same programs, in lockstep with QEMU, with memory behind the cache:
   a tiny one (16 lines, 512 bytes), so that nearly everything misses,
   evicts and refills, and a backing memory taking 0 to 8 cycles to answer
   each request. *)

open! Base
open Hardcaml_rv32im
open Rv32im_sim

let memory = System.Cached { index_bits = 4; addr_bits = 18 }

let run name =
  Lockstep.run
    ~memory
    ~backing_words:(1 lsl 18)
    ~latency:(Backing.random_latency ~seed:(String.hash name) ~max:8)
    ~max_cycles:20_000_000
    ~elf:("programs/out/" ^ name ^ ".elf")
    ~trace:("programs/out/" ^ name ^ ".trace")
    ()
;;

let%expect_test "every lockstep program through the cache" =
  let names =
    Stdlib.Sys.readdir "programs/out"
    |> Array.to_list
    |> List.filter_map ~f:(String.chop_suffix ~suffix:".trace")
    |> List.filter ~f:(fun name ->
      (* As in Test_cpu: these are checked there by their own verdict. *)
      not
        (List.Assoc.mem Test_cpu.differs_from_qemu name ~equal:String.equal
         || List.Assoc.mem Test_cpu.not_applicable name ~equal:String.equal))
    |> List.sort ~compare:String.compare
  in
  let passed = ref 0
  and cycles = ref 0 in
  List.iter names ~f:(fun name ->
    let t = run name in
    let expected =
      let file = "programs/out/" ^ name ^ ".expected" in
      if Stdlib.Sys.file_exists file then Stdio.In_channel.read_all file else ""
    in
    match t.outcome with
    | Exited { trace_ends_here = true; value = 0x5555; _ } when String.equal t.output expected ->
      Int.incr passed;
      cycles := !cycles + t.cycles
    | outcome -> Stdio.print_s [%sexp (name : string), (outcome : Lockstep.outcome)]);
  Stdio.printf "%d of %d match QEMU\n" !passed (List.length names);
  [%expect {| 63 of 63 match QEMU |}]
;;
