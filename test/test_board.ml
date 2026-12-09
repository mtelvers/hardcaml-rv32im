(* The whole board in simulation: load a program over the UART and run it,
   with the same host-side protocol code as the real tool. The UART runs at
   4 clocks per bit to keep the simulation short. *)

open! Base
open Hardcaml
open Doom_fpga
open Doom_host
module Sim = Cyclesim.With_interface (Board.I) (Board.O)

let clocks_per_bit = 4

(* A [Protocol.link] that bit-bangs the simulated UART. *)
let simulated_link () =
  let sim = Sim.create (Board.create ~clocks_per_bit) in
  let i = Cyclesim.inputs sim
  and o = Cyclesim.outputs sim in
  i.cpu_resetn := Bits.vdd;
  i.uart_rx := Bits.vdd;
  let received = Queue.create () in
  let rx_count = ref 0
  and rx_byte = ref 0 in
  let cycle () =
    Cyclesim.cycle sim;
    let line = Bits.to_int !(o.uart_tx) in
    if !rx_count = 0
    then (if line = 0 then rx_count := 1)
    else (
      Int.incr rx_count;
      let offset = !rx_count - 1 - (clocks_per_bit / 2) in
      if offset > 0 && offset % clocks_per_bit = 0
      then (
        let bit = offset / clocks_per_bit in
        if bit <= 8 then rx_byte := !rx_byte lor (line lsl (bit - 1));
        if bit = 9
        then (
          Queue.enqueue received (Char.of_int_exn !rx_byte);
          rx_byte := 0;
          rx_count := 0)))
  in
  let send_bit b =
    i.uart_rx := Bits.of_bool b;
    for _ = 1 to clocks_per_bit do
      cycle ()
    done
  in
  let send s =
    String.iter s ~f:(fun c ->
      let c = Char.to_int c in
      send_bit false;
      for n = 0 to 7 do
        send_bit ((c lsr n) land 1 = 1)
      done;
      send_bit true)
  in
  let receive n =
    let budget = ref 2_000_000 in
    while Queue.length received < n && !budget > 0 do
      cycle ();
      Int.decr budget
    done;
    if Queue.length received < n then raise Protocol.Timeout;
    String.init n ~f:(fun _ -> Queue.dequeue_exn received)
  in
  { Protocol.send; receive }
;;

let run_program ?(input = "") link name =
  Protocol.load_elf link (Elf.read ("programs/out/" ^ name ^ ".elf"));
  link.send (Protocol.go ^ Protocol.input input);
  let output = Buffer.create 64 in
  Protocol.terminal link ~output:(Buffer.add_string output);
  let s = Protocol.status link in
  Stdio.printf "%S\n" (Buffer.contents output);
  Stdio.print_s
    [%sexp (s.exited : bool), (s.exit_value : Int.Hex.t), (s.instructions : int), (s.illegal : bool)]
;;

let%expect_test "ping" =
  let link = simulated_link () in
  Stdio.printf "%b\n" (Protocol.ping link);
  [%expect {| true |}]
;;

let%expect_test "load hello over the UART and run it" =
  let link = simulated_link () in
  run_program link "hello";
  [%expect {|
    "Hello, RISC-V!\n"
    (true 0x5555 313 false)
    |}]
;;

let%expect_test "the program's input: echo in upper case" =
  let link = simulated_link () in
  run_program link "board_echo" ~input:"hello, board\n";
  [%expect {|
    "echo> HELLO, BOARD\n"
    (true 0x5555 390 false)
    |}]
;;

let%expect_test "read memory back" =
  let link = simulated_link () in
  Protocol.write link ~address:0x8000_1000 "\x01\x02\x03\x04\x05\x06\x07\x08";
  Stdio.print_s [%sexp (Protocol.read link ~address:0x8000_1000 ~words:2 : Int.Hex.t array)];
  [%expect {| (0x4030201 0x8070605) |}]
;;
