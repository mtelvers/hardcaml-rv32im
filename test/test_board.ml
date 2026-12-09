(* The whole board in simulation: load a program over the UART and run it,
   with the same host-side protocol code as the real tool. The UART runs at
   4 clocks per bit to keep the simulation short. *)

open! Base
open Hardcaml
open Doom_fpga
open Doom_host
module Sim = Cyclesim.With_interface (Board.I) (Board.With_pixel)

let clocks_per_bit = 4

(* A [Protocol.link] that bit-bangs the simulated UART. *)
let simulated_board () =
  let sim = Sim.create (Board.With_pixel.create ~clocks_per_bit) in
  let i = Cyclesim.inputs sim
  and o = (Cyclesim.outputs sim).board in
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
    let budget = ref 20_000_000 in
    while Queue.length received < n && !budget > 0 do
      cycle ();
      Int.decr budget
    done;
    if Queue.length received < n then raise Protocol.Timeout;
    String.init n ~f:(fun _ -> Queue.dequeue_exn received)
  in
  { Protocol.send; receive }, sim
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
  let link, _ = simulated_board () in
  Stdio.printf "%b\n" (Protocol.ping link);
  [%expect {| true |}]
;;

let%expect_test "load hello over the UART and run it" =
  let link, _ = simulated_board () in
  run_program link "hello";
  [%expect {|
    "Hello, RISC-V!\n"
    (true 0x5555 81 false)
    |}]
;;

let%expect_test "the program's input: echo in upper case" =
  let link, _ = simulated_board () in
  run_program link "board_echo" ~input:"hello, board\n";
  [%expect {|
    "echo> HELLO, BOARD\n"
    (true 0x5555 271 false)
    |}]
;;

let%expect_test "read memory back" =
  let link, _ = simulated_board () in
  Protocol.write link ~address:0x8000_1000 "\x01\x02\x03\x04\x05\x06\x07\x08";
  Stdio.print_s [%sexp (Protocol.read link ~address:0x8000_1000 ~words:2 : Int.Hex.t array)];
  [%expect {| (0x4030201 0x8070605) |}]
;;

(* One frame from the VGA outputs, 640x400 as 12-bit colours, from the
   start of the next vertical sync; and the sync timing seen meanwhile. *)
let capture_frame (sim : Sim.t) =
  let ({ board = o; pixel } : _ Board.With_pixel.t) = Cyclesim.outputs sim in
  let get s = Bits.to_int !s in
  let cycle () = Cyclesim.cycle sim in
  while get o.vga_vs = 0 do cycle () done;
  let image = Array.create ~len:(640 * 400) 0 in
  let n = ref 0
  and lines = ref 0
  and hsync_low = ref 0
  and last_hs = ref (get o.vga_hs) in
  (* Until the next vertical sync: one whole frame. *)
  while get o.vga_vs = 1 do cycle () done;
  while get o.vga_vs = 0 do
    if get pixel = 1
    then (
      image.(!n) <- (get o.vga_r lsl 8) lor (get o.vga_g lsl 4) lor get o.vga_b;
      Int.incr n);
    if get o.vga_hs = 0 && !lines = 1 then Int.incr hsync_low;
    if !last_hs = 1 && get o.vga_hs = 0 then Int.incr lines;
    last_hs := get o.vga_hs;
    cycle ()
  done;
  image, !n, !lines, !hsync_low
;;

let%expect_test "video: draw over the UART-loaded program, read the VGA outputs" =
  let link, sim = simulated_board () in
  run_program link "board_video";
  let image, pixels, lines, hsync_cycles = capture_frame sim in
  Stdio.printf "pixels %d, lines %d, hsync %d cycles\n" pixels lines hsync_cycles;
  let colour i = (((i lsr 4) land 15) lsl 8) lor ((((255 - i) lsr 4) land 15) lsl 4) lor (((i * 4) land 255) lsr 4) in
  let wrong = ref 0 in
  for y = 0 to 399 do
    for x = 0 to 639 do
      let index = ((x / 2) lxor (y / 2)) land 255 in
      if image.((y * 640) + x) <> colour index then Int.incr wrong
    done
  done;
  Stdio.printf "wrong pixels: %d\n" !wrong;
  (* VIDEO_PPM=path: write the frame out, to look at. *)
  Option.iter (Sys.getenv "VIDEO_PPM") ~f:(fun path ->
    Stdio.Out_channel.with_file path ~f:(fun oc ->
      Stdio.Out_channel.fprintf oc "P6 640 400 15\n";
      Array.iter image ~f:(fun c ->
        Stdio.Out_channel.output_char oc (Char.of_int_exn (c lsr 8));
        Stdio.Out_channel.output_char oc (Char.of_int_exn ((c lsr 4) land 15));
        Stdio.Out_channel.output_char oc (Char.of_int_exn (c land 15)))));
  [%expect {|
    "drawn\n"
    (true 0x5555 921781 false)
    pixels 256000, lines 447, hsync 192 cycles
    wrong pixels: 0
    |}]
;;
