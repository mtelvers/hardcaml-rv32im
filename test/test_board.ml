(* The whole board in simulation: load a program over the UART and run it,
   with the same host-side protocol code as the real tool. The UART runs at
   4 clocks per bit to keep the simulation short. *)

open! Base
open Hardcaml
open Hardcaml_rv32im
open Rv32im_host
let clocks_per_bit = 4

(* The board with its DDR2 side as ports, for a simulated backing memory. *)
module Full = struct
  module I = struct
    type 'a t =
      { board : 'a Board.I.t
      ; dram : 'a Board.From_dram.t [@rtlprefix "from_dram_"]
      }
    [@@deriving hardcaml]
  end

  module O = struct
    type 'a t =
      { board : 'a Board.O.t
      ; pixel : 'a
      ; to_dram : 'a Board.To_dram.t [@rtlprefix "to_dram_"]
      }
    [@@deriving hardcaml]
  end

  let create ~memory (i : _ I.t) : _ O.t =
    let board, pixel, to_dram, _ = Board.create_with ~clocks_per_bit ~memory ~dram:i.dram i.board in
    { board; pixel; to_dram }
  ;;
end

module Sim = Cyclesim.With_interface (Full.I) (Full.O)

(* A [Protocol.link] that bit-bangs the simulated UART. *)
let ps2_waveform = ref (Queue.create ())

(* A keyboard sending these bytes: each frame's bits held for 40 cycles,
   the clock low for the second half (the host samples as it falls). *)
let type_ps2 bytes =
  List.iter bytes ~f:(fun b ->
    let ones = Int.popcount b in
    let frame =
      [ false ]
      @ List.init 8 ~f:(fun n -> (b lsr n) land 1 = 1)
      @ [ ones % 2 = 0; true ]
    in
    List.iter frame ~f:(fun d ->
      for _ = 1 to 20 do Queue.enqueue !ps2_waveform (true, d) done;
      for _ = 1 to 20 do Queue.enqueue !ps2_waveform (false, d) done);
    for _ = 1 to 200 do Queue.enqueue !ps2_waveform (true, true) done)
;;

let simulated_board ?(memory = System.Bram { words = 64 * 1024 }) () =
  let sim = Sim.create (Full.create ~memory) in
  let i = (Cyclesim.inputs sim).board
  and dram = (Cyclesim.inputs sim).dram
  and o = (Cyclesim.outputs sim).board
  and to_dram = (Cyclesim.outputs sim).to_dram in
  dram.csr_done := Bits.vdd;
  let backing =
    Rv32im_sim.Backing.create
      ~words:(1 lsl 20)
      ~latency:(Rv32im_sim.Backing.random_latency ~seed:1 ~max:8)
  in
  i.cpu_resetn := Bits.vdd;
  i.uart_rx := Bits.vdd;
  i.ps2_clk := Bits.vdd;
  i.ps2_data := Bits.vdd;
  (* PS/2 lines to drive, a (clock, data) per cycle; idle when empty. *)
  ps2_waveform := Queue.create ();
  let received = Queue.create () in
  let rx_count = ref 0
  and rx_byte = ref 0 in
  let cycle () =
    (match Queue.dequeue !ps2_waveform with
     | Some (c, d) ->
       i.ps2_clk := Bits.of_bool c;
       i.ps2_data := Bits.of_bool d
     | None ->
       i.ps2_clk := Bits.vdd;
       i.ps2_data := Bits.vdd);
    (match memory with
     | Bram _ -> ()
     | Cached _ ->
       Rv32im_sim.Backing.step
         backing
         ~mem_valid:to_dram.mem_valid
         ~mem_we:to_dram.mem_we
         ~mem_addr:to_dram.mem_addr
         ~mem_wdata:to_dram.mem_wdata
         ~mem_ready:dram.mem_ready
         ~mem_rvalid:dram.mem_rvalid
         ~mem_rdata:dram.mem_rdata);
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
    (true 0x5555 128 false)
    |}]
;;

let%expect_test "the program's input: echo in upper case" =
  let link, _ = simulated_board () in
  run_program link "board_echo" ~input:"hello, board\n";
  [%expect {|
    "echo> HELLO, BOARD\n"
    (true 0x5555 413 false)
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
  let ({ board = o; pixel; _ } : _ Full.O.t) = Cyclesim.outputs sim in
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
    (true 0x5555 884087 false)
    pixels 256000, lines 447, hsync 192 cycles
    wrong pixels: 0
    |}]
;;

let%expect_test "keyboard: scan codes from PS/2 to the program" =
  let link, _ = simulated_board () in
  (* A pressed and released, right arrow (extended) pressed and released,
     then a frame with bad parity (dropped), then Esc. *)
  type_ps2 [ 0x1C; 0xF0; 0x1C; 0xE0; 0x74; 0xE0; 0xF0; 0x74 ];
  List.iter [ false; true; false; false; false; false; false; false; false; true; true ]
    ~f:(fun d ->
      for _ = 1 to 20 do Queue.enqueue !ps2_waveform (true, d) done;
      for _ = 1 to 20 do Queue.enqueue !ps2_waveform (false, d) done);
  type_ps2 [ 0x76; 0xF0; 0x76 ];
  run_program link "board_keys";
  [%expect {|
    "press keys; Esc to finish\n1c\nf0 1c\ne0 74\ne0 f0 74\n76\nf0 76\n"
    (true 0x5555 702 false)
    |}]
;;

let%expect_test "with DDR2 (simulated) behind the cache: load, run, read back" =
  let memory = System.Cached { index_bits = 4; addr_bits = 20 } in
  let link, _ = simulated_board ~memory () in
  run_program link "hello";
  Stdio.print_s [%sexp (Protocol.perf link : Protocol.perf)];
  run_program link "board_echo" ~input:"through the cache\n";
  (* Written through the cache, then read back past it (16 lines: these
     two addresses share one). *)
  Protocol.write link ~address:0x8000_1000 "\x01\x02\x03\x04\x05\x06\x07\x08";
  Protocol.write link ~address:0x8000_1200 "\xAA\xBB\xCC\xDD";
  Stdio.print_s [%sexp (Protocol.read link ~address:0x8000_1000 ~words:2 : Int.Hex.t array)];
  Stdio.print_s [%sexp (Protocol.read link ~address:0x8000_1200 ~words:1 : Int.Hex.t array)];
  [%expect {|
    "Hello, RISC-V!\n"
    (true 0x5555 128 false)
    ((memory_stalls 36) (load_use 32) (redirects 21) (mul_div 0) (i_misses 0)
     (d_misses 3) (evictions 2))
    "echo> THROUGH THE CACHE\n"
    (true 0x5555 518 false)
    (0x4030201 0x8070605)
    (0xddccbbaa)
    |}]
;;
