(* The Nexys A7 top level: the system (core, block RAM) with the board's
   devices, and the USB-UART to the host.

   While the core is stopped the host sends fixed 9-byte packets, as ZINC's
   board did: command (1 byte), address (4 bytes, big-endian), data (4).

   'D'  write the word [data] at byte address [address]
   'Y'  bulk write: [data] words (1..65535) from [address] follow, 4 bytes
        each, little-endian (as they are in memory), with no framing
   'B'  read [data] words from [address]        -> 4 bytes each, little-endian
   'G'  start the core at 0x80000000: from here on, see below
   'S'  status                                   -> 24 bytes, big-endian:
        flags (bit 0 running, 1 halted, 2 illegal instruction, 3 exited),
        3 zero bytes, pc, instruction, cycles, instructions, exit value
   'X'  stop the core
   'P'  ping                                     -> "RV32"

   While the core runs, the link is the program's terminal: bytes the
   program writes to its UART go to the host as they are, and bytes from the
   host arrive in its UART. 0xFE escapes: from the board, 0xFE 0xFE is a
   0xFE the program wrote and 0xFE 0x01 says the program has stopped (the
   host then asks for 'S'); from the host, 0xFE 0xFE is a 0xFE for the
   program and 0xFE 'X' stops it.

   The program's devices (QEMU virt's addresses, so programs run there too):
   - UART at 0x10000000: writing its first register sends a byte (the core
     waits if the 64-byte output buffer is full); reading it takes a byte
     the host sent; its line status register (0x10000005) says whether
     there's input (bit 0) and room for output (bits 5, 6);
   - the test device at 0x100000: writing it stops the program;
   - a 64-bit timer at 0x0200BFF8 (CLINT's mtime), counting at 10 MHz;
   - video at 0x40000000: a 320x200 framebuffer, palette and frame count
     (see Video);
   - the keyboard at 0x40030000: reading it takes the next byte the
     keyboard sent (PS/2 scan code set 2: a key's code when pressed, 0xF0
     then its code when released, 0xE0 before extended keys) as 0x100 |
     byte, or 0 if there's none. Up to 64 are kept.

   LEDs: 0 running, 1 halted, 2 illegal instruction, 3 exited. The 7-segment
   display shows the instructions executed, in hex. *)

open! Base
open Hardcaml
open Signal

module I = struct
  type 'a t =
    { clock : 'a [@rtlname "CLK100MHZ"]
    ; cpu_resetn : 'a [@rtlname "CPU_RESETN"]
    ; uart_rx : 'a [@rtlname "UART_TXD_IN"] (* named from the host's side *)
    ; ps2_clk : 'a [@rtlname "PS2_CLK"]
    ; ps2_data : 'a [@rtlname "PS2_DATA"]
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { led : 'a [@bits 16] [@rtlname "LED"]
    ; uart_tx : 'a [@rtlname "UART_RXD_OUT"]
    ; an : 'a [@bits 8] [@rtlname "AN"]
    ; ca : 'a [@rtlname "CA"]
    ; cb : 'a [@rtlname "CB"]
    ; cc : 'a [@rtlname "CC"]
    ; cd : 'a [@rtlname "CD"]
    ; ce : 'a [@rtlname "CE"]
    ; cf : 'a [@rtlname "CF"]
    ; cg : 'a [@rtlname "CG"]
    ; dp : 'a [@rtlname "DP"]
    ; vga_r : 'a [@bits 4] [@rtlname "VGA_R"]
    ; vga_g : 'a [@bits 4] [@rtlname "VGA_G"]
    ; vga_b : 'a [@bits 4] [@rtlname "VGA_B"]
    ; vga_hs : 'a [@rtlname "VGA_HS"]
    ; vga_vs : 'a [@rtlname "VGA_VS"]
    }
  [@@deriving hardcaml]
end

module State = struct
  type t =
    | Receive
    | Command
    | Bulk
    | Peek_address
    | Peek_data
    | Respond
    | Respond_wait
    | Run
    | Stop_escape
    | Stop_code
  [@@deriving compare, enumerate, sexp_of]
end

let uart_base = 0x1000_0000
let test_base = 0x0010_0000
let mtime_base = 0x0200_BFF8
let video_base = 0x4000_0000
let keyboard_base = 0x4003_0000
let escape = 0xFE
let response_bytes = 24

let create_with_pixel
  ?(clocks_per_bit = 25)
  ?(timeout = 5_000_000)
  ?(ram_words = 64 * 1024)
  ?(cycles_per_tick = 5) (* 50 MHz / 10 MHz *)
  (i : _ I.t)
  : _ O.t * _
  =
  let open Always in
  (* The reset button (and, on the FPGA, the MMCM's LOCKED) synchronised. *)
  let reset =
    let free = Reg_spec.create ~clock:i.clock () in
    reg free (reg free ~:(i.cpu_resetn))
  in
  let spec = Reg_spec.create ~clock:i.clock ~clear:reset () in
  let fifo ~capacity ~wr ~d ~rd =
    Fifo.create ~showahead:true ~capacity ~clock:i.clock ~clear:reset ~wr ~d ~rd ()
  in
  (* Bytes from the host, waiting for the state machine. *)
  let uart = Uart.Rx.create ~clocks_per_bit spec i.uart_rx in
  let rx_take = Variable.wire ~default:gnd in
  let rx_fifo = fifo ~capacity:32 ~wr:uart.valid ~d:uart.data ~rd:rx_take.value in
  let rx_valid = ~:(rx_fifo.empty)
  and rx_data = rx_fifo.q in
  let sm = State_machine.create (module State) spec in
  let reg width = Variable.reg spec ~width in
  let packet = reg 72 in
  let received = reg 4 in
  let idle = reg (Int.ceil_log2 (timeout + 1)) in
  let peek_addr = reg 32 in
  let peek_left = reg 16 in
  let response = reg (8 * response_bytes) in
  let to_send = reg 5 in
  let bulk_addr = reg 32 in
  let bulk_left = reg 16 in
  let bulk_word = reg 32 in
  let bulk_bytes = reg 2 in
  let load_we = Variable.wire ~default:gnd in
  let load_addr = Variable.wire ~default:(zero 32) in
  let load_data = Variable.wire ~default:(zero 32) in
  let start = Variable.wire ~default:gnd in
  let core_reset = Variable.wire ~default:gnd in
  let send = Variable.wire ~default:gnd in
  let send_data = Variable.wire ~default:(zero 8) in
  let host_escape = reg 1 in
  let out_escape = reg 1 in
  let exited = reg 1 in
  let exit_value = reg 32 in
  let command = sel_top packet.value 8 in
  let address = packet.value.:[63, 32] in
  let data = packet.value.:[31, 0] in
  (* The program's UART: input from the host, output to it. *)
  let prog_in_push = Variable.wire ~default:gnd in
  let prog_in_data = Variable.wire ~default:(zero 8) in
  let prog_in_pop = wire 1 in
  let prog_in =
    fifo ~capacity:64 ~wr:prog_in_push.value ~d:prog_in_data.value ~rd:prog_in_pop
  in
  let prog_out_push = wire 1
  and prog_out_data = wire 8 in
  let prog_out_pop = Variable.wire ~default:gnd in
  let prog_out = fifo ~capacity:64 ~wr:prog_out_push ~d:prog_out_data ~rd:prog_out_pop.value in
  (* The timer: 10 MHz, from a prescaler. *)
  let tick = Variable.reg spec ~width:(Int.ceil_log2 (cycles_per_tick + 1)) in
  let mtime = Variable.reg spec ~width:64 in
  (* RAM addresses: byte address -> word index. *)
  let ram_word a = srl (a -: of_int ~width:32 System.ram_base) 2 in
  let video_write = Video.Write.Of_signal.wires () in
  let video = Video.create ~clock:i.clock ~clear:reset video_write in
  let keyboard = Ps2.create spec ~ps2_clk:i.ps2_clk ~ps2_data:i.ps2_data in
  let key_pop = wire 1 in
  let keys = fifo ~capacity:64 ~wr:keyboard.valid ~d:keyboard.data ~rd:key_pop in
  let device_exit = wire 1
  and device_exit_value = wire 32 in
  let system, _bus =
    System.create
      ~ram_words
      { System.I.clock = i.clock
      ; clear = reset |: core_reset.value
      ; start = start.value
      ; load_we = load_we.value
      ; load_addr = load_addr.value
      ; load_data = load_data.value
      ; peek_addr = ram_word peek_addr.value
      }
      ~devices:(fun (bus : _ System.Bus.t) ->
        let at a = bus.addr ==:. a in
        let uart_data = at uart_base in
        prog_out_push <== (bus.we &: uart_data);
        prog_out_data <== sel_bottom bus.wdata 8;
        prog_in_pop <== (bus.re &: uart_data &: ~:(prog_in.empty));
        device_exit <== (bus.we &: at test_base);
        key_pop <== (bus.re &: at keyboard_base &: ~:(keys.empty));
        Video.Write.Of_signal.assign
          video_write
          { we = bus.we &: (sel_top bus.addr 4 ==:. video_base lsr 28)
          ; offset = sel_bottom bus.addr 18
          ; wdata = bus.wdata
          ; wstrb = bus.wstrb
          };
        device_exit_value <== bus.wdata;
        let dspec = Reg_spec.create ~clock:i.clock () in
        let word = Signal.reg dspec (srl bus.addr 2) in
        let input_byte = Signal.reg dspec (uresize prog_in.q 32) in
        let line_status =
          uresize (mux2 prog_out.full (zero 2) (of_int ~width:2 3) @: zero 4 @: ~:(prog_in.empty)) 8
        in
        let line_status = Signal.reg dspec (sll (uresize line_status 32) 8) in
        let mtime_v = Signal.reg dspec mtime.value in
        let frame = Signal.reg dspec video.frame in
        let key = Signal.reg dspec (uresize (~:(keys.empty) @: keys.q) 32) in
        let rdata =
          mux2
            (word ==:. uart_base / 4)
            input_byte
            (mux2
               (word ==:. (uart_base + 4) / 4)
               line_status
               (mux2
                  (word ==:. mtime_base / 4)
                  (sel_bottom mtime_v 32)
                  (mux2
                     (word ==:. (mtime_base + 4) / 4)
                     (sel_top mtime_v 32)
                     (mux2
                        (word ==:. (video_base + Video.frame_offset) / 4)
                        frame
                        (mux2 (word ==:. keyboard_base / 4) key (zero 32))))))
        in
        { System.Response.rdata
        ; stall = bus.write_request &: uart_data &: prog_out.full
        })
  in
  let cpu = system.cpu in
  let tx = Uart.Tx.create ~clocks_per_bit spec ~send:send.value ~data:send_data.value in
  let char c = of_int ~width:8 (Char.to_int c) in
  let reply ~bytes value =
    let aligned = sll (uresize value (8 * response_bytes)) (8 * (response_bytes - bytes)) in
    [ response <-- aligned; to_send <--. bytes; sm.set_next Respond ]
  in
  let done_ = [ received <--. 0; sm.set_next Receive ] in
  let instret = reg 32 in
  let cycles = reg 32 in
  let le32 w = concat_lsb (List.rev (split_lsb ~part_width:8 w)) in
  let known = [ 'D'; 'Y'; 'B'; 'G'; 'S'; 'X'; 'P' ] in
  compile
    [ (* The timer and the counters. *)
      if_
        (tick.value ==:. cycles_per_tick - 1)
        [ tick <--. 0; mtime <-- mtime.value +:. 1 ]
        [ tick <-- tick.value +:. 1 ]
    ; (* Not after the exit, while the program spins and its output drains. *)
      when_ (cpu.running &: ~:(exited.value)) [ cycles <-- cycles.value +:. 1 ]
    ; when_ (cpu.at_instruction &: ~:(exited.value)) [ instret <-- instret.value +:. 1 ]
    ; when_ device_exit [ exited <--. 1; exit_value <-- device_exit_value ]
    ; sm.switch
        [ ( Receive
          , [ idle <-- idle.value +:. 1
            ; when_ (idle.value ==:. timeout) [ received <--. 0; idle <--. 0 ]
            ; when_
                rx_valid
                [ rx_take <-- vdd
                ; packet <-- sel_bottom packet.value 64 @: rx_data
                ; received <-- received.value +:. 1
                ; idle <--. 0
                ; when_ (received.value ==:. 8) [ sm.set_next Command ]
                ]
            ] )
        ; ( Command
          , [ switch
                command
                [ ( char 'D'
                  , [ load_we <-- vdd; load_addr <-- ram_word address; load_data <-- data ]
                    @ done_ )
                ; ( char 'Y'
                  , [ bulk_addr <-- ram_word address
                    ; bulk_left <-- sel_bottom data 16
                    ; bulk_bytes <--. 0
                    ; idle <--. 0
                    ; if_ (sel_bottom data 16 ==:. 0) done_ [ sm.set_next Bulk ]
                    ] )
                ; ( char 'B'
                  , [ peek_addr <-- address
                    ; peek_left <-- sel_bottom data 16
                    ; received <--. 0
                    ; if_
                        (sel_bottom data 16 ==:. 0)
                        [ sm.set_next Receive ]
                        [ sm.set_next Peek_address ]
                    ] )
                ; ( char 'G'
                  , [ start <-- vdd
                    ; exited <--. 0
                    ; cycles <--. 0
                    ; instret <--. 0
                    ; received <--. 0
                    ; host_escape <--. 0
                    ; out_escape <--. 0
                    ; sm.set_next Run
                    ] )
                ; ( char 'S'
                  , [ received <--. 0 ]
                    @ reply
                        ~bytes:response_bytes
                        (concat_msb
                           [ zero 4
                           ; exited.value
                           ; cpu.illegal
                           ; cpu.halted
                           ; cpu.running
                           ; zero 24
                           ; cpu.pc
                           ; cpu.instruction
                           ; cycles.value
                           ; instret.value
                           ; exit_value.value
                           ]) )
                ; char 'X', [ core_reset <-- vdd ] @ done_
                ; ( char 'P'
                  , [ received <--. 0 ]
                    @ reply ~bytes:4 (concat_msb (List.map [ 'R'; 'V'; '3'; '2' ] ~f:char)) )
                ]
            ; when_
                (List.fold known ~init:vdd ~f:(fun acc c -> acc &: (command <>: char c)))
                done_
            ] )
        ; (* Bulk write: words little-endian, as they are in memory. *)
          ( Bulk
          , [ idle <-- idle.value +:. 1
            ; when_ (idle.value ==:. timeout) [ received <--. 0; idle <--. 0; sm.set_next Receive ]
            ; when_
                rx_valid
                [ rx_take <-- vdd
                ; idle <--. 0
                ; bulk_word <-- rx_data @: bulk_word.value.:[31, 8]
                ; bulk_bytes <-- bulk_bytes.value +:. 1
                ; when_
                    (bulk_bytes.value ==:. 3)
                    [ load_we <-- vdd
                    ; load_addr <-- bulk_addr.value
                    ; load_data <-- rx_data @: bulk_word.value.:[31, 8]
                    ; bulk_addr <-- bulk_addr.value +:. 1
                    ; bulk_left <-- bulk_left.value -:. 1
                    ; when_ (bulk_left.value ==:. 1) [ received <--. 0; sm.set_next Receive ]
                    ]
                ]
            ] )
        ; Peek_address, [ sm.set_next Peek_data ]
        ; Peek_data, reply ~bytes:4 (le32 system.peek_data)
        ; ( Respond
          , [ if_
                (to_send.value ==:. 0)
                [ if_
                    (peek_left.value >:. 1)
                    [ peek_left <-- peek_left.value -:. 1
                    ; peek_addr <-- peek_addr.value +:. 4
                    ; sm.set_next Peek_address
                    ]
                    [ peek_left <--. 0; sm.set_next Receive ]
                ]
                [ when_
                    ~:(tx.busy)
                    [ send <-- vdd
                    ; send_data <-- sel_top response.value 8
                    ; sm.set_next Respond_wait
                    ]
                ]
            ] )
        ; ( Respond_wait
          , [ (* [tx.busy] rises the cycle after [send]. *)
              response <-- sll response.value 8
            ; to_send <-- to_send.value -:. 1
            ; sm.set_next Respond
            ] )
        ; (* The program's terminal. *)
          ( Run
          , [ (* From the host: input for the program, or an escape. *)
              when_
                (rx_valid &: ~:(prog_in.full))
                [ rx_take <-- vdd
                ; if_
                    host_escape.value
                    [ host_escape <--. 0
                    ; if_
                        (rx_data ==:. escape)
                        [ prog_in_push <-- vdd; prog_in_data <-- rx_data ]
                        [ when_ (rx_data ==: char 'X') [ core_reset <-- vdd ] ]
                    ]
                    [ if_
                        (rx_data ==:. escape)
                        [ host_escape <--. 1 ]
                        [ prog_in_push <-- vdd; prog_in_data <-- rx_data ]
                    ]
                ]
            ; (* To the host: the program's output, escaped. *)
              when_
                ~:(tx.busy)
                [ if_
                    out_escape.value
                    [ send <-- vdd; send_data <--. escape; out_escape <--. 0 ]
                    [ when_
                        ~:(prog_out.empty)
                        [ send <-- vdd
                        ; send_data <-- prog_out.q
                        ; prog_out_pop <-- vdd
                        ; when_ (prog_out.q ==:. escape) [ out_escape <--. 1 ]
                        ]
                    ]
                ]
            ; (* Stopped (exited, halted, or reset by the host): once the
                 output is out, say so. *)
              when_
                ((exited.value |: cpu.halted |: ~:(cpu.running))
                 &: prog_out.empty
                 &: ~:(out_escape.value)
                 &: ~:(tx.busy))
                [ when_ exited.value [ core_reset <-- vdd ]; sm.set_next Stop_escape ]
            ] )
        ; ( Stop_escape
          , [ when_ ~:(tx.busy) [ send <-- vdd; send_data <--. escape; sm.set_next Stop_code ] ]
          )
        ; ( Stop_code
          , [ when_
                ~:(tx.busy)
                [ send <-- vdd; send_data <--. 1; received <--. 0; sm.set_next Receive ]
            ] )
        ]
    ];
  let seven = Seven_seg.create spec instret.value in
  let segment n = seven.seg.:(n) in
  { O.led =
      concat_msb [ zero 12; exited.value; cpu.illegal; cpu.halted; cpu.running ]
  ; uart_tx = tx.tx
  ; an = seven.an
  ; ca = segment 0
  ; cb = segment 1
  ; cc = segment 2
  ; cd = segment 3
  ; ce = segment 4
  ; cf = segment 5
  ; cg = segment 6
  ; dp = vdd
  ; vga_r = video.red
  ; vga_g = video.green
  ; vga_b = video.blue
  ; vga_hs = video.hsync
  ; vga_vs = video.vsync
  }, video.pixel
;;

let create ?clocks_per_bit ?timeout ?ram_words ?cycles_per_tick i =
  fst (create_with_pixel ?clocks_per_bit ?timeout ?ram_words ?cycles_per_tick i)
;;

(* For simulation: the board, and when a visible pixel is on the VGA
   outputs. *)
module With_pixel = struct
  type 'a t =
    { board : 'a O.t
    ; pixel : 'a
    }
  [@@deriving hardcaml]

  let create ?clocks_per_bit i =
    let board, pixel = create_with_pixel ?clocks_per_bit i in
    { board; pixel }
  ;;
end

(* On the FPGA: clocked at 50 MHz from the MMCM, held in reset until it
   locks. The UART runs at 2 Mbaud: 25 clocks per bit. *)
let create_top (i : _ I.t) : _ O.t =
  let clocking = Clocking.mhz_50 i.clock in
  create { i with clock = clocking.clock; cpu_resetn = i.cpu_resetn &: clocking.locked }
;;
