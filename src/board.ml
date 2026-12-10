(* The Nexys A7 top level: the system (core, block RAM) with the board's
   devices, and the USB-UART to the host.

   While the core is stopped the host sends fixed 9-byte packets, as ZINC's
   board did: command (1 byte), address (4 bytes, big-endian), data (4).

   'D'  write the word [data] at byte address [address]
   'Y'  bulk write: [data] words (1..65535) from [address] follow, 4 bytes
        each, little-endian (as they are in memory), with no framing
   'B'  read [data] words from [address]        -> 4 bytes each, little-endian
   'G'  start the core at 0x80000000: from here on, see below
   'S'  status                                   -> 32 bytes, big-endian:
        flags (bit 0 running, 1 halted, 2 illegal instruction, 3 exited),
        3 zero bytes, pc, instruction, cycles (8 bytes), instructions (8),
        exit value
   'X'  stop the core
   'P'  ping                                     -> "RV32"
   'T'  performance counters (since 'G')         -> 7 x 8 bytes, big-endian:
        cycles memory is filling a line, load-use bubbles, redirects (jumps and
        taken branches), multiply/divide cycles, instruction misses, data
        misses, dirty lines written back
   'W'  write DDR2 controller register [address] (a byte address) -> "k"
   'Q'  read DDR2 controller register [address]                  -> 4 bytes

   Status flags bit 7: memory is DDR2 (behind a cache; the host must
   initialise it with 'W' and 'Q' first, see Rv32im_host.Ddr_init); bit 6:
   the DDR2 is initialised. Commands wait for memory to be idle (a cache
   miss can hold it for a while).

   While the core runs, the link is the program's terminal: bytes the
   program writes to its UART go to the host as they are, and bytes from the
   host arrive in its UART. 0xFE escapes: from the board, 0xFE 0xFE is a
   0xFE the program wrote and 0xFE 0x01 says the program has stopped (the
   host then asks for 'S'); from the host, 0xFE 0xFE is a 0xFE for the
   program and 0xFE 'X' stops it.

   The program's devices (QEMU virt's addresses, so programs run there too):
   - UART at 0x10000000: writing its first register sends a byte (dropped
     if the 64-byte output buffer is full: check first, as for a 16550);
     reading it takes a byte the host sent; its line status register
     (0x10000005) says whether there's input (bit 0) and room for output
     (bits 5, 6);
   - the test device at 0x100000: writing it stops the program;
   - the CLINT at 0x02000000 (see Clint): mtime counting at 10 MHz, and
     mtimecmp for the timer interrupt;
   - video at 0x40000000: a 320x200 framebuffer, palette and frame count
     (see Video);
   - the keyboard at 0x40030000: reading it takes the next byte the
     keyboard sent (PS/2 scan code set 2: a key's code when pressed, 0xF0
     then its code when released, 0xE0 before extended keys) as 0x100 |
     byte, or 0 if there's none. Up to 64 are kept;
   - sound at 0x40040000: write two 16-bit samples, read the room left
     (see Audio), played at 11025 Hz.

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
    | Register
  [@@deriving compare, enumerate, sexp_of]
end

let uart_base = 0x1000_0000
let test_base = 0x0010_0000
let video_base = 0x4000_0000
let keyboard_base = 0x4003_0000
let audio_base = 0x4004_0000
(* The DDR2 side (Board_ddr), or nothing (block RAM). *)
module To_dram = struct
  type 'a t =
    { mem_valid : 'a
    ; mem_we : 'a
    ; mem_addr : 'a [@bits 32]
    ; mem_wdata : 'a [@bits 256]
    ; csr_start : 'a
    ; csr_we : 'a
    ; csr_addr : 'a [@bits 32]
    ; csr_wdata : 'a [@bits 32]
    }
  [@@deriving hardcaml]
end

module From_dram = struct
  type 'a t =
    { mem_ready : 'a
    ; mem_rvalid : 'a
    ; mem_rdata : 'a [@bits 256]
    ; csr_done : 'a
    ; csr_rdata : 'a [@bits 32]
    ; init_done : 'a (* synchronised to the board's clock *)
    }
  [@@deriving hardcaml]
end

let no_dram =
  { From_dram.mem_ready = gnd
  ; mem_rvalid = gnd
  ; mem_rdata = zero 256
  ; csr_done = vdd
  ; csr_rdata = zero 32
  ; init_done = gnd
  }
;;

let escape = 0xFE
let response_bytes = 56

let create_with
  ?(clocks_per_bit = 25)
  ?(timeout = 5_000_000)
  ?(memory = System.Bram { words = 64 * 1024 })
  ?(dram = no_dram)
  ?(clock_mhz = 50)
  (i : _ I.t)
  : _ O.t * _ * _ To_dram.t * _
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
  let to_send = reg 6 in
  let bulk_addr = reg 32 in
  let bulk_left = reg 16 in
  let bulk_word = reg 32 in
  let bulk_bytes = reg 2 in
  (* A word for memory, held until memory takes it (in a cycle it isn't
     busy). *)
  let load_pending = reg 1 in
  let load_taken = reg 1 (* presented last cycle and taken: answered now *) in
  let load_addr = reg 32 in
  let load_data = reg 32 in
  let peek_re = Variable.wire ~default:gnd in
  let csr_start = Variable.wire ~default:gnd in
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
  (* 10 ticks per [clock_mhz] cycles. *)
  let tick = Variable.reg spec ~width:(Int.ceil_log2 (clock_mhz + 10)) in
  let tick_now = tick.value +:. 10 >=:. clock_mhz in
  (* RAM addresses: byte address -> word index. *)
  let ram_word a = srl (a -: of_int ~width:32 System.ram_base) 2 in
  let video_write = Video.Write.Of_signal.wires () in
  let video =
    Video.create ~cycles_per_pixel:(clock_mhz / 25) ~clock:i.clock ~clear:reset video_write
  in
  let keyboard = Ps2.create spec ~ps2_clk:i.ps2_clk ~ps2_data:i.ps2_data in
  let audio_we = wire 1
  and audio_wdata = wire 32 in
  let audio =
    Audio.create
      ~cycles_per_sample:((clock_mhz * 1_000_000 + 5512) / 11025)
      ~clock:i.clock
      ~clear:reset
      ~we:audio_we
      ~wdata:audio_wdata
  in
  let key_pop = wire 1 in
  let keys = fifo ~capacity:64 ~wr:keyboard.valid ~d:keyboard.data ~rd:key_pop in
  let device_exit = wire 1
  and device_exit_value = wire 32 in
  let system, _bus =
    System.create
      ~memory
      { System.I.clock = i.clock
      ; clear = reset |: core_reset.value
      ; memory_clear = reset
      ; start = start.value
      ; load_we = load_pending.value &: ~:(load_taken.value)
      ; load_addr = load_addr.value
      ; load_data = load_data.value
      ; peek_re = peek_re.value
      ; peek_addr = ram_word peek_addr.value
      ; mem_ready = dram.mem_ready
      ; mem_rvalid = dram.mem_rvalid
      ; mem_rdata = dram.mem_rdata
      }
      ~devices:(fun (bus : _ System.Bus.t) ->
        let writes a = bus.we &: (bus.waddr ==:. a)
        and reads a = bus.rdone &: (bus.rdone_addr ==:. a) (* done: pop *) in
        prog_out_push <== writes uart_base;
        prog_out_data <== sel_bottom bus.wdata 8;
        prog_in_pop <== (reads uart_base &: ~:(prog_in.empty));
        device_exit <== writes test_base;
        key_pop <== (reads keyboard_base &: ~:(keys.empty));
        audio_we <== writes audio_base;
        audio_wdata <== bus.wdata;
        Video.Write.Of_signal.assign
          video_write
          { we = bus.we &: (sel_top bus.waddr 4 ==:. video_base lsr 28)
          ; offset = sel_bottom bus.waddr 18
          ; wdata = bus.wdata
          ; wstrb = bus.wstrb
          };
        device_exit_value <== bus.wdata;
        let in_clint a = sel_top a 16 ==:. Clint.base lsr 16 in
        let clint =
          Clint.create
            ~clock:i.clock
            ~clear:reset
            ~tick:tick_now
            ~we:(bus.we &: in_clint bus.waddr)
            ~woffset:(sel_bottom bus.waddr 16)
            ~wdata:bus.wdata
            ~roffset:(sel_bottom bus.raddr 16)
        in
        let dspec = Reg_spec.create ~clock:i.clock () in
        let clint_read = Signal.reg dspec (in_clint bus.raddr) in
        let word = Signal.reg dspec (srl bus.raddr 2) in
        let input_byte = Signal.reg dspec (uresize prog_in.q 32) in
        let line_status =
          uresize (mux2 prog_out.full (zero 2) (of_int ~width:2 3) @: zero 4 @: ~:(prog_in.empty)) 8
        in
        let line_status = Signal.reg dspec (sll (uresize line_status 32) 8) in
        let frame = Signal.reg dspec video.frame in
        let key = Signal.reg dspec (uresize (~:(keys.empty) @: keys.q) 32) in
        let audio_free = Signal.reg dspec audio.free in
        let rdata =
          priority_select_with_default
            ~default:(zero 32)
            [ { With_valid.valid = clint_read; value = clint.rdata }
            ; { valid = word ==:. uart_base / 4; value = input_byte }
            ; { valid = word ==:. (uart_base + 4) / 4; value = line_status }
            ; { valid = word ==:. (video_base + Video.frame_offset) / 4; value = frame }
            ; { valid = word ==:. keyboard_base / 4; value = key }
            ; { valid = word ==:. audio_base / 4; value = audio_free }
            ]
        in
        { System.Response.rdata; mtime = clint.mtime; mtip = clint.mtip })
  in
  let cpu = system.cpu in
  let tx = Uart.Tx.create ~clocks_per_bit spec ~send:send.value ~data:send_data.value in
  let char c = of_int ~width:8 (Char.to_int c) in
  let reply ~bytes value =
    let aligned = sll (uresize value (8 * response_bytes)) (8 * (response_bytes - bytes)) in
    [ response <-- aligned; to_send <--. bytes; sm.set_next Respond ]
  in
  let done_ = [ received <--. 0; sm.set_next Receive ] in
  let instret = reg 64 in
  let cycles = reg 64 in
  let counting = cpu.running &: ~:(exited.value) in
  let perf =
    List.map
      [ ~:(system.ready) (* memory filling a line *)
      ; cpu.perf_load_use
      ; cpu.perf_redirect
      ; cpu.perf_mop
      ; system.perf_i_miss
      ; system.perf_d_miss
      ; system.perf_evict
      ]
      ~f:(fun event -> event, reg 64)
  in
  let le32 w = concat_lsb (List.rev (split_lsb ~part_width:8 w)) in
  let known = [ 'D'; 'Y'; 'B'; 'G'; 'S'; 'X'; 'P'; 'W'; 'Q'; 'T' ] in
  let has_dram =
    match memory with
    | Bram _ -> gnd
    | Cached _ -> vdd
  in
  let ready = system.ready in
  let load addr value =
    [ load_pending <--. 1; load_addr <-- addr; load_data <-- value ]
  in
  compile
    [ (* The timer and the counters. *)
      if_
        tick_now
        [ tick <-- tick.value +:. 10 -:. clock_mhz ]
        [ tick <-- tick.value +:. 10 ]
    ; (* Not after the exit, while the program spins and its output drains. *)
      when_ (cpu.running &: ~:(exited.value)) [ cycles <-- cycles.value +:. 1 ]
    ; when_ (cpu.at_instruction &: ~:(exited.value)) [ instret <-- instret.value +:. 1 ]
    ; proc
        (List.map perf ~f:(fun (event, count) ->
           when_ (counting &: event) [ count <-- count.value +:. 1 ]))
    ; when_ device_exit [ exited <--. 1; exit_value <-- device_exit_value ]
    ; (* A write for memory: presented until taken, then done if its
         answer is valid (otherwise presented again). *)
      load_taken <-- (load_pending.value &: ~:(load_taken.value) &: ready)
    ; when_ (load_taken.value &: system.host_valid) [ load_pending <--. 0 ]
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
          , [ when_ ~:(load_pending.value) [ switch
                command
                [ char 'D', load (ram_word address) data @ done_
                ; char 'W', [ csr_start <-- vdd; received <--. 0; sm.set_next Register ]
                ; char 'Q', [ csr_start <-- vdd; received <--. 0; sm.set_next Register ]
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
                    ; proc (List.map perf ~f:(fun (_, count) -> count <--. 0))
                    ; received <--. 0
                    ; host_escape <--. 0
                    ; out_escape <--. 0
                    ; sm.set_next Run
                    ] )
                ; ( char 'S'
                  , [ received <--. 0 ]
                    @ reply
                        ~bytes:32
                        (concat_msb
                           [ has_dram
                           ; dram.init_done
                           ; zero 2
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
                ; ( char 'T'
                  , [ received <--. 0 ]
                    @ reply
                        ~bytes:(8 * List.length perf)
                        (concat_msb (List.map perf ~f:(fun (_, count) -> count.value))) )
                ; ( char 'P'
                  , [ received <--. 0 ]
                    @ reply ~bytes:4 (concat_msb (List.map [ 'R'; 'V'; '3'; '2' ] ~f:char)) )
                ]
            ; when_
                (List.fold known ~init:vdd ~f:(fun acc c -> acc &: (command <>: char c)))
                done_
            ] ] )
        ; ( Register
          , [ when_
                dram.csr_done
                [ if_
                    (command ==: char 'W')
                    (reply ~bytes:1 (char 'k'))
                    (reply ~bytes:4 dram.csr_rdata)
                ]
            ] )
        ; (* Bulk write: words little-endian, as they are in memory. *)
          ( Bulk
          , [ idle <-- idle.value +:. 1
            ; when_ (idle.value ==:. timeout) [ received <--. 0; idle <--. 0; sm.set_next Receive ]
            ; when_
                (rx_valid &: ~:(load_pending.value))
                [ rx_take <-- vdd
                ; idle <--. 0
                ; bulk_word <-- rx_data @: bulk_word.value.:[31, 8]
                ; bulk_bytes <-- bulk_bytes.value +:. 1
                ; when_
                    (bulk_bytes.value ==:. 3)
                    (load bulk_addr.value (rx_data @: bulk_word.value.:[31, 8])
                     @ [ bulk_addr <-- bulk_addr.value +:. 1
                    ; bulk_left <-- bulk_left.value -:. 1
                    ; when_ (bulk_left.value ==:. 1) [ received <--. 0; sm.set_next Receive ]
                    ])
                ]
            ] )
        ; (* The read is taken in a cycle memory is ready; its answer comes
             the next, if valid (otherwise ask again). *)
          Peek_address, [ peek_re <-- vdd; when_ ready [ sm.set_next Peek_data ] ]
        ; ( Peek_data
          , [ if_
                system.host_valid
                (reply ~bytes:4 (le32 system.peek_data))
                [ sm.set_next Peek_address ]
            ] )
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
  let seven = Seven_seg.create spec (sel_bottom instret.value 32) in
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
  }
  , video.pixel
  , { To_dram.mem_valid = system.mem_valid
    ; mem_we = system.mem_we
    ; mem_addr = system.mem_addr
    ; mem_wdata = system.mem_wdata
    ; csr_start = csr_start.value
    ; csr_we = command ==: char 'W'
    ; csr_addr = address
    ; csr_wdata = data
    }
  , audio.pwm
;;

let create ?clocks_per_bit ?timeout ?clock_mhz i =
  let o, _, _, _ = create_with ?clocks_per_bit ?timeout ?clock_mhz i in
  o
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
    let board, pixel, _, _ = create_with ?clocks_per_bit i in
    { board; pixel }
  ;;
end

(* On the FPGA: clocked at 50 MHz from the MMCM, held in reset until it
   locks. The UART runs at 2 Mbaud: 25 clocks per bit. *)
let create_top (i : _ I.t) : _ O.t =
  let clocking = Clocking.mhz_50 i.clock in
  create { i with clock = clocking.clock; cpu_resetn = i.cpu_resetn &: clocking.locked }
;;
