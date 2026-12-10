(* The board with DDR2: Board with its memory a Cache in front of the 128
   MiB DDR2, through LiteDRAM (ddr/build). fpga/board_ddr_top.v instantiates
   this next to [litedram_core] and owns the DDR2 pins.

   [create]: one clock, LiteDRAM's 75 MHz user clock, runs everything, so
   Dram_bridge (from ZINC, where the core had its own clock) has no
   synchronisers. [create ~own_clock:true]: the core and devices at 50 MHz
   from their own MMCM, the bridge crossing between the two (for the
   open-source flow, whose placer doesn't replicate the core's stall net,
   and so doesn't make 75 MHz). The host
   must initialise the DDR2 (Doom_host.Ddr_init, through 'W' and 'Q')
   before loading a program: until then LiteDRAM holds the user port. *)

open! Base
open Hardcaml
open Signal

module I = struct
  type 'a t =
    { clock : 'a [@rtlname "CLK100MHZ"]
    ; cpu_resetn : 'a [@rtlname "CPU_RESETN"]
    ; uart_rx : 'a [@rtlname "UART_TXD_IN"]
    ; ps2_clk : 'a [@rtlname "PS2_CLK"]
    ; ps2_data : 'a [@rtlname "PS2_DATA"]
    ; dram_clock : 'a
    ; dram_clear : 'a
    ; init_done : 'a
    ; cmd_ready : 'a
    ; wdata_ready : 'a
    ; rdata_valid : 'a
    ; rdata_data : 'a [@bits 64]
    ; wb_ack : 'a
    ; wb_dat_r : 'a [@bits 32]
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { board : 'a Board.O.t
    ; aud_pwm_level : 'a
      (* fpga/board_ddr_top.v: high lets AUD_PWM float, low pulls it low *)
    ; aud_sd : 'a [@rtlname "AUD_SD"] (* the amplifier on *)
    ; cmd_valid : 'a
    ; cmd_we : 'a
    ; cmd_addr : 'a [@bits 24]
    ; wdata_valid : 'a
    ; wdata_we : 'a [@bits 8]
    ; wdata_data : 'a [@bits 64]
    ; rdata_ready : 'a
    ; wb_adr : 'a [@bits 30]
    ; wb_dat_w : 'a [@bits 32]
    ; wb_cyc : 'a
    ; wb_stb : 'a
    ; wb_we : 'a
    ; wb_sel : 'a [@bits 4]
    }
  [@@deriving hardcaml]
end

(* 4096 lines of 8 words: 128 KiB (twice over in block RAM: see Cache). The
   DDR2 is 32M words. *)
let memory = System.Cached { index_bits = 12; addr_bits = 25 }

let create ?(own_clock = false) (i : _ I.t) : _ O.t =
  let clock, running =
    if own_clock
    then (
      let clocking = Clocking.mhz_50 i.clock in
      clocking.clock, i.cpu_resetn &: clocking.locked)
    else i.dram_clock, i.cpu_resetn &: ~:(i.dram_clear)
  in
  let reset =
    let free = Reg_spec.create ~clock () in
    reg free (reg free ~:running)
  in
  let from_dram = Board.From_dram.Of_signal.wires () in
  let board, _pixel, to_dram, aud_pwm_level =
    Board.create_with
      ~clock_mhz:(if own_clock then 50 else 75)
      ~clocks_per_bit:(if own_clock then 25 else 37 (* 2.03 Mbaud *))
      ~timeout:(if own_clock then 5_000_000 else 7_500_000)
      ~memory
      ~dram:from_dram
      { Board.I.clock
      ; cpu_resetn = running
      ; uart_rx = i.uart_rx
      ; ps2_clk = i.ps2_clk
      ; ps2_data = i.ps2_data
      }
  in
  let bridge =
    Dram_bridge.create
      ~same_clock:(not own_clock)
      { Dram_bridge.I.clock
      ; clear = reset
      ; dram_clock = i.dram_clock
      ; dram_clear = i.dram_clear
      ; mem_valid = to_dram.mem_valid
      ; mem_we = to_dram.mem_we
      ; mem_addr = to_dram.mem_addr
      ; mem_wdata = to_dram.mem_wdata
      ; csr_start = to_dram.csr_start
      ; csr_we = to_dram.csr_we
      ; csr_addr = to_dram.csr_addr
      ; csr_wdata = to_dram.csr_wdata
      ; cmd_ready = i.cmd_ready
      ; wdata_ready = i.wdata_ready
      ; rdata_valid = i.rdata_valid
      ; rdata_data = i.rdata_data
      ; wb_ack = i.wb_ack
      ; wb_dat_r = i.wb_dat_r
      }
  in
  let spec = Reg_spec.create ~clock () in
  Board.From_dram.Of_signal.assign
    from_dram
    { Board.From_dram.mem_ready = bridge.mem_ready
    ; mem_rvalid = bridge.mem_rvalid
    ; mem_rdata = bridge.mem_rdata
    ; csr_done = bridge.csr_done
    ; csr_rdata = bridge.csr_rdata
    ; init_done = reg spec (reg spec i.init_done)
    };
  { O.board
  ; aud_pwm_level
  ; aud_sd = vdd
  ; cmd_valid = bridge.cmd_valid
  ; cmd_we = bridge.cmd_we
  ; cmd_addr = bridge.cmd_addr
  ; wdata_valid = bridge.wdata_valid
  ; wdata_we = bridge.wdata_we
  ; wdata_data = bridge.wdata_data
  ; rdata_ready = bridge.rdata_ready
  ; wb_adr = bridge.wb_adr
  ; wb_dat_w = bridge.wb_dat_w
  ; wb_cyc = bridge.wb_cyc
  ; wb_stb = bridge.wb_stb
  ; wb_we = bridge.wb_we
  ; wb_sel = bridge.wb_sel
  }
;;
