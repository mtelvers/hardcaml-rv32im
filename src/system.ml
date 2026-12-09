(* The core with block RAM and the devices of QEMU's virt machine, so that a
   program runs the same here as under qemu-system-riscv32 -M virt:

   - RAM from 0x80000000: four byte-lane RAMs (so stores can write single
     bytes), with a port each for instructions and data;
   - a 16550 UART at 0x10000000: a write to its first register sends a
     byte; its line status register (0x10000005) always says ready;
   - the test device at 0x100000: a write ends the program with the value
     written (0x5555 for success, as on QEMU).

   The host can write RAM while the core is stopped ([load_*]). *)

open! Base
open Hardcaml
open Signal

let ram_base = 0x8000_0000
let uart_base = 0x1000_0000
let test_base = 0x0010_0000

module I = struct
  type 'a t =
    { clock : 'a
    ; clear : 'a
    ; start : 'a
    ; load_we : 'a
    ; load_addr : 'a [@bits 32] (* word index into RAM *)
    ; load_data : 'a [@bits 32]
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { cpu : 'a Cpu.O.t [@rtlprefix "cpu_"]
    ; uart_valid : 'a (* a byte written to the UART this cycle *)
    ; uart_data : 'a [@bits 8]
    ; exit_valid : 'a (* a write to the test device this cycle *)
    ; exit_value : 'a [@bits 32]
    }
  [@@deriving hardcaml]
end

let create ~ram_words (i : _ I.t) : _ O.t =
  let ram_bits = Int.ceil_log2 ram_words in
  let imem_q = wire 32
  and dmem_q = wire 32 in
  let cpu =
    Cpu.create
      { Cpu.I.clock = i.clock
      ; clear = i.clear
      ; start = i.start
      ; stall = gnd
      ; imem_q
      ; dmem_q
      }
  in
  let word a = sel_bottom (srl a 2) ram_bits in
  let in_ram a = msb a in
  let running = cpu.running in
  let ram_we = mux2 running (cpu.dmem_we &: in_ram cpu.dmem_addr) i.load_we in
  let ram_waddr = mux2 running (word cpu.dmem_addr) (sel_bottom i.load_addr ram_bits) in
  let ram_wdata = mux2 running cpu.dmem_wdata i.load_data in
  let ram_wstrb = mux2 running cpu.dmem_wstrb (ones 4) in
  let lanes =
    List.init 4 ~f:(fun n ->
      Ram.create
        ~name:(Printf.sprintf "ram%d" n)
        ~collision_mode:Read_before_write
        ~size:ram_words
        ~write_ports:
          [| { write_clock = i.clock
             ; write_address = ram_waddr
             ; write_enable = ram_we &: ram_wstrb.:(n)
             ; write_data = ram_wdata.:[(8 * n) + 7, 8 * n]
             }
          |]
        ~read_ports:
          [| { read_clock = i.clock; read_address = word cpu.imem_addr; read_enable = vdd }
           ; { read_clock = i.clock; read_address = word cpu.dmem_addr; read_enable = vdd }
          |]
        ())
  in
  let read port = concat_lsb (List.map lanes ~f:(fun l -> l.(port))) in
  (* A data read outside RAM gets the device's answer a cycle later. *)
  let spec = Reg_spec.create ~clock:i.clock () in
  let device_read = reg spec (cpu.dmem_re &: ~:(in_ram cpu.dmem_addr)) in
  let device_word = reg spec (srl cpu.dmem_addr 2) in
  let device_q =
    (* 16550 LSR (offset 5, byte lane 1 of the word at 0x10000004): THR empty
       and transmitter idle. *)
    mux2 (device_word ==:. (uart_base + 4) / 4) (of_int ~width:32 0x6000) (zero 32)
  in
  imem_q <== read 0;
  dmem_q <== mux2 device_read device_q (read 1);
  let device_write a = cpu.dmem_we &: (cpu.dmem_addr ==:. a) in
  { O.cpu
  ; uart_valid = device_write uart_base
  ; uart_data = sel_bottom cpu.dmem_wdata 8
  ; exit_valid = device_write test_base
  ; exit_value = cpu.dmem_wdata
  }
;;
