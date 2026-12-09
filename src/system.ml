(* The core with block RAM at 0x80000000, and a bus for devices everywhere
   else.

   RAM is four byte-lane RAMs (so stores can write single bytes), with a
   port each for instructions and data. The host can write it while the core
   is stopped ([load_*]).

   A device sees each data access outside RAM ([Bus]); it answers a read the
   next cycle, and may hold the core ([stall]) when it can't take a write
   yet. *)

open! Base
open Hardcaml
open Signal

let ram_base = 0x8000_0000

(* RAM is in banks of this many words (in each byte lane). *)
let bank_words = 32 * 1024

(* Where byte [offset] of RAM lives: the memory's name, and the index in it. *)
let ram_cell offset =
  let word = offset / 4 in
  Printf.sprintf "ram%d_%d" (offset % 4) (word / bank_words), word % bank_words
;;

module I = struct
  type 'a t =
    { clock : 'a
    ; clear : 'a
    ; start : 'a
    ; load_we : 'a
    ; load_addr : 'a [@bits 32] (* word index into RAM *)
    ; load_data : 'a [@bits 32]
    ; peek_addr : 'a [@bits 32] (* word index into RAM, read while stopped *)
    }
  [@@deriving hardcaml]
end

(* An access to a device. *)
module Bus = struct
  type 'a t =
    { re : 'a
    ; we : 'a (* only when the core isn't stalled *)
    ; write_request : 'a (* the write the core wants, stalled or not *)
    ; addr : 'a [@bits 32]
    ; wdata : 'a [@bits 32]
    ; wstrb : 'a [@bits 4]
    }
  [@@deriving hardcaml]
end

module Response = struct
  type 'a t =
    { rdata : 'a [@bits 32] (* for the read issued the cycle before *)
    ; stall : 'a
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { cpu : 'a Cpu.O.t [@rtlprefix "cpu_"]
    ; peek_data : 'a [@bits 32]
    }
  [@@deriving hardcaml]
end

let create ~ram_words ~devices (i : _ I.t) : _ O.t * _ =
  let ram_bits = Int.ceil_log2 ram_words in
  let imem_q = wire 32
  and dmem_q = wire 32
  and stall = wire 1 in
  let cpu =
    Cpu.create
      { Cpu.I.clock = i.clock
      ; clear = i.clear
      ; start = i.start
      ; stall
      ; imem_q
      ; dmem_q
      }
  in
  let word a = sel_bottom (srl a 2) ram_bits in
  let in_ram a = msb a in
  let running = cpu.running in
  let ram_we = mux2 running (cpu.dmem_we &: in_ram cpu.dmem_addr) i.load_we in
  let ram_wdata = mux2 running cpu.dmem_wdata i.load_data in
  let ram_wstrb = mux2 running cpu.dmem_wstrb (ones 4) in
  (* The data port reads and writes at one address, so that each lane is a
     two-port block RAM (instructions on the other port). *)
  let data_addr =
    mux2
      running
      (word cpu.dmem_addr)
      (mux2 i.load_we (sel_bottom i.load_addr ram_bits) (sel_bottom i.peek_addr ram_bits))
  in
  (* Each lane is banks of at most [bank_words] (one bank selected by the top
     address bits, registered with the read): Vivado would otherwise cascade
     block RAMs for depth, and got that wrong. *)
  let banks = (ram_words + bank_words - 1) / bank_words in
  let bank_bits = Int.ceil_log2 (Int.min ram_words bank_words) in
  let spec = Reg_spec.create ~clock:i.clock () in
  let split a =
    if banks = 1 then gnd, a else drop_bottom a bank_bits, sel_bottom a bank_bits
  in
  let imem_bank, imem_index = split (word cpu.imem_addr) in
  let data_bank, data_index = split data_addr in
  let lanes =
    List.init 4 ~f:(fun n ->
      let bank b =
        let selected s = if banks = 1 then vdd else s ==:. b in
        Ram.create
          ~name:(Printf.sprintf "ram%d_%d" n b)
            (* Vivado would otherwise put some lanes in LUTs, which overflows *)
          ~attributes:[ Rtl_attribute.Vivado.Ram_style.block ]
          ~collision_mode:Read_before_write
          ~size:(Int.min ram_words bank_words)
          ~write_ports:
            [| { write_clock = i.clock
               ; write_address = data_index
               ; write_enable = ram_we &: ram_wstrb.:(n) &: selected data_bank
               ; write_data = ram_wdata.:[(8 * n) + 7, 8 * n]
               }
            |]
          ~read_ports:
            [| { read_clock = i.clock; read_address = imem_index; read_enable = vdd }
             ; { read_clock = i.clock; read_address = data_index; read_enable = vdd }
            |]
          ()
      in
      let all = List.init banks ~f:bank in
      let pick port sel =
        if banks = 1
        then (List.hd_exn all).(port)
        else mux (reg spec sel) (List.map all ~f:(fun r -> r.(port)))
      in
      [| pick 0 imem_bank; pick 1 data_bank |])
  in
  let read port = concat_lsb (List.map lanes ~f:(fun l -> l.(port))) in
  let outside = ~:(in_ram cpu.dmem_addr) in
  let bus =
    { Bus.re = cpu.dmem_re &: outside
    ; we = cpu.dmem_we &: outside
    ; write_request = cpu.dmem_write_request &: outside
    ; addr = cpu.dmem_addr
    ; wdata = cpu.dmem_wdata
    ; wstrb = cpu.dmem_wstrb
    }
  in
  let (response : _ Response.t) = devices bus in
  let device_read = reg spec ~enable:~:(response.stall) (cpu.dmem_re &: outside) in
  imem_q <== read 0;
  dmem_q <== mux2 device_read response.rdata (read 1);
  stall <== response.stall;
  { O.cpu; peek_data = read 1 }, bus
;;

(* QEMU virt's devices, for running the same programs as under
   qemu-system-riscv32 -M virt: a 16550 UART at 0x10000000 (a write to its
   first register sends a byte; its line status register, 0x10000005, always
   says ready) and the test device at 0x100000 (a write ends the program).
   Never stalls. *)
module Qemu_devices = struct
  let uart_base = 0x1000_0000
  let test_base = 0x0010_0000

  module O = struct
    type 'a t =
      { uart_valid : 'a (* a byte written to the UART this cycle *)
      ; uart_data : 'a [@bits 8]
      ; exit_valid : 'a (* a write to the test device this cycle *)
      ; exit_value : 'a [@bits 32]
      }
    [@@deriving hardcaml]
  end

  let create ~clock (bus : _ Bus.t) : _ Response.t * _ O.t =
    let spec = Reg_spec.create ~clock () in
    let word = reg spec (srl bus.addr 2) in
    (* 16550 LSR (offset 5, byte lane 1 of the word at 0x10000004): THR empty
       and transmitter idle. *)
    let rdata = mux2 (word ==:. (uart_base + 4) / 4) (of_int ~width:32 0x6000) (zero 32) in
    let write a = bus.we &: (bus.addr ==:. a) in
    ( { Response.rdata; stall = gnd }
    , { O.uart_valid = write uart_base
      ; uart_data = sel_bottom bus.wdata 8
      ; exit_valid = write test_base
      ; exit_value = bus.wdata
      } )
  ;;
end
