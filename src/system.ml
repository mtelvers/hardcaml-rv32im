(* The core with memory at 0x80000000, and a bus for devices everywhere
   else.

   Memory is either
   - [Bram]: block RAM, four byte-lane RAMs (so stores can write single
     bytes) with a port each for instructions and data; or
   - [Cached]: a Cache in front of a larger backing memory (the DDR2),
     reached through the [mem_*] port a line at a time.
   The host reads and writes it while the core is stopped ([load_*],
   [peek_*]); with the cache, only while [busy] is low (a request is taken
   in a cycle [busy] is low, and a read's answer is on [peek_data] in the
   next cycle [busy] is low).

   A device sees each data access outside memory ([Bus]); it answers a read
   the next cycle, and may hold the core ([stall]) when it can't take a
   write yet. *)

open! Base
open Hardcaml
open Signal

let ram_base = 0x8000_0000

(* Block RAM is in banks of this many words (in each byte lane). *)
let bank_words = 32 * 1024

(* Where byte [offset] of block RAM lives: the memory's name, and the index
   in it. *)
let ram_cell offset =
  let word = offset / 4 in
  Printf.sprintf "ram%d_%d" (offset % 4) (word / bank_words), word % bank_words
;;

type memory =
  | Bram of { words : int }
  | Cached of
      { index_bits : int (* log2 of the number of 8-word lines *)
      ; addr_bits : int (* word address bits of the backing memory *)
      }

module I = struct
  type 'a t =
    { clock : 'a
    ; clear : 'a (* the core *)
    ; memory_clear : 'a
      (* the cache: not with the core, or what it holds of memory is lost *)
    ; start : 'a
    ; load_we : 'a
    ; load_addr : 'a [@bits 32] (* word index into memory *)
    ; load_data : 'a [@bits 32]
    ; peek_re : 'a
    ; peek_addr : 'a [@bits 32] (* word index into memory *)
    ; mem_ready : 'a
    ; mem_rvalid : 'a
    ; mem_rdata : 'a [@bits 256]
    }
  [@@deriving hardcaml]
end

(* An access to a device. *)
module Bus = struct
  type 'a t =
    { re : 'a (* when the core takes the read: for one cycle *)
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
    { rdata : 'a [@bits 32] (* for the read taken the cycle before *)
    ; stall : 'a
    ; mtime : 'a [@bits 64] (* the CLINT's timer, for the time CSR *)
    ; mtip : 'a (* its interrupt is pending *)
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { cpu : 'a Cpu.O.t [@rtlprefix "cpu_"]
    ; peek_data : 'a [@bits 32]
    ; busy : 'a
    ; mem_valid : 'a
    ; mem_we : 'a
    ; mem_addr : 'a [@bits 32] (* 8-word lines *)
    ; mem_wdata : 'a [@bits 256]
    ; perf_i_miss : 'a
    ; perf_d_miss : 'a
    ; perf_evict : 'a
    }
  [@@deriving hardcaml]
end

(* Block RAM: (instruction word, data word) for the addresses given, each
   the cycle after. *)
let bram ~clock ~words ~imem_word ~data_word ~we ~wdata ~wstrb =
  let ram_bits = Int.ceil_log2 words in
  (* Each lane is banks of at most [bank_words] (one bank selected by the top
     address bits, registered with the read): Vivado would otherwise cascade
     block RAMs for depth, and got that wrong. The data port reads and
     writes at one address, so that each bank is a two-port block RAM. *)
  let banks = (words + bank_words - 1) / bank_words in
  let bank_bits = Int.ceil_log2 (Int.min words bank_words) in
  let spec = Reg_spec.create ~clock () in
  let split a =
    let a = sel_bottom a ram_bits in
    if banks = 1 then gnd, a else drop_bottom a bank_bits, sel_bottom a bank_bits
  in
  let imem_bank, imem_index = split imem_word in
  let data_bank, data_index = split data_word in
  let lanes =
    List.init 4 ~f:(fun n ->
      let bank b =
        let selected s = if banks = 1 then vdd else s ==:. b in
        Ram.create
          ~name:(Printf.sprintf "ram%d_%d" n b)
            (* Vivado would otherwise put some lanes in LUTs, which overflows *)
          ~attributes:[ Rtl_attribute.Vivado.Ram_style.block ]
          ~collision_mode:Read_before_write
          ~size:(Int.min words bank_words)
          ~write_ports:
            [| { write_clock = clock
               ; write_address = data_index
               ; write_enable = we &: wstrb.:(n) &: selected data_bank
               ; write_data = wdata.:[(8 * n) + 7, 8 * n]
               }
            |]
          ~read_ports:
            [| { read_clock = clock; read_address = imem_index; read_enable = vdd }
             ; { read_clock = clock; read_address = data_index; read_enable = vdd }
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
  read 0, read 1
;;

let create ~memory ~devices (i : _ I.t) : _ O.t * _ =
  let imem_q = wire 32
  and dmem_q = wire 32
  and stall = wire 1
  and mtime = wire 64
  and mtip = wire 1 in
  let cpu =
    Cpu.create
      { Cpu.I.clock = i.clock
      ; clear = i.clear
      ; start = i.start
      ; stall
      ; imem_q
      ; dmem_q
      ; mtime
      ; mtip
      }
  in
  let word a = uresize (srl (sel_bottom a 31) 2) 32 in
  let in_ram a = msb a in
  let running = cpu.running in
  let outside = ~:(in_ram cpu.dmem_addr) in
  (* The data side: the core's, or the host's while the core is stopped. *)
  let d_re = mux2 running (cpu.dmem_re &: in_ram cpu.dmem_addr) i.peek_re in
  let d_we = mux2 running (cpu.dmem_write_request &: in_ram cpu.dmem_addr) i.load_we in
  let d_wdata = mux2 running cpu.dmem_wdata i.load_data in
  let d_wstrb = mux2 running cpu.dmem_wstrb (ones 4) in
  let d_word = mux2 running (word cpu.dmem_addr) (mux2 i.load_we i.load_addr i.peek_addr) in
  let imem_word = word cpu.imem_addr in
  let ram_i, ram_d, memory_stall, (mem : _ O.t -> _ O.t) =
    match memory with
    | Bram { words } ->
      let ri, rd =
        bram
          ~clock:i.clock
          ~words
          ~imem_word
          ~data_word:d_word
          ~we:(d_we &: ~:stall)
          ~wdata:d_wdata
          ~wstrb:d_wstrb
      in
      ri, rd, gnd, Fn.id
    | Cached { index_bits; addr_bits } ->
      let cache =
        Cache.create
          ~addr_bits
          ~index_bits
          { Cache.I.clock = i.clock
          ; clear = i.memory_clear
          ; freeze = stall
          ; i_re = cpu.imem_re
          ; i_addr = imem_word
          ; d_re
          ; d_we
          ; d_addr = d_word
          ; d_wdata
          ; d_wstrb
          ; mem_ready = i.mem_ready
          ; mem_rvalid = i.mem_rvalid
          ; mem_rdata = i.mem_rdata
          }
      in
      ( cache.i_q
      , cache.d_q
      , cache.stall
      , fun o ->
          { o with
            mem_valid = cache.mem_valid
          ; mem_we = cache.mem_we
          ; mem_addr = cache.mem_addr
          ; mem_wdata = cache.mem_wdata
          ; perf_i_miss = cache.perf_i_miss
          ; perf_d_miss = cache.perf_d_miss
          ; perf_evict = cache.perf_evict
          } )
  in
  let bus =
    { Bus.re = cpu.dmem_re &: outside &: ~:stall
    ; we = cpu.dmem_we &: outside
    ; write_request = cpu.dmem_write_request &: outside
    ; addr = cpu.dmem_addr
    ; wdata = cpu.dmem_wdata
    ; wstrb = cpu.dmem_wstrb
    }
  in
  let (response : _ Response.t) = devices bus in
  stall <== (memory_stall |: response.stall);
  mtime <== response.mtime;
  mtip <== response.mtip;
  (* A device's answer is there the cycle after the read is taken; keep it
     in case the core is held then. *)
  let spec = Reg_spec.create ~clock:i.clock () in
  let device_read = reg spec ~enable:~:stall (cpu.dmem_re &: outside) in
  let just_taken = reg spec bus.re in
  let device_data = reg spec ~enable:just_taken response.rdata in
  imem_q <== ram_i;
  dmem_q
  <== mux2 device_read (mux2 just_taken response.rdata device_data) ram_d;
  ( mem
      { O.cpu
      ; peek_data = ram_d
      ; busy = memory_stall
      ; mem_valid = gnd
      ; mem_we = gnd
      ; mem_addr = zero 32
      ; mem_wdata = zero 256
      ; perf_i_miss = gnd
      ; perf_d_miss = gnd
      ; perf_evict = gnd
      }
  , bus )
;;

(* QEMU virt's devices, for running the same programs as under
   qemu-system-riscv32 -M virt: a 16550 UART at 0x10000000 (a write to its
   first register sends a byte; its line status register, 0x10000005, always
   says ready), the test device at 0x100000 (a write ends the program) and
   the CLINT (its mtime counting every cycle). Never stalls. *)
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

  let create ~clock ~clear (bus : _ Bus.t) : _ Response.t * _ O.t =
    let spec = Reg_spec.create ~clock () in
    let word = reg spec (srl bus.addr 2) in
    let in_clint = sel_top bus.addr 16 ==:. Clint.base lsr 16 in
    let clint =
      Clint.create
        ~clock
        ~clear
        ~tick:vdd
        ~we:(bus.we &: in_clint)
        ~offset:(sel_bottom bus.addr 16)
        ~wdata:bus.wdata
    in
    let clint_read = reg spec in_clint in
    (* 16550 LSR (offset 5, byte lane 1 of the word at 0x10000004): THR empty
       and transmitter idle. *)
    let rdata =
      mux2
        clint_read
        clint.rdata
        (mux2 (word ==:. (uart_base + 4) / 4) (of_int ~width:32 0x6000) (zero 32))
    in
    let write a = bus.we &: (bus.addr ==:. a) in
    ( { Response.rdata; stall = gnd; mtime = clint.mtime; mtip = clint.mtip }
    , { O.uart_valid = write uart_base
      ; uart_data = sel_bottom bus.wdata 8
      ; exit_valid = write test_base
      ; exit_value = bus.wdata
      } )
  ;;
end
