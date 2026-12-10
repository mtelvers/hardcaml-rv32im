(* The core with memory at 0x80000000, and a bus for devices everywhere
   else.

   Memory is either
   - [Bram]: block RAM, four byte-lane RAMs (so stores can write single
     bytes) with a port each for instructions and data; or
   - [Cached]: a Cache in front of a larger backing memory (the DDR2),
     reached through the [mem_*] port a line at a time.
   The host reads and writes it while the core is stopped ([load_*],
   [peek_*]), as the core does: a request is taken in a cycle [ready] is
   high, and in the next cycle [host_valid] says whether it was done (a
   read's answer on [peek_data]); if not, it is asked again.

   Block RAM answers the same way as the cache (Cache), always valid: a
   write takes effect in the cycle after it is taken, unless the core
   cancels it ([kill]); since that uses the data port, nothing is taken in
   that cycle ([ready] low).

   Devices see the core's reads (from X: answered the next cycle) and writes
   (from M) outside memory ([Bus]). *)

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

(* Accesses to devices: each for one cycle. *)
module Bus = struct
  type 'a t =
    { re : 'a (* answer (next cycle), changing nothing *)
    ; raddr : 'a [@bits 32]
    ; rdone : 'a (* a read answered earlier takes effect (a FIFO pops) *)
    ; rdone_addr : 'a [@bits 32]
    ; we : 'a
    ; waddr : 'a [@bits 32]
    ; wdata : 'a [@bits 32]
    ; wstrb : 'a [@bits 4]
    }
  [@@deriving hardcaml]
end

module Response = struct
  type 'a t =
    { rdata : 'a [@bits 32] (* for the read the cycle before *)
    ; mtime : 'a [@bits 64] (* the CLINT's timer, for the time CSR *)
    ; mtip : 'a (* its interrupt is pending *)
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { cpu : 'a Cpu.O.t [@rtlprefix "cpu_"]
    ; peek_data : 'a [@bits 32]
    ; ready : 'a (* the host's request is taken now *)
    ; host_valid : 'a (* the host's request last cycle was done *)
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
  let imem_valid = wire 1
  and imem_q = wire 32
  and dmem_ready = wire 1
  and dmem_valid = wire 1
  and dmem_q = wire 32
  and io_q = wire 32
  and mtime = wire 64
  and mtip = wire 1 in
  let cpu =
    Cpu.create
      { Cpu.I.clock = i.clock
      ; clear = i.clear
      ; start = i.start
      ; imem_valid
      ; imem_q
      ; dmem_ready
      ; dmem_valid
      ; dmem_q
      ; io_q
      ; mtime
      ; mtip
      }
  in
  let word a = uresize (srl (sel_bottom a 31) 2) 32 in
  let running = cpu.running in
  (* The data side: the core's, or the host's while the core is stopped. *)
  let d_re = mux2 running cpu.dmem_re i.peek_re in
  let d_we = mux2 running cpu.dmem_we i.load_we in
  let d_wdata = mux2 running cpu.dmem_wdata i.load_data in
  let d_wstrb = mux2 running cpu.dmem_wstrb (ones 4) in
  let d_word = mux2 running (word cpu.dmem_addr) (mux2 i.load_we i.load_addr i.peek_addr) in
  let kill = running &: cpu.kill in
  let imem_word = word cpu.imem_addr in
  let spec = Reg_spec.create ~clock:i.clock () in
  let mem (o : _ O.t) = o in
  let i_valid, i_q, ready, d_valid, d_q, mem =
    match memory with
    | Bram { words } ->
      (* The request taken last cycle; a write lands now (port 2's address
         is the write's this cycle, so nothing else is taken). *)
      let ready = wire 1 in
      let taken_r = reg spec (d_re &: ready) in
      let taken_w = reg spec (d_we &: ready) in
      let w_word = reg spec d_word in
      let w_data = reg spec d_wdata in
      let w_strb = reg spec d_wstrb in
      ready <== ~:taken_w;
      let commit = taken_w &: ~:kill in
      let ri, rd =
        bram
          ~clock:i.clock
          ~words
          ~imem_word
          ~data_word:(mux2 taken_w w_word d_word)
          ~we:commit
          ~wdata:w_data
          ~wstrb:w_strb
      in
      (* A fetch of the word being written now sees the write. *)
      let merged =
        concat_lsb
          (List.init 4 ~f:(fun n ->
             mux2 w_strb.:(n) w_data.:[(8 * n) + 7, 8 * n] rd.:[(8 * n) + 7, 8 * n]))
      in
      let fwd_i = reg spec (commit &: cpu.imem_re &: (imem_word ==: w_word)) in
      let fwd_data = reg spec merged in
      ( reg spec cpu.imem_re
      , mux2 fwd_i fwd_data ri
      , ready
      , taken_r |: taken_w
      , rd
      , mem )
    | Cached { index_bits; addr_bits } ->
      let cache =
        Cache.create
          ~addr_bits
          ~index_bits
          { Cache.I.clock = i.clock
          ; clear = i.memory_clear
          ; kill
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
      ( cache.i_valid
      , cache.i_q
      , cache.ready
      , cache.d_valid
      , cache.d_q
      , fun (o : _ O.t) ->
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
    { Bus.re = cpu.io_re
    ; raddr = cpu.io_raddr
    ; rdone = cpu.io_rdone
    ; rdone_addr = cpu.io_rdone_addr
    ; we = cpu.io_we
    ; waddr = cpu.io_waddr
    ; wdata = cpu.io_wdata
    ; wstrb = cpu.io_wstrb
    }
  in
  let (response : _ Response.t) = devices bus in
  imem_valid <== i_valid;
  imem_q <== i_q;
  dmem_ready <== ready;
  dmem_valid <== d_valid;
  dmem_q <== d_q;
  io_q <== response.rdata;
  mtime <== response.mtime;
  mtip <== response.mtip;
  ( mem
      { O.cpu
      ; peek_data = d_q
      ; ready
      ; host_valid = d_valid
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
    let word = reg spec (srl bus.raddr 2) in
    let in_clint a = sel_top a 16 ==:. Clint.base lsr 16 in
    let clint =
      Clint.create
        ~clock
        ~clear
        ~tick:vdd
        ~we:(bus.we &: in_clint bus.waddr)
        ~woffset:(sel_bottom bus.waddr 16)
        ~wdata:bus.wdata
        ~roffset:(sel_bottom bus.raddr 16)
    in
    let clint_read = reg spec (in_clint bus.raddr) in
    (* 16550 LSR (offset 5, byte lane 1 of the word at 0x10000004): THR empty
       and transmitter idle. *)
    let rdata =
      mux2
        clint_read
        clint.rdata
        (mux2 (word ==:. (uart_base + 4) / 4) (of_int ~width:32 0x6000) (zero 32))
    in
    let write a = bus.we &: (bus.waddr ==:. a) in
    ( { Response.rdata; mtime = clint.mtime; mtip = clint.mtip }
    , { O.uart_valid = write uart_base
      ; uart_data = sel_bottom bus.wdata 8
      ; exit_valid = write test_base
      ; exit_value = bus.wdata
      } )
  ;;
end
