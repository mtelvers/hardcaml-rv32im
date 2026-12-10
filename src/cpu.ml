(* An RV32IM core with machine mode: the base integer instructions,
   multiply/divide, the CSRs (Zicsr, Zicntr), traps and the timer interrupt.

   A four-stage pipeline:
   - F  fetch: request the next instruction (at pc + 4; branches aren't
        predicted);
   - D  decode: the instruction arrives, and its registers are read (with
        the result M is writing this cycle bypassed in);
   - X  execute: the ALU, branches and jumps, load and store requests;
   - M  memory and commit: load data arrives, and the instruction takes
        effect: its register, a CSR, a device write, a trap, MRET.

   Nothing holds the whole pipeline. Whatever holds or cancels a stage
   comes from a register, so no late signal (such as a cache's hit) has to
   reach every register in one cycle:
   - a fetch answered "not valid" (a miss, or a busy cache) is a bubble in
     D, and fetch asks again;
   - loads and stores are sent from X as if they will hit; if one missed,
     M commits nothing and [kill] (a register) cancels everything younger
     in the next cycle and fetches from the missed instruction again, by
     when its line is on its way (X waits while the cache isn't ready);
   - traps and MRET are taken in M through [kill] in the same way.
   Since nothing younger than M can have changed anything, cancelling it is
   always safe. Devices see a read twice: from X, to answer it (without
   changing anything), and from M as it commits ([io_rdone]: when a UART
   read takes its byte, for instance); and writes from M. A device read
   waits in X while M holds an access it must follow.

   M's result is forwarded to X, except a late one (loaded data or a CSR's
   value, which M produces): an instruction using that waits a cycle in X.
   A taken branch or jump costs a cycle (X redirects the fetch it is
   issuing, and D's instruction is dropped). Multiplication stays two
   cycles in X, division 34 (a 32-step shift-and-subtract divider);
   meanwhile D asks for its instruction again rather than keep it.

   Memory: the instruction port answers the cycle after a request, valid or
   not; the data port takes a request in a cycle [dmem_ready] is high and
   answers it the next cycle, valid (it hit) or not. See Cache. Byte
   addresses are the system's (see System): RAM from 0x80000000, devices
   below.

   A trap while mtvec is still 0 (no handler) stops the core instead, with
   [halted] and [illegal] set and [pc] showing where. *)

open! Base
open Hardcaml
open Signal

let reset_pc = 0x8000_0000

module I = struct
  type 'a t =
    { clock : 'a
    ; clear : 'a
    ; start : 'a (* begin (again) at reset_pc *)
    ; imem_valid : 'a (* the instruction for last cycle's fetch is here *)
    ; imem_q : 'a [@bits 32]
    ; dmem_ready : 'a (* a data request now is taken (a register) *)
    ; dmem_valid : 'a (* last cycle's data request hit *)
    ; dmem_q : 'a [@bits 32]
    ; io_q : 'a [@bits 32] (* a device's answer to last cycle's read *)
    ; mtime : 'a [@bits 64] (* for the time CSR *)
    ; mtip : 'a (* the machine timer interrupt is pending *)
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { imem_re : 'a
    ; imem_addr : 'a [@bits 32]
    ; dmem_re : 'a (* RAM, from X *)
    ; dmem_we : 'a
    ; dmem_addr : 'a [@bits 32] (* byte address; the word is addr / 4 *)
    ; dmem_wdata : 'a [@bits 32] (* already in its byte lanes *)
    ; dmem_wstrb : 'a [@bits 4]
    ; kill : 'a (* last cycle's data request is cancelled (a register) *)
    ; io_re : 'a (* devices: a read from X, to answer ... *)
    ; io_raddr : 'a [@bits 32]
    ; io_rdone : 'a (* ... and done, from M (when it may take effect) *)
    ; io_rdone_addr : 'a [@bits 32]
    ; io_we : 'a (* ... and a write from M *)
    ; io_waddr : 'a [@bits 32]
    ; io_wdata : 'a [@bits 32]
    ; io_wstrb : 'a [@bits 4]
    ; running : 'a
    ; halted : 'a
    ; illegal : 'a (* halted on a trap with no handler *)
    ; at_instruction : 'a
      (* high once per instruction, in the cycle it commits in M: the
         registers are as they were before it *)
    ; pc : 'a [@bits 32] (* M's *)
    ; instruction : 'a [@bits 32] (* M's *)
      (* For counting, each for one cycle: *)
    ; perf_load_use : 'a (* X waiting for a late result *)
    ; perf_redirect : 'a (* a jump or taken branch (or FENCE) *)
    ; perf_mop : 'a (* X busy multiplying or dividing *)
    ; perf_replay : 'a (* M's access missed: it will be done again *)
    }
  [@@deriving hardcaml]
end

(* RV32 opcodes (instruction bits 6..0). *)
module Op = struct
  let lui = 0b0110111
  let auipc = 0b0010111
  let jal = 0b1101111
  let jalr = 0b1100111
  let branch = 0b1100011
  let load = 0b0000011
  let store = 0b0100011
  let op_imm = 0b0010011
  let op = 0b0110011
  let misc_mem = 0b0001111 (* FENCE, FENCE.I *)
  let system = 0b1110011 (* CSRs, ECALL, EBREAK, MRET, WFI *)
end

(* Exception causes (mcause). *)
module Cause = struct
  let misaligned_fetch = 0
  let fetch_fault = 1
  let illegal = 2
  let breakpoint = 3
  let misaligned_load = 4
  let load_fault = 5
  let misaligned_store = 6
  let store_fault = 7
  let ecall = 11
  let timer_interrupt = 0x8000_0007
end

(* Data accesses here fault: nothing is mapped in the low 1 MiB (QEMU virt's
   test device is at its top, 0x100000). *)
let unmapped addr = addr <:. 0x10_0000

(* Multiply/divide in X. *)
module Mstate = struct
  let first = 0 (* the instruction has just arrived *)
  let product = 1 (* the product is ready *)
  let dividing = 2
  let quotient = 3 (* the division is done *)
end

let create (i : _ I.t) : _ O.t =
  let open Always in
  let spec = Reg_spec.create ~clock:i.clock ~clear:i.clear () in
  let reg width = Variable.reg spec ~width in
  let running = reg 1 in
  let halted = reg 1 in
  let illegal = reg 1 in
  (* M's verdict last cycle: cancel everything younger and fetch here. *)
  let kill = reg 1 in
  let kill_target = reg 32 in
  (* F: where the next fetch is from. *)
  let pc_f = reg 32 in
  (* D: the instruction at [pc_d] is arriving on [imem_q] (if valid). *)
  let d_valid = reg 1 in
  let pc_d = reg 32 in
  (* X. *)
  let x_valid = reg 1 in
  let pc_x = reg 32 in
  let ir_x = reg 32 in
  let rs1v_x = reg 32 in
  let rs2v_x = reg 32 in
  (* Decided as the instruction comes into X, from the one going into M
     (keeping comparisons off X's paths): forward M's value to rs1/rs2, or
     wait a cycle for M's late result. *)
  let fwd1_x = reg 1 in
  let fwd2_x = reg 1 in
  let late_use_x = reg 1 in
  let mstate = reg 2 in
  let product = reg 64 in
  let div_n = reg 32
  and div_d = reg 32
  and div_q = reg 32
  and div_r = reg 32 in
  let div_count = reg 6 in
  let div_neg_q = reg 1
  and div_neg_r = reg 1
  and div_rem = reg 1 in
  (* M. *)
  let m_valid = reg 1 in
  let pc_m = reg 32 in
  let ir_m = reg 32 in
  let m_we = reg 1 in
  let m_rd = reg 5 in
  let m_value = reg 32 (* X's result; for a CSR instruction, its source *) in
  let m_ram = reg 1 (* a RAM access: its answer decides *) in
  let m_load = reg 1 (* a RAM load *) in
  let m_io_load = reg 1 in
  let m_io_store = reg 1 in
  let m_io_addr = reg 32 in
  let m_io_wdata = reg 32 in
  let m_io_wstrb = reg 4 in
  let m_load_ofs = reg 2 in
  let m_load_funct3 = reg 3 in
  let m_csr = reg 1 in
  let m_mret = reg 1 in
  let m_trap = reg 1 in
  let m_interrupt = reg 1 in
  let m_cause = reg 32 in
  let m_tval = reg 32 in
  (* Machine-mode CSRs (see the CSR table below). *)
  let st_mie = reg 1 (* mstatus.MIE *)
  and st_mpie = reg 1 (* mstatus.MPIE *) in
  let mtie = reg 1 (* mie.MTIE: the only interrupt *) in
  let mtvec = reg 32 in
  let mscratch = reg 32 in
  let mepc = reg 32 in
  let mcause = reg 32 in
  let mtval = reg 32 in
  let minstret = reg 64 in
  let mcycle = reg 64 in
  let live = running.value &: ~:(kill.value) in
  (* M: its instruction, if live, takes effect this cycle unless its RAM
     access missed. *)
  let m_live = live &: m_valid.value in
  let m_missed = m_live &: m_ram.value &: ~:(i.dmem_valid) in
  let m_takes_trap = m_live &: m_trap.value in
  let m_commits = m_live &: ~:(m_trap.value) &: ~:m_missed in
  (* The same for what isn't a RAM access (devices, CSRs, MRET), without the
     cache's answer: keeping it off those paths. *)
  let m_commits_other = m_live &: ~:(m_trap.value) in
  (* CSRs, read and written in M. *)
  let mf = ir_m.value in
  let m_funct3 = mf.:[14, 12] in
  let csr_addr = mf.:[31, 20] in
  let at a = csr_addr ==:. a in
  let within lo hi = (csr_addr >=:. lo) &: (csr_addr <=:. hi) in
  let mip = concat_msb [ zero 24; i.mtip; zero 7 ] in
  (* What each CSR reads as (anything else is illegal: see X). Machine mode
     only: mstatus.MPP reads as M; the performance counters 3-31 and their
     events, mstatush, mcountinhibit and the trigger registers read as
     zero. *)
  let csr_table =
    [ at 0x300, concat_msb [ zero 19; of_int ~width:2 3; zero 3; st_mpie.value; zero 3; st_mie.value; zero 3 ]
    ; at 0x301, of_int ~width:32 0x4000_1100 (* misa: RV32, I, M *)
    ; at 0x304, concat_msb [ zero 24; mtie.value; zero 7 ]
    ; at 0x305, mtvec.value
    ; at 0x310, zero 32 (* mstatush *)
    ; at 0x320, zero 32 (* mcountinhibit *)
    ; within 0x323 0x33F, zero 32 (* mhpmevent3-31 *)
    ; at 0x340, mscratch.value
    ; at 0x341, mepc.value
    ; at 0x342, mcause.value
    ; at 0x343, mtval.value
    ; at 0x344, mip
    ; within 0x7A0 0x7A3, zero 32 (* tselect, tdata1-3: no debug triggers *)
    ; at 0xB00 |: at 0xC00, sel_bottom mcycle.value 32
    ; at 0xB80 |: at 0xC80, sel_top mcycle.value 32
    ; at 0xB02 |: at 0xC02, sel_bottom minstret.value 32
    ; at 0xB82 |: at 0xC82, sel_top minstret.value 32
    ; at 0xC01, sel_bottom i.mtime 32
    ; at 0xC81, sel_top i.mtime 32
    ; within 0xB03 0xB1F |: within 0xB83 0xB9F, zero 32 (* mhpmcounter3-31 *)
    ; within 0xC03 0xC1F |: within 0xC83 0xC9F, zero 32 (* hpmcounter3-31 *)
    ; within 0xF11 0xF15, zero 32 (* vendor, architecture, implementation, hart, config *)
    ]
  in
  let csr_old =
    priority_select_with_default
      ~default:(zero 32)
      (List.map csr_table ~f:(fun (valid, value) -> { With_valid.valid; value }))
  in
  let csr_src = m_value.value in
  let csr_writes_m = (sel_bottom m_funct3 2 ==:. 1) |: (mf.:[19, 15] <>:. 0) in
  let csr_new =
    mux (sel_bottom m_funct3 2) [ csr_src; csr_src; csr_old |: csr_src; csr_old &: ~:csr_src ]
  in
  (* M's result: loaded data (from RAM or a device), aligned; a CSR's old
     value; or what X computed. *)
  let m_result =
    let q = mux2 m_io_load.value i.io_q i.dmem_q in
    let bytes = split_lsb ~part_width:8 q in
    let halves = split_lsb ~part_width:16 q in
    let byte = mux m_load_ofs.value bytes in
    let half = mux (msb m_load_ofs.value) halves in
    let loaded =
      mux
        m_load_funct3.value
        [ sresize byte 32; sresize half 32; q; q; uresize byte 32; uresize half 32 ]
    in
    mux2
      (m_load.value |: m_io_load.value)
      loaded
      (mux2 m_csr.value csr_old m_value.value)
  in
  let m_writes = m_commits &: m_we.value &: (m_rd.value <>:. 0) in
  (* Into D's register read: anything M writes. *)
  let from_m r v = mux2 (m_writes &: (m_rd.value ==: r)) m_result v in
  (* The register file: two asynchronous read ports (distributed RAM), read
     in D at the arriving instruction's fields; one write port, from M. *)
  let rs1_of x = x.:[19, 15]
  and rs2_of x = x.:[24, 20] in
  let regs =
    multiport_memory
      32
      ~name:"regs"
        (* In LUTs: otherwise Vivado makes it a block RAM by taking the
           instruction memory's output register as its address register,
           and the instruction memory can't be a block RAM without it *)
      ~attributes:[ Rtl_attribute.Vivado.Ram_style.distributed ]
      ~write_ports:
        [| { write_clock = i.clock
           ; write_address = m_rd.value
           ; write_enable = m_writes
           ; write_data = m_result
           }
        |]
      ~read_addresses:[| rs1_of i.imem_q; rs2_of i.imem_q |]
  in
  let d_rs1 = from_m (rs1_of i.imem_q) regs.(0)
  and d_rs2 = from_m (rs2_of i.imem_q) regs.(1) in
  (* X: decoding. *)
  let x = ir_x.value in
  let pc = pc_x.value in
  let opcode = x.:[6, 0] in
  let funct3 = x.:[14, 12] in
  let funct7 = x.:[31, 25] in
  let imm_i = sresize x.:[31, 20] 32 in
  let imm_s = sresize (x.:[31, 25] @: x.:[11, 7]) 32 in
  let imm_b = sresize (x.:[31, 31] @: x.:[7, 7] @: x.:[30, 25] @: x.:[11, 8] @: gnd) 32 in
  let imm_u = x.:[31, 12] @: zero 12 in
  let imm_j = sresize (x.:[31, 31] @: x.:[19, 12] @: x.:[20, 20] @: x.:[30, 21] @: gnd) 32 in
  let a = mux2 fwd1_x.value m_value.value rs1v_x.value
  and b = mux2 fwd2_x.value m_value.value rs2v_x.value in
  let x_live = live &: x_valid.value in
  (* Waiting for M's late result (registered). *)
  let late_use = x_live &: late_use_x.value in
  let is op = opcode ==:. op in
  let is_lui = is Op.lui
  and is_auipc = is Op.auipc
  and is_jal = is Op.jal
  and is_jalr = is Op.jalr
  and is_branch = is Op.branch &: (funct3 <>:. 2) &: (funct3 <>:. 3)
  and is_load = is Op.load
  and is_store = is Op.store
  and is_op_imm =
    (* Shifts: SLLI and SRLI with funct7 0, SRAI 0x20 (and so a shift
       amount under 32); the rest take any immediate. *)
    is Op.op_imm
    &: mux2
         (sel_bottom funct3 2 ==:. 1)
         ((funct7 ==:. 0) |: ((funct3 ==:. 5) &: (funct7 ==:. 0x20)))
         vdd
  and is_alu_op =
    (* funct7 0x20 only for SUB and SRA. *)
    is Op.op &: ((funct7 ==:. 0) |: ((funct7 ==:. 0x20) &: ((funct3 ==:. 0) |: (funct3 ==:. 5))))
  and is_mop = is Op.op &: (funct7 ==:. 1)
  and is_fence = is Op.misc_mem
  and is_csr = is Op.system &: (sel_bottom funct3 2 <>:. 0)
  and is_ecall = x ==:. 0x0000_0073
  and is_ebreak = x ==:. 0x0010_0073
  and is_mret = x ==:. 0x3020_0073
  and is_wfi = x ==:. 0x1050_0073 (* a no-op: allowed *) in
  (* Which CSRs exist (the table above, by address) and are writable. *)
  let x_csr_addr = x.:[31, 20] in
  let x_at a = x_csr_addr ==:. a in
  let x_within lo hi = (x_csr_addr >=:. lo) &: (x_csr_addr <=:. hi) in
  let csr_exists =
    List.reduce_exn
      ~f:( |: )
      [ x_at 0x300
      ; x_at 0x301
      ; x_at 0x304
      ; x_at 0x305
      ; x_at 0x310
      ; x_at 0x320
      ; x_within 0x323 0x33F
      ; x_within 0x340 0x344
      ; x_within 0x7A0 0x7A3
      ; x_at 0xB00
      ; x_at 0xB02
      ; x_within 0xB03 0xB1F
      ; x_at 0xB80
      ; x_at 0xB82
      ; x_within 0xB83 0xB9F
      ; x_within 0xC00 0xC1F
      ; x_within 0xC80 0xC9F
      ; x_within 0xF11 0xF15
      ]
  in
  let x_csr_writes = (sel_bottom funct3 2 ==:. 1) |: (x.:[19, 15] <>:. 0) in
  let csr_illegal = ~:csr_exists |: (x_csr_writes &: (x_csr_addr.:[11, 10] ==:. 3)) in
  let known =
    List.reduce_exn
      ~f:( |: )
      [ is_lui
      ; is_auipc
      ; is_jal
      ; is_jalr
      ; is_branch
      ; is_load
      ; is_store
      ; is_op_imm
      ; is_alu_op
      ; is_mop
      ; is_fence
      ; is_csr &: ~:csr_illegal
      ; is_ecall
      ; is_ebreak
      ; is_mret
      ; is_wfi
      ]
  in
  let next_pc = pc +:. 4 in
  let alu ~rhs ~sub_or_sra =
    let shamt = sel_bottom rhs 5 in
    mux
      funct3
      [ (* ADD/SUB *) mux2 sub_or_sra (a -: rhs) (a +: rhs)
      ; (* SLL *) log_shift sll a shamt
      ; (* SLT *) uresize (a <+ rhs) 32
      ; (* SLTU *) uresize (a <: rhs) 32
      ; (* XOR *) a ^: rhs
      ; (* SRL/SRA *) mux2 sub_or_sra (log_shift sra a shamt) (log_shift srl a shamt)
      ; (* OR *) a |: rhs
      ; (* AND *) a &: rhs
      ]
  in
  let taken = mux funct3 [ a ==: b; a <>: b; gnd; gnd; a <+ b; a >=+ b; a <: b; a >=: b ] in
  (* Multiply/divide: done this cycle? *)
  let m_done = (mstate.value ==:. Mstate.product) |: (mstate.value ==:. Mstate.quotient) in
  (* Loads and stores. *)
  let load_addr = a +: imm_i in
  let store_addr = a +: imm_s in
  let mem_addr = mux2 is_store store_addr load_addr in
  let in_ram = msb mem_addr in
  (* Exceptions, in priority order. Misalignment comes from the low bits of
     the operands, not the adders (keeping it off the redirect path). *)
  let low2 p q = (* bits 1..0 of p + q *)
    (p.:(1) ^: q.:(1) ^: (p.:(0) &: q.:(0))) @: (p.:(0) ^: q.:(0))
  in
  let jalr_low = low2 a imm_i &: of_int ~width:2 2 in
  let load_low = low2 a imm_i in
  let store_low = low2 a imm_s in
  let misaligned low ~funct3 =
    ((sel_bottom funct3 2 ==:. 1) &: lsb low) |: ((sel_bottom funct3 2 ==:. 2) &: (low <>:. 0))
  in
  let jump_target =
    priority_select_with_default
      ~default:next_pc
      [ { With_valid.valid = is_jal; value = pc +: imm_j }
      ; { valid = is_jalr; value = (a +: imm_i) &: of_int ~width:32 (lnot 1) }
      ; { valid = is_branch; value = pc +: imm_b }
      ]
  in
  let exceptions =
    [ ~:(msb pc), Cause.fetch_fault, pc (* fetched from outside memory *)
    ; ~:known, Cause.illegal, x
    ; is_ebreak, Cause.breakpoint, pc
    ; is_ecall, Cause.ecall, zero 32
    ; ( (is_jal &: imm_j.:(1))
        |: (is_jalr &: jalr_low.:(1))
        |: (is_branch &: taken &: imm_b.:(1))
      , Cause.misaligned_fetch
      , jump_target )
    ; is_load &: misaligned load_low ~funct3, Cause.misaligned_load, load_addr
    ; is_store &: misaligned store_low ~funct3, Cause.misaligned_store, store_addr
    ; is_load &: unmapped load_addr, Cause.load_fault, load_addr
    ; is_store &: unmapped store_addr, Cause.store_fault, store_addr
    ]
  in
  let excepts = List.reduce_exn ~f:( |: ) (List.map exceptions ~f:(fun (c, _, _) -> c)) in
  let exception_cause, exception_tval =
    let pick f =
      priority_select_with_default
        ~default:(zero 32)
        (List.map exceptions ~f:(fun (c, cause, tval) ->
           { With_valid.valid = c; value = f cause tval }))
    in
    pick (fun cause _ -> of_int ~width:32 cause), pick (fun _ tval -> tval)
  in
  let memory = (is_load |: is_store) &: ~:excepts in
  (* X waits (all for registered reasons, bar whether the address is RAM):
     for a multiply or divide, for M's late result, for the cache to take a
     RAM access, and with a device read for M to hold nothing that might be
     cancelled or that the read must follow. *)
  let mop_busy = is_mop &: ~:m_done in
  let ram_wait = memory &: in_ram &: ~:(i.dmem_ready) in
  let io_wait =
    memory
    &: is_load
    &: ~:in_ram
    &: m_valid.value
    &: (m_ram.value |: m_io_store.value |: m_io_load.value)
  in
  let hold = x_live &: (late_use |: mop_busy |: ram_wait |: io_wait) in
  (* The timer interrupt, taken in place of X's instruction (before a
     multiply or divide starts), unless M is changing mstatus or mie. *)
  let interrupt =
    x_live
    &: st_mie.value
    &: mtie.value
    &: i.mtip
    &: ~:(m_valid.value &: (m_csr.value |: m_mret.value))
    &: (~:is_mop |: (mstate.value ==:. Mstate.first))
  in
  let x_trap = interrupt |: (x_live &: ~:hold &: excepts) in
  (* X's instruction goes on to M this cycle (with a trap to take, or to
     take effect). *)
  let advance = interrupt |: (x_live &: ~:hold) in
  let leaves = advance &: ~:x_trap in
  (* Results. *)
  let negate_if c v = mux2 c (zero 32 -: v) v in
  let quotient =
    (* Division by zero: quotient all ones, remainder the dividend, which
       the magnitudes already give (with the signs). *)
    mux2 (div_d.value ==:. 0) (ones 32) (negate_if div_neg_q.value div_q.value)
  in
  let remainder = negate_if div_neg_r.value div_r.value in
  let p = product.value in
  let m_op_result =
    mux2
      (mstate.value ==:. Mstate.product)
      (mux2 (funct3 ==:. 0) (sel_bottom p 32) p.:[63, 32])
      (mux2 div_rem.value remainder quotient)
  in
  let x_value =
    priority_select_with_default
      ~default:(alu ~rhs:b ~sub_or_sra:x.:[30, 30])
      [ { With_valid.valid = is_lui; value = imm_u }
      ; { valid = is_auipc; value = pc +: imm_u }
      ; { valid = is_jal |: is_jalr; value = next_pc }
      ; { valid = is_op_imm
        ; value = alu ~rhs:imm_i ~sub_or_sra:(x.:[30, 30] &: (funct3 ==:. 5))
          (* SRAI has bit 30 set; SUB doesn't exist for immediates *)
        }
      ; { valid = is_mop; value = m_op_result }
      ; { valid = is_csr; value = mux2 funct3.:(2) (uresize x.:[19, 15] 32) a (* the source *) }
      ]
  in
  let x_we =
    is_lui |: is_auipc |: is_jal |: is_jalr |: is_load |: is_op_imm |: is_alu_op |: is_mop |: is_csr
  in
  let x_late = is_load |: is_csr (* the result comes from M *) in
  (* Redirection from X: jumps, taken branches, and FENCE (FENCE.I: whatever
     is in D may predate a store). *)
  let redirect = leaves &: (is_jal |: is_jalr |: (is_branch &: taken) |: is_fence) in
  let store_ofs = sel_bottom store_addr 2 in
  let wdata =
    (* The value in its lanes: sb repeats the byte, sh the half, and the
       strobes pick. *)
    mux funct3 [ repeat (sel_bottom b 8) 4; repeat (sel_bottom b 16) 2; b ]
  in
  let wstrb =
    mux
      funct3
      [ log_shift sll (of_int ~width:4 0b0001) store_ofs
      ; log_shift sll (of_int ~width:4 0b0011) store_ofs
      ; of_int ~width:4 0b1111
      ]
  in
  let ram_access = leaves &: memory &: in_ram in
  (* M's verdicts: where the next fetch comes from after a trap, MRET or a
     miss. Traps go to mtvec's base: exceptions in either mode, and
     interrupts in direct mode; vectored, an interrupt goes to base + 4 x
     cause. *)
  let mtvec_base = mtvec.value &: of_int ~width:32 (lnot 3) in
  let trap_target =
    mux2 (m_interrupt.value &: lsb mtvec.value) (mtvec_base +:. (4 * 7)) mtvec_base
  in
  let no_handler = mtvec.value ==:. 0 in
  let m_mret_now = m_commits_other &: m_mret.value in
  (* F: what to fetch. While D's answer isn't valid, D's address again. *)
  let d_ok = d_valid.value &: i.imem_valid in
  let d_bubble = d_valid.value &: ~:(i.imem_valid) in
  let fetch_addr =
    mux2
      kill.value
      kill_target.value
      (mux2 redirect jump_target (mux2 (hold |: d_bubble) pc_d.value pc_f.value))
  in
  let stopping = m_takes_trap &: no_handler in
  let start = i.start &: ~:(running.value) in
  compile
    [ if_
        start
        [ running <--. 1
        ; halted <--. 0
        ; illegal <--. 0
        ; kill <--. 0
        ; pc_f <--. reset_pc
        ; d_valid <--. 0
        ; x_valid <--. 0
        ; m_valid <--. 0
        ; mstate <--. Mstate.first
        ]
        [ when_
            running.value
            [ mcycle <-- mcycle.value +:. 1
            ; (* M: committing, with CSR writes, MRET, traps and misses. *)
              when_ m_commits [ minstret <-- minstret.value +:. 1 ]
            ; when_
                (m_commits_other &: m_csr.value &: csr_writes_m)
                [ switch
                    csr_addr
                    [ ( of_int ~width:12 0x300
                      , [ st_mie <-- csr_new.:(3); st_mpie <-- csr_new.:(7) ] )
                    ; of_int ~width:12 0x304, [ mtie <-- csr_new.:(7) ]
                    ; ( of_int ~width:12 0x305
                      , (* Modes 2 and 3 are reserved: such writes are ignored. *)
                        [ when_ (~:(csr_new.:(1))) [ mtvec <-- csr_new ] ] )
                    ; of_int ~width:12 0x340, [ mscratch <-- csr_new ]
                    ; of_int ~width:12 0x341, [ mepc <-- (csr_new &: of_int ~width:32 (lnot 3)) ]
                    ; of_int ~width:12 0x342, [ mcause <-- csr_new ]
                    ; of_int ~width:12 0x343, [ mtval <-- csr_new ]
                    ; ( of_int ~width:12 0xB00
                      , [ mcycle <-- sel_top mcycle.value 32 @: csr_new ] )
                    ; ( of_int ~width:12 0xB80
                      , [ mcycle <-- csr_new @: sel_bottom mcycle.value 32 ] )
                    ; ( of_int ~width:12 0xB02
                      , [ minstret <-- sel_top minstret.value 32 @: csr_new ] )
                    ; ( of_int ~width:12 0xB82
                      , [ minstret <-- csr_new @: sel_bottom minstret.value 32 ] )
                    ]
                ]
            ; when_ m_mret_now [ st_mie <-- st_mpie.value; st_mpie <--. 1 ]
            ; when_
                (m_takes_trap &: ~:no_handler)
                [ mepc <-- pc_m.value
                ; mcause <-- m_cause.value
                ; mtval <-- m_tval.value
                ; st_mpie <-- st_mie.value
                ; st_mie <--. 0
                ]
            ; kill <-- (m_takes_trap |: m_missed |: m_mret_now)
            ; kill_target
              <-- mux2 m_takes_trap trap_target (mux2 m_mret_now mepc.value pc_m.value)
            ; when_
                stopping
                [ (* No trap handler: stop. *)
                  halted <--. 1
                ; illegal <--. 1
                ; running <--. 0
                ]
            ; (* X into M (unless stopping, to keep M's instruction to show). *)
              when_ ~:stopping [ m_valid <-- advance
            ; pc_m <-- pc
            ; ir_m <-- x
            ; m_we <-- (x_we &: ~:x_trap)
            ; m_rd <-- x.:[11, 7]
            ; m_value <-- x_value
            ; m_ram <-- ram_access
            ; m_load <-- (ram_access &: is_load)
            ; m_io_load <-- (leaves &: memory &: ~:in_ram &: is_load)
            ; m_io_store <-- (leaves &: memory &: ~:in_ram &: is_store)
            ; m_io_addr <-- mem_addr
            ; m_io_wdata <-- wdata
            ; m_io_wstrb <-- wstrb
            ; m_load_ofs <-- sel_bottom load_addr 2
            ; m_load_funct3 <-- funct3
            ; m_csr <-- (leaves &: is_csr)
            ; m_mret <-- (leaves &: is_mret)
            ; m_trap <-- x_trap
            ; m_interrupt <-- interrupt
            ; m_cause <-- mux2 interrupt (of_int ~width:32 Cause.timer_interrupt) exception_cause
            ; m_tval <-- mux2 interrupt (zero 32) exception_tval ]
            ; (* The late value, for the instruction waiting for it. *)
              when_
                late_use
                [ rs1v_x <-- from_m (rs1_of x) rs1v_x.value
                ; rs2v_x <-- from_m (rs2_of x) rs2v_x.value
                ]
            ; (* Multiply/divide (not while waiting for M, nor if interrupted
                 before starting). *)
              when_
                (x_live &: is_mop &: ~:late_use &: ~:interrupt)
                [ switch
                    mstate.value
                    [ ( of_int ~width:2 Mstate.first
                      , [ if_
                            (funct3 <:. 4)
                            (* MUL, MULH, MULHSU, MULHU: a 33x33 signed
                               product covers every signedness. *)
                            (let ext signed v = mux2 signed (msb v) gnd @: v in
                             let sa = ext (funct3 <>:. 3) a
                             and sb = ext (funct3 ==:. 1) b in
                             [ product <-- sel_bottom (sa *+ sb) 64
                             ; mstate <--. Mstate.product
                             ])
                            (* DIV, DIVU, REM, REMU, on magnitudes. *)
                            (let signed = ~:(lsb funct3) in
                             let neg_a = signed &: msb a
                             and neg_b = signed &: msb b in
                             let abs v n = mux2 n (zero 32 -: v) v in
                             [ div_n <-- abs a neg_a
                             ; div_d <-- abs b neg_b
                             ; div_q <--. 0
                             ; div_r <--. 0
                             ; div_count <--. 32
                             ; div_neg_q <-- (neg_a ^: neg_b)
                             ; div_neg_r <-- neg_a
                             ; div_rem <-- funct3.:[1, 1]
                             ; mstate <--. Mstate.dividing
                             ])
                        ] )
                    ; ( of_int ~width:2 Mstate.dividing
                      , let partial = sel_bottom div_r.value 31 @: msb div_n.value in
                        let fits = partial >=: div_d.value in
                        [ div_r <-- mux2 fits (partial -: div_d.value) partial
                        ; div_q <-- sel_bottom div_q.value 31 @: fits
                        ; div_n <-- sll div_n.value 1
                        ; div_count <-- div_count.value -:. 1
                        ; when_ (div_count.value ==:. 1) [ mstate <--. Mstate.quotient ]
                        ] )
                    ; of_int ~width:2 Mstate.product, [ mstate <--. Mstate.first ]
                    ; of_int ~width:2 Mstate.quotient, [ mstate <--. Mstate.first ]
                    ]
                ]
            ; (* F, D and X. *)
              if_
                kill.value
                [ (* Everything younger than last cycle's M is cancelled:
                     start again at the target. *)
                  pc_f <-- kill_target.value +:. 4
                ; d_valid <--. 1
                ; pc_d <-- kill_target.value
                ; x_valid <--. 0
                ; m_valid <--. 0
                ; mstate <--. Mstate.first
                ]
              @@ elif
                   redirect
                   [ pc_f <-- jump_target +:. 4
                   ; d_valid <--. 1
                   ; pc_d <-- jump_target
                   ; x_valid <--. 0
                   ]
              @@ elif hold [ fwd1_x <--. 0; fwd2_x <--. 0; late_use_x <--. 0 ]
              @@ [ (* X takes D's instruction, if it came. *)
                   when_ ~:d_bubble [ pc_f <-- pc_f.value +:. 4; pc_d <-- pc_f.value ]
                 ; d_valid <--. 1
                 ; x_valid <-- d_ok
                 ; pc_x <-- pc_d.value
                 ; ir_x <-- i.imem_q
                 ; rs1v_x <-- d_rs1
                 ; rs2v_x <-- d_rs2
                 ; (let into_m r = leaves &: x_we &: (x.:[11, 7] <>:. 0) &: (x.:[11, 7] ==: r) in
                    let r1 = into_m (rs1_of i.imem_q)
                    and r2 = into_m (rs2_of i.imem_q) in
                    proc
                      [ fwd1_x <-- (r1 &: ~:x_late)
                      ; fwd2_x <-- (r2 &: ~:x_late)
                      ; late_use_x <-- (x_late &: (r1 |: r2))
                      ])
                 ]
            ]
        ]
    ];
  { O.imem_re = running.value
  ; imem_addr = fetch_addr
  ; dmem_re = ram_access &: is_load
  ; dmem_we = ram_access &: is_store
  ; dmem_addr = mem_addr
  ; dmem_wdata = wdata
  ; dmem_wstrb = wstrb
  ; kill = kill.value
  ; io_re = leaves &: memory &: ~:in_ram &: is_load
  ; io_raddr = load_addr
  ; io_rdone = m_commits_other &: m_io_load.value
  ; io_rdone_addr = m_io_addr.value
  ; io_we = m_commits_other &: m_io_store.value
  ; io_waddr = m_io_addr.value
  ; io_wdata = m_io_wdata.value
  ; io_wstrb = m_io_wstrb.value
  ; running = running.value
  ; halted = halted.value
  ; illegal = illegal.value
  ; at_instruction = m_live &: ~:m_missed &: ~:(m_interrupt.value)
  ; pc = pc_m.value
  ; instruction = ir_m.value
  ; perf_load_use = late_use
  ; perf_redirect = redirect
  ; perf_mop = x_live &: is_mop &: ~:m_done &: ~:late_use
  ; perf_replay = m_missed
  }
;;
