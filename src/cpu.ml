(* An RV32IM core: the base integer instructions and multiply/divide.

   A four-stage pipeline:
   - F  fetch: request the next instruction (at pc + 4; branches aren't
        predicted);
   - D  decode: the instruction arrives, and its registers are read (with
        the result M is writing this cycle bypassed in);
   - X  execute: the ALU, branches and jumps, load and store requests;
   - M  memory: load data arrives; the result is written back.
   M's result is forwarded to X, except a load's: an instruction using a
   register the load in M is writing waits a cycle in X (taking the loaded
   value into its operand registers meanwhile). Forwarding load data would
   put the cache's RAM output, the address adder and the next request in
   one cycle. A taken branch or jump costs a cycle: X redirects the fetch it
   is issuing that cycle, and the instruction in D is dropped.
   Multiplication stays two cycles in X (the product registered out of the
   DSPs), division 34 (a 32-step shift-and-subtract divider); meanwhile D
   asks for its instruction again rather than keep it.

   Memory is behind a request interface: a read issued in one cycle answers
   the next, and while [stall] is high every register holds and the same
   requests go out again. Instruction and data reads are separate ports; the
   byte address space is the system's (see System).

   Anything else (CSR instructions, ECALL, EBREAK, an illegal instruction)
   stops the core with [halted] and [illegal] set and [pc] showing where. *)

open! Base
open Hardcaml
open Signal

let reset_pc = 0x8000_0000

module I = struct
  type 'a t =
    { clock : 'a
    ; clear : 'a
    ; start : 'a (* begin (again) at reset_pc *)
    ; stall : 'a
    ; imem_q : 'a [@bits 32] (* the instruction at imem_addr, a cycle later *)
    ; dmem_q : 'a [@bits 32] (* the word at dmem_addr, a cycle later *)
    ; mtime : 'a [@bits 64] (* for the time CSR *)
    ; mtip : 'a (* the machine timer interrupt is pending *)
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { imem_re : 'a
    ; imem_addr : 'a [@bits 32]
    ; dmem_re : 'a
    ; dmem_we : 'a
    ; dmem_addr : 'a [@bits 32] (* byte address; the word is addr / 4 *)
    ; dmem_wdata : 'a [@bits 32] (* already in its byte lanes *)
    ; dmem_wstrb : 'a [@bits 4]
    ; dmem_write_request : 'a
      (* [dmem_we] before the stall gates it: a device may stall the core on
         it, where gating it by the stall would be a loop *)
    ; running : 'a
    ; halted : 'a
    ; illegal : 'a (* halted on an instruction it doesn't implement *)
    ; at_instruction : 'a
      (* high once per instruction, in the cycle it leaves X: the registers
         (with [pending_*] applied) are as they were before it *)
    ; pc : 'a [@bits 32] (* X's *)
    ; instruction : 'a [@bits 32] (* X's *)
    ; pending_we : 'a (* M's register write, landing at the end of this cycle *)
    ; pending_rd : 'a [@bits 5]
    ; pending_value : 'a [@bits 32]
      (* For counting, each for one (unstalled) cycle: *)
    ; perf_load_use : 'a (* X waiting for a load *)
    ; perf_redirect : 'a (* a jump or taken branch (or FENCE) *)
    ; perf_mop : 'a (* X busy multiplying or dividing *)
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
  let enable = ~:(i.stall) in
  let reg width = Variable.reg ~enable spec ~width in
  let running = reg 1 in
  let halted = reg 1 in
  let illegal = reg 1 in
  (* F: where the next fetch is from. *)
  let pc_f = reg 32 in
  (* D: the instruction at [pc_d] is arriving on [imem_q]. *)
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
     wait a cycle for M's load. *)
  let fwd1_x = reg 1 in
  let fwd2_x = reg 1 in
  let load_use_x = reg 1 in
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
  let mcycle = Variable.reg spec ~width:64 (* every cycle, stalled or not *) in
  (* M. *)
  let m_valid = reg 1 in
  let m_we = reg 1 in
  let m_rd = reg 5 in
  let m_value = reg 32 in
  let m_load = reg 1 in
  let m_load_ofs = reg 2 in
  let m_load_funct3 = reg 3 in
  (* M's result: a load's data, aligned, or what X computed. *)
  let m_result =
    let q = i.dmem_q in
    let bytes = split_lsb ~part_width:8 q in
    let halves = split_lsb ~part_width:16 q in
    let byte = mux m_load_ofs.value bytes in
    let half = mux (msb m_load_ofs.value) halves in
    let loaded =
      mux
        m_load_funct3.value
        [ sresize byte 32; sresize half 32; q; q; uresize byte 32; uresize half 32 ]
    in
    mux2 m_load.value loaded m_value.value
  in
  let m_writes = running.value &: m_valid.value &: m_we.value &: (m_rd.value <>:. 0) in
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
           ; write_enable = m_writes &: enable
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
  (* Waiting for a load in M. *)
  let load_use = x_valid.value &: load_use_x.value in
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
  (* CSRs: what each address reads as. Anything else is an illegal
     instruction, as is writing a read-only one (address bits 11..10 set).
     Machine mode only: mstatus.MPP reads as M; the performance counters
     3-31 and their events read as zero (allowed). *)
  let csr_addr = x.:[31, 20] in
  let at a = csr_addr ==:. a in
  let within lo hi = (csr_addr >=:. lo) &: (csr_addr <=:. hi) in
  let mip = concat_msb [ zero 20; gnd; zero 3; i.mtip; zero 3; gnd; zero 3 ] in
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
  let csr_exists = List.reduce_exn ~f:( |: ) (List.map csr_table ~f:fst) in
  let csr_old =
    priority_select_with_default
      ~default:(zero 32)
      (List.map csr_table ~f:(fun (valid, value) -> { With_valid.valid; value }))
  in
  let csr_src = mux2 funct3.:(2) (uresize x.:[19, 15] 32) a in
  let csr_writes = (sel_bottom funct3 2 ==:. 1) |: (x.:[19, 15] <>:. 0) in
  let csr_new =
    mux (sel_bottom funct3 2) [ csr_src; csr_src; csr_old |: csr_src; csr_old &: ~:csr_src ]
  in
  let csr_illegal = ~:csr_exists |: (csr_writes &: (csr_addr.:[11, 10] ==:. 3)) in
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
  let complete = (~:is_mop |: m_done) &: ~:load_use in
  let hold = x_valid.value &: ((is_mop &: ~:m_done) |: load_use) in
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
  let exceptions =
    [ ~:(msb pc), Cause.fetch_fault, pc (* fetched from outside memory *)
    ; ~:known, Cause.illegal, x
    ; is_ebreak, Cause.breakpoint, pc
    ; is_ecall, Cause.ecall, zero 32
    ; ( (is_jal &: imm_j.:(1))
        |: (is_jalr &: jalr_low.:(1))
        |: (is_branch &: taken &: imm_b.:(1))
      , Cause.misaligned_fetch
      , zero 32 (* the target: filled in below *) )
    ; is_load &: misaligned load_low ~funct3, Cause.misaligned_load, a +: imm_i
    ; is_store &: misaligned store_low ~funct3, Cause.misaligned_store, a +: imm_s
    ; is_load &: unmapped (a +: imm_i), Cause.load_fault, a +: imm_i
    ; is_store &: unmapped (a +: imm_s), Cause.store_fault, a +: imm_s
    ]
  in
  let excepts = List.reduce_exn ~f:( |: ) (List.map exceptions ~f:(fun (c, _, _) -> c)) in
  let ready = running.value &: x_valid.value &: complete in
  (* The timer interrupt, taken at the instruction in X before it runs (or
     before a multiply or divide starts). *)
  let interrupt =
    running.value
    &: x_valid.value
    &: st_mie.value
    &: mtie.value
    &: i.mtip
    &: (~:is_mop |: (mstate.value ==:. Mstate.first))
  in
  let trap = interrupt |: (ready &: excepts) in
  let leaves = ready &: ~:excepts &: ~:interrupt in
  (* With no trap handler yet (mtvec still 0), stop instead. *)
  let bad = trap &: (mtvec.value ==:. 0) in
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
      ; { valid = is_csr; value = csr_old }
      ]
  in
  let x_we =
    is_lui |: is_auipc |: is_jal |: is_jalr |: is_load |: is_op_imm |: is_alu_op |: is_mop |: is_csr
  in
  (* Redirection: jumps, taken branches, and FENCE (FENCE.I: whatever is
     in D may predate a store). *)
  let redirect =
    (leaves &: (is_jal |: is_jalr |: (is_branch &: taken) |: is_fence |: is_mret)) |: (trap &: ~:bad)
  in
  let jump_target =
    priority_select_with_default
      ~default:next_pc
      [ { With_valid.valid = is_jal; value = pc +: imm_j }
      ; { valid = is_jalr; value = (a +: imm_i) &: of_int ~width:32 (lnot 1) }
      ; { valid = is_branch; value = pc +: imm_b }
      ]
  in
  (* Traps go to mtvec's base: exceptions in either mode, and interrupts in
     direct mode; vectored, an interrupt goes to base + 4 x cause. *)
  let mtvec_base = mtvec.value &: of_int ~width:32 (lnot 3) in
  let trap_target =
    mux2 (interrupt &: lsb mtvec.value) (mtvec_base +:. (4 * 7)) mtvec_base
  in
  let target = mux2 trap trap_target (mux2 is_mret mepc.value jump_target) in
  let cause, tval =
    let pick f =
      priority_select_with_default
        ~default:(zero 32)
        (List.map exceptions ~f:(fun (c, cause, tval) ->
           { With_valid.valid = c; value = f cause tval }))
    in
    ( mux2
        interrupt
        (of_int ~width:32 Cause.timer_interrupt)
        (pick (fun cause _ -> of_int ~width:32 cause))
    , mux2
        interrupt
        (zero 32)
        (pick (fun cause tval -> if cause = Cause.misaligned_fetch then jump_target else tval)) )
  in
  (* Loads and stores. *)
  let load_addr = a +: imm_i in
  let store_addr = a +: imm_s in
  let store_ofs = sel_bottom store_addr 2 in
  let dmem_re = leaves &: is_load in
  let dmem_we = leaves &: is_store in
  let dmem_addr = mux2 is_store store_addr load_addr in
  let dmem_wdata =
    (* The value in its lanes: sb repeats the byte, sh the half, and the
       strobes pick. *)
    mux funct3 [ repeat (sel_bottom b 8) 4; repeat (sel_bottom b 16) 2; b ]
  in
  let dmem_wstrb =
    mux
      funct3
      [ log_shift sll (of_int ~width:4 0b0001) store_ofs
      ; log_shift sll (of_int ~width:4 0b0011) store_ofs
      ; of_int ~width:4 0b1111
      ]
  in
  (* F: what to fetch. *)
  let fetch_addr = mux2 redirect target (mux2 hold pc_d.value pc_f.value) in
  let start = i.start &: ~:(running.value) in
  compile
    [ if_
        start
        [ running <--. 1
        ; halted <--. 0
        ; illegal <--. 0
        ; pc_f <--. reset_pc
        ; d_valid <--. 0
        ; x_valid <--. 0
        ; m_valid <--. 0
        ; mstate <--. Mstate.first
        ]
        [ when_ running.value [ mcycle <-- mcycle.value +:. 1 ]
        ; when_
            running.value
            [ (* Counting, CSR writes, traps and returns. *)
              when_ leaves [ minstret <-- minstret.value +:. 1 ]
            ; when_
                (leaves &: is_csr &: csr_writes)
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
            ; when_ (leaves &: is_mret) [ st_mie <-- st_mpie.value; st_mpie <--. 1 ]
            ; when_
                (trap &: ~:bad)
                [ mepc <-- pc
                ; mcause <-- cause
                ; mtval <-- tval
                ; st_mpie <-- st_mie.value
                ; st_mie <--. 0
                ]
            ; (* M takes what leaves X. *)
              m_valid <-- leaves
            ; m_we <-- x_we
            ; m_rd <-- x.:[11, 7]
            ; m_value <-- x_value
            ; m_load <-- is_load
            ; m_load_ofs <-- sel_bottom load_addr 2
            ; m_load_funct3 <-- funct3
            ; (* The loaded value, for the instruction waiting for it. *)
              when_
                load_use
                [ rs1v_x <-- from_m (rs1_of x) rs1v_x.value
                ; rs2v_x <-- from_m (rs2_of x) rs2v_x.value
                ]
            ; (* Multiply/divide (not while waiting for a load, nor if
                 interrupted before starting). *)
              when_
                (x_valid.value &: is_mop &: ~:load_use &: ~:interrupt)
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
            ; if_
                bad
                [ halted <--. 1
                ; illegal <--. 1
                ; running <--. 0
                ; d_valid <--. 0
                ; x_valid <--. 0
                ]
              @@ elif
                   redirect
                   [ pc_f <-- target +:. 4
                   ; d_valid <--. 1
                   ; pc_d <-- target
                   ; x_valid <--. 0
                   ]
              @@ elif hold [ fwd1_x <--. 0; fwd2_x <--. 0; load_use_x <--. 0 ]
              @@ [ pc_f <-- pc_f.value +:. 4
                 ; d_valid <--. 1
                 ; pc_d <-- pc_f.value
                 ; x_valid <-- d_valid.value
                 ; pc_x <-- pc_d.value
                 ; ir_x <-- i.imem_q
                 ; rs1v_x <-- d_rs1
                 ; rs2v_x <-- d_rs2
                 ; (let into_m r =
                      leaves &: x_we &: (x.:[11, 7] <>:. 0) &: (x.:[11, 7] ==: r)
                    in
                    let r1 = into_m (rs1_of i.imem_q)
                    and r2 = into_m (rs2_of i.imem_q) in
                    proc
                      [ fwd1_x <-- (r1 &: ~:is_load)
                      ; fwd2_x <-- (r2 &: ~:is_load)
                      ; load_use_x <-- (is_load &: (r1 |: r2))
                      ])
                 ]
            ]
        ]
    ];
  { O.imem_re = running.value &: ~:bad
  ; imem_addr = fetch_addr
  ; dmem_re
  ; dmem_we = dmem_we &: enable
  ; dmem_addr
  ; dmem_wdata
  ; dmem_wstrb
  ; dmem_write_request = dmem_we
  ; running = running.value
  ; halted = halted.value
  ; illegal = illegal.value
  ; at_instruction = running.value &: x_valid.value &: complete &: ~:interrupt &: enable
  ; pc
  ; instruction = x
  ; pending_we = m_writes
  ; pending_rd = m_rd.value
  ; pending_value = m_result
  ; perf_load_use = running.value &: load_use &: enable
  ; perf_redirect = redirect &: enable
  ; perf_mop = running.value &: x_valid.value &: is_mop &: ~:m_done &: ~:load_use &: enable
  }
;;
