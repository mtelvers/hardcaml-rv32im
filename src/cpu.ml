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
end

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
  and is_op_imm = is Op.op_imm
  and is_alu_op = is Op.op &: ((funct7 ==:. 0) |: (funct7 ==:. 0x20))
  and is_mop = is Op.op &: (funct7 ==:. 1)
  and is_fence = is Op.misc_mem in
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
      ]
  in
  let bad = x_valid.value &: ~:known in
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
  let leaves = running.value &: x_valid.value &: complete &: ~:bad in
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
      ]
  in
  let x_we = is_lui |: is_auipc |: is_jal |: is_jalr |: is_load |: is_op_imm |: is_alu_op |: is_mop in
  (* Redirection: jumps, taken branches, and FENCE (FENCE.I: whatever is
     in D may predate a store). *)
  let redirect = leaves &: (is_jal |: is_jalr |: (is_branch &: taken) |: is_fence) in
  let target =
    priority_select_with_default
      ~default:next_pc
      [ { With_valid.valid = is_jal; value = pc +: imm_j }
      ; { valid = is_jalr; value = (a +: imm_i) &: of_int ~width:32 (lnot 1) }
      ; { valid = is_branch; value = pc +: imm_b }
      ]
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
        [ when_
            running.value
            [ (* M takes what leaves X. *)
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
            ; (* Multiply/divide (not while waiting for a load). *)
              when_
                (x_valid.value &: is_mop &: ~:load_use)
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
  ; at_instruction = running.value &: x_valid.value &: complete &: enable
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
