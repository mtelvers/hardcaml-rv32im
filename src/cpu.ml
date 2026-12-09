(* An RV32IM core: the base integer instructions and multiply/divide.

   A multi-cycle design, to start: each instruction is decoded (its
   registers read) in one cycle and executed in the next, which also fetches
   the next instruction, so most instructions take 2 cycles and loads 3.
   Multiplication takes the DSPs two cycles; division is a 32-step
   shift-and-subtract divider.

   Memory is behind a request interface, as in the ZINC core: a read issued
   in one cycle answers the next, and while [stall] is high every register
   holds and the same requests go out again. Instruction and data reads are
   separate ports; the byte address space is the system's (see System).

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
    ; at_instruction : 'a (* high once per instruction, as it starts *)
    ; pc : 'a [@bits 32]
    ; instruction : 'a [@bits 32] (* in [Execute] *)
    }
  [@@deriving hardcaml]
end

module State = struct
  type t =
    | Idle
    | Fetch
    | Decode
    | Execute
    | Load
    | Multiply
    | Divide
    | Divide_done
    | Halted
  [@@deriving compare, enumerate, sexp_of]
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
  let misc_mem = 0b0001111 (* FENCE *)
end

let create (i : _ I.t) : _ O.t =
  let open Always in
  let spec = Reg_spec.create ~clock:i.clock ~clear:i.clear () in
  let enable = ~:(i.stall) in
  let sm = State_machine.create ~enable (module State) spec in
  let reg width = Variable.reg ~enable spec ~width in
  let pc = reg 32 in
  let ir = reg 32 in
  let rs1v = reg 32 in
  let rs2v = reg 32 in
  let illegal = reg 1 in
  (* Loads: the byte offset and kind, waiting for the data. *)
  let load_ofs = reg 2 in
  let load_funct3 = reg 3 in
  (* M extension: the product, and the divider's state. *)
  let product = reg 64 in
  let div_n = reg 32
  and div_d = reg 32
  and div_q = reg 32
  and div_r = reg 32 in
  let div_count = reg 6 in
  let div_neg_q = reg 1
  and div_neg_r = reg 1
  and div_rem = reg 1 in
  (* Ports, driven below. *)
  let wire width = Variable.wire ~default:(zero width) in
  let imem_re = wire 1 in
  let imem_addr = wire 32 in
  let dmem_re = wire 1 in
  let dmem_we = wire 1 in
  let dmem_addr = wire 32 in
  let dmem_wdata = wire 32 in
  let dmem_wstrb = wire 4 in
  let rd_we = wire 1 in
  let rd_value = wire 32 in
  (* The register file: two read ports (asynchronous, so distributed RAM),
     one write port. x0 is never written. *)
  let fields ir =
    let rs1 = ir.:[19, 15]
    and rs2 = ir.:[24, 20]
    and rd = ir.:[11, 7] in
    rs1, rs2, rd
  in
  let _, _, rd = fields ir.value in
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
           ; write_address = rd
           ; write_enable = rd_we.value &: (rd <>:. 0) &: enable
           ; write_data = rd_value.value
           }
        |]
      ~read_addresses:
        (let rs1, rs2, _ = fields i.imem_q in
         [| rs1; rs2 |])
  in
  (* Decoding [ir]. *)
  let x = ir.value in
  let opcode = x.:[6, 0] in
  let funct3 = x.:[14, 12] in
  let funct7 = x.:[31, 25] in
  let imm_i = sresize x.:[31, 20] 32 in
  let imm_s = sresize (x.:[31, 25] @: x.:[11, 7]) 32 in
  let imm_b = sresize (x.:[31, 31] @: x.:[7, 7] @: x.:[30, 25] @: x.:[11, 8] @: gnd) 32 in
  let imm_u = x.:[31, 12] @: zero 12 in
  let imm_j = sresize (x.:[31, 31] @: x.:[19, 12] @: x.:[20, 20] @: x.:[30, 21] @: gnd) 32 in
  let a = rs1v.value
  and b = rs2v.value in
  let is op = opcode ==:. op in
  let next_pc = pc.value +:. 4 in
  (* ALU: register-register (OP) or register-immediate (OP-IMM). *)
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
  let taken =
    mux
      funct3
      [ a ==: b; a <>: b; gnd; gnd; a <+ b; a >=+ b; a <: b; a >=: b ]
  in
  (* Go on to the next instruction at [target]: fetch it now. *)
  let go target =
    [ pc <-- target; imem_re <-- vdd; imem_addr <-- target; sm.set_next Decode ]
  in
  let write_rd v = [ rd_we <-- vdd; rd_value <-- v ] in
  let stop ~bad = [ illegal <--. Bool.to_int bad; sm.set_next Halted ] in
  let load_addr = a +: imm_i in
  let store_addr = a +: imm_s in
  let is_m = funct7 ==:. 1 in
  compile
    [ sm.switch
        [ ( Idle
          , [ when_ i.start [ pc <--. reset_pc; illegal <--. 0; sm.set_next Fetch ] ] )
        ; Fetch, [ imem_re <-- vdd; imem_addr <-- pc.value; sm.set_next Decode ]
        ; (* The instruction arrives; its registers are read from it. *)
          ( Decode
          , [ ir <-- i.imem_q
            ; rs1v <-- regs.(0)
            ; rs2v <-- regs.(1)
            ; sm.set_next Execute
            ] )
        ; ( Execute
          , [ if_ (is Op.lui) (write_rd imm_u @ go next_pc)
              @@ elif (is Op.auipc) (write_rd (pc.value +: imm_u) @ go next_pc)
              @@ elif (is Op.jal) (write_rd next_pc @ go (pc.value +: imm_j))
              @@ elif
                   (is Op.jalr)
                   (write_rd next_pc @ go ((a +: imm_i) &: of_int ~width:32 (lnot 1)))
              @@ elif
                   (is Op.branch)
                   [ if_
                       ((funct3 ==:. 2) |: (funct3 ==:. 3))
                       (stop ~bad:true)
                       [ if_ taken (go (pc.value +: imm_b)) (go next_pc) ]
                   ]
              @@ elif
                   (is Op.load)
                   [ dmem_re <-- vdd
                   ; dmem_addr <-- load_addr
                   ; load_ofs <-- sel_bottom load_addr 2
                   ; load_funct3 <-- funct3
                   ; sm.set_next Load
                   ]
              @@ elif
                   (is Op.store)
                   (let ofs = sel_bottom store_addr 2 in
                    [ dmem_we <-- vdd
                    ; dmem_addr <-- store_addr
                    ; (* The value in its lanes: sb repeats the byte, sh the
                         half, and the strobes pick. *)
                      dmem_wdata
                      <-- mux
                            funct3
                            [ repeat (sel_bottom b 8) 4
                            ; repeat (sel_bottom b 16) 2
                            ; b
                            ]
                    ; dmem_wstrb
                      <-- mux
                            funct3
                            [ log_shift sll (of_int ~width:4 0b0001) ofs
                            ; log_shift sll (of_int ~width:4 0b0011) ofs
                            ; of_int ~width:4 0b1111
                            ]
                    ]
                    @ go next_pc)
              @@ elif
                   (is Op.op_imm)
                   (* SRAI has bit 30 set; SUB doesn't exist for immediates. *)
                   (write_rd (alu ~rhs:imm_i ~sub_or_sra:(x.:[30, 30] &: (funct3 ==:. 5)))
                    @ go next_pc)
              @@ elif
                   (is Op.op &: is_m)
                   [ if_
                       (funct3 <:. 4)
                       (* MUL, MULH, MULHSU, MULHU: a 33x33 signed product
                          covers every signedness. *)
                       (let ext signed v = mux2 signed (msb v) gnd @: v in
                        let sa = ext (funct3 <>:. 3) a
                        and sb = ext (funct3 ==:. 1) b in
                        [ product <-- sel_bottom (sa *+ sb) 64; sm.set_next Multiply ])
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
                        ; sm.set_next Divide
                        ])
                   ]
              @@ elif
                   (is Op.op &: ((funct7 ==:. 0) |: (funct7 ==:. 0x20)))
                   (write_rd (alu ~rhs:b ~sub_or_sra:x.:[30, 30]) @ go next_pc)
              @@ elif (is Op.misc_mem) (go next_pc)
              @@ (* ECALL, EBREAK, CSRs and anything else. *)
              stop ~bad:true
            ] )
        ; ( Load
          , let bytes = split_lsb ~part_width:8 i.dmem_q in
            let halves = split_lsb ~part_width:16 i.dmem_q in
            let byte = mux load_ofs.value bytes in
            let half = mux (msb load_ofs.value) halves in
            let value =
              mux
                load_funct3.value
                [ sresize byte 32
                ; sresize half 32
                ; i.dmem_q
                ; i.dmem_q
                ; uresize byte 32
                ; uresize half 32
                ]
            in
            write_rd value @ go next_pc )
        ; ( Multiply
          , let p = product.value in
            write_rd (mux2 (funct3 ==:. 0) (sel_bottom p 32) p.:[63, 32]) @ go next_pc )
        ; ( Divide
          , let partial = sel_bottom div_r.value 31 @: msb div_n.value in
            let fits = partial >=: div_d.value in
            [ div_r <-- mux2 fits (partial -: div_d.value) partial
            ; div_q <-- sel_bottom div_q.value 31 @: fits
            ; div_n <-- sll div_n.value 1
            ; div_count <-- div_count.value -:. 1
            ; when_ (div_count.value ==:. 1) [ sm.set_next Divide_done ]
            ] )
        ; ( Divide_done
          , (* Division by zero: quotient all ones, remainder the dividend,
               which the magnitudes already give (with the signs below). *)
            let negate_if c v = mux2 c (zero 32 -: v) v in
            let zero_divisor = b ==:. 0 in
            let q = mux2 zero_divisor (ones 32) (negate_if div_neg_q.value div_q.value) in
            let r = negate_if div_neg_r.value div_r.value in
            write_rd (mux2 div_rem.value r q) @ go next_pc )
        ; Halted, [ when_ i.start [ pc <--. reset_pc; illegal <--. 0; sm.set_next Fetch ] ]
        ]
    ];
  { O.imem_re = imem_re.value
  ; imem_addr = imem_addr.value
  ; dmem_re = dmem_re.value
  ; dmem_we = dmem_we.value &: enable
  ; dmem_addr = dmem_addr.value
  ; dmem_wdata = dmem_wdata.value
  ; dmem_wstrb = dmem_wstrb.value
  ; dmem_write_request = dmem_we.value
  ; running = ~:(sm.is Idle) &: ~:(sm.is Halted)
  ; halted = sm.is Halted
  ; illegal = illegal.value
  ; at_instruction = sm.is Decode &: enable
  ; pc = pc.value
  ; instruction = ir.value
  }
;;
