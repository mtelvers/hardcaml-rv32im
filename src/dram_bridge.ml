(* From the core's clock domain to LiteDRAM's (fpga/zinc_ddr_top.v): one
   request at a time, either a cache line (8 words: four 64-bit beats on the
   controller's native port) or a 32-bit access to its control registers
   (the host's DDR2 initialisation and read leveling).

   The two sides hand over with toggles through two-flop synchronisers: the
   requester sets up its request registers, then flips [req]; the DRAM side
   sees the flip, does the access, sets up the answer and flips [ack]. Each
   side's registers are stable while the other reads them. With
   [~same_clock:true] (the core on LiteDRAM's clock) there are no
   synchronisers, just the toggles.

   A line write is answered ([mem_ready]) as soon as it is taken, and done
   while the cache goes on; the next request waits for it. (After ZINC's
   bridge, which waited.) *)

open! Base
open Hardcaml
open Signal

module I = struct
  type 'a t =
    { clock : 'a (* the core's *)
    ; clear : 'a
    ; dram_clock : 'a (* LiteDRAM's user_clk *)
    ; dram_clear : 'a (* its user_rst *)
      (* The caches' backing port (Memory.O / Machine.O). *)
    ; mem_valid : 'a
    ; mem_we : 'a
    ; mem_addr : 'a [@bits 32] (* 8-word lines *)
    ; mem_wdata : 'a [@bits 256]
      (* A control register access from the host: [csr_start] for one cycle. *)
    ; csr_start : 'a
    ; csr_we : 'a
    ; csr_addr : 'a [@bits 32] (* byte address *)
    ; csr_wdata : 'a [@bits 32]
      (* LiteDRAM, in its own domain. *)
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
    { mem_ready : 'a
    ; mem_rvalid : 'a
    ; mem_rdata : 'a [@bits 256]
    ; csr_done : 'a (* for one cycle; [csr_rdata] holds a read's value *)
    ; csr_rdata : 'a [@bits 32]
      (* To LiteDRAM. *)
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

module Core_state = struct
  type t =
    | Idle
    | Writing (* a line write, already answered *)
    | Waiting
    | Answer (* mem_ready this cycle; a read's data the next *)
    | Read_data
  [@@deriving compare, enumerate, sexp_of]
end

module Dram_state = struct
  type t =
    | Idle
    | Command
    | Write_data
    | Read_data
    | Register
  [@@deriving compare, enumerate, sexp_of]
end

let create ?(same_clock = false) (i : _ I.t) : _ O.t =
  let open Always in
  let spec = Reg_spec.create ~clock:i.clock ~clear:i.clear () in
  let dspec = Reg_spec.create ~clock:i.dram_clock ~clear:i.dram_clear () in
  let sync spec x = if same_clock then x else reg spec (reg spec x) in
  (* Core side: the request, held until answered. *)
  let csm = State_machine.create (module Core_state) spec in
  let req = Variable.reg spec ~width:1 in
  let is_csr = Variable.reg spec ~width:1 in
  let we = Variable.reg spec ~width:1 in
  let addr = Variable.reg spec ~width:32 in
  let wdata = Variable.reg spec ~width:256 in
  let ack_seen = Variable.reg spec ~width:1 in
  let csr_done = Variable.wire ~default:gnd in
  (* DRAM side: the answer. *)
  let dsm = State_machine.create (module Dram_state) dspec in
  let ack = Variable.reg dspec ~width:1 in
  let req_seen = Variable.reg dspec ~width:1 in
  let answer = Variable.reg dspec ~width:256 in
  (* Beats: commands issued, data beats done (written or read). *)
  let cmd_k = Variable.reg dspec ~width:3 in
  let data_k = Variable.reg dspec ~width:3 in
  let ack_synced = sync spec ack.value in
  let reading = dsm.is Read_data |: (dsm.is Command &: ~:(we.value)) in
  let read_beat =
    when_
      (reading &: i.rdata_valid)
      [ answer
        <-- mux
              data_k.value
              (List.init 4 ~f:(fun n ->
                 let pieces =
                   List.init 4 ~f:(fun b ->
                     if b = n then i.rdata_data else answer.value.:[(64 * b) + 63, 64 * b])
                 in
                 concat_lsb pieces))
      ; data_k <-- data_k.value +:. 1
      ]
  in
  let req_synced = sync dspec req.value in
  compile
    [ csm.switch
        [ ( Idle
          , [ if_
                i.csr_start
                [ is_csr <--. 1
                ; we <-- i.csr_we
                ; addr <-- i.csr_addr
                ; wdata <-- uresize i.csr_wdata 256
                ; req <-- ~:(req.value)
                ; csm.set_next Waiting
                ]
              @@ elif
                   i.mem_valid
                   [ is_csr <--. 0
                   ; we <-- i.mem_we
                   ; addr <-- i.mem_addr
                   ; wdata <-- i.mem_wdata
                   ; req <-- ~:(req.value)
                   ; if_ i.mem_we [ csm.set_next Writing ] [ csm.set_next Waiting ]
                   ]
                   []
            ] )
        ; ( Writing
          , [ when_
                (ack_synced <>: ack_seen.value)
                [ ack_seen <-- ack_synced; csm.set_next Idle ]
            ] )
        ; ( Waiting
          , [ when_
                (ack_synced <>: ack_seen.value)
                [ ack_seen <-- ack_synced
                ; if_ is_csr.value [ csr_done <-- vdd; csm.set_next Idle ] [ csm.set_next Answer ]
                ]
            ] )
        ; Answer, [ if_ we.value [ csm.set_next Idle ] [ csm.set_next Read_data ] ]
        ; Read_data, [ csm.set_next Idle ]
        ]
    ; dsm.switch
        [ ( Idle
          , [ when_
                (req_synced <>: req_seen.value)
                [ req_seen <-- req_synced
                ; cmd_k <--. 0
                ; data_k <--. 0
                ; if_ is_csr.value [ dsm.set_next Register ] [ dsm.set_next Command ]
                ]
            ] )
        ; (* A write: command then data, four times. A read: four commands
             back to back, collecting the data as it comes. *)
          ( Command
          , [ when_
                i.cmd_ready
                [ cmd_k <-- cmd_k.value +:. 1
                ; if_
                    we.value
                    [ dsm.set_next Write_data ]
                    [ when_ (cmd_k.value ==:. 3) [ dsm.set_next Read_data ] ]
                ]
            ; read_beat
            ] )
        ; ( Write_data
          , [ when_
                i.wdata_ready
                [ data_k <-- data_k.value +:. 1
                ; if_
                    (data_k.value ==:. 3)
                    [ ack <-- ~:(ack.value); dsm.set_next Idle ]
                    [ dsm.set_next Command ]
                ]
            ] )
        ; ( Read_data
          , [ read_beat
            ; when_
                ((data_k.value ==:. 3) &: i.rdata_valid)
                [ ack <-- ~:(ack.value); dsm.set_next Idle ]
            ] )
        ; ( Register
          , [ when_
                i.wb_ack
                [ answer <-- uresize i.wb_dat_r 256; ack <-- ~:(ack.value); dsm.set_next Idle ]
            ] )
        ]
    ];
  let in_register = dsm.is Register in
  { O.mem_ready = (csm.is Answer &: ~:(we.value)) |: (csm.is Idle &: ~:(i.csr_start) &: i.mem_valid &: i.mem_we)
  ; mem_rvalid = csm.is Read_data
  ; mem_rdata = answer.value
  ; csr_done = csr_done.value
  ; csr_rdata = sel_bottom answer.value 32
  ; cmd_valid = dsm.is Command
  ; cmd_we = we.value
  ; cmd_addr = sel_bottom (sll addr.value 2 +: uresize cmd_k.value 32) 24
  ; wdata_valid = dsm.is Write_data
  ; wdata_we = ones 8
  ; wdata_data = mux data_k.value (List.init 4 ~f:(fun b -> wdata.value.:[(64 * b) + 63, 64 * b]))
  ; rdata_ready = reading
  ; wb_adr = sel_bottom (srl addr.value 2) 30
  ; wb_dat_w = sel_bottom wdata.value 32
  ; wb_cyc = in_register
  ; wb_stb = in_register
  ; wb_we = in_register &: we.value
  ; wb_sel = ones 4
  }
;;
