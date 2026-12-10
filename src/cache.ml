(* A write-back, direct-mapped cache in block RAM in front of a slower
   backing memory (the DDR2), with two ports: instruction fetches ([i_*],
   read only) and data ([d_*], a read or a write with byte strobes). Both
   see one memory, so stores are seen by fetches (no FENCE.I needed) and
   whatever the host writes through the data port is there for the core.

   (After ZINC's cache, which had one cache per port: code and data were
   separate memories there.)

   The protocol for each port is the core's: a request in cycle t is
   answered in t+1, unless [stall] is high in t+1, in which case the answer
   is there in the first cycle [stall] is low again. Requests are only
   taken while [freeze] (anything holding the core, this cache included) is
   low.

   A request is taken in cycle t (the RAMs read at its address) and checked
   in t+1 against the tags. A write that hits is committed in t+1; a read
   issued in t+1 of the same word gets the new value forwarded. On a miss,
   [stall] rises in t+1 and a state machine deals with the data port first
   (allocating its line, reading or committing), then the instruction port
   (whose line it checks again: the data port's allocation may have
   changed things), and keeps both answers in [hold_*] until the core moves
   again.

   The block RAMs have two address ports each, and the cache needs three
   (two reads and a write), so the data and tags are kept twice, one copy
   read by each port, both written together.

   A fetch of the word a write in the same cycle is writing gets either
   value (the old one if it hits, the new one if it missed). RISC-V only
   promises that fetches see stores after a FENCE.I.

   Lines are 8 words, and the backing memory is reached a line at a time
   (256 bits, word 0 lowest): a request held until [mem_ready]; a read's
   data later, with [mem_rvalid]. One request is ever outstanding. *)

open! Base
open Hardcaml
open Signal

let line_words = 8
let offset_bits = 3

module I = struct
  type 'a t =
    { clock : 'a
    ; clear : 'a
    ; freeze : 'a
    ; i_re : 'a
    ; i_addr : 'a [@bits 32] (* word addresses, from 0 *)
    ; d_re : 'a
    ; d_we : 'a
    ; d_addr : 'a [@bits 32]
    ; d_wdata : 'a [@bits 32]
    ; d_wstrb : 'a [@bits 4]
    ; mem_ready : 'a
    ; mem_rvalid : 'a
    ; mem_rdata : 'a [@bits 256]
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { i_q : 'a [@bits 32]
    ; d_q : 'a [@bits 32]
    ; stall : 'a
    ; mem_valid : 'a
    ; mem_we : 'a
    ; mem_addr : 'a [@bits 32] (* line address: word address / 8 *)
    ; mem_wdata : 'a [@bits 256]
    ; perf_i_miss : 'a (* for one cycle per miss *)
    ; perf_d_miss : 'a
    ; perf_evict : 'a (* a dirty line written back *)
    }
  [@@deriving hardcaml]
end

module State = struct
  type t =
    | Run
    | Release
    | Victim (* allocation: the line's current tag and dirty bit *)
    | Evict_read
    | Evict_send
    | Fill_request
    | Fill_wait
    | Fill_write
    | Fill_done
    | Read_back_d
    | Read_hold_d
    | Commit
    | I_check_read
    | I_check
    | Read_back_i
    | Read_hold_i
  [@@deriving compare, enumerate, sexp_of]
end

(* What a line is being allocated for. *)
let for_i = 0
let for_d_read = 1
let for_d_write = 2

(* [addr_bits]: word address bits of the backing memory; [index_bits]: log2
   of the number of lines. *)
let create ?(name = "cache") ~addr_bits ~index_bits (i : _ I.t) : _ O.t =
  let open Always in
  let tag_bits = addr_bits - offset_bits - index_bits in
  let word_bits = offset_bits + index_bits in
  let lines = 1 lsl index_bits in
  let spec = Reg_spec.create ~clock:i.clock ~clear:i.clear () in
  let sm = State_machine.create (module State) spec in
  let reg width = Variable.reg spec ~width in
  let index a = a.:[word_bits - 1, offset_bits] in
  let tag_of a = a.:[addr_bits - 1, word_bits] in
  let slot a = sel_bottom a word_bits in
  (* The accepted requests. *)
  let ri_valid = reg 1 in
  let ri_addr = reg 32 in
  let rd_valid = reg 1 in
  let w_valid = reg 1 in
  let d_addr = reg 32 in
  let w_data = reg 32 in
  let w_strb = reg 4 in
  (* The miss handler. *)
  let i_pending = reg 1 in
  let alloc_addr = reg 32 in
  let alloc_for = reg 2 in
  let victim_tag = reg tag_bits in
  let line_buf = Array.init line_words ~f:(fun _ -> reg 32) in
  let k = reg 4 in
  let hold_i = reg 32 in
  let hold_d = reg 32 in
  let fwd_i = reg 1 in
  let fwd_d = reg 1 in
  let fwd_data = reg 32 in
  (* RAM ports, driven below. *)
  let wire width = Variable.wire ~default:(zero width) in
  let data_raddr_i = wire word_bits in
  let data_raddr_d = wire word_bits in
  let tag_raddr_i = wire index_bits in
  let tag_raddr_d = wire index_bits in
  let data_we = wire 4 in
  let data_waddr = wire word_bits in
  let data_wdata = wire 32 in
  let tag_we = wire 1 in
  let tag_waddr = wire index_bits in
  let tag_wdata = wire (tag_bits + 1) in
  let dirty_we = wire 1 in
  let dirty_waddr = wire index_bits in
  let dirty_wdata = wire 1 in
  let mem_valid = wire 1 in
  let mem_we = wire 1 in
  let mem_addr = wire 32 in
  let mem_wdata = wire 256 in
  (* A copy of the data and tags, read at [data_raddr]/[tag_raddr]. *)
  let copy suffix ~(data_raddr : Variable.t) ~(tag_raddr : Variable.t) =
    let lane n =
      (Ram.create
         ~name:(Printf.sprintf "%s_data%s%d" name suffix n)
         ~attributes:[ Rtl_attribute.Vivado.Ram_style.block ]
         ~collision_mode:Read_before_write
         ~size:(lines * line_words)
         ~write_ports:
           [| { write_clock = i.clock
              ; write_address = data_waddr.value
              ; write_enable = data_we.value.:(n)
              ; write_data = data_wdata.value.:[(8 * n) + 7, 8 * n]
              }
           |]
         ~read_ports:
           [| { read_clock = i.clock; read_address = data_raddr.value; read_enable = vdd } |]
         ()).(0)
    in
    let tag =
      (Ram.create
         ~name:(Printf.sprintf "%s_tag%s" name suffix)
         ~collision_mode:Read_before_write
         ~size:lines
         ~write_ports:
           [| { write_clock = i.clock
              ; write_address = tag_waddr.value
              ; write_enable = tag_we.value
              ; write_data = tag_wdata.value
              }
           |]
         ~read_ports:
           [| { read_clock = i.clock; read_address = tag_raddr.value; read_enable = vdd } |]
         ()).(0)
    in
    concat_lsb (List.init 4 ~f:lane), tag
  in
  let data_i, tag_i = copy "_i" ~data_raddr:data_raddr_i ~tag_raddr:tag_raddr_i in
  let data_d, tag_d = copy "_d" ~data_raddr:data_raddr_d ~tag_raddr:tag_raddr_d in
  let dirty =
    (multiport_memory
       lines
       ~name:(name ^ "_dirty")
       ~attributes:[ Rtl_attribute.Vivado.Ram_style.distributed ]
       ~write_ports:
         [| { write_clock = i.clock
            ; write_address = dirty_waddr.value
            ; write_enable = dirty_we.value
            ; write_data = dirty_wdata.value
            }
         |]
       ~read_addresses:[| index alloc_addr.value |]).(0)
  in
  let tag_field entry = sel_bottom entry tag_bits in
  let hit entry addr = msb entry &: (tag_field entry ==: tag_of addr) in
  let i_ok = ~:(ri_valid.value) |: hit tag_i ri_addr.value in
  let d_ok = ~:(rd_valid.value |: w_valid.value) |: hit tag_d d_addr.value in
  let running = sm.is Run in
  let q_i_now = mux2 fwd_i.value fwd_data.value data_i in
  let q_d_now = mux2 fwd_d.value fwd_data.value data_d in
  let miss = running &: ~:(i_ok &: d_ok) in
  let stall = miss |: ~:(running |: sm.is Release) in
  let accept = ~:(i.freeze) in
  (* The word at [d_addr] with the write merged in. *)
  let merged =
    concat_lsb
      (List.init 4 ~f:(fun n ->
         mux2 w_strb.value.:(n) w_data.value.:[(8 * n) + 7, 8 * n] q_d_now.:[(8 * n) + 7, 8 * n]))
  in
  let commit =
    [ data_we <-- w_strb.value
    ; data_waddr <-- slot d_addr.value
    ; data_wdata <-- w_data.value
    ; dirty_we <-- vdd
    ; dirty_waddr <-- index d_addr.value
    ; dirty_wdata <-- vdd
    ]
  in
  let allocate addr ~for_ =
    [ alloc_addr <-- addr
    ; alloc_for <-- for_
    ; tag_raddr_d <-- index addr
    ; sm.set_next Victim
    ]
  in
  let after_d = [ if_ i_pending.value [ sm.set_next I_check_read ] [ sm.set_next Release ] ] in
  let line_addr word = uresize (srl word offset_bits) 32 in
  let buf_word n = mux (sel_bottom n 3) (Array.to_list (Array.map line_buf ~f:(fun r -> r.value))) in
  let line_slot n = index alloc_addr.value @: n in
  compile
    [ when_
        accept
        [ ri_valid <-- i.i_re
        ; ri_addr <-- i.i_addr
        ; rd_valid <-- i.d_re
        ; w_valid <-- i.d_we
        ; d_addr <-- i.d_addr
        ; w_data <-- i.d_wdata
        ; w_strb <-- i.d_wstrb
        ; data_raddr_i <-- slot i.i_addr
        ; data_raddr_d <-- slot i.d_addr
        ; tag_raddr_i <-- index i.i_addr
        ; tag_raddr_d <-- index i.d_addr
        ]
    ; fwd_i <--. 0
    ; fwd_d <--. 0
    ; sm.switch
        [ ( Run
          , [ when_
                (w_valid.value &: d_ok)
                (commit
                 @ [ (* A request now for the same word sees the write. *)
                     fwd_i <-- (accept &: i.i_re &: (i.i_addr ==: d_addr.value))
                   ; fwd_d
                     <-- (accept &: (i.d_re |: i.d_we) &: (i.d_addr ==: d_addr.value))
                   ; fwd_data <-- merged
                   ])
            ; if_
                miss
                [ hold_i <-- q_i_now
                ; hold_d <-- q_d_now
                ; i_pending <-- ~:i_ok
                ; if_
                    d_ok
                    [ sm.set_next I_check_read ]
                    (allocate
                       d_addr.value
                       ~for_:
                         (mux2
                            w_valid.value
                            (of_int ~width:2 for_d_write)
                            (of_int ~width:2 for_d_read)))
                ]
                [ (* Something else holds the core: keep the answers. *)
                  when_
                    i.freeze
                    [ hold_i <-- q_i_now; hold_d <-- q_d_now; sm.set_next Release ]
                ]
            ] )
        ; Release, [ when_ accept [ sm.set_next Run ] ]
        ; ( Victim
          , let entry = tag_d in
            [ victim_tag <-- tag_field entry
            ; k <--. 0
            ; if_ (msb entry &: dirty) [ sm.set_next Evict_read ] [ sm.set_next Fill_request ]
            ] )
        ; (* Write the dirty line back: its 8 words, each a cycle after its
             address, then sent in one request. *)
          ( Evict_read
          , [ when_ (k.value <:. line_words) [ data_raddr_d <-- line_slot (sel_bottom k.value 3) ]
            ; when_
                (k.value >:. 0)
                (Array.to_list
                   (Array.mapi line_buf ~f:(fun n r -> when_ (k.value ==:. n + 1) [ r <-- data_d ])))
            ; k <-- k.value +:. 1
            ; when_ (k.value ==:. line_words) [ sm.set_next Evict_send ]
            ] )
        ; ( Evict_send
          , let line = victim_tag.value @: index alloc_addr.value @: zero offset_bits in
            [ mem_valid <-- vdd
            ; mem_we <-- vdd
            ; mem_addr <-- line_addr (uresize line 32)
            ; mem_wdata <-- concat_lsb (Array.to_list (Array.map line_buf ~f:(fun r -> r.value)))
            ; when_ i.mem_ready [ sm.set_next Fill_request ]
            ] )
        ; ( Fill_request
          , [ mem_valid <-- vdd
            ; mem_addr <-- line_addr alloc_addr.value
            ; when_ i.mem_ready [ sm.set_next Fill_wait ]
            ] )
        ; ( Fill_wait
          , [ when_
                i.mem_rvalid
                (Array.to_list
                   (Array.mapi line_buf ~f:(fun n r -> r <-- i.mem_rdata.:[(32 * n) + 31, 32 * n]))
                 @ [ k <--. 0; sm.set_next Fill_write ])
            ] )
        ; ( Fill_write
          , [ data_we <-- ones 4
            ; data_waddr <-- line_slot (sel_bottom k.value 3)
            ; data_wdata <-- buf_word k.value
            ; k <-- k.value +:. 1
            ; when_ (k.value ==:. line_words - 1) [ sm.set_next Fill_done ]
            ] )
        ; ( Fill_done
          , [ tag_we <-- vdd
            ; tag_waddr <-- index alloc_addr.value
            ; tag_wdata <-- vdd @: tag_of alloc_addr.value
            ; dirty_we <-- vdd
            ; dirty_waddr <-- index alloc_addr.value
            ; dirty_wdata <-- gnd
            ; switch
                alloc_for.value
                [ of_int ~width:2 for_i, [ sm.set_next Read_back_i ]
                ; of_int ~width:2 for_d_read, [ sm.set_next Read_back_d ]
                ; of_int ~width:2 for_d_write, [ sm.set_next Commit ]
                ; of_int ~width:2 3, [ sm.set_next Release ]
                ]
            ] )
        ; Read_back_d, [ data_raddr_d <-- slot d_addr.value; sm.set_next Read_hold_d ]
        ; Read_hold_d, [ hold_d <-- data_d ] @ after_d
        ; Commit, commit @ after_d
        ; I_check_read, [ tag_raddr_i <-- index ri_addr.value; sm.set_next I_check ]
        ; ( I_check
          , [ if_
                (hit tag_i ri_addr.value)
                [ sm.set_next Read_back_i ]
                (allocate ri_addr.value ~for_:(of_int ~width:2 for_i))
            ] )
        ; Read_back_i, [ data_raddr_i <-- slot ri_addr.value; sm.set_next Read_hold_i ]
        ; Read_hold_i, [ hold_i <-- data_i; sm.set_next Release ]
        ]
    ];
  let releasing = sm.is Release in
  { O.i_q = mux2 releasing hold_i.value q_i_now
  ; d_q = mux2 releasing hold_d.value q_d_now
  ; stall
  ; mem_valid = mem_valid.value
  ; mem_we = mem_we.value
  ; mem_addr = mem_addr.value
  ; mem_wdata = mem_wdata.value
  ; perf_i_miss = sm.is I_check &: ~:(hit tag_i ri_addr.value)
  ; perf_d_miss = running &: ~:d_ok
  ; perf_evict = sm.is Evict_send &: i.mem_ready
  }
;;
