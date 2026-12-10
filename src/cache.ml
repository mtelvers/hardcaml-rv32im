(* A write-back, direct-mapped cache in block RAM in front of a slower
   backing memory (the DDR2), with two ports: instruction fetches ([i_*],
   read only) and data ([d_*], a read or a write with byte strobes). Both
   see one memory, so stores are seen by fetches (no FENCE.I needed) and
   whatever the host writes through the data port is there for the core.

   (After ZINC's cache, which had one cache per port: code and data were
   separate memories there.)

   The protocol, for each port: a request is taken in a cycle [ready] is
   high (a register: the cache is running, not filling a line), and in the
   next cycle its answer is either valid ([i_valid], [d_valid]: it hit) or
   not, and then the requester asks again later. Nothing here holds the
   requester: a miss starts the line's fill in the background, with [ready]
   low until the line is in; requests taken in the cycle a miss is found
   are answered as not valid too. A write commits in the cycle its answer
   is valid, unless [kill] (a register in the requester, cancelling the
   request being answered) is high.

   A request is taken in cycle t (the RAMs read at its address) and checked
   in t+1 against the tags. A read issued in t+1 of the word a write is
   committing then gets the new value forwarded.

   The block RAMs have two address ports each, and the cache needs three
   (two reads and a write), so the data and tags are kept twice, one copy
   read by each port, both written together. The data is a line wide (32
   byte-wide RAMs), so a line goes in from the backing memory, or out to
   it, in one cycle; the word asked for is picked from the line read.

   A missed data access is completed by its fill: a load's word is kept,
   and a write is merged into the line as it goes in. Asked again (the
   requester's replay), it is answered from that, even if the line has been
   replaced meanwhile (by the fill for the replayed instruction's fetch: in
   a direct-mapped cache the two may share a line, and each would evict the
   other for ever). Any other data request forgets it; a write matches only
   with the same data and strobes.

   A fetch of the word a write in the same cycle is writing gets either
   value. RISC-V only promises that fetches see stores after a FENCE.I.

   Lines are 8 words, and the backing memory is reached a line at a time
   (256 bits, word 0 lowest): a request held until [mem_ready]; a read's
   data later, with [mem_rvalid]. The new line is fetched before the old
   one (if dirty) is written back, so the backing memory may write it back
   while the cache is running again. *)

open! Base
open Hardcaml
open Signal

let line_words = 8
let offset_bits = 3

module I = struct
  type 'a t =
    { clock : 'a
    ; clear : 'a
    ; kill : 'a (* the data request being answered is cancelled *)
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
    { ready : 'a (* requests are taken this cycle (a register) *)
    ; i_valid : 'a (* the answer to last cycle's fetch: it hit *)
    ; i_q : 'a [@bits 32]
    ; d_valid : 'a (* last cycle's data request hit (and a write committed) *)
    ; d_q : 'a [@bits 32]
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
    | Victim (* allocation: the line's tag, dirty bit and data *)
    | Fill_request
    | Fill_wait
    | Evict_send
  [@@deriving compare, enumerate, sexp_of]
end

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
  let offset a = sel_bottom a offset_bits in
  let tag_of a = a.:[addr_bits - 1, word_bits] in
  (* The requests taken last cycle. *)
  let ri_valid = reg 1 in
  let ri_addr = reg 32 in
  let rd_valid = reg 1 in
  let w_valid = reg 1 in
  let d_addr = reg 32 in
  let w_data = reg 32 in
  let w_strb = reg 4 in
  (* The line being filled, and the data access it is for, if any. *)
  let alloc_addr = reg 32 in
  let alloc_d = reg 1 in
  let alloc_store = reg 1 in
  let alloc_data = reg 32 in
  let alloc_strb = reg 4 in
  (* The access a data fill completed, until asked again. *)
  let saved_valid = reg 1 in
  let saved_addr = reg 32 in
  let saved_store = reg 1 in
  let saved_data = reg 32 (* a load's word, or the write's data *) in
  let saved_strb = reg 4 in
  let victim_tag = reg tag_bits in
  let victim_line = reg 256 in
  let victim_dirty = reg 1 in
  let fwd_i = reg 1 in
  let fwd_d = reg 1 in
  let fwd_data = reg 32 in
  (* RAM ports, driven below. *)
  let wire width = Variable.wire ~default:(zero width) in
  let data_raddr_i = wire index_bits in
  let data_raddr_d = wire index_bits in
  let tag_raddr_i = wire index_bits in
  let tag_raddr_d = wire index_bits in
  let data_we = wire 32 (* a byte lane each *) in
  let data_waddr = wire index_bits in
  let data_wdata = wire 256 in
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
  (* A copy of the data (a line per entry, as 32 byte-wide RAMs, so a line
     is written or read in one cycle) and the tags. *)
  let copy suffix ~(data_raddr : Variable.t) ~(tag_raddr : Variable.t) =
    let lane n =
      (Ram.create
         ~name:(Printf.sprintf "%s_data%s%d" name suffix n)
         ~attributes:[ Rtl_attribute.Vivado.Ram_style.block ]
         ~collision_mode:Read_before_write
         ~size:lines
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
    concat_lsb (List.init 32 ~f:lane), tag
  in
  let line_i, tag_i = copy "_i" ~data_raddr:data_raddr_i ~tag_raddr:tag_raddr_i in
  let line_d, tag_d = copy "_d" ~data_raddr:data_raddr_d ~tag_raddr:tag_raddr_d in
  let word_of line a = mux (offset a) (split_lsb ~part_width:32 line) in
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
  let running = sm.is Run in
  let ready = running in
  let i_hit = running &: ri_valid.value &: hit tag_i ri_addr.value in
  let d_asked = running &: (rd_valid.value |: w_valid.value) in
  (* The access a fill completed, asked again. *)
  let d_saved =
    d_asked
    &: saved_valid.value
    &: (d_addr.value ==: saved_addr.value)
    &: mux2
         w_valid.value
         (saved_store.value
          &: (w_data.value ==: saved_data.value)
          &: (w_strb.value ==: saved_strb.value))
         ~:(saved_store.value)
  in
  let d_hit = d_asked &: hit tag_d d_addr.value &: ~:d_saved in
  let i_missed = running &: ri_valid.value &: ~:(hit tag_i ri_addr.value) in
  let d_missed = d_asked &: ~:(hit tag_d d_addr.value) &: ~:d_saved &: ~:(i.kill) in
  let q_i = mux2 fwd_i.value fwd_data.value (word_of line_i ri_addr.value) in
  let q_d =
    mux2
      d_saved
      saved_data.value
      (mux2 fwd_d.value fwd_data.value (word_of line_d d_addr.value))
  in
  let committing = w_valid.value &: d_hit &: ~:(i.kill) in
  (* The word at [d_addr] with the write merged in. *)
  let merged =
    concat_lsb
      (List.init 4 ~f:(fun n ->
         mux2 w_strb.value.:(n) w_data.value.:[(8 * n) + 7, 8 * n] q_d.:[(8 * n) + 7, 8 * n]))
  in
  (* The line's tag, dirty bit and data are read now, for [Victim]. *)
  let allocate addr ~for_d =
    [ alloc_addr <-- addr
    ; alloc_d <--. Bool.to_int for_d
    ; alloc_store <-- w_valid.value
    ; alloc_data <-- w_data.value
    ; alloc_strb <-- w_strb.value
    ; tag_raddr_d <-- index addr
    ; data_raddr_d <-- index addr
    ; sm.set_next Victim
    ]
  in
  let line_addr word = uresize (srl word offset_bits) 32 in
  compile
    [ (* Requests are taken while running; otherwise none are pending. *)
      if_
        ready
        [ ri_valid <-- i.i_re
        ; ri_addr <-- i.i_addr
        ; rd_valid <-- i.d_re
        ; w_valid <-- i.d_we
        ; d_addr <-- i.d_addr
        ; w_data <-- i.d_wdata
        ; w_strb <-- i.d_wstrb
        ; data_raddr_i <-- index i.i_addr
        ; data_raddr_d <-- index i.d_addr
        ; tag_raddr_i <-- index i.i_addr
        ; tag_raddr_d <-- index i.d_addr
        ]
        [ ri_valid <--. 0; rd_valid <--. 0; w_valid <--. 0 ]
    ; fwd_i <--. 0
    ; fwd_d <--. 0
    ; sm.switch
        [ ( Run
          , [ when_
                committing
                [ data_we <-- log_shift sll (uresize w_strb.value 32) (offset d_addr.value @: zero 2)
                ; data_waddr <-- index d_addr.value
                ; data_wdata <-- repeat w_data.value 8
                ; dirty_we <-- vdd
                ; dirty_waddr <-- index d_addr.value
                ; dirty_wdata <-- vdd
                ; (* A request now for the same word sees the write. *)
                  fwd_i <-- (i.i_re &: (i.i_addr ==: d_addr.value))
                ; fwd_d <-- ((i.d_re |: i.d_we) &: (i.d_addr ==: d_addr.value))
                ; fwd_data <-- merged
                ]
            ; (* A miss: fetch its line (the data port's first). Not while a
                 write commits: the old line, read now to be written back,
                 wouldn't have it (the fetch is asked again anyway). *)
              if_
                d_missed
                (allocate d_addr.value ~for_d:true)
                [ when_
                    (i_missed &: ~:(i.kill) &: ~:committing)
                    (allocate ri_addr.value ~for_d:false)
                ]
            ; (* Any other data request forgets the completed access. *)
              when_ d_asked [ saved_valid <--. 0 ]
            ] )
        ; ( Victim
          , let entry = tag_d in
            [ victim_tag <-- tag_field entry
            ; victim_line <-- line_d
            ; victim_dirty <-- (msb entry &: dirty)
            ; sm.set_next Fill_request
            ] )
        ; ( Fill_request
          , [ mem_valid <-- vdd
            ; mem_addr <-- line_addr alloc_addr.value
            ; when_ i.mem_ready [ sm.set_next Fill_wait ]
            ] )
        ; (* The line arrives: into the RAMs in one cycle. *)
          ( Fill_wait
          , let storing = alloc_d.value &: alloc_store.value in
            (* A missed write, merged into the line. *)
            let lanes =
              log_shift sll (uresize alloc_strb.value 32) (offset alloc_addr.value @: zero 2)
            in
            let line =
              concat_lsb
                (List.init 32 ~f:(fun n ->
                   mux2
                     (storing &: lanes.:(n))
                     alloc_data.value.:[(8 * (n % 4)) + 7, 8 * (n % 4)]
                     i.mem_rdata.:[(8 * n) + 7, 8 * n]))
            in
            [ when_
                i.mem_rvalid
                [ data_we <-- ones 32
                ; data_waddr <-- index alloc_addr.value
                ; data_wdata <-- line
                ; tag_we <-- vdd
                ; tag_waddr <-- index alloc_addr.value
                ; tag_wdata <-- vdd @: tag_of alloc_addr.value
                ; dirty_we <-- vdd
                ; dirty_waddr <-- index alloc_addr.value
                ; dirty_wdata <-- storing
                ; when_
                    alloc_d.value
                    [ saved_valid <--. 1
                    ; saved_addr <-- alloc_addr.value
                    ; saved_store <-- alloc_store.value
                    ; saved_data
                      <-- mux2 alloc_store.value alloc_data.value (word_of i.mem_rdata alloc_addr.value)
                    ; saved_strb <-- alloc_strb.value
                    ]
                ; if_ victim_dirty.value [ sm.set_next Evict_send ] [ sm.set_next Run ]
                ]
            ] )
        ; (* The old line, if dirty, goes back after the new one is in: the
             backing memory may take it and write it while the cache runs. *)
          ( Evict_send
          , let line = victim_tag.value @: index alloc_addr.value @: zero offset_bits in
            [ mem_valid <-- vdd
            ; mem_we <-- vdd
            ; mem_addr <-- line_addr (uresize line 32)
            ; mem_wdata <-- victim_line.value
            ; when_ i.mem_ready [ sm.set_next Run ]
            ] )
        ]
    ];
  { O.ready
  ; i_valid = i_hit
  ; i_q = q_i
  ; d_valid = d_hit |: d_saved
  ; d_q = q_d
  ; mem_valid = mem_valid.value
  ; mem_we = mem_we.value
  ; mem_addr = mem_addr.value
  ; mem_wdata = mem_wdata.value
  ; perf_i_miss = i_missed &: ~:d_missed &: ~:(i.kill) &: ~:committing
  ; perf_d_miss = d_missed
  ; perf_evict = sm.is Evict_send &: i.mem_ready
  }
;;
