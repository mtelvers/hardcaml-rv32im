(* A PS/2 receiver (keyboard to host): the device drives the clock (10-17
   kHz) and changes data while the clock is high; we take each bit on the
   clock's falling edge. A frame is 11 bits: a 0, eight data bits (least
   significant first), odd parity, a 1. Bad frames are dropped, and a gap
   of [idle_cycles] without a clock edge starts a new frame, so a lost bit
   costs one byte rather than everything after it.

   On the Nexys A7 a USB keyboard on the USB host port appears as a PS/2
   keyboard (scan code set 2). *)

open! Base
open Hardcaml
open Signal

module O = struct
  type 'a t =
    { valid : 'a
    ; data : 'a [@bits 8]
    }
  [@@deriving hardcaml]
end

let create ?(idle_cycles = 100_000) spec ~ps2_clk ~ps2_data : _ O.t =
  let sync s = reg spec (reg spec s) in
  let clk = sync ps2_clk
  and data = sync ps2_data in
  (* The clock, filtered: it changes after 8 cycles at the new level. *)
  let history = reg_fb spec ~width:8 ~f:(fun h -> sel_bottom h 7 @: clk) in
  let open Always in
  let filtered = Variable.reg spec ~width:1 in
  let falling = (history ==:. 0) &: filtered.value in
  let bits = Variable.reg spec ~width:11 in
  let count = Variable.reg spec ~width:4 in
  let idle = Variable.reg spec ~width:(Int.ceil_log2 (idle_cycles + 1)) in
  let valid = Variable.wire ~default:gnd in
  (* [bits] fills from the top: after 11 bits, bit 0 is the start bit. *)
  let frame = data @: bits.value.:[10, 1] in
  compile
    [ when_ (history ==:. 0xFF) [ filtered <--. 1 ]
    ; when_ (history ==:. 0) [ filtered <--. 0 ]
    ; idle <-- idle.value +:. 1
    ; when_ (idle.value ==:. idle_cycles) [ count <--. 0; idle <--. 0 ]
    ; when_
        falling
        [ idle <--. 0
        ; bits <-- frame
        ; if_
            (count.value ==:. 10)
            [ count <--. 0
            ; when_
                (~:(frame.:(0)) &: frame.:(10) &: tree ~arity:2 ~f:(reduce ~f:( ^: )) (bits_lsb frame.:[9, 1]))
                [ valid <-- vdd ]
            ]
            [ count <-- count.value +:. 1 ]
        ]
    ];
  { O.valid = valid.value; data = frame.:[8, 1] }
;;
