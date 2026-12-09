(* Drive the Nexys A7's eight 7-segment digits with a 32-bit value in hex.

   The digits share their segment lines, so they are lit one at a time, each
   for 2^14 cycles (164 us at 100 MHz): fast enough to look continuous.
   Anodes and segments are active low. *)

open! Base
open Hardcaml
open Signal

type t =
  { an : Signal.t (* 8 bits, digit 0 rightmost *)
  ; seg : Signal.t (* 7 bits: g f e d c b a *)
  }

(* Segments for hex digits 0-F, bit 0 = a ... bit 6 = g, active high. *)
let font =
  [ 0x3F; 0x06; 0x5B; 0x4F; 0x66; 0x6D; 0x7D; 0x07; 0x7F; 0x6F; 0x77; 0x7C; 0x39; 0x5E
  ; 0x79; 0x71
  ]
;;

let create spec value =
  let refresh = reg_fb spec ~width:17 ~f:(fun c -> c +:. 1) in
  let digit = sel_top refresh 3 in
  let nibble = mux digit (split_lsb ~part_width:4 value) in
  let segments = mux nibble (List.map font ~f:(of_int ~width:7)) in
  { an = ~:(binary_to_onehot digit); seg = ~:segments }
;;
