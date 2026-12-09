(* 8N1 UART receiver and transmitter. [clocks_per_bit] is the clock frequency
   divided by the baud rate: 868 for 115200 baud at 100 MHz. *)

open! Base
open Hardcaml
open Signal

module Rx = struct
  module State = struct
    type t =
      | Idle
      | Start
      | Data
      | Stop
    [@@deriving compare, enumerate, sexp_of]
  end

  type t =
    { valid : Signal.t (* high for one cycle when [data] holds a new byte *)
    ; data : Signal.t
    }

  let create ~clocks_per_bit spec rx =
    let open Always in
    let counter_bits = Int.ceil_log2 (clocks_per_bit + 1) in
    (* The line idles high, but registers clear to 0, so keep it inverted:
       [busy_line] is 1 during a start bit or a 0 data bit. Two registers
       synchronise the asynchronous input to our clock. *)
    let busy_line = reg spec (reg spec ~:rx) in
    let sm = State_machine.create (module State) spec in
    let count = Variable.reg spec ~width:counter_bits in
    let bit = Variable.reg spec ~width:3 in
    let shift = Variable.reg spec ~width:8 in
    let valid = Variable.wire ~default:gnd in
    let full = of_int ~width:counter_bits (clocks_per_bit - 1) in
    compile
      [ sm.switch
          [ ( Idle
            , [ when_
                  busy_line
                  [ count <--. clocks_per_bit / 2; sm.set_next Start ]
              ] )
          ; ( Start
            , [ count <-- count.value -:. 1
              ; when_
                  (count.value ==:. 0)
                  [ (* Middle of the start bit: still low, or a glitch? *)
                    if_
                      busy_line
                      [ count <-- full; bit <--. 0; sm.set_next Data ]
                      [ sm.set_next Idle ]
                  ]
              ] )
          ; ( Data
            , [ count <-- count.value -:. 1
              ; when_
                  (count.value ==:. 0)
                  [ (* LSB first: shift in from the top. *)
                    shift <-- ~:busy_line @: msbs shift.value
                  ; count <-- full
                  ; bit <-- bit.value +:. 1
                  ; when_ (bit.value ==:. 7) [ sm.set_next Stop ]
                  ]
              ] )
          ; ( Stop
            , [ count <-- count.value -:. 1
              ; when_ (count.value ==:. 0) [ valid <-- vdd; sm.set_next Idle ]
              ] )
          ]
      ];
    { valid = valid.value; data = shift.value }
  ;;
end

module Tx = struct
  type t =
    { tx : Signal.t
    ; busy : Signal.t
    }

  (* [send] with [data] starts a byte if not [busy]. *)
  let create ~clocks_per_bit spec ~send ~data =
    let open Always in
    let counter_bits = Int.ceil_log2 (clocks_per_bit + 1) in
    let count = Variable.reg spec ~width:counter_bits in
    let bits_left = Variable.reg spec ~width:4 in
    (* Start bit, 8 data bits LSB first, stop bit; stored inverted so that the
       cleared register means an idle (high) line. *)
    let shift_n = Variable.reg spec ~width:10 in
    let busy = bits_left.value <>:. 0 in
    compile
      [ if_
          busy
          [ count <-- count.value -:. 1
          ; when_
              (count.value ==:. 0)
              [ count <--. clocks_per_bit - 1
              ; shift_n <-- srl shift_n.value 1
              ; bits_left <-- bits_left.value -:. 1
              ]
          ]
          [ when_
              send
              [ shift_n <-- ~:(vdd @: data @: gnd)
              ; count <--. clocks_per_bit - 1
              ; bits_left <--. 10
              ]
          ]
      ];
    { tx = ~:(lsb shift_n.value); busy }
  ;;
end
