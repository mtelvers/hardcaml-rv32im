(* Mono sound out of the Nexys A7's audio jack: a buffer of samples played
   at a fixed rate as pulse-width modulation (the board's low-pass filter
   and amplifier make the sound).

   The program sees (offsets from the device's base):
   - write: two 16-bit signed samples, the low half first, into the buffer
     (dropped if it's full);
   - read: how many pairs there is room for.
   When the buffer runs dry the output rests at the middle (silence).

   Samples are played every [cycles_per_sample] cycles (11025 Hz: Doom's
   sound effects' rate); each is turned into a PWM duty cycle of 10 bits, a
   period of 1024 cycles (73 kHz at 75 MHz, well above hearing). *)

open! Base
open Hardcaml
open Signal

let pairs = 1024
let pwm_bits = 10

module O = struct
  type 'a t =
    { pwm : 'a (* high: the pin let float (the board pulls it up); low: pulled low *)
    ; free : 'a [@bits 32] (* pairs there is room for *)
    }
  [@@deriving hardcaml]
end

let create ~cycles_per_sample ~clock ~clear ~we ~wdata : _ O.t =
  let spec = Reg_spec.create ~clock ~clear () in
  let open Always in
  let tick = Variable.reg spec ~width:(Int.ceil_log2 (cycles_per_sample + 1)) in
  let sample_due = tick.value ==:. cycles_per_sample - 1 in
  let second_half = Variable.reg spec ~width:1 in
  let pop = sample_due &: second_half.value in
  let fifo =
    Fifo.create
      ~showahead:true
      ~capacity:pairs
      ~clock
      ~clear
      ~wr:we (* ignored when full *)
      ~d:wdata
      ~rd:pop
      ()
  in
  let sample = Variable.reg spec ~width:16 in
  let counter = Variable.reg spec ~width:pwm_bits in
  compile
    [ tick <-- mux2 sample_due (zero (Signal.width tick.value)) (tick.value +:. 1)
    ; counter <-- counter.value +:. 1
    ; when_
        sample_due
        [ if_
            fifo.empty
            [ sample <--. 0; second_half <--. 0 ]
            [ sample <-- mux2 second_half.value (sel_top fifo.q 16) (sel_bottom fifo.q 16)
            ; second_half <-- ~:(second_half.value)
            ]
        ]
    ];
  (* Signed to offset binary, top [pwm_bits] bits. *)
  let level = ~:(msb sample.value) @: sample.value.:[14, 16 - pwm_bits] in
  let used = uresize fifo.used 32 in
  { O.pwm = reg spec (counter.value <: level)
  ; free = of_int ~width:32 pairs -: used
  }
;;
