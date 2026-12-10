(* The audio device: samples queued, room counted, then each played for
   [cycles_per_sample] cycles at a PWM duty cycle of its level. *)

open! Base
open Hardcaml
open Hardcaml_rv32im

module Harness = struct
  module I = struct
    type 'a t =
      { clock : 'a
      ; clear : 'a
      ; we : 'a
      ; wdata : 'a [@bits 32]
      }
    [@@deriving hardcaml]
  end
end

let cycles_per_sample = 4096

let%expect_test "samples become duty cycles, in order, then silence" =
  let module Sim = Cyclesim.With_interface (Harness.I) (Audio.O) in
  let sim =
    Sim.create (fun (i : _ Harness.I.t) ->
      Audio.create ~cycles_per_sample ~clock:i.clock ~clear:i.clear ~we:i.we ~wdata:i.wdata)
  in
  let i = Cyclesim.inputs sim
  and o = Cyclesim.outputs sim in
  let get s = Bits.to_int !s in
  (* Pairs, low half first: full scale, minimum; silence, half scale. *)
  List.iter [ 0x8000_7FFF; 0x4000_0000 ] ~f:(fun w ->
    i.we := Bits.vdd;
    i.wdata := Bits.of_int ~width:32 w;
    Cyclesim.cycle sim);
  i.we := Bits.gnd;
  Cyclesim.cycle sim;
  Stdio.printf "room for %d pairs\n" (get o.free);
  (* Line up with the sample clock: run until the first sample starts
     (the output leaves its resting duty). *)
  let duty () =
    let high = ref 0 in
    for _ = 1 to cycles_per_sample do
      high := !high + get o.pwm;
      Cyclesim.cycle sim
    done;
    Float.(of_int !high / of_int cycles_per_sample * 100.)
  in
  let first = ref (duty ()) in
  while Float.(abs (!first - 50.) < 1.) do first := duty () done;
  Stdio.printf "%.1f%%" !first;
  for _ = 1 to 4 do Stdio.printf " %.1f%%" (duty ()) done;
  Stdio.printf "\nroom for %d pairs\n" (get o.free);
  [%expect {|
    room for 1022 pairs
    99.9% 0.0% 50.0% 75.0% 50.0%
    room for 1024 pairs
    |}]
;;
