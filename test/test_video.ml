(* Video timing at 75 MHz (a pixel every 3 cycles): the same 640x400 at
   70 Hz as at 50 MHz, in cycles of the faster clock. *)

open! Base
open Hardcaml
open Hardcaml_rv32im

module Harness = struct
  module I = struct
    type 'a t =
      { clock : 'a
      ; clear : 'a
      }
    [@@deriving hardcaml]
  end
end

let%expect_test "75 MHz: hsync 96 pixels, 447 lines between vsyncs, 800x449 pixels a frame" =
  let module Sim = Cyclesim.With_interface (Harness.I) (Video.O) in
  let sim =
    Sim.create (fun (i : _ Harness.I.t) ->
      Video.create
        ~cycles_per_pixel:3
        ~clock:i.clock
        ~clear:i.clear
        { Video.Write.we = Signal.gnd
        ; offset = Signal.zero 18
        ; wdata = Signal.zero 32
        ; wstrb = Signal.zero 4
        })
  in
  let o = Cyclesim.outputs sim in
  let get s = Bits.to_int !s in
  let cycle () = Cyclesim.cycle sim in
  while get o.vsync = 0 do cycle () done;
  while get o.vsync = 1 do cycle () done;
  let cycles = ref 0
  and lines = ref 0
  and hsync_low = ref 0
  and last = ref (get o.hsync) in
  while get o.vsync = 0 do
    if get o.hsync = 0 && !lines = 1 then Int.incr hsync_low;
    if !last = 1 && get o.hsync = 0 then Int.incr lines;
    last := get o.hsync;
    Int.incr cycles;
    cycle ()
  done;
  while get o.vsync = 1 do Int.incr cycles; cycle () done;
  Stdio.printf "hsync %d cycles, %d lines, frame %d cycles (%d expected)\n"
    !hsync_low !lines !cycles (800 * 449 * 3);
  [%expect {| hsync 288 cycles, 447 lines, frame 1077600 cycles (1077600 expected) |}]
;;
