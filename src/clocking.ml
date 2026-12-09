(* Clock generation with a Xilinx 7-series MMCM.

   The board's 100 MHz oscillator drives the MMCM's input; CLKOUT0 gives
   50 MHz (1 GHz / 20) or 75 MHz (750 MHz / 10). The output goes through a BUFG
   onto the global clock network.

   These are vendor primitives instantiated by name, so they exist only in the
   generated Verilog: simulations use the logic below the MMCM directly. *)

open! Base
open Hardcaml
open Signal

type t =
  { clock : Signal.t
  ; locked : Signal.t
  }

(* The VCO runs at 100 MHz * [mult] (600-1200 MHz for a -1 part), and the
   output divides that by [divide]. *)
let create ~mult ~divide clk100 =
  let feedback = wire 1 in
  let real name v = Parameter.create ~name ~value:(Real v) in
  let mmcm =
    Instantiation.create
      ()
      ~name:"MMCME2_BASE"
      ~instance:"mmcm"
      ~parameters:
        [ real "CLKIN1_PERIOD" 10.0
        ; real "CLKFBOUT_MULT_F" mult
        ; real "CLKOUT0_DIVIDE_F" divide
        ; Parameter.create ~name:"DIVCLK_DIVIDE" ~value:(Int 1)
        ]
      ~inputs:[ "CLKIN1", clk100; "CLKFBIN", feedback; "RST", gnd; "PWRDWN", gnd ]
      ~outputs:[ "CLKOUT0", 1; "CLKFBOUT", 1; "LOCKED", 1 ]
  in
  feedback <== Map.find_exn mmcm "CLKFBOUT";
  let bufg =
    Instantiation.create
      ()
      ~name:"BUFG"
      ~instance:"clock_buffer"
      ~inputs:[ "I", Map.find_exn mmcm "CLKOUT0" ]
      ~outputs:[ "O", 1 ]
  in
  { clock = Map.find_exn bufg "O"; locked = Map.find_exn mmcm "LOCKED" }
;;

let mhz_50 = create ~mult:10.0 ~divide:20.0

(* 750 MHz / 10: LiteDRAM's user clock's frequency. *)
let mhz_75 = create ~mult:7.5 ~divide:10.0
