(* Clock generation with a Xilinx 7-series MMCM.

   The board's 100 MHz oscillator drives the MMCM's input; the VCO runs at
   100 MHz * 10 = 1 GHz (inside the 600-1200 MHz range for a -1 part) and
   CLKOUT0 divides that by 20 to give 50 MHz. The output goes through a BUFG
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

let mhz_50 clk100 =
  let feedback = wire 1 in
  let real name v = Parameter.create ~name ~value:(Real v) in
  let mmcm =
    Instantiation.create
      ()
      ~name:"MMCME2_BASE"
      ~instance:"mmcm"
      ~parameters:
        [ real "CLKIN1_PERIOD" 10.0
        ; real "CLKFBOUT_MULT_F" 10.0
        ; real "CLKOUT0_DIVIDE_F" 20.0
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
