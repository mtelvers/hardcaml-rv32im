(* Print the Verilog for a top-level design on stdout:
     generate.exe board       the board with block RAM (module top)
     generate.exe board_ddr   the board with DDR2 (module board_ddr, inside
                              fpga/board_ddr_top.v's top)
     generate.exe board_ddr_50   the same with the core at 50 MHz on its
                              own clock (for the open-source flow) *)

open Hardcaml
open Doom_fpga

let () =
  match Sys.argv with
  | [| _; "board" |] ->
    let module Top = Circuit.With_interface (Board.I) (Board.O) in
    Rtl.print Verilog (Top.create_exn ~name:"top" Board.create_top)
  | [| _; ("board_ddr" | "board_ddr_50") as design |] ->
    let module Top = Circuit.With_interface (Board_ddr.I) (Board_ddr.O) in
    let own_clock = String.equal design "board_ddr_50" in
    Rtl.print Verilog (Top.create_exn ~name:"board_ddr" (Board_ddr.create ~own_clock))
  | _ ->
    prerr_endline "usage: generate.exe board|board_ddr|board_ddr_50";
    exit 2
;;
