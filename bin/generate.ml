(* Print the Verilog for a top-level design on stdout:
     generate.exe board       the board with block RAM (module top)
     generate.exe board_ddr   the board with DDR2 (module board_ddr, inside
                              fpga/board_ddr_top.v's top) *)

open Hardcaml
open Hardcaml_rv32im

let () =
  match Sys.argv with
  | [| _; "board" |] ->
    let module Top = Circuit.With_interface (Board.I) (Board.O) in
    Rtl.print Verilog (Top.create_exn ~name:"top" Board.create_top)
  | [| _; "board_ddr" |] ->
    let module Top = Circuit.With_interface (Board_ddr.I) (Board_ddr.O) in
    Rtl.print Verilog (Top.create_exn ~name:"board_ddr" Board_ddr.create)
  | _ ->
    prerr_endline "usage: generate.exe board|board_ddr";
    exit 2
;;
