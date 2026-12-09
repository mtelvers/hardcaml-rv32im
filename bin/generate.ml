(* Print the Verilog for a top-level design on stdout:
     generate.exe board *)

open Hardcaml
open Doom_fpga

let () =
  match Sys.argv with
  | [| _; "board" |] ->
    let module Top = Circuit.With_interface (Board.I) (Board.O) in
    Rtl.print Verilog (Top.create_exn ~name:"top" Board.create_top)
  | _ ->
    prerr_endline "usage: generate.exe board";
    exit 2
;;
