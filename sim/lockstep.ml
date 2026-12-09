(* Run a program on the simulated system and check it, instruction by
   instruction, against QEMU's trace of the same program: at the start of
   every instruction the pc and all 32 registers must be what QEMU had. *)

open! Base
open Hardcaml
open Doom_fpga
open Doom_host
module Sim = Cyclesim.With_interface (System.I) (Qemu_system.O)

type outcome =
  | Exited of
      { steps : int
      ; value : int (* what the program wrote to the test device *)
      ; trace_ends_here : bool (* QEMU's trace stops here too *)
      }
  | Mismatch of
      { step : int (* 0-based index into the trace *)
      ; pc : int
      ; what : string
      ; expected : int
      ; got : int
      }
  | Illegal of
      { step : int
      ; pc : int
      ; instruction : int
      }
  | Ran_off_end_of_trace of { steps : int }
  | Out_of_cycles of { steps : int }
[@@deriving sexp_of]

type t =
  { outcome : outcome
  ; cycles : int
  ; output : string (* what the program wrote to the UART *)
  }

let reg_names =
  [| "zero"; "ra"; "sp"; "gp"; "tp"; "t0"; "t1"; "t2"; "s0"; "s1"; "a0"; "a1"; "a2"; "a3"
   ; "a4"; "a5"; "a6"; "a7"; "s2"; "s3"; "s4"; "s5"; "s6"; "s7"; "s8"; "s9"; "s10"; "s11"
   ; "t3"; "t4"; "t5"; "t6"
  |]
;;

let run ?(max_cycles = 10_000_000) ?(ram_words = 64 * 1024) ~elf ~trace () =
  let elf = Elf.read elf in
  let reference = Qemu_trace.read trace in
  if Array.is_empty reference then failwith "the trace never reaches 0x80000000";
  let sim = Sim.create ~config:Cyclesim.Config.trace_all (Qemu_system.create ~ram_words) in
  let i = Cyclesim.inputs sim
  and o = (Cyclesim.outputs sim).system
  and dev = (Cyclesim.outputs sim).devices in
  let memory name = Option.value_exn (Cyclesim.lookup_mem_by_name sim name) in
  let lanes = Array.init 4 ~f:(fun n -> memory (Printf.sprintf "ram%d" n)) in
  let regs = memory "regs" in
  (* Load the program, byte by byte into its lane. *)
  List.iter elf.segments ~f:(fun { addr; data } ->
    String.iteri data ~f:(fun k c ->
      let a = addr + k - System.ram_base in
      if a < 0 || a / 4 >= ram_words then failwith "program outside RAM";
      Cyclesim.Memory.of_bits
        lanes.(a % 4)
        ~address:(a / 4)
        (Bits.of_int ~width:8 (Char.to_int c))));
  (* Start from QEMU's state at 0x80000000 (what its boot ROM left). *)
  Array.iteri reference.(0).regs ~f:(fun n v ->
    Cyclesim.Memory.of_bits regs ~address:n (Bits.of_int ~width:32 v));
  let get s = Bits.to_int !s in
  let read_reg n = Bits.to_int (Cyclesim.Memory.to_bits regs ~address:n) in
  i.start := Bits.vdd;
  Cyclesim.cycle sim;
  i.start := Bits.gnd;
  let output = Buffer.create 64 in
  let check step (r : Qemu_trace.step) =
    let pc = get o.cpu.pc in
    if pc <> r.pc
    then Some (Mismatch { step; pc; what = "pc"; expected = r.pc; got = pc })
    else
      List.find_map (List.init 32 ~f:Fn.id) ~f:(fun n ->
        let v = if n = 0 then 0 else read_reg n in
        if v = r.regs.(n)
        then None
        else
          Some
            (Mismatch
               { step; pc; what = "x" ^ Int.to_string n ^ "/" ^ reg_names.(n); expected = r.regs.(n); got = v }))
  in
  let rec loop ~cycles ~steps =
    if get dev.uart_valid = 1 then Buffer.add_char output (Char.of_int_exn (get dev.uart_data));
    if get dev.exit_valid = 1
    then
      ( cycles
      , Exited
          { steps
          ; value = get dev.exit_value
          ; trace_ends_here =
              (* QEMU stops a little after the write to the test device: any
                 entries left are the program's final jump to itself. *)
              (let left = Array.length reference - steps in
               left >= 0
               && Array.for_all (Array.sub reference ~pos:steps ~len:left) ~f:(fun r ->
                 r.pc = reference.(steps).pc))
          } )
    else if get o.cpu.halted = 1
    then
      ( cycles
      , Illegal { step = steps; pc = get o.cpu.pc; instruction = get o.cpu.instruction } )
    else if cycles >= max_cycles
    then cycles, Out_of_cycles { steps }
    else if get o.cpu.at_instruction = 1
    then
      if steps >= Array.length reference
      then cycles, Ran_off_end_of_trace { steps }
      else (
        match check steps reference.(steps) with
        | Some failure -> cycles, failure
        | None ->
          Cyclesim.cycle sim;
          loop ~cycles:(cycles + 1) ~steps:(steps + 1))
    else (
      Cyclesim.cycle sim;
      loop ~cycles:(cycles + 1) ~steps)
  in
  let cycles, outcome = loop ~cycles:0 ~steps:0 in
  { outcome; cycles; output = Buffer.contents output }
;;
