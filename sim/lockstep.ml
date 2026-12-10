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

(* [memory]: the System's (block RAM by default). With a cache, the
   backing memory has [backing_words] words and answers with [latency]. *)
(* [~lockstep:false]: just run (from QEMU's starting state) to the end,
   comparing nothing: for programs where QEMU legitimately differs. *)
let run
  ?(lockstep = true)
  ?(max_cycles = 10_000_000)
  ?(memory = System.Bram { words = 64 * 1024 })
  ?(backing_words = 1 lsl 20)
  ?(latency = fun () -> 0)
  ~elf
  ?trace
  ()
  =
  let elf = Elf.read elf in
  (* With no trace (self-checking programs): from zeroed registers, comparing
     nothing. *)
  let lockstep = lockstep && Option.is_some trace in
  let reference =
    match trace with
    | Some trace -> Qemu_trace.read trace
    | None -> [| { Qemu_trace.pc = System.ram_base; regs = Array.create ~len:32 0 } |]
  in
  if Array.is_empty reference then failwith "the trace never reaches 0x80000000";
  let sim = Sim.create ~config:Cyclesim.Config.trace_all (Qemu_system.create ~memory) in
  let i = Cyclesim.inputs sim
  and o = (Cyclesim.outputs sim).system
  and dev = (Cyclesim.outputs sim).devices in
  let memory_named name = Option.value_exn (Cyclesim.lookup_mem_by_name sim name) in
  let regs = memory_named "regs" in
  (* Load the program: byte by byte into block RAM's lanes, or into the
     backing memory. *)
  let backing = Backing.create ~words:backing_words ~latency in
  List.iter elf.segments ~f:(fun { addr; data } ->
    match memory with
    | Bram { words } ->
      String.iteri data ~f:(fun k c ->
        let a = addr + k - System.ram_base in
        if a < 0 || a / 4 >= words then failwith "program outside RAM";
        let name, address = System.ram_cell a in
        Cyclesim.Memory.of_bits
          (memory_named name)
          ~address
          (Bits.of_int ~width:8 (Char.to_int c)))
    | Cached _ -> Backing.load backing ~offset:(addr - System.ram_base) data);
  let cycle () =
    (match memory with
     | Bram _ -> ()
     | Cached _ ->
       Backing.step
         backing
         ~mem_valid:o.mem_valid
         ~mem_we:o.mem_we
         ~mem_addr:o.mem_addr
         ~mem_wdata:o.mem_wdata
         ~mem_ready:i.mem_ready
         ~mem_rvalid:i.mem_rvalid
         ~mem_rdata:i.mem_rdata);
    Cyclesim.cycle sim
  in
  (* Start from QEMU's state at 0x80000000 (what its boot ROM left). *)
  Array.iteri reference.(0).regs ~f:(fun n v ->
    Cyclesim.Memory.of_bits regs ~address:n (Bits.of_int ~width:32 v));
  let get s = Bits.to_int !s in
  (* The registers as they are before the instruction leaving X: the file,
     with the write M is making this cycle. *)
  let read_reg n =
    if get o.cpu.pending_we = 1 && get o.cpu.pending_rd = n
    then get o.cpu.pending_value
    else Bits.to_int (Cyclesim.Memory.to_bits regs ~address:n)
  in
  i.start := Bits.vdd;
  cycle ();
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
  (* The program's words, to see what QEMU was executing. *)
  let word_at =
    let words = Hashtbl.create (module Int) in
    List.iter elf.segments ~f:(fun { addr; data } ->
      String.iteri data ~f:(fun k c ->
        let a = addr + k in
        let w = Hashtbl.find words (a / 4) |> Option.value ~default:0 in
        Hashtbl.set words ~key:(a / 4) ~data:(w lor (Char.to_int c lsl (8 * (a % 4))))));
    fun a -> Hashtbl.find words (a / 4)
  in
  (* QEMU (with no supervisor mode) still has medeleg and mideleg, which the
     specification says shouldn't exist, and this core traps (as Sail does).
     Where QEMU goes through such accesses and this core trapped past them,
     skip QEMU's steps up to where this core went. *)
  let qemu_only_csr pc =
    match word_at pc with
    | Some w ->
      w land 0x7F = 0x73
      && (w lsr 12) land 7 <> 0
      && (let csr = w lsr 20 in
          csr = 0x302 || csr = 0x303)
    | None -> false
  in
  let rec skip_qemu_only steps ~to_pc =
    if steps < Array.length reference && reference.(steps).pc = to_pc
    then Some steps
    else if steps < Array.length reference && qemu_only_csr reference.(steps).pc
    then skip_qemu_only (steps + 1) ~to_pc
    else None
  in
  let rec loop ~cycles ~steps =
    (* An instruction starting this cycle is checked first: it may be the
       store that exits. *)
    match
      if get o.cpu.at_instruction = 1 && not lockstep
      then Ok (steps + 1)
      else if get o.cpu.at_instruction = 1
      then
        if steps >= Array.length reference
        then Error (Ran_off_end_of_trace { steps })
        else (
          let steps =
            if reference.(steps).pc <> get o.cpu.pc && qemu_only_csr reference.(steps).pc
            then Option.value (skip_qemu_only steps ~to_pc:(get o.cpu.pc)) ~default:steps
            else steps
          in
          match check steps reference.(steps) with
          | Some failure -> Error failure
          | None -> Ok (steps + 1))
      else Ok steps
    with
    | Error failure -> cycles, failure
    | Ok steps -> after_check ~cycles ~steps
  and after_check ~cycles ~steps =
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
    else (
      cycle ();
      loop ~cycles:(cycles + 1) ~steps)
  in
  let cycles, outcome = loop ~cycles:0 ~steps:0 in
  { outcome; cycles; output = Buffer.contents output }
;;
