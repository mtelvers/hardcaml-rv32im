(* Dram_bridge against a model of LiteDRAM's native port (commands and
   write data with random readiness, read data a few cycles after each
   read command, in order): random line writes and reads, every read
   checked against what was last written. Simulated with one clock, both
   with and without the synchronisers. *)

open! Base
open Hardcaml
open Hardcaml_rv32im
module Sim = Cyclesim.With_interface (Dram_bridge.I) (Dram_bridge.O)

let run ~same_clock ~seed =
  let rand = Random.State.make [| seed |] in
  let chance p = Float.(Random.State.float rand 1.0 < p) in
  let sim = Sim.create (Dram_bridge.create ~same_clock) in
  let i = Cyclesim.inputs sim
  and o = Cyclesim.outputs ~clock_edge:Before sim in
  let get s = Bits.to_int !s in
  let lines = 16 in
  let beats = Hashtbl.create (module Int) (* beat address -> 64 bits, as Bits *) in
  let reference = Array.init lines ~f:(fun _ -> Bits.zero 256) in
  let random_line () =
    Bits.concat_lsb (List.init 8 ~f:(fun _ -> Bits.of_int ~width:32 (Random.State.bits rand)))
  in
  let pending_reads = Queue.create () (* (cycles left, beat address) *) in
  let write_beat = ref None (* beat address awaiting its data *) in
  let request = ref None (* (we, line, data) *) in
  let expected = ref None in
  let checked = ref 0
  and wrong = ref 0 in
  for _ = 1 to 100_000 do
    (* The cache's side. *)
    if Option.is_none !request && Option.is_none !expected && chance 0.3
    then (
      let line = Random.State.int rand lines in
      if chance 0.5
      then request := Some (true, line, random_line ())
      else request := Some (false, line, Bits.zero 256));
    (match !request with
     | Some (we, line, data) ->
       i.mem_valid := Bits.vdd;
       i.mem_we := Bits.of_bool we;
       i.mem_addr := Bits.of_int ~width:32 line;
       i.mem_wdata := data
     | None -> i.mem_valid := Bits.gnd);
    (* LiteDRAM's side. *)
    i.cmd_ready := Bits.of_bool (chance 0.7);
    i.wdata_ready := Bits.of_bool (chance 0.7);
    i.rdata_valid := Bits.gnd;
    (match Queue.peek pending_reads with
     | Some (0, beat) ->
       i.rdata_valid := Bits.vdd;
       i.rdata_data
       := Option.value (Hashtbl.find beats beat) ~default:(Bits.zero 64)
     | _ -> ());
    Cyclesim.cycle sim;
    (* What happened this cycle. *)
    if get o.cmd_valid = 1 && get i.cmd_ready = 1
    then (
      let beat = get o.cmd_addr in
      if get o.cmd_we = 1
      then write_beat := Some beat
      else Queue.enqueue pending_reads (2 + Random.State.int rand 5, beat));
    if get o.wdata_valid = 1 && get i.wdata_ready = 1
    then (
      match !write_beat with
      | Some beat ->
        Hashtbl.set beats ~key:beat ~data:!(o.wdata_data);
        write_beat := None
      | None -> failwith "write data before its command");
    (match Queue.peek pending_reads with
     | Some (0, _) when get o.rdata_ready = 1 -> ignore (Queue.dequeue_exn pending_reads : int * int)
     | Some (0, _) -> ()
     | Some _ ->
       let rest = Queue.to_list pending_reads in
       Queue.clear pending_reads;
       List.iter rest ~f:(fun (n, b) -> Queue.enqueue pending_reads (Int.max 0 (n - 1), b))
     | None -> ());
    (match !request with
     | Some (we, line, data) when get o.mem_ready = 1 ->
       if we then reference.(line) <- data else expected := Some reference.(line);
       request := None
     | _ -> ());
    match !expected with
    | Some want when get o.mem_rvalid = 1 ->
      Int.incr checked;
      if not (Bits.equal want !(o.mem_rdata)) then Int.incr wrong;
      expected := None
    | _ -> ()
  done;
  Stdio.printf "same_clock %b: %d reads checked, %d wrong\n" same_clock !checked !wrong
;;

let%expect_test "line writes and reads through the bridge" =
  run ~same_clock:true ~seed:1;
  run ~same_clock:false ~seed:2;
  [%expect {|
    same_clock true: 2863 reads checked, 0 wrong
    same_clock false: 2339 reads checked, 0 wrong
    |}]
;;
