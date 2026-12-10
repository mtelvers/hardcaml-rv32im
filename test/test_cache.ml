(* The cache against a reference memory: random fetches, reads and
   byte-strobed writes on both ports, over few enough addresses for lines
   to collide all the time, with a backing memory answering after random
   delays, and random kills (the requester cancelling a data request as it
   is answered). Requests are made the way the core makes them: taken in a
   cycle [ready] is high; an answer that isn't valid means asking again;
   every valid answer is checked. *)

open! Base
open Hardcaml
open Hardcaml_rv32im

let index_bits = 2
let addr_bits = 8
let words = 1 lsl addr_bits

module Sim = Cyclesim.With_interface (Cache.I) (Cache.O)

type d_op =
  | Read
  | Write of int * int (* data, strobes *)

let run ?(debug = false) ~seed ~cycles ~address_words () =
  let rand = Random.State.make [| seed |] in
  let chance p = Float.(Random.State.float rand 1.0 < p) in
  let sim = Sim.create (Cache.create ~addr_bits ~index_bits) in
  let i = Cyclesim.inputs sim in
  let o = Cyclesim.outputs ~clock_edge:Before sim in
  let get s = Bits.to_int !s in
  let set s w v = s := Bits.of_int ~width:w v in
  let backing = Array.init words ~f:(fun _ -> Random.State.bits rand land 0xFFFF_FFFF) in
  let reference = Array.copy backing in
  let busy = ref None
  and read_reply = ref None in
  (* What each port is asking for, until a valid answer (or a kill). *)
  let new_fetch () = if chance 0.7 then Some (Random.State.int rand address_words) else None in
  let new_data () =
    if chance 0.7
    then
      Some
        ( Random.State.int rand address_words
        , if chance 0.5
          then Read
          else Write (Random.State.bits rand land 0xFFFF_FFFF, 1 + Random.State.int rand 15) )
    else None
  in
  let fetch = ref (new_fetch ())
  and data = ref (new_data ()) in
  (* Taken last cycle (what is being answered now). *)
  let fetch_taken = ref None
  and data_taken = ref None in
  let kill_next = ref false in
  (* The data request being presented is one asked again: the oldest, which
     nothing cancels (the core never kills its replayed access). *)
  let again = ref false
  and taken_again = ref false in
  let checks = ref 0
  and errors = ref 0
  and kills = ref 0 in
  let history = Queue.create () in
  let note fmt =
    Printf.ksprintf
      (fun s ->
        if debug then Queue.enqueue history s;
        if Queue.length history > 12 then ignore (Queue.dequeue_exn history : string))
      fmt
  in
  for _ = 1 to cycles do
    (* A fetch of the word a write is writing may see either value (see
       Cache), so not that. *)
    (match !fetch, !data with
     | Some ia, Some (da, Write _) when ia = da -> fetch := None
     | _ -> ());
    let presented_fetch = !fetch
    and presented_data = !data in
    (* The requester cancels the data request being answered: after a miss
       (it is younger than the miss: the core replays), or now and then. *)
    let kill = !kill_next || ((not !taken_again) && chance 0.05) in
    kill_next := false;
    i.kill := Bits.of_bool kill;
    (match presented_fetch with
     | Some ia ->
       i.i_re := Bits.vdd;
       set i.i_addr 32 ia
     | None -> i.i_re := Bits.gnd);
    i.d_re := Bits.gnd;
    i.d_we := Bits.gnd;
    (match presented_data with
     | Some (da, op) ->
       set i.d_addr 32 da;
       (match op with
        | Read -> i.d_re := Bits.vdd
        | Write (wd, strb) ->
          i.d_we := Bits.vdd;
          set i.d_wdata 32 wd;
          set i.d_wstrb 4 strb)
     | None -> ());
    (* The backing memory. *)
    i.mem_ready := Bits.gnd;
    i.mem_rvalid := Bits.gnd;
    (match !busy with
     | Some 0 ->
       i.mem_ready := Bits.vdd;
       busy := None;
       let line = get o.mem_addr in
       if get o.mem_we = 1
       then
         for n = 0 to 7 do
           backing.((8 * line) + n)
           <- Bits.to_int (Bits.select !(o.mem_wdata) ((32 * n) + 31) (32 * n))
         done
       else read_reply := Some (1 + Random.State.int rand 6, line)
     | Some n -> busy := Some (n - 1)
     | None -> ());
    (match !read_reply with
     | Some (0, line) ->
       i.mem_rvalid := Bits.vdd;
       i.mem_rdata
       := Bits.concat_lsb
            (List.init 8 ~f:(fun n -> Bits.of_int ~width:32 backing.((8 * line) + n)));
       read_reply := None
     | Some (n, line) -> read_reply := Some (n - 1, line)
     | None -> ());
    Cyclesim.cycle sim;
    note
      "ready %d fetch %s taken %s i_valid %d i_q %08x | data %s taken %s d_valid %d kill %b"
      (get o.ready)
      (Option.value_map presented_fetch ~default:"-" ~f:Int.to_string)
      (Option.value_map !fetch_taken ~default:"-" ~f:(fun (a, _) -> Int.to_string a))
      (get o.i_valid)
      (get o.i_q)
      (Option.value_map presented_data ~default:"-" ~f:(fun (a, op) ->
         Printf.sprintf
           "%d%s"
           a
           (match op with
            | Read -> "r"
            | Write (w, st) -> Printf.sprintf "w%08x/%x" w st)))
      (Option.value_map !data_taken ~default:"-" ~f:(fun (a, _, _) -> Int.to_string a))
      (get o.d_valid)
      kill;
    if get o.mem_valid = 1 && Option.is_none !busy && get i.mem_ready = 0
    then busy := Some (Random.State.int rand 4);
    let check name want got =
      Int.incr checks;
      if want <> got
      then (
        if debug && !errors = 0 then Queue.iter history ~f:Stdio.print_endline;
        Int.incr errors;
        if !errors <= 5 then Stdio.printf "%s: expected %08x, got %08x\n" name want got)
    in
    (* Answers to what was taken last cycle: data first (a write commits
       now, before anything taken now is read). *)
    let data_again = ref None
    and fetch_again = ref None in
    (match !data_taken with
     | Some (da, op, expected) ->
       if kill
       then Int.incr kills
       else if get o.d_valid = 1
       then (
         match op with
         | Read -> check "read" expected (get o.d_q)
         | Write (wd, strb) ->
           let old = reference.(da) in
           let merged = ref 0 in
           for n = 0 to 3 do
             let byte = if strb land (1 lsl n) <> 0 then wd else old in
             merged := !merged lor (byte land (0xFF lsl (8 * n)))
           done;
           reference.(da) <- !merged)
       else (
         data_again := Some (da, op);
         kill_next := true)
     | None -> ());
    (match !fetch_taken with
     | Some (ia, expected) ->
       if get o.i_valid = 1 then check "fetch" expected (get o.i_q) else fetch_again := Some ia
     | None -> ());
    (* Taken now (if ready), with what memory holds now; unless cancelled
       as younger than a miss. Then what to ask next. *)
    let ready = get o.ready = 1 in
    fetch_taken := None;
    data_taken := None;
    taken_again := false;
    if ready && Option.is_none !fetch_again
    then
      Option.iter presented_fetch ~f:(fun ia -> fetch_taken := Some (ia, reference.(ia)));
    if ready && Option.is_none !data_again
    then
      Option.iter presented_data ~f:(fun (da, op) ->
        data_taken := Some (da, op, reference.(da));
        taken_again := !again);
    fetch
    := (match !fetch_again with
        | Some _ as again -> again
        | None -> if ready || Option.is_none presented_fetch then new_fetch () else presented_fetch);
    (data
     := match !data_again with
        | Some _ as a -> a
        | None -> if ready || Option.is_none presented_data then new_data () else presented_data);
    again
    := Option.is_some !data_again || ((not ready) && !again && Option.is_some presented_data)
  done;
  Stdio.printf "checked %d answers (%d kills), %d wrong\n" !checks !kills !errors
;;

let%expect_test "random traffic over 64 words (8 lines for 4 slots)" =
  run ~seed:1 ~cycles:200_000 ~address_words:64 ();
  [%expect {| checked 24163 answers (868 kills), 0 wrong |}]
;;

let%expect_test "random traffic over the whole backing memory" =
  run ~seed:2 ~cycles:200_000 ~address_words:words ();
  [%expect {| checked 15293 answers (616 kills), 0 wrong |}]
;;

let%expect_test "random traffic over 32 words (fits: mostly hits, forwarding)" =
  run ~seed:3 ~cycles:100_000 ~address_words:32 ();
  [%expect {| checked 102575 answers (3414 kills), 0 wrong |}]
;;
