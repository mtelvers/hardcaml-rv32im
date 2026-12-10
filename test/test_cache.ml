(* The cache against a reference memory: random fetches, reads and
   byte-strobed writes on both ports, over few enough addresses for lines
   to collide all the time, with random outside freezes (as a device
   holding the core would) and a backing memory answering after random
   delays. Each answer is checked as the core would take it: in the first
   cycle after the request that nothing holds the core. *)

open! Base
open Hardcaml
open Doom_fpga

module Harness = struct
  module I = struct
    type 'a t =
      { cache : 'a Cache.I.t [@rtlprefix "c_"]
      ; outside_freeze : 'a
      }
    [@@deriving hardcaml]
  end

  module O = Cache.O
end

let index_bits = 2
let addr_bits = 8
let words = 1 lsl addr_bits

let create (i : _ Harness.I.t) =
  let freeze = Signal.wire 1 in
  let o = Doom_fpga.Cache.create ~addr_bits ~index_bits { i.cache with freeze } in
  Signal.(freeze <== (o.stall |: i.outside_freeze));
  o
;;

module Sim = Cyclesim.With_interface (Harness.I) (Harness.O)

let run ~seed ~cycles ~address_words =
  let rand = Random.State.make [| seed |] in
  let chance p = Float.(Random.State.float rand 1.0 < p) in
  let sim = Sim.create create in
  let i = Cyclesim.inputs sim in
  let o = Cyclesim.outputs ~clock_edge:Before sim in
  let get s = Bits.to_int !s in
  let set s w v = s := Bits.of_int ~width:w v in
  let backing = Array.init words ~f:(fun _ -> Random.State.bits rand land 0xFFFF_FFFF) in
  let reference = Array.copy backing in
  (* The backing memory's progress on the request it is answering. *)
  let busy = ref None (* cycles left before [mem_ready] *)
  and read_reply = ref None (* (cycles left, line) *) in
  let request () =
    let i_re = chance 0.7 in
    let kind = Random.State.int rand 3 in
    let d_re = kind = 0
    and d_we = kind = 1 in
    let strb = 1 + Random.State.int rand 15 in
    let ia = Random.State.int rand address_words
    and da = Random.State.int rand address_words in
    (* A fetch of the word being written in the same cycle may see either
       value (see Cache), so not that. *)
    let i_re = i_re && not (d_we && ia = da) in
    ( i_re
    , ia
    , d_re
    , d_we
    , da
    , Random.State.bits rand land 0xFFFF_FFFF
    , strb )
  in
  let current = ref (request ()) in
  let expected = ref None in
  let stalled = ref 0 in
  let checks = ref 0
  and errors = ref 0 in
  for _ = 1 to cycles do
    let i_re, ia, d_re, d_we, da, wd, strb = !current in
    let outside = chance 0.1 in
    i.outside_freeze := Bits.of_bool outside;
    i.cache.i_re := Bits.of_bool i_re;
    set i.cache.i_addr 32 ia;
    i.cache.d_re := Bits.of_bool d_re;
    i.cache.d_we := Bits.of_bool d_we;
    set i.cache.d_addr 32 da;
    set i.cache.d_wdata 32 wd;
    set i.cache.d_wstrb 4 strb;
    (* The backing memory. *)
    i.cache.mem_ready := Bits.gnd;
    i.cache.mem_rvalid := Bits.gnd;
    (match !busy with
     | Some 0 ->
       i.cache.mem_ready := Bits.vdd;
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
       i.cache.mem_rvalid := Bits.vdd;
       i.cache.mem_rdata
       := Bits.concat_lsb
            (List.init 8 ~f:(fun n -> Bits.of_int ~width:32 backing.((8 * line) + n)));
       read_reply := None
     | Some (n, line) -> read_reply := Some (n - 1, line)
     | None -> ());
    Cyclesim.cycle sim;
    if get o.mem_valid = 1 && Option.is_none !busy && Bool.equal (get i.cache.mem_ready = 0) true
    then busy := Some (Random.State.int rand 4);
    if get o.stall = 1 then Int.incr stalled else stalled := 0;
    if !stalled = 1000
    then
      Stdio.printf
        "stuck: mem_valid %d we %d addr %x ready %d busy %s reply %s\n"
        (get o.mem_valid) (get o.mem_we) (get o.mem_addr) (get i.cache.mem_ready)
        (Option.value_map !busy ~default:"-" ~f:Int.to_string)
        (Option.value_map !read_reply ~default:"-" ~f:(fun (n, _) -> Int.to_string n));
    let frozen = get o.stall = 1 || outside in
    if not frozen
    then (
      (* The answers to the last accepted request. *)
      (match !expected with
       | Some (ei, ed) ->
         let check name want got =
           match want with
           | Some v ->
             Int.incr checks;
             if v <> got
             then (
               Int.incr errors;
               if !errors <= 5 then Stdio.printf "%s: expected %08x, got %08x\n" name v got)
           | None -> ()
         in
         check "fetch" ei (get o.i_q);
         check "read" ed (get o.d_q)
       | None -> ());
      (* This request is taken now. *)
      expected
      := Some
           ( (if i_re then Some reference.(ia) else None)
           , if d_re then Some reference.(da) else None );
      if d_we
      then (
        let old = reference.(da) in
        let merged = ref 0 in
        for n = 0 to 3 do
          let byte = if strb land (1 lsl n) <> 0 then wd else old in
          merged := !merged lor (byte land (0xFF lsl (8 * n)))
        done;
        reference.(da) <- !merged);
      current := request ())
  done;
  Stdio.printf "checked %d answers, %d wrong\n" !checks !errors
;;

let%expect_test "random traffic over 64 words (8 lines for 4 slots)" =
  run ~seed:1 ~cycles:200_000 ~address_words:64;
  [%expect {| checked 23308 answers, 0 wrong |}]
;;

let%expect_test "random traffic over the whole backing memory" =
  run ~seed:2 ~cycles:200_000 ~address_words:words;
  [%expect {| checked 14732 answers, 0 wrong |}]
;;

let%expect_test "random traffic over 32 words (fits: mostly hits, forwarding)" =
  run ~seed:3 ~cycles:100_000 ~address_words:32;
  [%expect {| checked 92343 answers, 0 wrong |}]
;;
