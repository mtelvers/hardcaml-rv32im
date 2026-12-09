(* A simulated backing memory (the DDR2) for System's [mem_*] port: takes a
   request [latency ()] cycles after it appears, and answers a read
   [1 + latency ()] cycles after that. Call [step] before each cycle. *)

open! Base
open Hardcaml

type t =
  { words : int array
  ; latency : unit -> int
  ; mutable busy : int option (* cycles before [mem_ready] *)
  ; mutable reply : (int * int) option (* cycles before [mem_rvalid], line *)
  }

let create ~words ~latency = { words = Array.create ~len:words 0; latency; busy = None; reply = None }

let random_latency ~seed ~max =
  let rand = Random.State.make [| seed |] in
  fun () -> Random.State.int rand (max + 1)
;;

(* Bytes at [offset] (from the start of the memory). *)
let load t ~offset data =
  String.iteri data ~f:(fun k c ->
    let a = offset + k in
    let shift = 8 * (a % 4) in
    let w = t.words.(a / 4) in
    t.words.(a / 4) <- w land lnot (0xFF lsl shift) lor (Char.to_int c lsl shift))
;;

let line_words = 8

let step
  t
  ~(mem_valid : Bits.t ref)
  ~mem_we
  ~mem_addr
  ~mem_wdata
  ~mem_ready
  ~mem_rvalid
  ~mem_rdata
  =
  let get s = Bits.to_int !s in
  mem_ready := Bits.gnd;
  mem_rvalid := Bits.gnd;
  (match t.busy with
   | Some 0 ->
     mem_ready := Bits.vdd;
     t.busy <- None;
     let line = get mem_addr % (Array.length t.words / line_words) in
     if get mem_we = 1
     then
       for n = 0 to line_words - 1 do
         t.words.((line_words * line) + n)
         <- Bits.to_int (Bits.select !mem_wdata ((32 * n) + 31) (32 * n))
       done
     else t.reply <- Some (1 + t.latency (), line)
   | Some n -> t.busy <- Some (n - 1)
   | None -> if get mem_valid = 1 then t.busy <- Some (t.latency ()));
  match t.reply with
  | Some (0, line) ->
    mem_rvalid := Bits.vdd;
    mem_rdata
    := Bits.concat_lsb
         (List.init line_words ~f:(fun n ->
            Bits.of_int ~width:32 t.words.((line_words * line) + n)));
    t.reply <- None
  | Some (n, line) -> t.reply <- Some (n - 1, line)
  | None -> ()
;;
