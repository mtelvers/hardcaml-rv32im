(* The host side of the board's protocol (see Hardcaml_rv32im.Board), over an
   abstract [link] so that the simulated board and the real one are driven
   by the same code. *)

open! Base

type link =
  { send : string -> unit
  ; receive : int -> string (* exactly n bytes, or raise [Timeout] *)
  }

exception Timeout

let escape = '\xFE'

let be32 v =
  String.init 4 ~f:(fun n -> Char.of_int_exn ((v lsr (8 * (3 - n))) land 0xFF))
;;

let le32 v = String.init 4 ~f:(fun n -> Char.of_int_exn ((v lsr (8 * n)) land 0xFF))

let get_be32 s pos =
  List.fold (List.init 4 ~f:Fn.id) ~init:0 ~f:(fun acc k ->
    (acc lsl 8) lor Char.to_int s.[pos + k])
;;

let get_le32 s pos =
  List.fold (List.init 4 ~f:Fn.id) ~init:0 ~f:(fun acc k ->
    acc lor (Char.to_int s.[pos + k] lsl (8 * k)))
;;

let packet c ~address ~data =
  String.of_char c ^ be32 (address land 0xFFFF_FFFF) ^ be32 (data land 0xFFFF_FFFF)
;;

(* Send a packet and take its [bytes]-byte reply. *)
let query link packet ~bytes =
  link.send packet;
  link.receive bytes
;;

let ping link =
  link.send (packet 'P' ~address:0 ~data:0);
  match link.receive 4 with
  | "RV32" -> true
  | _ -> false
  | exception Timeout -> false
;;

let stop = packet 'X' ~address:0 ~data:0
let go = packet 'G' ~address:0 ~data:0

(* Bytes at a byte address, as bulk writes of up to 65535 words. *)
let write link ~address (bytes : string) =
  let padded = bytes ^ String.make ((4 - (String.length bytes % 4)) % 4) '\000' in
  let words = String.length padded / 4 in
  let max_run = 65535 in
  let rec go first =
    if first < words
    then (
      let n = Int.min max_run (words - first) in
      link.send
        (packet 'Y' ~address:(address + (4 * first)) ~data:n
         ^ String.sub padded ~pos:(4 * first) ~len:(4 * n));
      go (first + n))
  in
  go 0
;;

let load_elf link (elf : Elf.t) =
  List.iter elf.segments ~f:(fun { addr; data } -> write link ~address:addr data)
;;

let read link ~address ~words =
  link.send (packet 'B' ~address ~data:words);
  let r = link.receive (4 * words) in
  Array.init words ~f:(fun n -> get_le32 r (4 * n))
;;

type status =
  { has_dram : bool (* memory is DDR2, behind a cache *)
  ; dram_ready : bool (* ... and initialised (Ddr_init) *)
  ; running : bool
  ; halted : bool
  ; illegal : bool
  ; exited : bool
  ; pc : int
  ; instruction : int
  ; cycles : int
  ; instructions : int
  ; exit_value : int
  }
[@@deriving sexp_of]

let status link =
  link.send (packet 'S' ~address:0 ~data:0);
  let r = link.receive 32 in
  let flags = Char.to_int r.[0] in
  { has_dram = flags land 128 <> 0
  ; dram_ready = flags land 64 <> 0
  ; running = flags land 1 <> 0
  ; halted = flags land 2 <> 0
  ; illegal = flags land 4 <> 0
  ; exited = flags land 8 <> 0
  ; pc = get_be32 r 4
  ; instruction = get_be32 r 8
  ; cycles = (get_be32 r 12 lsl 32) lor get_be32 r 16
  ; instructions = (get_be32 r 20 lsl 32) lor get_be32 r 24
  ; exit_value = get_be32 r 28
  }
;;

type perf =
  { memory_stalls : int
  ; load_use : int
  ; redirects : int
  ; mul_div : int
  ; i_misses : int
  ; d_misses : int
  ; evictions : int
  }
[@@deriving sexp_of]

let perf link =
  link.send (packet 'T' ~address:0 ~data:0);
  let r = link.receive 56 in
  let get n = (get_be32 r (8 * n) lsl 32) lor get_be32 r ((8 * n) + 4) in
  { memory_stalls = get 0
  ; load_use = get 1
  ; redirects = get 2
  ; mul_div = get 3
  ; i_misses = get 4
  ; d_misses = get 5
  ; evictions = get 6
  }
;;

(* While the program runs: its output, unescaped, until it stops. [output]
   gets each piece as it arrives. *)
let terminal link ~output =
  let rec loop () =
    match link.receive 1 with
    | s when Char.equal s.[0] escape ->
      (match link.receive 1 with
       | "\x01" -> ()
       | e ->
         output e;
         loop ())
    | s ->
      output s;
      loop ()
  in
  loop ()
;;

(* Input for the running program, escaped. *)
let input s =
  String.concat_map s ~f:(fun c ->
    if Char.equal c escape then String.make 2 escape else String.of_char c)
;;

let interrupt = String.of_char escape ^ "X"
