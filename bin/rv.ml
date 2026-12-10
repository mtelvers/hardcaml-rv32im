(* rv: run a RISC-V program on the Nexys A7.

     rv run PROG.elf [FILE@ADDRESS]... [-- ARG...]
         load it (and each FILE at its ADDRESS, e.g. a WAD), start it, and
         be its terminal: its output on stdout, our stdin as its input;
         exit with its status (0 for 0x5555, else the code in the upper half
         of what it wrote to the test device). ARGs are written at
         0x86FFF000 as "ARGS" and NUL-terminated words, ending with an empty
         one (see doom/platform.c); with none, a zero word is.
     rv ping

   A board with DDR2 has it initialised first, if it isn't already.

   The board's UART is reached through a command that copies stdin to the
   serial port and the serial port to stdout: RV_SERIAL, by default
   'socat - /dev/ttyUSB1,b2000000,raw,echo=0' for a board plugged in here
   (tools/pi.sh sets it to run rv on the Raspberry Pi the board is on). *)

open! Base
open Rv32im_host

let default_serial = "socat - /dev/ttyUSB1,b2000000,raw,echo=0"

type serial =
  { link : Protocol.link
  ; from_board : Unix.file_descr
  ; close : unit -> unit
  }

(* A link over a child process's stdin and stdout, with a timeout on every
   read so a silent board is an error rather than a hang. *)
let open_serial command =
  let to_child_r, to_child_w = Unix.pipe ~cloexec:true () in
  let from_child_r, from_child_w = Unix.pipe ~cloexec:true () in
  let pid =
    Unix.create_process "/bin/sh" [| "/bin/sh"; "-c"; command |] to_child_r from_child_w Unix.stderr
  in
  Unix.close to_child_r;
  Unix.close from_child_w;
  let send s =
    let b = Bytes.of_string s in
    let rec loop pos =
      if pos < Bytes.length b then loop (pos + Unix.write to_child_w b pos (Bytes.length b - pos))
    in
    loop 0
  in
  let receive n =
    let b = Bytes.create n in
    let rec loop pos =
      if pos < n
      then (
        match Unix.select [ from_child_r ] [] [] 5.0 with
        | [], _, _ -> raise Protocol.Timeout
        | _ ->
          let got = Unix.read from_child_r b pos (n - pos) in
          if got = 0 then failwith "serial link closed";
          loop (pos + got))
    in
    loop 0;
    Bytes.to_string b
  in
  let close () =
    Unix.close to_child_w;
    Unix.close from_child_r;
    ignore (Unix.waitpid [] pid : int * Unix.process_status)
  in
  { link = { Protocol.send; receive }; from_board = from_child_r; close }
;;

let with_board f =
  let command = Option.value (Sys.getenv "RV_SERIAL") ~default:default_serial in
  let serial = open_serial command in
  Exn.protect ~f:(fun () -> f serial) ~finally:serial.close
;;

(* The first ping can be lost if the board was mid-packet. *)
let connect link =
  let rec attempt n =
    if not (Protocol.ping link)
    then
      if n = 0
      then failwith "the board didn't answer (is the bitstream loaded?)"
      else (
        Unix.sleepf 0.2;
        attempt (n - 1))
  in
  attempt 3
;;

(* Be the program's terminal until it stops: its output (unescaped) to
   stdout, stdin (escaped) to it. *)
let terminal serial =
  let buf = Bytes.create 4096 in
  let escaped = ref false in
  let stdin_open = ref true in
  let rec loop () =
    let fds = if !stdin_open then [ serial.from_board; Unix.stdin ] else [ serial.from_board ] in
    let ready, _, _ = Unix.select fds [] [] (-1.0) in
    let stopped = ref false in
    if List.mem ready Unix.stdin ~equal:Poly.equal
    then (
      let n = Unix.read Unix.stdin buf 0 4096 in
      if n = 0
      then stdin_open := false
      else serial.link.send (Protocol.input (Bytes.To_string.sub buf ~pos:0 ~len:n)));
    if List.mem ready serial.from_board ~equal:Poly.equal
    then (
      let n = Unix.read serial.from_board buf 0 4096 in
      if n = 0 then failwith "serial link closed";
      let out = Buffer.create n in
      for k = 0 to n - 1 do
        let c = Bytes.get buf k in
        if !stopped
        then ()
        else if !escaped
        then (
          escaped := false;
          if Char.equal c '\x01' then stopped := true else Buffer.add_char out c)
        else if Char.equal c Protocol.escape
        then escaped := true
        else Buffer.add_char out c
      done;
      Stdio.Out_channel.output_string Stdio.stdout (Buffer.contents out);
      Stdio.Out_channel.flush Stdio.stdout);
    if not !stopped then loop ()
  in
  loop ()
;;

let args_address = 0x86FF_F000

let run path ~files ~args =
  let elf = Elf.read path in
  let files =
    List.map files ~f:(fun spec ->
      match String.rsplit2 spec ~on:'@' with
      | Some (file, address) ->
        Stdio.In_channel.read_all file, Int.of_string address
      | None -> failwith (spec ^ ": expected FILE@ADDRESS"))
  in
  with_board (fun serial ->
    let link = serial.link in
    connect link;
    link.send Protocol.stop;
    let board = Protocol.status link in
    if board.has_dram && not board.dram_ready
    then (
      Stdio.eprintf "[rv] initialising the DDR2\n%!";
      Ddr_init.run
        ~verbose:false
        ~sleep_ms:(fun n -> Unix.sleepf (Float.of_int n /. 1000.))
        link);
    let t0 = Unix.gettimeofday () in
    Protocol.load_elf link elf;
    List.iter files ~f:(fun (data, address) ->
      Stdio.eprintf "[rv] loading %d bytes at %#x\n%!" (String.length data) address;
      Protocol.write link ~address data);
    (* Always: memory (the DDR2) keeps the last run's otherwise. *)
    Protocol.write
      link
      ~address:args_address
      (if List.is_empty args
       then "\000\000\000\000"
       else "ARGS" ^ String.concat (List.map args ~f:(fun a -> a ^ "\000")) ^ "\000");
    if not (Protocol.ping link) then failwith "the board didn't answer after loading";
    let t1 = Unix.gettimeofday () in
    link.send Protocol.go;
    terminal serial;
    let t2 = Unix.gettimeofday () in
    let s = Protocol.status link in
    Stdio.eprintf
      "[rv] loaded in %.2fs, ran %d instructions in %d cycles (%.2fs)\n"
      (t1 -. t0)
      s.instructions
      s.cycles
      (t2 -. t1);
    let p = Protocol.perf link in
    let share n = 100. *. Float.of_int n /. Float.of_int (Int.max 1 s.cycles) in
    Stdio.eprintf
      "[rv] cycles: %.1f%% memory stalls, %.1f%% load-use, %.1f%% redirects, %.1f%% mul/div; \
       misses: %d instruction, %d data, %d written back\n"
      (share p.memory_stalls)
      (share p.load_use)
      (share p.redirects)
      (share p.mul_div)
      p.i_misses
      p.d_misses
      p.evictions;
    if s.illegal
    then (
      Stdio.eprintf "[rv] illegal instruction %08x at %08x\n" s.instruction s.pc;
      125)
    else if s.exit_value = 0x5555
    then 0
    else s.exit_value lsr 16)
;;

let () =
  match List.tl_exn (Array.to_list (Sys.get_argv ())) with
  | [ "ping" ] ->
    with_board (fun serial ->
      connect serial.link;
      Stdio.print_endline "RV32")
  | "run" :: path :: rest ->
    let files, args =
      match List.split_while rest ~f:(fun a -> not (String.equal a "--")) with
      | files, [] -> files, []
      | files, _ :: args -> files, args
    in
    Stdlib.exit (run path ~files ~args)
  | _ ->
    Stdio.eprintf "usage: rv run PROG.elf [FILE@ADDRESS]... [-- ARG...] | rv ping\n";
    Stdlib.exit 2
;;
