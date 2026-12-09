(* QEMU's per-instruction CPU log (-d cpu with one instruction per
   translation block): the pc and the 32 registers before each instruction,
   from the first at 0x80000000 on (QEMU's boot ROM runs first, at 0x1000).

   After an instruction touches a device, QEMU sometimes logs the next one
   twice (it translates it again); a repeated entry with the same pc and
   registers is dropped. (Only a jump to itself would really repeat like
   that, and our programs only do that after exiting.) *)

open! Base

type step =
  { pc : int
  ; regs : int array (* x0 .. x31 *)
  }

let read path =
  let lines = Stdio.In_channel.read_lines path in
  let steps = ref [] in
  let pc = ref None in
  let regs = Array.create ~len:32 0 in
  let seen = ref 0 in
  let finish () =
    match !pc with
    | Some p when !seen = 32 -> steps := { pc = p; regs = Array.copy regs } :: !steps
    | _ -> ()
  in
  List.iter lines ~f:(fun line ->
    match String.split line ~on:' ' |> List.filter ~f:(fun s -> not (String.is_empty s)) with
    | [ "pc"; v ] ->
      finish ();
      pc := Some (Int.of_string ("0x" ^ v));
      seen := 0
    | words when (not (List.is_empty words)) && String.is_prefix (List.hd_exn words) ~prefix:"x" ->
      (* "x0/zero 00000000 x1/ra 00000000 ..." *)
      let rec pairs = function
        | name :: v :: rest ->
          (match String.lsplit2 name ~on:'/' with
           | Some (x, _) when String.is_prefix x ~prefix:"x" ->
             (match Int.of_string_opt (String.drop_prefix x 1) with
              | Some n when n < 32 ->
                regs.(n) <- Int.of_string ("0x" ^ v);
                Int.incr seen
              | _ -> ())
           | _ -> ());
          pairs rest
        | _ -> ()
      in
      pairs words
    | _ -> ());
  finish ();
  let same a b = a.pc = b.pc && Array.equal Int.equal a.regs b.regs in
  List.rev !steps
  |> List.drop_while ~f:(fun s -> s.pc <> 0x8000_0000)
  |> List.remove_consecutive_duplicates ~equal:same
  |> Array.of_list
;;
