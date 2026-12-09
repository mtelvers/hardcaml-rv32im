(* The loadable segments of a 32-bit little-endian ELF executable. *)

open! Base

type segment =
  { addr : int (* physical address *)
  ; data : string (* the file's bytes, then zeros up to the memory size *)
  }

type t =
  { entry : int
  ; segments : segment list
  }

let le s pos n =
  List.fold (List.init n ~f:Fn.id) ~init:0 ~f:(fun acc k ->
    acc lor (Char.to_int s.[pos + k] lsl (8 * k)))
;;

let of_string s =
  if String.length s < 52 || not (String.is_prefix s ~prefix:"\x7fELF\x01\x01")
  then failwith "not a 32-bit little-endian ELF file";
  let phoff = le s 0x1C 4
  and phentsize = le s 0x2A 2
  and phnum = le s 0x2C 2 in
  let segments =
    List.filter_map (List.init phnum ~f:Fn.id) ~f:(fun n ->
      let ph = phoff + (n * phentsize) in
      if le s ph 4 <> 1 (* PT_LOAD *)
      then None
      else (
        let offset = le s (ph + 4) 4
        and paddr = le s (ph + 12) 4
        and filesz = le s (ph + 16) 4
        and memsz = le s (ph + 20) 4 in
        Some
          { addr = paddr
          ; data = String.sub s ~pos:offset ~len:filesz ^ String.make (memsz - filesz) '\000'
          }))
  in
  { entry = le s 0x18 4; segments }
;;

let read path = of_string (Stdio.In_channel.read_all path)
