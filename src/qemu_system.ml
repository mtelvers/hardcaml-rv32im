(* The system as QEMU's virt machine has it (System with Qemu_devices): what
   the lockstep tests run. *)

open! Base

module O = struct
  type 'a t =
    { system : 'a System.O.t
    ; devices : 'a System.Qemu_devices.O.t
    }
  [@@deriving hardcaml]
end

let create ~ram_words (i : _ System.I.t) : _ O.t =
  let devices_o = ref None in
  let system, _bus =
    System.create ~ram_words i ~devices:(fun bus ->
      let response, o = System.Qemu_devices.create ~clock:i.clock bus in
      devices_o := Some o;
      response)
  in
  { O.system; devices = Option.value_exn !devices_o }
;;
