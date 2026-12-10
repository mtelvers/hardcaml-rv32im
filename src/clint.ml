(* The core-local interruptor, at QEMU virt's (and SiFive's) addresses:
   offsets from 0x02000000

   - 0x0000 msip: reads 0, writes ignored (no software interrupts)
   - 0x4000 mtimecmp (low word, then high at 0x4004)
   - 0xBFF8 mtime (low, then high at 0xBFFC), counting up on each [tick]

   both readable and writable. The timer interrupt is pending while
   mtime >= mtimecmp (mtimecmp resets to all ones, so not at first). *)

open! Base
open Hardcaml
open Signal

let base = 0x0200_0000

module O = struct
  type 'a t =
    { rdata : 'a [@bits 32] (* for the read the cycle before *)
    ; mtime : 'a [@bits 64]
    ; mtip : 'a
    }
  [@@deriving hardcaml]
end

(* [we]: a write to the CLINT, at byte offset [woffset]; reads are of
   [roffset]. *)
let create ~clock ~clear ~tick ~we ~woffset ~wdata ~roffset : _ O.t =
  let spec = Reg_spec.create ~clock ~clear () in
  let open Always in
  let mtime = Variable.reg spec ~width:64 in
  let mtimecmp = Variable.reg (Reg_spec.override spec ~clear_to:(ones 64)) ~width:64 in
  let at a = woffset ==:. a in
  let rat a = roffset ==:. a in
  let low v = sel_bottom v 32
  and high v = sel_top v 32 in
  compile
    [ if_
        (we &: at 0xBFF8)
        [ mtime <-- high mtime.value @: wdata ]
        [ if_
            (we &: at 0xBFFC)
            [ mtime <-- wdata @: low mtime.value ]
            [ when_ tick [ mtime <-- mtime.value +:. 1 ] ]
        ]
    ; when_ (we &: at 0x4000) [ mtimecmp <-- high mtimecmp.value @: wdata ]
    ; when_ (we &: at 0x4004) [ mtimecmp <-- wdata @: low mtimecmp.value ]
    ];
  let read =
    priority_select_with_default
      ~default:(zero 32)
      [ { With_valid.valid = rat 0x4000; value = low mtimecmp.value }
      ; { valid = rat 0x4004; value = high mtimecmp.value }
      ; { valid = rat 0xBFF8; value = low mtime.value }
      ; { valid = rat 0xBFFC; value = high mtime.value }
      ]
  in
  { O.rdata = reg (Reg_spec.create ~clock ()) read
  ; mtime = mtime.value
  ; mtip = mtime.value >=: mtimecmp.value
  }
;;
