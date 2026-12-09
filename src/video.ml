(* A 320x200, 256-colour framebuffer on the VGA port, as VGA's mode 13h:
   each pixel drawn as 2x2, giving 640x400 at 70 Hz (a 25 MHz pixel clock:
   a pixel every [cycles_per_pixel] cycles of the system clock).

   The program sees (offsets from the device's base):
   - 0x00000-0x0F9FF  the framebuffer, a byte per pixel, rows of 320; write
                      only, any width (bytes, halves or words)
   - 0x10000-0x103FF  the palette: entry n at 4n, 0x00RRGGBB (the board
                      has 4 bits per channel, so the top 4 of each count)
   - 0x20000          the frame count (read): goes up at the start of each
                      vertical blank

   The Nexys A7's VGA DAC is 4 bits per channel. *)

open! Base
open Hardcaml
open Signal

let width = 320
let height = 200

(* 640x400 at 70 Hz: the timing VGA used for mode 13h (with a 25.175 MHz
   pixel clock; 25 MHz is within what monitors accept). Horizontal sync is
   negative, vertical positive. *)
let h_visible = 640
let h_sync_start = 656
let h_sync_end = 752
let h_total = 800
let v_visible = 400
let v_sync_start = 412
let v_sync_end = 414
let v_total = 449
let palette_offset = 0x10000
let frame_offset = 0x20000

module Write = struct
  type 'a t =
    { we : 'a
    ; offset : 'a [@bits 18] (* byte offset from the device's base *)
    ; wdata : 'a [@bits 32]
    ; wstrb : 'a [@bits 4]
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { red : 'a [@bits 4]
    ; green : 'a [@bits 4]
    ; blue : 'a [@bits 4]
    ; hsync : 'a
    ; vsync : 'a
    ; frame : 'a [@bits 32]
    ; pixel : 'a (* a visible pixel is on red/green/blue this cycle (for tests) *)
    }
  [@@deriving hardcaml]
end

let create ?(cycles_per_pixel = 2) ~clock ~clear (w : _ Write.t) : _ O.t =
  let spec = Reg_spec.create ~clock ~clear () in
  let free = Reg_spec.create ~clock () in
  let open Always in
  let divider = Variable.reg spec ~width:(Int.ceil_log2 (cycles_per_pixel + 1)) in
  let pixel_enable = divider.value ==:. cycles_per_pixel - 1 in
  let h = Variable.reg spec ~width:10 in
  let v = Variable.reg spec ~width:9 in
  let frame = Variable.reg spec ~width:32 in
  compile
    [ divider <-- mux2 pixel_enable (zero (Signal.width divider.value)) (divider.value +:. 1)
    ; when_
        pixel_enable
        [ if_
            (h.value ==:. h_total - 1)
            [ h <--. 0
            ; if_ (v.value ==:. v_total - 1) [ v <--. 0 ] [ v <-- v.value +:. 1 ]
            ; when_ (v.value ==:. v_visible - 1) [ frame <-- frame.value +:. 1 ]
            ]
            [ h <-- h.value +:. 1 ]
        ]
    ];
  let h = h.value
  and v = v.value in
  (* Stage 0: the pixel's address. *)
  let active = (h <:. h_visible) &: (v <:. v_visible) in
  let x = uresize (srl h 1) 16
  and y = uresize (srl v 1) 16 in
  let address = sll y 8 +: sll y 6 +: x (* y * 320 + x *) in
  let hsync = ~:((h >=:. h_sync_start) &: (h <:. h_sync_end)) in
  let vsync = (v >=:. v_sync_start) &: (v <:. v_sync_end) in
  (* The framebuffer: four byte lanes of words, written by the program and
     read a word at a time for the screen. *)
  let in_framebuffer = w.offset <:. width * height in
  let words = 16 * 1024 in
  let word_index a = sel_bottom (srl a 2) (Int.ceil_log2 words) in
  let lanes =
    List.init 4 ~f:(fun n ->
      (Ram.create
         ~name:(Printf.sprintf "framebuffer%d" n)
         ~attributes:[ Rtl_attribute.Vivado.Ram_style.block ]
         ~collision_mode:Read_before_write
         ~size:words
         ~write_ports:
           [| { write_clock = clock
              ; write_address = word_index w.offset
              ; write_enable = w.we &: in_framebuffer &: w.wstrb.:(n)
              ; write_data = w.wdata.:[(8 * n) + 7, 8 * n]
              }
           |]
         ~read_ports:
           [| { read_clock = clock; read_address = word_index address; read_enable = vdd } |]
         ()).(0))
  in
  (* Stage 1: the pixel's colour index, then its colour. *)
  let delay = reg free in
  let index = mux (delay (sel_bottom address 2)) lanes in
  let palette_we = w.we &: (sel_top w.offset 8 ==:. palette_offset lsr 10) in
  let rgb = w.wdata in
  let palette =
    multiport_memory
      256
      ~name:"palette"
      ~attributes:[ Rtl_attribute.Vivado.Ram_style.distributed ]
      ~write_ports:
        [| { write_clock = clock
           ; write_address = w.offset.:[9, 2]
           ; write_enable = palette_we
           ; write_data = concat_msb [ rgb.:[23, 20]; rgb.:[15, 12]; rgb.:[7, 4] ]
           }
        |]
      ~read_addresses:[| index |]
  in
  (* Stage 2: out, blank outside the picture. *)
  let active1 = delay active in
  let colour = delay (mux2 active1 palette.(0) (zero 12)) in
  { O.red = colour.:[11, 8]
  ; green = colour.:[7, 4]
  ; blue = colour.:[3, 0]
  ; hsync = delay (delay hsync)
  ; vsync = delay (delay vsync)
  ; frame = frame.value
  ; pixel = delay (delay (active &: pixel_enable))
  }
;;
