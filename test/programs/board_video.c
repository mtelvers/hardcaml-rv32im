/* For the board simulation: set a palette, draw (x ^ y) & 255 at every
   pixel (the top half a byte at a time, the bottom half a word at a time),
   then wait two frames by the frame counter. */
#include "rt.h"
#define VIDEO 0x40000000u
#define FB ((volatile unsigned char *)VIDEO)
#define FB32 ((volatile unsigned *)VIDEO)
#define PALETTE ((volatile unsigned *)(VIDEO + 0x10000))
#define FRAME (*(volatile unsigned *)(VIDEO + 0x20000))
int main(void) {
  for (unsigned i = 0; i < 256; i++)
    PALETTE[i] = (i << 16) | ((255 - i) << 8) | ((i * 4) & 255);
  for (unsigned y = 0; y < 100; y++)
    for (unsigned x = 0; x < 320; x++) FB[y * 320 + x] = (x ^ y) & 255;
  for (unsigned y = 100; y < 200; y++)
    for (unsigned x = 0; x < 320; x += 4) {
      unsigned w = 0;
      for (unsigned k = 0; k < 4; k++) w |= ((((x + k) ^ y) & 255)) << (8 * k);
      FB32[(y * 320 + x) / 4] = w;
    }
  unsigned f = FRAME;
  while (FRAME < f + 2) {}
  puts_("drawn\n");
  return 0;
}
