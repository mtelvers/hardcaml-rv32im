/* Loads and stores of every width and signedness, at every alignment they
   allow. */
#include "rt.h"
static unsigned char buf[64];
int main(void) {
  for (int i = 0; i < 64; i++) buf[i] = (unsigned char)(i * 37 + 200);
  unsigned sum = 0;
  for (int i = 0; i < 60; i++) {
    sum = sum * 3 + ((signed char *)buf)[i];
    sum = sum * 3 + buf[i];
    if (i % 2 == 0) { sum = sum * 3 + *(short *)(buf + i); sum = sum * 3 + *(unsigned short *)(buf + i); }
    if (i % 4 == 0) sum = sum * 3 + *(unsigned *)(buf + i);
  }
  puthex(sum);
  for (int i = 0; i < 16; i++) ((short *)buf)[i] = (short)(i * -1234);
  for (int i = 0; i < 8; i++) ((unsigned *)buf)[8 + i] ^= 0xa5a5a5a5u * i;
  for (int i = 0; i < 64; i++) buf[i] += i;
  sum = 0;
  for (int i = 0; i < 16; i++) sum = sum * 7 + ((unsigned *)buf)[i];
  puthex(sum);
  puts_("\n");
  return 0;
}
