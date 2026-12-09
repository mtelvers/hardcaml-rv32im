#include "rt.h"
#define UART ((volatile unsigned char *)0x10000000)
void putch(char c) { *UART = c; }
void puts_(const char *s) { while (*s) putch(*s++); }
void puthex(unsigned v) {
  for (int i = 28; i >= 0; i -= 4) putch("0123456789abcdef"[(v >> i) & 15]);
  putch(' ');
}
void *memcpy(void *d, const void *s, unsigned n) {
  char *dd = d; const char *ss = s;
  while (n--) *dd++ = *ss++;
  return d;
}
void *memset(void *d, int c, unsigned n) {
  char *dd = d;
  while (n--) *dd++ = c;
  return d;
}
