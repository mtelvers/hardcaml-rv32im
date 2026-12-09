/* For the board simulation: read characters from the UART (waiting on the
   line status register) and echo them in upper case, until a newline. */
#include "rt.h"
#define UART ((volatile unsigned char *)0x10000000)
int main(void) {
  puts_("echo> ");
  for (;;) {
    while (!(UART[5] & 1)) {}
    char c = UART[0];
    putch(c >= 'a' && c <= 'z' ? c - 32 : c);
    if (c == '\n') return 0;
  }
}
