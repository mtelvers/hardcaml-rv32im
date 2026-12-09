/* Print the keyboard's scan codes, one key event per line, until Esc is
   released (0xF0 0x76). */
#include "rt.h"
#define KEYBOARD (*(volatile unsigned *)0x40030000)
static void hex2(unsigned v) {
  const char *d = "0123456789abcdef";
  putch(d[(v >> 4) & 15]);
  putch(d[v & 15]);
}
int main(void) {
  puts_("press keys; Esc to finish\n");
  unsigned previous = 0;
  for (;;) {
    unsigned k = KEYBOARD;
    if (!(k & 0x100)) continue;
    unsigned code = k & 0xFF;
    hex2(code);
    if (code == 0xF0 || code == 0xE0) { putch(' '); }
    else putch('\n');
    if (previous == 0xF0 && code == 0x76) return 0;
    previous = code;
  }
}
