/* Every ALU and M-extension operation over awkward values. The operands go
   through volatile so the compiler can't fold them. */
#include "rt.h"
static volatile int vals[] = { 0, 1, -1, 2, -2, 7, -7, 31, 32, 0x7fffffff,
                               (int)0x80000000, 0x12345678, (int)0xdeadbeef, 0x0000ffff };
#define N (int)(sizeof vals / sizeof vals[0])

static unsigned mulh(int a, int b) { int r; asm("mulh %0,%1,%2" : "=r"(r) : "r"(a), "r"(b)); return r; }
static unsigned mulhu(int a, int b) { int r; asm("mulhu %0,%1,%2" : "=r"(r) : "r"(a), "r"(b)); return r; }
static unsigned mulhsu(int a, int b) { int r; asm("mulhsu %0,%1,%2" : "=r"(r) : "r"(a), "r"(b)); return r; }
static unsigned divs(int a, int b) { int r; asm("div %0,%1,%2" : "=r"(r) : "r"(a), "r"(b)); return r; }
static unsigned divu(int a, int b) { int r; asm("divu %0,%1,%2" : "=r"(r) : "r"(a), "r"(b)); return r; }
static unsigned rems(int a, int b) { int r; asm("rem %0,%1,%2" : "=r"(r) : "r"(a), "r"(b)); return r; }
static unsigned remu(int a, int b) { int r; asm("remu %0,%1,%2" : "=r"(r) : "r"(a), "r"(b)); return r; }

int main(void) {
  unsigned sum = 0;
  for (int i = 0; i < N; i++)
    for (int j = 0; j < N; j++) {
      int a = vals[i], b = vals[j];
      unsigned r[] = {
        a + b, a - b, a & b, a | b, a ^ b, a << (b & 31), (unsigned)a >> (b & 31), a >> (b & 31),
        a < b, (unsigned)a < (unsigned)b, (unsigned)(a * b),
        mulh(a, b), mulhu(a, b), mulhsu(a, b), divs(a, b), divu(a, b), rems(a, b), remu(a, b),
        a + 5, a ^ 0x555, a < 3, (unsigned)a < 3u, a << 3, a >> 3, (unsigned)a >> 31
      };
      for (unsigned k = 0; k < sizeof r / sizeof r[0]; k++) sum = sum * 31 + r[k];
      if (j == 0) puthex(sum);
    }
  puts_("\n");
  return 0;
}
