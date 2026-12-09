/* Recursion and the stack: quicksort, then check. */
#include "rt.h"
static int a[200];
static void qs(int *v, int lo, int hi) {
  if (lo >= hi) return;
  int p = v[(lo + hi) / 2], i = lo, j = hi;
  while (i <= j) {
    while (v[i] < p) i++;
    while (v[j] > p) j--;
    if (i <= j) { int t = v[i]; v[i] = v[j]; v[j] = t; i++; j--; }
  }
  qs(v, lo, j); qs(v, i, hi);
}
int main(void) {
  unsigned x = 12345;
  for (int i = 0; i < 200; i++) { x = x * 1103515245 + 12345; a[i] = (int)(x >> 8) % 1000 - 500; }
  qs(a, 0, 199);
  for (int i = 1; i < 200; i++) if (a[i - 1] > a[i]) { puts_("unsorted\n"); return 1; }
  puthex(a[0]); puthex(a[100]); puthex(a[199]); puts_("sorted\n");
  return 0;
}
