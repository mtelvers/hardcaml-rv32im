/* picolibc on the core: printf (with soft-float %f), malloc, strings,
   qsort, setjmp. */
#include <setjmp.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static int cmp(const void *a, const void *b) { return *(const int *)a - *(const int *)b; }
static jmp_buf env;
static void jump(int n) { longjmp(env, n); }

int main(void) {
  printf("hello from picolibc: %d %u %x %s %c %5d|%-5d|%05d\n", -42, 42u, 0xbeefu, "str", 'z', 7, 7, 7);
  printf("long long: %lld %llx\n", -1234567890123LL, 0x123456789abcULL);
  printf("float: %.3f %e %g\n", 3.14159, 12345.678, 0.0001);
  char buf[64];
  int n = snprintf(buf, sizeof buf, "%s-%d", "abc", 123);
  printf("snprintf: %s (%d) strlen %u strcmp %d\n", buf, n, (unsigned)strlen(buf), strcmp(buf, "abc-123"));
  int *v = malloc(100 * sizeof *v);
  unsigned x = 1;
  for (int i = 0; i < 100; i++) { x = x * 1103515245 + 12345; v[i] = (int)(x >> 16) % 1000; }
  qsort(v, 100, sizeof *v, cmp);
  printf("qsort: %d %d %d\n", v[0], v[50], v[99]);
  char *s = malloc(32);
  strcpy(s, "malloc'd ");
  strcat(s, "string");
  printf("%s %s\n", s, strstr(s, "str"));
  free(v);
  free(s);
  int r = setjmp(env);
  if (r == 0) jump(17);
  printf("longjmp returned %d\n", r);
  return 0;
}
