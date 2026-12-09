/* What picolibc needs from the platform: stdout through QEMU virt's UART,
   and _exit through its test device (0 becomes 0x5555, pass). */
#include <stdio.h>
#include <stdlib.h>

#define UART ((volatile unsigned char *)0x10000000)
#define TEST ((volatile unsigned *)0x100000)

static int uart_putc(char c, FILE *file) {
  (void)file;
  while (!(UART[5] & 0x20)) {} /* room, as for a 16550 */
  UART[0] = (unsigned char)c;
  return (unsigned char)c;
}

static FILE uart = FDEV_SETUP_STREAM(uart_putc, NULL, NULL, _FDEV_SETUP_WRITE);
FILE *const stdout = &uart;
FILE *const stderr = &uart;

void _exit(int status) {
  *TEST = status == 0 ? 0x5555 : ((unsigned)status << 16) | 0x3333;
  for (;;) {}
}
