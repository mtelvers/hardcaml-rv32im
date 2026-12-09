/* doomgeneric on the RISC-V board, or on qemu-system-riscv32 -M virt (built
   with -DRV_QEMU).

   Memory (the same on both):
     0x80000000  code and read-only data
     0x80200000  data, heap and stack
     0x86FFF000  the command line (if the 4 bytes there are "ARGS", the
                 words after them, NUL-separated, ending with an empty one)
     0x87000000  the WAD, as loaded by whoever started us

   Devices: the UART (stdout) and test device (exit) as QEMU's virt has
   them, CLINT's mtime at 10 MHz; on the board also the framebuffer, the
   palette and the PS/2 keyboard (see src/board.ml).

   Options, besides Doom's own:
     -rvshot N   print frame N to stdout (see doom/frame.py)
     -rvexit N   exit after frame N */

#include <errno.h>
#include <fcntl.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/types.h>
#include <sys/stat.h>
#include <unistd.h>

#include "doomgeneric.h"
#include "doomkeys.h"
#include "i_video.h"
#include "m_argv.h"

#define UART ((volatile uint8_t *)0x10000000)
#define TEST (*(volatile uint32_t *)0x00100000)
#define MTIME_LO (*(volatile uint32_t *)0x0200BFF8)
#define MTIME_HI (*(volatile uint32_t *)0x0200BFFC)
#define FRAMEBUFFER ((uint8_t *)0x40000000)
#define PALETTE ((volatile uint32_t *)0x40010000)
#define KEYBOARD (*(volatile uint32_t *)0x40030000)
#define ARGS ((const char *)0x86FFF000)
#define WAD ((const uint8_t *)0x87000000)

/* --- stdout, exit ------------------------------------------------------ */

static int uart_putc(char c, FILE *file) {
  (void)file;
  while (!(UART[5] & 0x20)) {} /* room, as for a 16550 */
  UART[0] = (uint8_t)c;
  return (uint8_t)c;
}
static FILE uart = FDEV_SETUP_STREAM(uart_putc, NULL, NULL, _FDEV_SETUP_WRITE);
FILE *const stdout = &uart;
FILE *const stderr = &uart;

void _exit(int status) {
  TEST = status == 0 ? 0x5555 : ((unsigned)status << 16) | 0x3333;
  for (;;) {
  }
}

/* --- files: just the WAD, read-only ------------------------------------- */

static uint32_t le32(const uint8_t *p) {
  return p[0] | (p[1] << 8) | (p[2] << 16) | ((uint32_t)p[3] << 24);
}

/* The WAD's length (from its directory), or 0 if there isn't one. */
uint32_t rv_wad_length(void) {
  if (memcmp(WAD, "IWAD", 4) != 0 && memcmp(WAD, "PWAD", 4) != 0) return 0;
  uint32_t lumps = le32(WAD + 4), directory = le32(WAD + 8);
  uint32_t end = directory + 16 * lumps;
  for (uint32_t n = 0; n < lumps; n++) {
    const uint8_t *entry = WAD + directory + 16 * n;
    uint32_t e = le32(entry) + le32(entry + 4);
    if (e > end) end = e;
  }
  return end;
}

const uint8_t *rv_wad = WAD;

static int is_wad(const char *path) {
  size_t n = strlen(path);
  return n >= 4 && strcasecmp(path + n - 4, ".wad") == 0 && rv_wad_length() != 0;
}

#define WAD_FD 3
static uint32_t wad_position;

int open(const char *path, int flags, ...) {
  if ((flags & O_ACCMODE) == O_RDONLY && is_wad(path)) {
    wad_position = 0;
    return WAD_FD;
  }
  errno = ENOENT;
  return -1;
}

int close(int fd) { return fd == WAD_FD ? 0 : -1; }

ssize_t read(int fd, void *buf, size_t n) {
  if (fd != WAD_FD) return -1;
  uint32_t length = rv_wad_length();
  if (wad_position >= length) return 0;
  if (n > length - wad_position) n = length - wad_position;
  memcpy(buf, WAD + wad_position, n);
  wad_position += n;
  return n;
}

ssize_t write(int fd, const void *buf, size_t n) {
  if (fd != 1 && fd != 2) return -1;
  for (size_t k = 0; k < n; k++) uart_putc(((const char *)buf)[k], NULL);
  return n;
}

off_t lseek(int fd, off_t offset, int whence) {
  if (fd != WAD_FD) return -1;
  off_t base = whence == SEEK_SET ? 0 : whence == SEEK_CUR ? wad_position : rv_wad_length();
  wad_position = base + offset;
  return wad_position;
}

/* No filesystem to save to: saving games and config fails quietly. */
int mkdir(const char *path, mode_t mode) {
  (void)path;
  (void)mode;
  errno = EROFS;
  return -1;
}
int unlink(const char *path) {
  (void)path;
  errno = EROFS;
  return -1;
}
int rename(const char *from, const char *to) {
  (void)from;
  (void)to;
  errno = EROFS;
  return -1;
}

/* --- time --------------------------------------------------------------- */

static uint64_t mtime(void) {
  uint32_t hi, lo;
  do {
    hi = MTIME_HI;
    lo = MTIME_LO;
  } while (hi != MTIME_HI);
  return ((uint64_t)hi << 32) | lo;
}

uint32_t DG_GetTicksMs(void) { return (uint32_t)(mtime() / 10000); }

void DG_SleepMs(uint32_t ms) {
  uint64_t until = mtime() + (uint64_t)ms * 10000;
  while (mtime() < until) {
  }
}

/* --- video -------------------------------------------------------------- */

static int frames, shot_frame = -1, exit_frame = -1;

static int arg_int(const char *name) {
  int p = M_CheckParmWithArgs((char *)name, 1);
  return p ? atoi(myargv[p + 1]) : -1;
}

void DG_Init(void) {
  shot_frame = arg_int("-rvshot");
  exit_frame = arg_int("-rvexit");
#ifndef RV_QEMU
  /* Doom's 320x200 copied straight to the framebuffer. */
  free(DG_ScreenBuffer);
  DG_ScreenBuffer = (pixel_t *)FRAMEBUFFER;
#endif
}

static void print_frame(void) {
  const char *hex = "0123456789abcdef";
  printf("\n#FRAME %d\n", frames);
  for (int i = 0; i < 256; i++) printf("%02x%02x%02x\n", colors[i].r, colors[i].g, colors[i].b);
  for (int y = 0; y < 200; y++) {
    for (int x = 0; x < 320; x++) {
      uint8_t p = I_VideoBuffer[y * 320 + x];
      putchar(hex[p >> 4]);
      putchar(hex[p & 15]);
    }
    putchar('\n');
  }
  printf("#END\n");
}

void DG_DrawFrame(void) {
  if (palette_changed) {
#ifndef RV_QEMU
    for (int i = 0; i < 256; i++)
      PALETTE[i] = ((uint32_t)colors[i].r << 16) | (colors[i].g << 8) | colors[i].b;
#endif
    palette_changed = false;
  }
  if (frames == shot_frame) print_frame();
  if (frames == exit_frame) exit(0);
  frames++;
}

void DG_SetWindowTitle(const char *title) { (void)title; }

/* --- keyboard: PS/2 scan code set 2 to Doom's keys ---------------------- */

static unsigned char doom_key(int extended, unsigned code) {
  if (extended) switch (code) {
      case 0x75: return KEY_UPARROW;
      case 0x72: return KEY_DOWNARROW;
      case 0x6B: return KEY_LEFTARROW;
      case 0x74: return KEY_RIGHTARROW;
      case 0x14: return KEY_FIRE; /* right ctrl */
      case 0x11: return KEY_RALT; /* right alt */
      case 0x5A: return KEY_ENTER; /* keypad enter */
      case 0x71: return KEY_DEL;
      case 0x70: return KEY_INS;
      case 0x6C: return KEY_HOME;
      case 0x69: return KEY_END;
      case 0x7D: return KEY_PGUP;
      case 0x7A: return KEY_PGDN;
      default: return 0;
    }
  switch (code) {
    case 0x76: return KEY_ESCAPE;
    case 0x5A: return KEY_ENTER;
    case 0x0D: return KEY_TAB;
    case 0x66: return KEY_BACKSPACE;
    case 0x29: return KEY_USE; /* space */
    case 0x14: return KEY_FIRE; /* left ctrl */
    case 0x11: return KEY_RALT; /* left alt: strafe */
    case 0x12: case 0x59: return KEY_RSHIFT; /* run */
    case 0x55: return KEY_EQUALS;
    case 0x4E: return KEY_MINUS;
    case 0x05: return KEY_F1; case 0x06: return KEY_F2; case 0x04: return KEY_F3;
    case 0x0C: return KEY_F4; case 0x03: return KEY_F5; case 0x0B: return KEY_F6;
    case 0x83: return KEY_F7; case 0x0A: return KEY_F8; case 0x01: return KEY_F9;
    case 0x09: return KEY_F10; case 0x78: return KEY_F11; case 0x07: return KEY_F12;
    case 0x41: return ','; case 0x49: return '.'; case 0x4A: return '/';
    case 0x4C: return ';'; case 0x52: return '\''; case 0x54: return '[';
    case 0x5B: return ']'; case 0x5D: return '\\'; case 0x0E: return '`';
    default: break;
  }
  static const struct { unsigned char code, key; } plain[] = {
      {0x1C, 'a'}, {0x32, 'b'}, {0x21, 'c'}, {0x23, 'd'}, {0x24, 'e'}, {0x2B, 'f'},
      {0x34, 'g'}, {0x33, 'h'}, {0x43, 'i'}, {0x3B, 'j'}, {0x42, 'k'}, {0x4B, 'l'},
      {0x3A, 'm'}, {0x31, 'n'}, {0x44, 'o'}, {0x4D, 'p'}, {0x15, 'q'}, {0x2D, 'r'},
      {0x1B, 's'}, {0x2C, 't'}, {0x3C, 'u'}, {0x2A, 'v'}, {0x1D, 'w'}, {0x22, 'x'},
      {0x35, 'y'}, {0x1A, 'z'}, {0x45, '0'}, {0x16, '1'}, {0x1E, '2'}, {0x26, '3'},
      {0x25, '4'}, {0x2E, '5'}, {0x36, '6'}, {0x3D, '7'}, {0x3E, '8'}, {0x46, '9'},
  };
  for (unsigned i = 0; i < sizeof plain / sizeof plain[0]; i++)
    if (plain[i].code == code) return plain[i].key;
  return 0;
}

int DG_GetKey(int *pressed, unsigned char *key) {
#ifdef RV_QEMU
  (void)pressed;
  (void)key;
  return 0;
#else
  static int extended, released;
  for (;;) {
    uint32_t k = KEYBOARD;
    if (!(k & 0x100)) return 0;
    unsigned code = k & 0xFF;
    if (code == 0xE0) { extended = 1; continue; }
    if (code == 0xF0) { released = 1; continue; }
    unsigned char d = doom_key(extended, code);
    int was_released = released;
    extended = released = 0;
    if (d) {
      *pressed = !was_released;
      *key = d;
      return 1;
    }
  }
#endif
}

/* --- main --------------------------------------------------------------- */

int main(void) {
  static char *argv[64];
  int argc = 0;
  argv[argc++] = "doom";
  if (memcmp(ARGS, "ARGS", 4) == 0) {
    for (const char *p = ARGS + 4; *p && argc < 63; p += strlen(p) + 1) argv[argc++] = (char *)p;
  } else {
    argv[argc++] = "-iwad";
    argv[argc++] = "doom1.wad";
  }
  argv[argc] = NULL;
  printf("doomgeneric on RV32IM: WAD of %u bytes\n", (unsigned)rv_wad_length());
  doomgeneric_Create(argc, argv);
  for (;;) doomgeneric_Tick();
}
