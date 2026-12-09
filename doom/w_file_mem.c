/* In place of doomgeneric's w_file_stdc.c: the WAD is already in memory
   (see platform.c), so it's "mapped" and Doom reads lumps where they are
   instead of copying them into its zone. */

#include <string.h>

#include "w_file.h"
#include "z_zone.h"

extern const unsigned char *rv_wad;
unsigned int rv_wad_length(void);

static wad_file_class_t mem_wad_file_class;

static wad_file_t *mem_OpenFile(char *path) {
  size_t n = strlen(path);
  if (n < 4 || strcasecmp(path + n - 4, ".wad") != 0 || rv_wad_length() == 0) return NULL;
  wad_file_t *f = Z_Malloc(sizeof(wad_file_t), PU_STATIC, 0);
  f->file_class = &mem_wad_file_class;
  f->mapped = (byte *)rv_wad;
  f->length = rv_wad_length();
  return f;
}

static void mem_CloseFile(wad_file_t *wad) { Z_Free(wad); }

static size_t mem_Read(wad_file_t *wad, unsigned int offset, void *buffer, size_t len) {
  if (offset >= wad->length) return 0;
  if (len > wad->length - offset) len = wad->length - offset;
  memcpy(buffer, wad->mapped + offset, len);
  return len;
}

static wad_file_class_t mem_wad_file_class = {mem_OpenFile, mem_CloseFile, mem_Read};

/* The name w_file.c looks for. */
wad_file_class_t stdc_wad_file = {mem_OpenFile, mem_CloseFile, mem_Read};
