/* Doom's sound effects on the board's audio device (src/audio.ml): eight
   channels mixed in software, each playing a sound straight from the WAD
   in memory, into the device's buffer at 11025 Hz. Music: none (the music
   module plays nothing).

   The device, at 0x40040000: a write queues two 16-bit signed samples (the
   low half first); a read says how many pairs there is room for. */

#include <stdint.h>
#include <stdio.h>
#include <string.h>

#include "doomtype.h"
#include "i_sound.h"
#include "w_wad.h"
#include "z_zone.h"

#define AUDIO (*(volatile uint32_t *)0x40040000)
#define RATE 11025
#define CHANNELS 8
#define BUFFER_PAIRS 1024
/* Keep about 0.1 s queued: enough to cover a slow frame, little enough
   that sounds start promptly. */
#define TARGET_PAIRS 600

typedef struct {
  const uint8_t *data; /* unsigned 8-bit samples */
  uint32_t length; /* samples */
  uint32_t position; /* 16.16 */
  uint32_t step; /* 16.16: the sound's rate / RATE */
  int volume; /* 0-127 */
  int playing;
} channel_t;

static channel_t channels[CHANNELS];

/* Configuration that i_sound.c binds (SDL's resampler, not used here). */
int use_libsamplerate = 0;
float libsamplerate_scale = 0.65f;
static boolean use_prefix;

static boolean Init(boolean use_sfx_prefix) {
  use_prefix = use_sfx_prefix;
  memset(channels, 0, sizeof channels);
  return true;
}

static void Shutdown(void) {}

static int GetSfxLumpNum(sfxinfo_t *sfx) {
  char name[16];
  if (sfx->link != NULL) sfx = sfx->link;
  if (use_prefix)
    snprintf(name, sizeof name, "ds%s", sfx->name);
  else
    snprintf(name, sizeof name, "%s", sfx->name);
  return W_GetNumForName(name);
}

/* Mix one sample from every playing channel. */
static int16_t mix(void) {
  int32_t sum = 0;
  for (int c = 0; c < CHANNELS; c++) {
    channel_t *ch = &channels[c];
    if (!ch->playing) continue;
    uint32_t n = ch->position >> 16;
    if (n >= ch->length) {
      ch->playing = 0;
      continue;
    }
    sum += ((int32_t)ch->data[n] - 128) * ch->volume;
    ch->position += ch->step;
  }
  sum *= 2;
  if (sum > 32767) sum = 32767;
  if (sum < -32768) sum = -32768;
  return (int16_t)sum;
}

static void Update(void) {
#ifndef RV_QEMU
  uint32_t free = AUDIO;
  if (free > BUFFER_PAIRS) return;
  int queued = BUFFER_PAIRS - (int)free;
  for (int n = queued; n < TARGET_PAIRS; n++) {
    uint16_t a = (uint16_t)mix();
    uint16_t b = (uint16_t)mix();
    AUDIO = a | ((uint32_t)b << 16);
  }
#endif
}

static void UpdateSoundParams(int channel, int vol, int sep) {
  (void)sep; /* mono */
  if (channel >= 0 && channel < CHANNELS) channels[channel].volume = vol;
}

/* A DMX sound lump: format (3), rate, sample count (16 bits each, then 32),
   then the samples, with 16 bytes of padding at each end. */
static int StartSound(sfxinfo_t *sfx, int channel, int vol, int sep) {
  (void)sep;
  if (channel < 0 || channel >= CHANNELS) return -1;
  const uint8_t *lump = W_CacheLumpNum(sfx->lumpnum, PU_STATIC);
  int lump_length = W_LumpLength(sfx->lumpnum);
  if (lump_length < 8 || lump[0] != 3 || lump[1] != 0) return -1;
  uint32_t rate = lump[2] | (lump[3] << 8);
  uint32_t length = lump[4] | (lump[5] << 8) | (lump[6] << 16) | ((uint32_t)lump[7] << 24);
  if (length > (uint32_t)lump_length - 8) length = lump_length - 8;
  const uint8_t *data = lump + 8;
  if (length > 32) {
    data += 16;
    length -= 32;
  }
  channel_t *ch = &channels[channel];
  ch->data = data;
  ch->length = length;
  ch->position = 0;
  ch->step = (uint32_t)(((uint64_t)rate << 16) / RATE);
  ch->volume = vol;
  ch->playing = 1;
  return channel;
}

static void StopSound(int channel) {
  if (channel >= 0 && channel < CHANNELS) channels[channel].playing = 0;
}

static boolean SoundIsPlaying(int channel) {
  return channel >= 0 && channel < CHANNELS && channels[channel].playing;
}

static void CacheSounds(sfxinfo_t *sounds, int num_sounds) {
  (void)sounds;
  (void)num_sounds;
}

static snddevice_t devices[] = {SNDDEVICE_SB, SNDDEVICE_PAS, SNDDEVICE_GUS,
                                SNDDEVICE_WAVEBLASTER, SNDDEVICE_SOUNDCANVAS,
                                SNDDEVICE_AWE32};

sound_module_t DG_sound_module = {
    devices, sizeof devices / sizeof devices[0], Init, Shutdown, GetSfxLumpNum, Update,
    UpdateSoundParams, StartSound, StopSound, SoundIsPlaying, CacheSounds,
};

/* No music. */
static boolean MusicInit(void) { return true; }
static void MusicNothing(void) {}
static void MusicVolume(int volume) { (void)volume; }
static void *RegisterSong(void *data, int len) {
  (void)data;
  (void)len;
  return NULL;
}
static void UnRegisterSong(void *handle) { (void)handle; }
static void PlaySong(void *handle, boolean looping) {
  (void)handle;
  (void)looping;
}
static boolean MusicIsPlaying(void) { return false; }

music_module_t DG_music_module = {
    devices, sizeof devices / sizeof devices[0], MusicInit, MusicNothing, MusicVolume,
    MusicNothing, MusicNothing, RegisterSong, UnRegisterSong, PlaySong, MusicNothing,
    MusicIsPlaying, NULL,
};
