/* audio-engine.h -- pip-tui's audio engine, without PulseAudio

   The engine makes the sound of four streams, as PLAN.md's "Audio
   design" describes: music, voice, ambient (two loop slots) and
   effects.  Every stream is 48 kHz, stereo, 32-bit float, with the
   frames interleaved.

   Threads.  The engine is written for three threads, though it can be
   driven from one, as the tests do:

   - The render thread asks for a stream's frames with ae_render.  It
     must not wait on the disk or the network, and it does not.
   - The feeder thread calls ae_feed, which decodes files into the
     music and voice ring buffers.  It may block.
   - The control thread (Guile) calls everything else.

   ae_render and the control functions must be called with one lock
   held, the engine lock; with PulseAudio, it is the threaded main
   loop's lock.  ae_feed takes no engine lock: it shares only the ring
   buffers, which are single-producer single-consumer, and a command
   queue with a lock of its own.  */

#ifndef PIPTUI_AUDIO_ENGINE_H
#define PIPTUI_AUDIO_ENGINE_H

#include <stddef.h>
#include <stdint.h>

#define AE_RATE 48000
#define AE_CHANNELS 2

typedef struct ae_engine ae_engine;
typedef struct ae_sample ae_sample;

typedef enum { AE_MUSIC, AE_VOICE, AE_AMBIENT, AE_EFFECTS, AE_STREAMS } ae_stream;
typedef enum { AE_PLAYER_MUSIC, AE_PLAYER_VOICE, AE_PLAYERS } ae_player_id;

typedef enum {
  AE_EVENT_STARTED,
  AE_EVENT_ENDED
} ae_event_kind;

typedef enum {
  AE_FINISHED,
  AE_STOPPED,
  AE_SKIPPED,
  AE_FAILED
} ae_reason;

typedef struct {
  ae_event_kind kind;
  ae_player_id player;
  int id;
  ae_reason reason;             /* for AE_EVENT_ENDED */
} ae_event;

ae_engine *ae_engine_new (void);
void ae_engine_free (ae_engine *e);

/* Render N frames of stream S into OUT, which holds N * AE_CHANNELS
   floats.  Return how many frames have sound: the music and voice
   streams may have fewer than N, or none, while nothing plays or the
   feeder has not caught up.  The rest of OUT is silence.  Called on
   the render thread.  */
int64_t ae_render (ae_engine *e, ae_stream s, float *out, int64_t n);

/* Do the feeder's work: carry out the players' commands, then decode
   until the ring buffers are full or there is nothing to decode.
   Return nonzero if it did anything.  Called on the feeder thread.  */
int ae_feed (ae_engine *e);

/* Take the oldest event into EV.  Return 0 if there is none.  */
int ae_take_event (ae_engine *e, ae_event *ev);

/* Samples: sounds decoded into memory, at 48 kHz in stereo.  A sample
   is counted: the engine holds a reference while it plays one.  */
ae_sample *ae_sample_load (const char *path, char *err, size_t errlen);
/* Read the length of the sound file PATH, in frames at its own RATE,
   from its header.  Return 0 if it cannot be read or is not known.  */
int ae_file_length (const char *path, int64_t *frames, int *rate);
ae_sample *ae_sample_from_frames (const float *frames, int64_t length);
/* Render the whole of tune T, which must have an end.  */
struct ae_tune;
ae_sample *ae_sample_from_tune (struct ae_tune *t);
void ae_sample_ref (ae_sample *s);
void ae_sample_unref (ae_sample *s);
int64_t ae_sample_length (const ae_sample *s);
const float *ae_sample_frames (const ae_sample *s);

/* Effects.  AT is a frame on the effects stream's clock, or negative
   for as soon as possible.  PAN is from -1, left, to 1, right.  */
#define AE_EFFECT_VOICES 8
void ae_effect_play (ae_engine *e, ae_sample *s, int64_t at, float gain, float pan);
int64_t ae_effects_time (ae_engine *e);

/* Loops.  Lengths of fades and ramps are in frames.  */
#define AE_LOOP_SLOTS 2
void ae_loop_start (ae_engine *e, int slot, ae_sample *s, float gain, int64_t fade);
void ae_loop_stop (ae_engine *e, int slot, int64_t fade);
void ae_loop_volume (ae_engine *e, int slot, float gain, int64_t ramp);
int ae_loop_playing (ae_engine *e, int slot);

/* Music and voice play sources: a sound file, a tune of the chiptune
   generator (audio-chiptune.h), or a command whose standard output is
   raw frames: 32-bit floats in the machine's byte order, at AE_RATE, in
   stereo.  The engine keeps a copy of the path or the command, or a
   reference to the tune.  A command is killed when it is stopped.  START is the frame of the
   source to start at, at 48 kHz.  Each returns the id of what it
   starts, or 0.  */
#ifndef AE_TUNE_TYPEDEF
#define AE_TUNE_TYPEDEF
typedef struct ae_tune ae_tune;
#endif
typedef struct {
  const char *path;             /* if TUNE and ARGV are NULL */
  ae_tune *tune;
  char *const *argv;            /* NULL-terminated */
} ae_source;
int ae_player_play (ae_engine *e, ae_player_id p, const ae_source *src,
                    int64_t start, int64_t fade);
int ae_player_queue (ae_engine *e, ae_player_id p, const ae_source *src, int64_t start);
int ae_player_skip (ae_engine *e, ae_player_id p, int64_t fade);
void ae_player_stop (ae_engine *e, ae_player_id p, int64_t fade);
void ae_player_volume (ae_engine *e, ae_player_id p, float gain, int64_t ramp);
/* Return nonzero, with the id of the source playing and the frame of
   it reached, if one is playing.  */
int ae_player_position (ae_engine *e, ae_player_id p, int *id, int64_t *frame);
/* Return nonzero, with the frame of the source that playing started
   at, if one is playing.  */
int ae_player_first_frame (ae_engine *e, ae_player_id p, int64_t *frame);
/* While a voice plays, the music is lowered to LEVEL, ramping over
   RAMP frames.  */
void ae_voice_duck (ae_engine *e, float level, int64_t ramp);
/* How many times the player's ring ran out in the middle of a source,
   as ae_render was asked for frames.  That counts as an underrun only
   where the caller of ae_render must fill every frame, as in tests.  */
int64_t ae_player_underruns (ae_engine *e, ae_player_id p);
/* Whether a source of the player is being heard.  Render side.  */
int ae_player_audible (ae_engine *e, ae_player_id p);

#endif
