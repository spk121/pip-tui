/* audio-chiptune.h -- the chiptune generator, as a source of frames

   A tune is a list of notes on AE_TUNE_VOICES voices, timed in frames
   from the tune's start.  Each voice plays one note at a time: a note
   cuts off the one before on its voice.

   A tune is written by one thread, Guile's, and read by the feeder.
   The writer promises, by moving the commit point, that every note
   before it has been added; the reader never renders past it, so a
   note is never missed because the reader had passed its time.  A
   tune with an end is complete: its commit point is its end.

   Rendering is deterministic, noise included, so a tune can start at
   any frame and sound as if it had played from the start.  */

#ifndef PIP_AUDIO_CHIPTUNE_H
#define PIP_AUDIO_CHIPTUNE_H

#include <stdint.h>

#define AE_TUNE_VOICES 8

/* Each voice's output is scaled by this, so that four voices at full
   level reach full scale.  */
#define AE_TUNE_GAIN 0.25f

typedef enum { AE_WAVE_SQUARE, AE_WAVE_SINE } ae_wave;

typedef struct {
  int voice;
  int64_t start;                /* frame */
  /* Attack, decay, sustain and release, in seconds.  */
  double attack, decay, sustain, release;
  /* The frequency at the start, and at the ends of the attack, the
     decay and the release, in Hz.  */
  double f_initial, f_attack, f_sustain, f_release;
  /* The level at the end of the attack, and through the sustain, from
     0 to 1.  */
  double a_attack, a_sustain;
  double duty;                  /* the share of a period that is high */
  ae_wave wave;
  int noise;                    /* a random sign each period */
} ae_note;

#ifndef AE_TUNE_TYPEDEF
#define AE_TUNE_TYPEDEF
typedef struct ae_tune ae_tune;
#endif

ae_tune *ae_tune_new (void);
void ae_tune_ref (ae_tune *t);
void ae_tune_unref (ae_tune *t);

/* Add NOTE.  Return 0 if it starts before the commit point, or after
   the end, or its voice is out of range.  */
int ae_tune_add (ae_tune *t, const ae_note *note);
/* Promise that every note before FRAME has been added.  The commit
   point never moves back.  */
void ae_tune_commit (ae_tune *t, int64_t frame);
/* End the tune at FRAME, committing it.  */
void ae_tune_end (ae_tune *t, int64_t frame);
int64_t ae_tune_commit_point (ae_tune *t);
/* The frame at which the tune ends, or -1 if it is not ended.  */
int64_t ae_tune_length (ae_tune *t);

/* Reading a tune, in stereo at AE_RATE.  */
typedef struct {
  ae_note note;
  int active;
  int64_t k;                    /* frames since the note started */
  double t_start, period;
  double t_eval;                /* when the envelope was last followed */
  float level_a, level_b;
  int first;
  uint32_t rng;
} ae_tune_voice;

typedef struct {
  ae_tune *tune;                /* referenced */
  int64_t pos;
  int64_t next;                 /* the index of the next note to start */
  int64_t seek;                 /* a start not yet committed, or -1 */
  ae_tune_voice v[AE_TUNE_VOICES];
} ae_tune_reader;

/* Start reading T at frame START.  */
void ae_tune_reader_open (ae_tune_reader *r, ae_tune *t, int64_t start);
void ae_tune_reader_close (ae_tune_reader *r);
/* Render up to MAX frames into OUT.  Return how many, 0 at the end of
   the tune, or -1 if the reader has reached the commit point and must
   wait for more notes.  */
long ae_tune_read (ae_tune_reader *r, float *out, long max);

#endif
