/* audio-chiptune.c -- the chiptune generator, as a source of frames

   See audio-chiptune.h.  The tones are those of the generator in
   pulseaudio.c: an envelope of attack, decay, sustain and release for
   both the level and the frequency, and a square or half-sine wave with
   a duty cycle, or noise.  */

#include "audio-chiptune.h"
#include "audio-engine.h"

#include <math.h>
#include <pthread.h>
#include <stdatomic.h>
#include <stdlib.h>
#include <string.h>

struct ae_tune {
  pthread_mutex_t lock;
  ae_note *notes;               /* in order of start */
  int64_t n, size;
  int64_t commit;
  int64_t end;                  /* -1 if not ended */
  _Atomic int refs;             /* the feeder drops its references */
};

ae_tune *
ae_tune_new (void)
{
  ae_tune *t = calloc (1, sizeof *t);
  if (!t)
    return NULL;
  pthread_mutex_init (&t->lock, NULL);
  t->end = -1;
  atomic_init (&t->refs, 1);
  return t;
}

void
ae_tune_ref (ae_tune *t)
{
  atomic_fetch_add (&t->refs, 1);
}

void
ae_tune_unref (ae_tune *t)
{
  if (t && atomic_fetch_sub (&t->refs, 1) == 1)
    {
      pthread_mutex_destroy (&t->lock);
      free (t->notes);
      free (t);
    }
}

int
ae_tune_add (ae_tune *t, const ae_note *note)
{
  int ok = 0;
  if (note->voice < 0 || note->voice >= AE_TUNE_VOICES)
    return 0;
  pthread_mutex_lock (&t->lock);
  if (note->start >= t->commit && (t->end < 0 || note->start < t->end))
    {
      if (t->n == t->size)
        {
          int64_t size = t->size ? 2 * t->size : 64;
          ae_note *n = realloc (t->notes, sizeof (ae_note) * size);
          if (!n)
            goto done;
          t->notes = n;
          t->size = size;
        }
      /* After any note that starts at the same frame or earlier.  The
         reader has passed only notes before the commit point, so none
         that it has passed moves.  */
      {
        int64_t i = t->n;
        while (i > 0 && t->notes[i - 1].start > note->start)
          i--;
        memmove (t->notes + i + 1, t->notes + i, sizeof (ae_note) * (t->n - i));
        t->notes[i] = *note;
        t->n++;
      }
      ok = 1;
    }
 done:
  pthread_mutex_unlock (&t->lock);
  return ok;
}

void
ae_tune_commit (ae_tune *t, int64_t frame)
{
  pthread_mutex_lock (&t->lock);
  if (t->end < 0 && frame > t->commit)
    t->commit = frame;
  pthread_mutex_unlock (&t->lock);
}

void
ae_tune_end (ae_tune *t, int64_t frame)
{
  pthread_mutex_lock (&t->lock);
  if (t->end < 0)
    {
      if (frame < t->commit)
        frame = t->commit;
      t->end = t->commit = frame;
    }
  pthread_mutex_unlock (&t->lock);
}

int64_t
ae_tune_commit_point (ae_tune *t)
{
  int64_t c;
  pthread_mutex_lock (&t->lock);
  c = t->commit;
  pthread_mutex_unlock (&t->lock);
  return c;
}

int64_t
ae_tune_length (ae_tune *t)
{
  int64_t e;
  pthread_mutex_lock (&t->lock);
  e = t->end;
  pthread_mutex_unlock (&t->lock);
  return e;
}

/****************************************************************/
/* Voices */

static int64_t
note_frames (const ae_note *n)
{
  return (int64_t) ceil ((n->attack + n->decay + n->sustain + n->release) * AE_RATE);
}

static uint32_t
next_random (ae_tune_voice *v)
{
  /* xorshift32: the same noise each time the note is rendered.  */
  uint32_t x = v->rng;
  x ^= x << 13;
  x ^= x >> 17;
  x ^= x << 5;
  return v->rng = x;
}

static void
voice_start (ae_tune_voice *v, const ae_note *n)
{
  memset (v, 0, sizeof *v);
  v->note = *n;
  v->active = 1;
  v->first = 1;
  v->rng = (uint32_t) (n->start * 2654435761u) ^ (uint32_t) (n->voice * 40503u + 1u);
  if (v->rng == 0)
    v->rng = 1;
}

/* A period longer than this, in seconds, is not waited for to follow
   the envelope, which is followed every AE_TUNE_EVAL seconds instead.  */
#define AE_TUNE_LONG_PERIOD (1.0 / 20)
#define AE_TUNE_EVAL 0.001

/* The level and frequency of note N at T seconds into it.  */
static void
envelope (const ae_note *n, double t, double *amp, double *freq)
{
  double a = n->attack, d = n->decay, s = n->sustain, r = n->release;
  if (t < a)
    {
      *amp = n->a_attack * t / a;
      *freq = n->f_initial + (n->f_attack - n->f_initial) * t / a;
    }
  else if (t < a + d)
    {
      *amp = n->a_attack + (n->a_sustain - n->a_attack) * (t - a) / d;
      *freq = n->f_attack + (n->f_sustain - n->f_attack) * (t - a) / d;
    }
  else if (t < a + d + s)
    {
      *amp = n->a_sustain;
      *freq = n->f_sustain;
    }
  else if (t < a + d + s + r)
    {
      *amp = n->a_sustain - n->a_sustain * (t - a - d - s) / r;
      *freq = n->f_sustain + (n->f_release - n->f_sustain) * (t - a - d - s) / r;
    }
  else
    {
      *amp = 0.0;
      *freq = n->f_release;
    }
}

static float
voice_next (ae_tune_voice *v)
{
  const ae_note *n = &v->note;
  double t, dt, high;
  float x;

  if (!v->active)
    return 0.0f;
  if (v->k >= note_frames (n))
    {
      v->active = 0;
      return 0.0f;
    }
  t = (double) v->k / AE_RATE;
  v->k++;
  /* The level and frequency change only at the start of a period, so
     that the wave has no steps within one...  */
  if (v->first || t - v->t_start >= v->period)
    {
      double amp, freq;
      if (v->first)
        v->first = 0;
      else
        v->t_start += v->period * floor ((t - v->t_start) / v->period);
      v->t_eval = t;
      envelope (n, t, &amp, &freq);
      if (freq > AE_RATE / 2)
        freq = AE_RATE / 2;
      v->period = freq > 0 ? 1.0 / freq : INFINITY;
      if (n->noise)
        {
          v->level_a = (float) ((next_random (v) & 0x10000) ? amp : -amp);
          v->level_b = (float) ((next_random (v) & 0x10000) ? amp : -amp);
        }
      else
        {
          v->level_a = (float) amp;
          v->level_b = (float) -amp;
        }
    }
  /* ...except a period too long to wait for, as at a frequency of 0,
     whose next might never come: then they follow the envelope every
     AE_TUNE_EVAL seconds, in the same phase of the wave.  */
  else if (v->period > AE_TUNE_LONG_PERIOD && t - v->t_eval >= AE_TUNE_EVAL)
    {
      double amp, freq, phase = 0;
      if (isfinite (v->period))
        phase = (t - v->t_start) / v->period;
      v->t_eval = t;
      envelope (n, t, &amp, &freq);
      if (freq > AE_RATE / 2)
        freq = AE_RATE / 2;
      v->period = freq > 0 ? 1.0 / freq : INFINITY;
      v->t_start = isfinite (v->period) ? t - phase * v->period : t;
      v->level_a = (float) copysign (amp, v->level_a);
      v->level_b = (float) copysign (amp, v->level_b);
    }
  dt = t - v->t_start;
  high = v->period * n->duty;
  if (dt < high)
    x = n->wave == AE_WAVE_SINE
      ? v->level_a * (float) sin (M_PI * dt / high)
      : v->level_a;
  else
    x = n->wave == AE_WAVE_SINE
      ? v->level_b * (float) sin (M_PI * (dt - high) / (v->period - high))
      : v->level_b;
  return x * AE_TUNE_GAIN;
}

/****************************************************************/
/* Reading */

/* Start the notes of R's tune that have started by START, the last on
   each voice, and render them up to START, so that they go on as they
   would have.  START must be committed, so that no note can be added
   among those started.  The tune is locked.  */
static void
reader_seek (ae_tune_reader *r, int64_t start)
{
  ae_tune *t = r->tune;
  while (r->next < t->n && t->notes[r->next].start < start)
    {
      voice_start (&r->v[t->notes[r->next].voice], &t->notes[r->next]);
      r->next++;
    }
  for (int i = 0; i < AE_TUNE_VOICES; i++)
    if (r->v[i].active)
      {
        int64_t skip = start - r->v[i].note.start;
        if (skip >= note_frames (&r->v[i].note))
          r->v[i].active = 0;
        else
          while (skip-- > 0)
            voice_next (&r->v[i]);
      }
}

void
ae_tune_reader_open (ae_tune_reader *r, ae_tune *t, int64_t start)
{
  memset (r, 0, sizeof *r);
  ae_tune_ref (t);
  r->tune = t;
  r->pos = start;
  r->seek = -1;
  pthread_mutex_lock (&t->lock);
  /* Notes may still be added before a START past the commit point: the
     seek waits until START is committed (ae_tune_read).  */
  if (start <= t->commit)
    reader_seek (r, start);
  else
    r->seek = start;
  pthread_mutex_unlock (&t->lock);
}

void
ae_tune_reader_close (ae_tune_reader *r)
{
  ae_tune_unref (r->tune);
  r->tune = NULL;
}

long
ae_tune_read (ae_tune_reader *r, float *out, long max)
{
  ae_tune *t = r->tune;
  int64_t limit;
  long done = 0;

  pthread_mutex_lock (&t->lock);
  if (r->seek >= 0 && r->seek <= t->commit)
    {
      reader_seek (r, r->seek);
      r->seek = -1;
    }
  limit = r->pos + max;
  if (limit > t->commit)
    limit = t->commit;
  if (limit <= r->pos)
    {
      long ret = (t->end >= 0 && r->pos >= t->end) ? 0 : -1;
      pthread_mutex_unlock (&t->lock);
      return ret;
    }
  while (r->pos < limit)
    {
      int64_t until = limit;
      while (r->next < t->n && t->notes[r->next].start <= r->pos)
        {
          voice_start (&r->v[t->notes[r->next].voice], &t->notes[r->next]);
          r->next++;
        }
      if (r->next < t->n && t->notes[r->next].start < until)
        until = t->notes[r->next].start;
      for (; r->pos < until; r->pos++, done++)
        {
          float x = 0.0f;
          for (int i = 0; i < AE_TUNE_VOICES; i++)
            x += voice_next (&r->v[i]);
          out[2 * done] = out[2 * done + 1] = x;
        }
    }
  pthread_mutex_unlock (&t->lock);
  return done;
}
