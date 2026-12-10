/* audio-engine.c -- pip-tui's audio engine, without PulseAudio

   See audio-engine.h for the threads and the lock.  */

#define _GNU_SOURCE             /* pipe2 */
#include "audio-engine.h"
#include "audio-chiptune.h"

#include <errno.h>
#include <fcntl.h>
#include <math.h>
#include <pthread.h>
#include <signal.h>
#include <spawn.h>
#include <sys/wait.h>
#include <unistd.h>
#include <samplerate.h>
#include <sndfile.h>
#include <stdatomic.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* The length of the fade that a cut is given when none is asked for,
   so that it does not click: 5 ms.  */
#define AE_MIN_FADE (AE_RATE / 200)

/* The music and voice ring buffers hold 4 seconds.  */
#define AE_RING_FRAMES (4 * AE_RATE)
#define AE_MARKERS 64
#define AE_COMMANDS 16
#define AE_EVENTS 256
/* Effects voices, counting those fading out after being stolen.  */
#define AE_EFFECT_SLOTS (2 * AE_EFFECT_VOICES)
/* Frames decoded at a time.  */
#define AE_CHUNK 4096

static int64_t
min64 (int64_t a, int64_t b)
{
  return a < b ? a : b;
}

static int64_t
max64 (int64_t a, int64_t b)
{
  return a > b ? a : b;
}

/****************************************************************/
/* Ramps: a gain that moves in a straight line to a target.  */

typedef struct {
  float value;
  float target;
  float step;
  int64_t left;
} ae_ramp;

static void
ramp_init (ae_ramp *r, float value)
{
  r->value = r->target = value;
  r->step = 0.0f;
  r->left = 0;
}

static void
ramp_to (ae_ramp *r, float target, int64_t frames)
{
  r->target = target;
  if (frames <= 0)
    {
      r->value = target;
      r->left = 0;
    }
  else
    {
      r->step = (target - r->value) / (float) frames;
      r->left = frames;
    }
}

/* The gain for the next frame.  */
static float
ramp_next (ae_ramp *r)
{
  if (r->left > 0)
    {
      r->left--;
      r->value = r->left ? r->value + r->step : r->target;
    }
  return r->value;
}

static int
ramp_done_at (const ae_ramp *r, float value)
{
  return r->left == 0 && r->value == value;
}

/****************************************************************/
/* Decoding: any file libsndfile reads, as 48 kHz stereo.  */

typedef struct {
  int is_tune;
  ae_tune_reader tune;
  int is_command;
  pid_t pid;
  int fd;                       /* the read end of the child's stdout */
  unsigned char part[AE_CHANNELS * sizeof (float)]; /* a partial frame */
  int npart;
  int64_t skip;                 /* frames still to throw away */
  SNDFILE *sf;
  int channels;
  SRC_STATE *src;               /* NULL if the file is at 48 kHz */
  double ratio;
  int eof;
  float *raw;                   /* AE_CHUNK frames of the file's channels */
  float *mix;                   /* of more than 2 channels, the share of
                                   each in the left and the right */
  float in[AE_CHUNK * AE_CHANNELS]; /* stereo frames not yet resampled */
  long in_frames;
  long in_used;
} ae_decoder;

/* The left and right of RAW, FRAMES frames of CHANNELS channels, into
   OUT.  More than 2 channels are mixed down with MIX.  */
static void
to_stereo (const float *raw, int channels, const float *mix, float *out,
           long frames)
{
  for (long i = 0; i < frames; i++)
    {
      const float *f = raw + i * channels;
      if (channels <= 2)
        {
          out[2 * i] = f[0];
          out[2 * i + 1] = channels > 1 ? f[1] : f[0];
        }
      else
        {
          float l = 0, r = 0;
          for (int c = 0; c < channels; c++)
            {
              l += mix[2 * c] * f[c];
              r += mix[2 * c + 1] * f[c];
            }
          out[2 * i] = l;
          out[2 * i + 1] = r;
        }
    }
}

/* The shares in MIX of each of the CHANNELS (more than 2) of SF in the
   left and the right: by the file's channel map if it has one, else
   the first on the left, the second on the right and the rest on both,
   as a centre is, at 1/sqrt 2, as a standard downmix has them.  */
static void
mix_down (SNDFILE *sf, int channels, float *mix)
{
  int *map = malloc (sizeof (int) * channels);
  int have_map = map
    && sf_command (sf, SFC_GET_CHANNEL_MAP_INFO, map,
                   (int) (sizeof (int) * channels)) == SF_TRUE;
  for (int c = 0; c < channels; c++)
    {
      float l = (float) M_SQRT1_2, r = (float) M_SQRT1_2;
      if (have_map)
        switch (map[c])
          {
          case SF_CHANNEL_MAP_LEFT:
          case SF_CHANNEL_MAP_FRONT_LEFT:
          case SF_CHANNEL_MAP_REAR_LEFT:
          case SF_CHANNEL_MAP_SIDE_LEFT:
          case SF_CHANNEL_MAP_FRONT_LEFT_OF_CENTER:
          case SF_CHANNEL_MAP_TOP_FRONT_LEFT:
          case SF_CHANNEL_MAP_TOP_REAR_LEFT:
            l = 1, r = 0;
            break;
          case SF_CHANNEL_MAP_RIGHT:
          case SF_CHANNEL_MAP_FRONT_RIGHT:
          case SF_CHANNEL_MAP_REAR_RIGHT:
          case SF_CHANNEL_MAP_SIDE_RIGHT:
          case SF_CHANNEL_MAP_FRONT_RIGHT_OF_CENTER:
          case SF_CHANNEL_MAP_TOP_FRONT_RIGHT:
          case SF_CHANNEL_MAP_TOP_REAR_RIGHT:
            l = 0, r = 1;
            break;
          case SF_CHANNEL_MAP_LFE:
            l = 0, r = 0;
            break;
          default:
            break;
          }
      else if (c < 2)
        l = c == 0, r = c == 1;
      mix[2 * c] = l;
      mix[2 * c + 1] = r;
    }
  free (map);
}

static void
dec_close (ae_decoder *d)
{
  if (d->is_tune)
    {
      ae_tune_reader_close (&d->tune);
      d->is_tune = 0;
      return;
    }
  if (d->is_command)
    {
      close (d->fd);
      kill (d->pid, SIGKILL);
      while (waitpid (d->pid, NULL, 0) < 0 && errno == EINTR)
        ;
      d->is_command = 0;
      return;
    }
  if (d->sf)
    sf_close (d->sf);
  if (d->src)
    src_delete (d->src);
  free (d->raw);
  free (d->mix);
  d->sf = NULL;
  d->src = NULL;
  d->raw = NULL;
}

int
ae_file_length (const char *path, int64_t *frames, int *rate)
{
  SF_INFO info;
  SNDFILE *sf;

  memset (&info, 0, sizeof info);
  sf = sf_open (path, SFM_READ, &info);
  if (!sf)
    return 0;
  sf_close (sf);
  /* A format whose length is not in its header reads as SF_COUNT_MAX.  */
  if (info.channels < 1 || info.samplerate < 1 || info.frames <= 0
      || info.frames == SF_COUNT_MAX)
    return 0;
  *frames = info.frames;
  *rate = info.samplerate;
  return 1;
}

/* Open PATH, at frame START of its 48 kHz version.  */
static int
dec_open (ae_decoder *d, const char *path, int64_t start, char *err, size_t errlen)
{
  SF_INFO info;

  memset (d, 0, sizeof *d);
  memset (&info, 0, sizeof info);
  d->sf = sf_open (path, SFM_READ, &info);
  if (!d->sf)
    {
      snprintf (err, errlen, "%s", sf_strerror (NULL));
      return 0;
    }
  if (info.channels < 1 || info.samplerate < 1)
    {
      snprintf (err, errlen, "no sound in the file");
      dec_close (d);
      return 0;
    }
  d->channels = info.channels;
  d->raw = malloc (sizeof (float) * AE_CHUNK * info.channels);
  if (info.channels > 2)
    {
      d->mix = malloc (sizeof (float) * 2 * info.channels);
      if (d->mix)
        mix_down (d->sf, info.channels, d->mix);
    }
  if (!d->raw || (info.channels > 2 && !d->mix))
    {
      snprintf (err, errlen, "out of memory");
      dec_close (d);
      return 0;
    }
  if (info.samplerate != AE_RATE)
    {
      int e;
      d->ratio = (double) AE_RATE / info.samplerate;
      d->src = src_new (SRC_SINC_MEDIUM_QUALITY, AE_CHANNELS, &e);
      if (!d->src)
        {
          snprintf (err, errlen, "%s", src_strerror (e));
          dec_close (d);
          return 0;
        }
    }
  if (start > 0)
    {
      sf_count_t frame = (sf_count_t) ((double) start * info.samplerate / AE_RATE);
      if (frame >= info.frames)
        d->eof = 1;
      else if (sf_seek (d->sf, frame, SEEK_SET) < 0)
        {
          snprintf (err, errlen, "cannot seek in the file");
          dec_close (d);
          return 0;
        }
    }
  return 1;
}

static void
dec_open_tune (ae_decoder *d, ae_tune *t, int64_t start)
{
  memset (d, 0, sizeof *d);
  d->is_tune = 1;
  ae_tune_reader_open (&d->tune, t, start);
}

extern char **environ;

/* Run ARGV, whose standard output is raw frames: 32-bit floats in the
   machine's byte order, at AE_RATE, in stereo.  Throw away its first
   START frames.  */
static int
dec_open_command (ae_decoder *d, char *const *argv, int64_t start,
                  char *err, size_t errlen)
{
  int fds[2];
  posix_spawn_file_actions_t fa;
  int e;

  memset (d, 0, sizeof *d);
  if (pipe2 (fds, O_CLOEXEC) < 0)
    {
      snprintf (err, errlen, "%s", strerror (errno));
      return 0;
    }
  posix_spawn_file_actions_init (&fa);
  posix_spawn_file_actions_adddup2 (&fa, fds[1], 1);
  posix_spawn_file_actions_addopen (&fa, 0, "/dev/null", O_RDONLY, 0);
  posix_spawn_file_actions_addopen (&fa, 2, "/dev/null", O_WRONLY, 0);
  e = posix_spawnp (&d->pid, argv[0], &fa, NULL, argv, environ);
  posix_spawn_file_actions_destroy (&fa);
  close (fds[1]);
  if (e != 0)
    {
      close (fds[0]);
      snprintf (err, errlen, "%s: %s", argv[0], strerror (e));
      return 0;
    }
  /* The feeder must not wait on a stream that has stalled: the voice
     needs it too.  */
  fcntl (fds[0], F_SETFL, fcntl (fds[0], F_GETFL) | O_NONBLOCK);
  d->fd = fds[0];
  d->is_command = 1;
  d->skip = start > 0 ? start : 0;
  return 1;
}

static long
command_read (ae_decoder *d, float *out, long max)
{
  const size_t frame = sizeof d->part;
  for (;;)
    {
      unsigned char *buf = (unsigned char *) out;
      ssize_t got;
      size_t have;
      long n;

      memcpy (buf, d->part, (size_t) d->npart);
      got = read (d->fd, buf + d->npart, (size_t) max * frame - (size_t) d->npart);
      if (got < 0)
        return (errno == EAGAIN || errno == EINTR) ? -1 : 0;
      if (got == 0)
        return 0;
      have = (size_t) d->npart + (size_t) got;
      n = (long) (have / frame);
      d->npart = (int) (have % frame);
      memcpy (d->part, buf + n * frame, (size_t) d->npart);
      if (d->skip > 0)
        {
          long drop = (long) min64 (d->skip, n);
          d->skip -= drop;
          memmove (buf, buf + drop * frame, (size_t) (n - drop) * frame);
          n -= drop;
        }
      if (n > 0)
        return n;
    }
}

/* Decode up to MAX frames into OUT.  Return how many, 0 at the end, or
   -1 if there are none yet: a tune at its commit point, or a command
   that has not written more.  */
static long
dec_read (ae_decoder *d, float *out, long max)
{
  if (d->is_tune)
    return ae_tune_read (&d->tune, out, max);
  if (d->is_command)
    return command_read (d, out, max);
  if (!d->src)
    {
      long n;
      if (d->eof)
        return 0;
      n = (long) sf_readf_float (d->sf, d->raw, min64 (max, AE_CHUNK));
      if (n <= 0)
        {
          d->eof = 1;
          return 0;
        }
      to_stereo (d->raw, d->channels, d->mix, out, n);
      return n;
    }
  for (;;)
    {
      SRC_DATA data;
      if (d->in_used == d->in_frames && !d->eof)
        {
          long n = (long) sf_readf_float (d->sf, d->raw, AE_CHUNK);
          if (n <= 0)
            {
              d->eof = 1;
              n = 0;
            }
          to_stereo (d->raw, d->channels, d->mix, d->in, n);
          d->in_frames = n;
          d->in_used = 0;
        }
      memset (&data, 0, sizeof data);
      data.data_in = d->in + 2 * d->in_used;
      data.input_frames = d->in_frames - d->in_used;
      data.data_out = out;
      data.output_frames = max;
      data.end_of_input = d->eof;
      data.src_ratio = d->ratio;
      if (src_process (d->src, &data) != 0)
        return 0;
      d->in_used += data.input_frames_used;
      if (data.output_frames_gen > 0)
        return data.output_frames_gen;
      if (d->eof && d->in_used == d->in_frames)
        return 0;
    }
}

/****************************************************************/
/* Samples */

struct ae_sample {
  float *frames;
  int64_t length;
  int refs;
};

ae_sample *
ae_sample_from_frames (const float *frames, int64_t length)
{
  ae_sample *s = malloc (sizeof *s);
  if (!s)
    return NULL;
  s->frames = malloc (sizeof (float) * AE_CHANNELS * max64 (length, 1));
  if (!s->frames)
    {
      free (s);
      return NULL;
    }
  memcpy (s->frames, frames, sizeof (float) * AE_CHANNELS * length);
  s->length = length;
  s->refs = 1;
  return s;
}

ae_sample *
ae_sample_load (const char *path, char *err, size_t errlen)
{
  ae_decoder d;
  float *frames = NULL;
  int64_t length = 0, size = 0;
  ae_sample *s;

  if (!dec_open (&d, path, 0, err, errlen))
    return NULL;
  for (;;)
    {
      long n;
      if (size - length < AE_CHUNK)
        {
          float *f;
          size = size ? 2 * size : 4 * AE_CHUNK;
          f = realloc (frames, sizeof (float) * AE_CHANNELS * size);
          if (!f)
            {
              free (frames);
              dec_close (&d);
              snprintf (err, errlen, "out of memory");
              return NULL;
            }
          frames = f;
        }
      n = dec_read (&d, frames + AE_CHANNELS * length, AE_CHUNK);
      if (n == 0)
        break;
      length += n;
    }
  dec_close (&d);
  s = malloc (sizeof *s);
  if (!s)
    {
      free (frames);
      snprintf (err, errlen, "out of memory");
      return NULL;
    }
  s->frames = frames;
  s->length = length;
  s->refs = 1;
  return s;
}

ae_sample *
ae_sample_from_tune (ae_tune *t)
{
  int64_t length = ae_tune_length (t), done = 0;
  ae_tune_reader r;
  float *frames;
  ae_sample *s;

  if (length < 0)
    return NULL;
  frames = malloc (sizeof (float) * AE_CHANNELS * max64 (length, 1));
  s = malloc (sizeof *s);
  if (!frames || !s)
    {
      free (frames);
      free (s);
      return NULL;
    }
  ae_tune_reader_open (&r, t, 0);
  while (done < length)
    {
      long n = ae_tune_read (&r, frames + AE_CHANNELS * done,
                             (long) min64 (length - done, AE_CHUNK));
      if (n <= 0)
        break;
      done += n;
    }
  ae_tune_reader_close (&r);
  s->frames = frames;
  s->length = done;
  s->refs = 1;
  return s;
}

void
ae_sample_ref (ae_sample *s)
{
  s->refs++;
}

void
ae_sample_unref (ae_sample *s)
{
  if (s && --s->refs == 0)
    {
      free (s->frames);
      free (s);
    }
}

int64_t
ae_sample_length (const ae_sample *s)
{
  return s->length;
}

const float *
ae_sample_frames (const ae_sample *s)
{
  return s->frames;
}

/****************************************************************/
/* Ring buffers and markers, from the feeder to the render thread.
   Positions count frames from the start, and only grow.  */

typedef struct {
  float *buf;
  _Atomic int64_t wpos;         /* written by the feeder */
  _Atomic int64_t rpos;         /* written by the render thread */
} ae_ring;

typedef enum { MARK_START, MARK_END, MARK_FAILED } ae_mark_kind;

/* A marker says where in the ring a source starts or ends.  */
typedef struct {
  int64_t pos;
  ae_mark_kind kind;
  int id;
  int64_t offset;               /* MARK_START: the source's first frame */
} ae_marker;

typedef struct {
  ae_marker m[AE_MARKERS];
  _Atomic int64_t head;         /* written by the feeder */
  _Atomic int64_t tail;         /* written by the render thread */
} ae_markers;

static int
marker_push (ae_markers *q, ae_marker m)
{
  int64_t h = atomic_load_explicit (&q->head, memory_order_relaxed);
  int64_t t = atomic_load_explicit (&q->tail, memory_order_acquire);
  if (h - t >= AE_MARKERS)
    return 0;
  q->m[h % AE_MARKERS] = m;
  atomic_store_explicit (&q->head, h + 1, memory_order_release);
  return 1;
}

static int
marker_space (ae_markers *q, int n)
{
  int64_t h = atomic_load_explicit (&q->head, memory_order_relaxed);
  int64_t t = atomic_load_explicit (&q->tail, memory_order_acquire);
  return AE_MARKERS - (h - t) >= n;
}

static ae_marker *
marker_peek (ae_markers *q)
{
  int64_t t = atomic_load_explicit (&q->tail, memory_order_relaxed);
  int64_t h = atomic_load_explicit (&q->head, memory_order_acquire);
  return h > t ? &q->m[t % AE_MARKERS] : NULL;
}

static void
marker_pop (ae_markers *q)
{
  int64_t t = atomic_load_explicit (&q->tail, memory_order_relaxed);
  atomic_store_explicit (&q->tail, t + 1, memory_order_release);
}

/****************************************************************/
/* Players: the music and the voice.  */

typedef enum { CMD_PLAY, CMD_QUEUE, CMD_STOP } ae_cmd_kind;

/* A source that the engine owns: a copy of the path or the command,
   or a reference to the tune.  */
typedef struct {
  char *path;
  ae_tune *tune;
  char **argv;
} ae_src;

/* Copy S.  If there is no memory for all of it, copy none of it: a
   source with nothing in it fails to play.  */
static ae_src
src_copy (const ae_source *s)
{
  ae_src c = { NULL, NULL, NULL };
  if (s && s->tune)
    {
      ae_tune_ref (s->tune);
      c.tune = s->tune;
    }
  else if (s && s->argv)
    {
      int n = 0;
      while (s->argv[n])
        n++;
      c.argv = calloc ((size_t) n + 1, sizeof (char *));
      for (int i = 0; c.argv && i < n; i++)
        if (!(c.argv[i] = strdup (s->argv[i])))
          {
            /* Not a command cut short.  */
            for (int j = 0; j < i; j++)
              free (c.argv[j]);
            free (c.argv);
            c.argv = NULL;
          }
    }
  else if (s && s->path)
    c.path = strdup (s->path);
  return c;
}

static void
src_free (ae_src *s)
{
  free (s->path);
  if (s->tune)
    ae_tune_unref (s->tune);
  if (s->argv)
    {
      for (int i = 0; s->argv[i]; i++)
        free (s->argv[i]);
      free (s->argv);
    }
  s->path = NULL;
  s->tune = NULL;
  s->argv = NULL;
}

static ae_source
src_view (const ae_src *s)
{
  ae_source v = { s->path, s->tune, s->argv };
  return v;
}

typedef struct {
  ae_cmd_kind kind;
  int id;
  ae_src src;
  int64_t start;
} ae_cmd;

typedef struct {
  ae_player_id which;
  ae_ring ring;
  ae_markers markers;

  /* Render side.  The frames at the read position belong to the
     source SEG_ID, or to none if it is 0.  Frames of a source whose id
     is below MIN_ID are thrown away: it was stopped.  */
  int seg_id;
  int seg_heard;                /* its start has been reported */
  int64_t seg_start;            /* where it starts in the ring */
  int64_t seg_offset;           /* the frame of the source it starts at */
  int min_id;
  int switching;                /* fading out before raising MIN_ID */
  int pending_min_id;
  ae_reason pending_reason;
  int64_t fade_in;
  ae_ramp fade, volume, duck;
  int64_t underruns;

  /* Control side.  */
  int queued_id;
  ae_src queued_src;
  int64_t queued_start;
  float duck_level;             /* voice: the music's level while it plays */
  int64_t duck_ramp;

  /* Feeder side.  */
  pthread_mutex_t cmd_lock;
  ae_cmd cmds[AE_COMMANDS];
  int ncmds;
  ae_decoder dec;
  int dec_id;                   /* 0 if nothing is being decoded */
  int dec_unstarted;            /* a command that has written nothing yet */
  int64_t dec_offset;
  int next_id;
  ae_src next_src;
  int64_t next_start;
} ae_player;

typedef struct {
  ae_sample *sample;
  int64_t start;                /* the effects frame at which it starts */
  float gl, gr;
  int fading;
  ae_ramp fade;
} ae_voice;

typedef struct {
  ae_sample *sample;
  int64_t pos;
  int stopping;
  ae_ramp fade, volume;
} ae_loop;

struct ae_engine {
  ae_player players[AE_PLAYERS];
  int next_id;

  ae_voice voices[AE_EFFECT_SLOTS];
  int64_t effects_clock;

  ae_loop loops[AE_LOOP_SLOTS];

  pthread_mutex_t event_lock;
  ae_event events[AE_EVENTS];
  int64_t event_head, event_tail;
};

static void
push_event (ae_engine *e, ae_event_kind kind, ae_player_id p, int id, ae_reason reason)
{
  pthread_mutex_lock (&e->event_lock);
  if (e->event_head - e->event_tail < AE_EVENTS)
    {
      ae_event *ev = &e->events[e->event_head % AE_EVENTS];
      ev->kind = kind;
      ev->player = p;
      ev->id = id;
      ev->reason = reason;
      e->event_head++;
    }
  pthread_mutex_unlock (&e->event_lock);
}

int
ae_take_event (ae_engine *e, ae_event *ev)
{
  int got = 0;
  pthread_mutex_lock (&e->event_lock);
  if (e->event_tail < e->event_head)
    {
      *ev = e->events[e->event_tail % AE_EVENTS];
      e->event_tail++;
      got = 1;
    }
  pthread_mutex_unlock (&e->event_lock);
  return got;
}

ae_engine *
ae_engine_new (void)
{
  ae_engine *e = calloc (1, sizeof *e);
  if (!e)
    return NULL;
  /* The locks first: ae_engine_free destroys them all.  */
  pthread_mutex_init (&e->event_lock, NULL);
  for (int i = 0; i < AE_PLAYERS; i++)
    pthread_mutex_init (&e->players[i].cmd_lock, NULL);
  for (int i = 0; i < AE_PLAYERS; i++)
    {
      ae_player *p = &e->players[i];
      p->which = i;
      p->ring.buf = calloc ((size_t) AE_RING_FRAMES * AE_CHANNELS, sizeof (float));
      if (!p->ring.buf)
        {
          ae_engine_free (e);
          return NULL;
        }
      ramp_init (&p->fade, 1.0f);
      ramp_init (&p->volume, 1.0f);
      ramp_init (&p->duck, 1.0f);
      p->duck_level = 1.0f;
    }
  for (int i = 0; i < AE_LOOP_SLOTS; i++)
    {
      ramp_init (&e->loops[i].fade, 0.0f);
      ramp_init (&e->loops[i].volume, 1.0f);
    }
  return e;
}

void
ae_engine_free (ae_engine *e)
{
  if (!e)
    return;
  for (int i = 0; i < AE_PLAYERS; i++)
    {
      ae_player *p = &e->players[i];
      free (p->ring.buf);
      if (p->dec_id)
        dec_close (&p->dec);
      for (int c = 0; c < p->ncmds; c++)
        src_free (&p->cmds[c].src);
      src_free (&p->next_src);
      src_free (&p->queued_src);
      pthread_mutex_destroy (&p->cmd_lock);
    }
  for (int i = 0; i < AE_EFFECT_SLOTS; i++)
    ae_sample_unref (e->voices[i].sample);
  for (int i = 0; i < AE_LOOP_SLOTS; i++)
    ae_sample_unref (e->loops[i].sample);
  pthread_mutex_destroy (&e->event_lock);
  free (e);
}

/****************************************************************/
/* Players: the control side.  */

static void
send_command (ae_player *p, ae_cmd_kind kind, int id, const ae_source *src, int64_t start)
{
  pthread_mutex_lock (&p->cmd_lock);
  if (kind != CMD_QUEUE)
    {
      /* A play or a stop makes the commands before it moot.  */
      for (int c = 0; c < p->ncmds; c++)
        src_free (&p->cmds[c].src);
      p->ncmds = 0;
    }
  if (p->ncmds == AE_COMMANDS)
    {
      src_free (&p->cmds[0].src);
      memmove (p->cmds, p->cmds + 1, sizeof (ae_cmd) * (AE_COMMANDS - 1));
      p->ncmds--;
    }
  p->cmds[p->ncmds].kind = kind;
  p->cmds[p->ncmds].id = id;
  p->cmds[p->ncmds].src = src_copy (src);
  p->cmds[p->ncmds].start = start;
  p->ncmds++;
  pthread_mutex_unlock (&p->cmd_lock);
}

/* Whether the player is heard: a cut must fade it out first.  */
static int
audible (ae_player *p)
{
  return p->switching || (p->seg_id && p->seg_id >= p->min_id && p->seg_heard);
}

/* Stop what is heard, fading out over FADE frames, and throw away
   everything before NEW_MIN_ID.  */
static void
cut (ae_player *p, int new_min_id, ae_reason reason, int64_t fade)
{
  p->pending_min_id = new_min_id;
  p->pending_reason = reason;
  if (audible (p))
    {
      if (!p->switching)
        ramp_to (&p->fade, 0.0f, max64 (fade, AE_MIN_FADE));
      p->switching = 1;
    }
  else
    {
      p->min_id = new_min_id;
      ramp_init (&p->fade, 0.0f);
    }
  p->fade_in = max64 (fade, AE_MIN_FADE);
}

static void
clear_queued (ae_player *p)
{
  src_free (&p->queued_src);
  p->queued_id = 0;
}

int
ae_player_play (ae_engine *e, ae_player_id which, const ae_source *src,
                int64_t start, int64_t fade)
{
  ae_player *p = &e->players[which];
  int id = ++e->next_id;
  clear_queued (p);
  cut (p, id, AE_STOPPED, fade);
  send_command (p, CMD_PLAY, id, src, start);
  return id;
}

int
ae_player_queue (ae_engine *e, ae_player_id which, const ae_source *src, int64_t start)
{
  ae_player *p = &e->players[which];
  int id = ++e->next_id;
  clear_queued (p);
  p->queued_id = id;
  p->queued_src = src_copy (src);
  p->queued_start = start;
  send_command (p, CMD_QUEUE, id, src, start);
  return id;
}

int
ae_player_skip (ae_engine *e, ae_player_id which, int64_t fade)
{
  ae_player *p = &e->players[which];
  if (p->queued_id)
    {
      ae_src src = p->queued_src;
      ae_source view = src_view (&src);
      int64_t start = p->queued_start;
      int id = ++e->next_id;
      memset (&p->queued_src, 0, sizeof p->queued_src);
      clear_queued (p);
      cut (p, id, AE_SKIPPED, fade);
      send_command (p, CMD_PLAY, id, &view, start);
      src_free (&src);
      return id;
    }
  cut (p, ++e->next_id, AE_SKIPPED, fade);
  send_command (p, CMD_STOP, 0, NULL, 0);
  return 0;
}

void
ae_player_stop (ae_engine *e, ae_player_id which, int64_t fade)
{
  ae_player *p = &e->players[which];
  clear_queued (p);
  cut (p, ++e->next_id, AE_STOPPED, fade);
  send_command (p, CMD_STOP, 0, NULL, 0);
}

void
ae_player_volume (ae_engine *e, ae_player_id which, float gain, int64_t ramp)
{
  ramp_to (&e->players[which].volume, gain, ramp);
}

int
ae_player_position (ae_engine *e, ae_player_id which, int *id, int64_t *frame)
{
  ae_player *p = &e->players[which];
  if (!(p->seg_id && p->seg_heard && p->seg_id >= p->min_id))
    return 0;
  *id = p->seg_id;
  *frame = p->seg_offset
    + (atomic_load_explicit (&p->ring.rpos, memory_order_relaxed) - p->seg_start);
  return 1;
}

int
ae_player_first_frame (ae_engine *e, ae_player_id which, int64_t *frame)
{
  ae_player *p = &e->players[which];
  if (!(p->seg_id && p->seg_heard && p->seg_id >= p->min_id))
    return 0;
  *frame = p->seg_offset;
  return 1;
}

void
ae_voice_duck (ae_engine *e, float level, int64_t ramp)
{
  e->players[AE_PLAYER_VOICE].duck_level = level;
  e->players[AE_PLAYER_VOICE].duck_ramp = ramp;
}

int64_t
ae_player_underruns (ae_engine *e, ae_player_id which)
{
  return e->players[which].underruns;
}

int
ae_player_audible (ae_engine *e, ae_player_id which)
{
  return audible (&e->players[which]);
}

/****************************************************************/
/* Players: the render side.  */

static void
heard_start (ae_engine *e, ae_player *p)
{
  ae_player *voice = &e->players[AE_PLAYER_VOICE];
  p->seg_heard = 1;
  if (p->queued_id == p->seg_id)
    clear_queued (p);
  if (p->fade.value < 1.0f || p->fade.target < 1.0f)
    ramp_to (&p->fade, 1.0f, p->fade_in);
  push_event (e, AE_EVENT_STARTED, p->which, p->seg_id, AE_FINISHED);
  if (p->which == AE_PLAYER_VOICE)
    ramp_to (&e->players[AE_PLAYER_MUSIC].duck, voice->duck_level, voice->duck_ramp);
}

static void
heard_end (ae_engine *e, ae_player *p, int id, ae_reason reason)
{
  push_event (e, AE_EVENT_ENDED, p->which, id, reason);
  if (p->which == AE_PLAYER_VOICE)
    ramp_to (&e->players[AE_PLAYER_MUSIC].duck, 1.0f,
             e->players[AE_PLAYER_VOICE].duck_ramp);
}

static void
take_marker (ae_engine *e, ae_player *p, ae_marker *m)
{
  switch (m->kind)
    {
    case MARK_START:
      p->seg_id = m->id;
      p->seg_heard = 0;
      p->seg_start = m->pos;
      p->seg_offset = m->offset;
      if (m->id >= p->min_id && !p->switching)
        heard_start (e, p);
      break;
    case MARK_END:
      if (m->id == p->seg_id && p->seg_heard && m->id >= p->min_id)
        heard_end (e, p, m->id, AE_FINISHED);
      if (m->id == p->seg_id)
        p->seg_id = 0;
      break;
    case MARK_FAILED:
      if (m->id >= p->min_id && !(p->switching && m->id < p->pending_min_id))
        {
          if (p->queued_id == m->id)
            clear_queued (p);
          push_event (e, AE_EVENT_ENDED, p->which, m->id, AE_FAILED);
        }
      break;
    }
}

/* The fade-out of a cut is over: report the end of what was heard,
   and throw the rest of it away.  */
static void
finish_cut (ae_engine *e, ae_player *p)
{
  if (p->seg_id && p->seg_heard && p->seg_id >= p->min_id
      && p->seg_id < p->pending_min_id)
    heard_end (e, p, p->seg_id, p->pending_reason);
  p->min_id = p->pending_min_id;
  p->switching = 0;
  /* A source that started during the fade-out and is to be heard.  */
  if (p->seg_id && p->seg_id >= p->min_id && !p->seg_heard)
    heard_start (e, p);
}

static int64_t
render_player (ae_engine *e, ae_player *p, float *out, int64_t n)
{
  int64_t done = 0;

  while (done < n)
    {
      int64_t r = atomic_load_explicit (&p->ring.rpos, memory_order_relaxed);
      int64_t w, limit;
      ae_marker *m;

      while ((m = marker_peek (&p->markers)) && m->pos <= r)
        {
          take_marker (e, p, m);
          marker_pop (&p->markers);
        }
      /* The fade-out of a cut ends early if what it faded has ended,
         or what it makes way for has arrived.  */
      if (p->switching
          && (ramp_done_at (&p->fade, 0.0f) || !p->seg_id
              || p->seg_id >= p->pending_min_id))
        {
          ramp_init (&p->fade, 0.0f);
          finish_cut (e, p);
        }

      w = atomic_load_explicit (&p->ring.wpos, memory_order_acquire);
      limit = w - r;
      if ((m = marker_peek (&p->markers)))
        limit = min64 (limit, m->pos - r);

      /* Frames of a stopped source, or of none, are thrown away
         without taking the place of any output.  */
      if (!p->seg_id || (p->seg_id < p->min_id && !p->switching))
        {
          if (limit <= 0)
            break;
          atomic_store_explicit (&p->ring.rpos, r + limit, memory_order_release);
          continue;
        }
      if (limit <= 0)
        {
          if (p->seg_heard || p->switching)
            p->underruns++;
          break;
        }

      {
        int64_t k = min64 (limit, n - done);
        int64_t i;
        for (i = 0; i < k; i++)
          {
            const float *f = p->ring.buf + ((r + i) % AE_RING_FRAMES) * AE_CHANNELS;
            float g = ramp_next (&p->fade) * ramp_next (&p->volume) * ramp_next (&p->duck);
            out[2 * (done + i)] += f[0] * g;
            out[2 * (done + i) + 1] += f[1] * g;
            if (p->switching && ramp_done_at (&p->fade, 0.0f))
              {
                i++;
                break;
              }
          }
        atomic_store_explicit (&p->ring.rpos, r + i, memory_order_release);
        done += i;
      }
    }
  return done;
}

/****************************************************************/
/* Players: the feeder side.  */

static void
feeder_close (ae_player *p)
{
  if (p->dec_id)
    dec_close (&p->dec);
  p->dec_id = 0;
  p->dec_unstarted = 0;
}

static void
drop_next (ae_player *p)
{
  src_free (&p->next_src);
  p->next_id = 0;
}

/* Start decoding source ID.  Return 0 if the markers are full.  */
static int
feeder_open (ae_player *p, int id, const ae_src *src, int64_t start)
{
  char err[256];
  int64_t w = atomic_load_explicit (&p->ring.wpos, memory_order_relaxed);
  ae_marker m;

  if (!marker_space (&p->markers, 2))
    return 0;
  m.pos = w;
  m.id = id;
  m.offset = start;
  if (src->tune)
    {
      dec_open_tune (&p->dec, src->tune, start);
      m.kind = MARK_START;
      p->dec_id = id;
    }
  else if (src->argv && src->argv[0]
           && dec_open_command (&p->dec, src->argv, start, err, sizeof err))
    {
      /* It starts when it first writes, and fails if it never does.  */
      p->dec_id = id;
      p->dec_unstarted = 1;
      p->dec_offset = start;
      return 1;
    }
  else if (src->path && dec_open (&p->dec, src->path, start, err, sizeof err))
    {
      m.kind = MARK_START;
      p->dec_id = id;
    }
  else
    m.kind = MARK_FAILED;
  marker_push (&p->markers, m);
  return 1;
}

static void
feeder_command (ae_player *p, ae_cmd *c)
{
  switch (c->kind)
    {
    case CMD_PLAY:
      feeder_close (p);
      drop_next (p);
      feeder_open (p, c->id, &c->src, c->start);
      break;
    case CMD_QUEUE:
      if (p->dec_id)
        {
          drop_next (p);
          p->next_id = c->id;
          p->next_src = c->src;
          p->next_start = c->start;
          memset (&c->src, 0, sizeof c->src);
        }
      else
        feeder_open (p, c->id, &c->src, c->start);
      break;
    case CMD_STOP:
      feeder_close (p);
      drop_next (p);
      break;
    }
  src_free (&c->src);
}

static int
feed_player (ae_player *p)
{
  ae_cmd cmds[AE_COMMANDS];
  int ncmds, did = 0;
  float chunk[AE_CHUNK * AE_CHANNELS];

  pthread_mutex_lock (&p->cmd_lock);
  ncmds = p->ncmds;
  memcpy (cmds, p->cmds, sizeof (ae_cmd) * ncmds);
  p->ncmds = 0;
  pthread_mutex_unlock (&p->cmd_lock);
  for (int c = 0; c < ncmds; c++)
    feeder_command (p, &cmds[c]);
  did = ncmds > 0;

  while (p->dec_id)
    {
      int64_t w = atomic_load_explicit (&p->ring.wpos, memory_order_relaxed);
      int64_t r = atomic_load_explicit (&p->ring.rpos, memory_order_acquire);
      int64_t space = AE_RING_FRAMES - (w - r);
      long n;

      if (space <= 0 || !marker_space (&p->markers, 2))
        break;
      n = dec_read (&p->dec, chunk, (long) min64 (space, AE_CHUNK));
      if (n < 0)
        break;                  /* nothing yet */
      if (n == 0)
        {
          ae_marker m = { w, p->dec_unstarted ? MARK_FAILED : MARK_END, p->dec_id, 0 };
          p->dec_unstarted = 0;
          marker_push (&p->markers, m);
          feeder_close (p);
          if (p->next_id)
            {
              feeder_open (p, p->next_id, &p->next_src, p->next_start);
              drop_next (p);
            }
          did = 1;
          continue;
        }
      if (p->dec_unstarted)
        {
          ae_marker m = { w, MARK_START, p->dec_id, p->dec_offset };
          marker_push (&p->markers, m);
          p->dec_unstarted = 0;
        }
      for (long i = 0; i < n; i++)
        {
          float *f = p->ring.buf + ((w + i) % AE_RING_FRAMES) * AE_CHANNELS;
          f[0] = chunk[2 * i];
          f[1] = chunk[2 * i + 1];
        }
      atomic_store_explicit (&p->ring.wpos, w + n, memory_order_release);
      did = 1;
    }
  return did;
}

int
ae_feed (ae_engine *e)
{
  int did = 0;
  for (int i = 0; i < AE_PLAYERS; i++)
    did |= feed_player (&e->players[i]);
  return did;
}

/****************************************************************/
/* Effects */

int64_t
ae_effects_time (ae_engine *e)
{
  return e->effects_clock;
}

void
ae_effect_play (ae_engine *e, ae_sample *s, int64_t at, float gain, float pan)
{
  int heard = 0, slot = -1, oldest = -1;

  if (at < e->effects_clock)
    at = e->effects_clock;
  for (int i = 0; i < AE_EFFECT_SLOTS; i++)
    {
      ae_voice *v = &e->voices[i];
      if (!v->sample)
        {
          if (slot < 0)
            slot = i;
          continue;
        }
      if (!v->fading)
        {
          heard++;
          if (oldest < 0 || v->start < e->voices[oldest].start)
            oldest = i;
        }
    }
  /* A ninth effect stops the oldest, which fades out quickly.  */
  if (heard >= AE_EFFECT_VOICES && oldest >= 0)
    {
      e->voices[oldest].fading = 1;
      ramp_to (&e->voices[oldest].fade, 0.0f, AE_MIN_FADE);
    }
  if (slot < 0)
    {
      /* Every slot is busy, even with fading voices: cut the oldest.  */
      slot = 0;
      for (int i = 1; i < AE_EFFECT_SLOTS; i++)
        if (e->voices[i].start < e->voices[slot].start)
          slot = i;
      ae_sample_unref (e->voices[slot].sample);
    }
  ae_sample_ref (s);
  e->voices[slot].sample = s;
  e->voices[slot].start = at;
  e->voices[slot].gl = gain * (pan > 0.0f ? 1.0f - pan : 1.0f);
  e->voices[slot].gr = gain * (pan < 0.0f ? 1.0f + pan : 1.0f);
  e->voices[slot].fading = 0;
  ramp_init (&e->voices[slot].fade, 1.0f);
}

static void
render_effects (ae_engine *e, float *out, int64_t n)
{
  int64_t clock = e->effects_clock;
  for (int i = 0; i < AE_EFFECT_SLOTS; i++)
    {
      ae_voice *v = &e->voices[i];
      const float *s;
      int64_t from, to;
      int ended;

      if (!v->sample)
        continue;
      s = v->sample->frames;
      from = max64 (clock, v->start);
      to = min64 (clock + n, v->start + v->sample->length);
      ended = v->start + v->sample->length <= clock + n;
      for (int64_t f = from; f < to; f++)
        {
          int64_t j = f - v->start;
          float g = ramp_next (&v->fade);
          out[2 * (f - clock)] += s[2 * j] * v->gl * g;
          out[2 * (f - clock) + 1] += s[2 * j + 1] * v->gr * g;
          if (v->fading && ramp_done_at (&v->fade, 0.0f))
            {
              ended = 1;
              break;
            }
        }
      if (ended)
        {
          ae_sample_unref (v->sample);
          v->sample = NULL;
        }
    }
  e->effects_clock += n;
}

/****************************************************************/
/* Loops */

void
ae_loop_start (ae_engine *e, int slot, ae_sample *s, float gain, int64_t fade)
{
  ae_loop *l = &e->loops[slot];
  if (s->length == 0)
    return;
  ae_sample_ref (s);
  ae_sample_unref (l->sample);
  l->sample = s;
  l->pos = 0;
  l->stopping = 0;
  ramp_init (&l->fade, 0.0f);
  ramp_to (&l->fade, 1.0f, fade);
  ramp_init (&l->volume, gain);
}

void
ae_loop_stop (ae_engine *e, int slot, int64_t fade)
{
  ae_loop *l = &e->loops[slot];
  if (!l->sample)
    return;
  l->stopping = 1;
  ramp_to (&l->fade, 0.0f, max64 (fade, 1));
}

void
ae_loop_volume (ae_engine *e, int slot, float gain, int64_t ramp)
{
  ramp_to (&e->loops[slot].volume, gain, ramp);
}

int
ae_loop_playing (ae_engine *e, int slot)
{
  return e->loops[slot].sample != NULL;
}

static void
render_ambient (ae_engine *e, float *out, int64_t n)
{
  for (int i = 0; i < AE_LOOP_SLOTS; i++)
    {
      ae_loop *l = &e->loops[i];
      if (!l->sample)
        continue;
      for (int64_t f = 0; f < n; f++)
        {
          const float *s = l->sample->frames + 2 * l->pos;
          float g = ramp_next (&l->fade) * ramp_next (&l->volume);
          out[2 * f] += s[0] * g;
          out[2 * f + 1] += s[1] * g;
          l->pos = (l->pos + 1) % l->sample->length;
          if (l->stopping && ramp_done_at (&l->fade, 0.0f))
            {
              ae_sample_unref (l->sample);
              l->sample = NULL;
              break;
            }
        }
    }
}

/****************************************************************/

static void
clip (float *out, int64_t n)
{
  for (int64_t i = 0; i < n * AE_CHANNELS; i++)
    {
      if (out[i] > 1.0f)
        out[i] = 1.0f;
      else if (out[i] < -1.0f)
        out[i] = -1.0f;
    }
}

int64_t
ae_render (ae_engine *e, ae_stream s, float *out, int64_t n)
{
  int64_t got = n;
  memset (out, 0, sizeof (float) * AE_CHANNELS * n);
  switch (s)
    {
    case AE_MUSIC:
      got = render_player (e, &e->players[AE_PLAYER_MUSIC], out, n);
      break;
    case AE_VOICE:
      got = render_player (e, &e->players[AE_PLAYER_VOICE], out, n);
      break;
    case AE_AMBIENT:
      render_ambient (e, out, n);
      break;
    case AE_EFFECTS:
      render_effects (e, out, n);
      break;
    default:
      break;
    }
  clip (out, n);
  return got;
}
