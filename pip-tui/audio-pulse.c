/* audio-pulse.c -- the audio engine's connection to PulseAudio

   See audio-pulse.h.  Built without HAVE_PULSE, it connects to nothing,
   and ap_open fails.  */

#include "audio-pulse.h"

#include <errno.h>
#include <pthread.h>
#include <stdio.h>
#include <string.h>
#include <time.h>

static pthread_mutex_t own_lock = PTHREAD_MUTEX_INITIALIZER;

#ifdef HAVE_PULSE

#include <pulse/pulseaudio.h>

static const struct {
  const char *name;
  const char *role;
  unsigned latency_ms;
} stream_info[AE_STREAMS] = {
  [AE_MUSIC] = { "music", "music", 500 },
  [AE_VOICE] = { "voice", "game", 500 },
  [AE_AMBIENT] = { "ambient", "game", 200 },
  [AE_EFFECTS] = { "effects", "event", 25 },
};

static ae_engine *engine;
static pa_threaded_mainloop *mainloop;
static pa_context *context;
static pa_stream *streams[AE_STREAMS];
static ap_state_t state = AP_CLOSED;
static int64_t underflows[AE_STREAMS];

static pthread_t feeder;
static int feeder_running;
static pthread_mutex_t feeder_lock = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t feeder_cond = PTHREAD_COND_INITIALIZER;

/****************************************************************/
/* The feeder thread */

static void *
feeder_main (void *unused)
{
  (void) unused;
  pthread_mutex_lock (&feeder_lock);
  while (feeder_running)
    {
      struct timespec t;
      pthread_mutex_unlock (&feeder_lock);
      while (ae_feed (engine))
        ;
      pthread_mutex_lock (&feeder_lock);
      if (!feeder_running)
        break;
      /* Sleep until woken, or for 20 ms: the rings hold seconds.  */
      clock_gettime (CLOCK_REALTIME, &t);
      t.tv_nsec += 20 * 1000 * 1000;
      if (t.tv_nsec >= 1000000000)
        {
          t.tv_sec++;
          t.tv_nsec -= 1000000000;
        }
      pthread_cond_timedwait (&feeder_cond, &feeder_lock, &t);
    }
  pthread_mutex_unlock (&feeder_lock);
  return NULL;
}

void
ap_wake_feeder (void)
{
  pthread_cond_signal (&feeder_cond);
}

/****************************************************************/
/* Callbacks, on the main loop's thread, with its lock held */

static void
context_state_cb (pa_context *c, void *unused)
{
  (void) unused;
  switch (pa_context_get_state (c))
    {
    case PA_CONTEXT_READY:
    case PA_CONTEXT_FAILED:
    case PA_CONTEXT_TERMINATED:
      pa_threaded_mainloop_signal (mainloop, 0);
      break;
    default:
      break;
    }
  if (state == AP_READY && pa_context_get_state (c) == PA_CONTEXT_FAILED)
    state = AP_FAILED;
}

static void
stream_state_cb (pa_stream *s, void *unused)
{
  (void) unused;
  switch (pa_stream_get_state (s))
    {
    case PA_STREAM_READY:
    case PA_STREAM_FAILED:
    case PA_STREAM_TERMINATED:
      pa_threaded_mainloop_signal (mainloop, 0);
      break;
    default:
      break;
    }
}

/* Write up to NBYTES of stream WHICH.  The music and voice write only
   the frames they have: padding them with silence would delay what
   comes next by the length of the stream's buffer.  */
static void
write_cb (pa_stream *s, size_t nbytes, void *userdata)
{
  ae_stream which = (ae_stream) (intptr_t) userdata;
  const size_t frame_bytes = sizeof (float) * AE_CHANNELS;

  while (nbytes >= frame_bytes)
    {
      void *data;
      size_t n = nbytes;
      int64_t got;
      if (pa_stream_begin_write (s, &data, &n) < 0 || n < frame_bytes)
        break;
      n -= n % frame_bytes;
      got = ae_render (engine, which, data, (int64_t) (n / frame_bytes));
      if (got <= 0)
        {
          pa_stream_cancel_write (s);
          break;
        }
      pa_stream_write (s, data, (size_t) got * frame_bytes, NULL, 0, PA_SEEK_RELATIVE);
      nbytes -= (size_t) got * frame_bytes;
      if ((size_t) got * frame_bytes < n)
        break;
    }
  if (which == AE_MUSIC || which == AE_VOICE)
    ap_wake_feeder ();
}

/* Every 10 ms, write what the feeder has decoded since the server last
   asked, so that music and voice start as soon as they can.  */
static pa_time_event *timer;

static void
timer_cb (pa_mainloop_api *api, pa_time_event *e, const struct timeval *tv, void *unused)
{
  (void) api;
  (void) tv;
  (void) unused;
  for (int i = AE_MUSIC; i <= AE_VOICE; i++)
    if (streams[i] && pa_stream_get_state (streams[i]) == PA_STREAM_READY)
      {
        size_t n = pa_stream_writable_size (streams[i]);
        if (n != (size_t) -1 && n > 0)
          write_cb (streams[i], n, (void *) (intptr_t) i);
      }
  pa_context_rttime_restart (context, e, pa_rtclock_now () + 10 * PA_USEC_PER_MSEC);
}

/* The music and voice streams run dry whenever nothing plays, so
   they count only when a source is being heard.  */
/* A server that takes the connection but never sets up a stream must
   not hang audio-open: it gives up after AP_OPEN_TIMEOUT seconds.  */
#define AP_OPEN_TIMEOUT 5
static pa_time_event *deadline;
static int timed_out;

static void
deadline_cb (pa_mainloop_api *api, pa_time_event *e, const struct timeval *tv, void *unused)
{
  (void) api;
  (void) e;
  (void) tv;
  (void) unused;
  timed_out = 1;
  pa_threaded_mainloop_signal (mainloop, 0);
}

static void
free_deadline (void)
{
  if (deadline)
    {
      pa_threaded_mainloop_get_api (mainloop)->time_free (deadline);
      deadline = NULL;
    }
}

static void
underflow_cb (pa_stream *s, void *userdata)
{
  intptr_t i = (intptr_t) userdata;
  (void) s;
  if ((i != AE_MUSIC || ae_player_audible (engine, AE_PLAYER_MUSIC))
      && (i != AE_VOICE || ae_player_audible (engine, AE_PLAYER_VOICE)))
    underflows[i]++;
}

/****************************************************************/

static void
teardown (void)
{
  /* With the main loop's lock held.  */
  free_deadline ();
  if (timer)
    {
      pa_mainloop_api *api = pa_threaded_mainloop_get_api (mainloop);
      api->time_free (timer);
      timer = NULL;
    }
  for (int i = 0; i < AE_STREAMS; i++)
    if (streams[i])
      {
        pa_stream_set_write_callback (streams[i], NULL, NULL);
        pa_stream_set_underflow_callback (streams[i], NULL, NULL);
        pa_stream_set_state_callback (streams[i], NULL, NULL);
        pa_stream_disconnect (streams[i]);
        pa_stream_unref (streams[i]);
        streams[i] = NULL;
      }
  if (context)
    {
      pa_context_set_state_callback (context, NULL, NULL);
      pa_context_disconnect (context);
      pa_context_unref (context);
      context = NULL;
    }
}

static int
open_stream (int i, char *err, size_t errlen)
{
  pa_sample_spec spec = { PA_SAMPLE_FLOAT32NE, AE_RATE, AE_CHANNELS };
  pa_buffer_attr attr;
  pa_proplist *props = pa_proplist_new ();
  pa_stream *s;

  pa_proplist_sets (props, PA_PROP_MEDIA_ROLE, stream_info[i].role);
  s = pa_stream_new_with_proplist (context, stream_info[i].name, &spec, NULL, props);
  pa_proplist_free (props);
  if (!s)
    {
      snprintf (err, errlen, "%s", pa_strerror (pa_context_errno (context)));
      return 0;
    }
  streams[i] = s;
  pa_stream_set_state_callback (s, stream_state_cb, NULL);
  pa_stream_set_write_callback (s, write_cb, (void *) (intptr_t) i);
  pa_stream_set_underflow_callback (s, underflow_cb, (void *) (intptr_t) i);
  attr.maxlength = (uint32_t) -1;
  attr.tlength = (uint32_t) pa_usec_to_bytes (stream_info[i].latency_ms * PA_USEC_PER_MSEC, &spec);
  /* Start at once: with the default prebuffer, a stream whose first
     request is shorter than the prebuffer never starts, and the music
     would wait until half a second of it had been decoded.  */
  attr.prebuf = 0;
  attr.minreq = (uint32_t) -1;
  attr.fragsize = (uint32_t) -1;
  if (pa_stream_connect_playback (s, NULL, &attr,
                                  PA_STREAM_ADJUST_LATENCY
                                  | PA_STREAM_INTERPOLATE_TIMING
                                  | PA_STREAM_AUTO_TIMING_UPDATE,
                                  NULL, NULL) < 0)
    {
      snprintf (err, errlen, "%s", pa_strerror (pa_context_errno (context)));
      return 0;
    }
  for (;;)
    {
      pa_stream_state_t st = pa_stream_get_state (s);
      if (st == PA_STREAM_READY)
        return 1;
      if (st == PA_STREAM_FAILED || st == PA_STREAM_TERMINATED)
        {
          snprintf (err, errlen, "%s", pa_strerror (pa_context_errno (context)));
          return 0;
        }
      if (timed_out)
        {
          snprintf (err, errlen, "the sound server did not set up the %s stream",
                    stream_info[i].name);
          return 0;
        }
      pa_threaded_mainloop_wait (mainloop);
    }
}

ap_state_t
ap_open (ae_engine *e, char *err, size_t errlen)
{
  pa_proplist *props;

  if (mainloop)
    return state;
  engine = e;
  mainloop = pa_threaded_mainloop_new ();
  if (!mainloop)
    {
      snprintf (err, errlen, "cannot make a PulseAudio main loop");
      return state = AP_FAILED;
    }
  props = pa_proplist_new ();
  pa_proplist_sets (props, PA_PROP_APPLICATION_NAME, "pip-tui");
  context = pa_context_new_with_proplist (pa_threaded_mainloop_get_api (mainloop),
                                          "pip-tui", props);
  pa_proplist_free (props);
  if (!context)
    {
      pa_threaded_mainloop_free (mainloop);
      mainloop = NULL;
      snprintf (err, errlen, "cannot make a PulseAudio context");
      return state = AP_FAILED;
    }
  pa_context_set_state_callback (context, context_state_cb, NULL);
  state = AP_CONNECTING;

  /* While the main loop is not running, the engine lock is our own;
     once it runs, it is the main loop's.  Take ours so that no one
     uses the engine during the change.  */
  pthread_mutex_lock (&own_lock);
  pa_threaded_mainloop_lock (mainloop);
  timed_out = 0;
  deadline = pa_context_rttime_new (context,
                                    pa_rtclock_now () + AP_OPEN_TIMEOUT * PA_USEC_PER_SEC,
                                    deadline_cb, NULL);
  if (pa_context_connect (context, NULL, PA_CONTEXT_NOAUTOSPAWN, NULL) < 0
      || pa_threaded_mainloop_start (mainloop) < 0)
    {
      snprintf (err, errlen, "%s", pa_strerror (pa_context_errno (context)));
      goto fail;
    }
  for (;;)
    {
      pa_context_state_t st = pa_context_get_state (context);
      if (st == PA_CONTEXT_READY)
        break;
      if (!PA_CONTEXT_IS_GOOD (st))
        {
          snprintf (err, errlen, "%s", pa_strerror (pa_context_errno (context)));
          goto fail;
        }
      if (timed_out)
        {
          snprintf (err, errlen, "the sound server did not answer");
          goto fail;
        }
      pa_threaded_mainloop_wait (mainloop);
    }
  for (int i = 0; i < AE_STREAMS; i++)
    if (!open_stream (i, err, errlen))
      goto fail;
  free_deadline ();
  memset (underflows, 0, sizeof underflows);
  timer = pa_context_rttime_new (context, pa_rtclock_now () + 10 * PA_USEC_PER_MSEC,
                                 timer_cb, NULL);
  state = AP_READY;
  pa_threaded_mainloop_unlock (mainloop);

  feeder_running = 1;
  if (pthread_create (&feeder, NULL, feeder_main, NULL) != 0)
    {
      feeder_running = 0;
      pthread_mutex_unlock (&own_lock);
      snprintf (err, errlen, "cannot start the feeder thread");
      ap_close ();
      return state = AP_FAILED;
    }
  pthread_mutex_unlock (&own_lock);
  return state;

 fail:
  teardown ();
  pa_threaded_mainloop_unlock (mainloop);
  pa_threaded_mainloop_stop (mainloop);
  pa_threaded_mainloop_free (mainloop);
  mainloop = NULL;
  pthread_mutex_unlock (&own_lock);
  return state = AP_FAILED;
}

void
ap_close (void)
{
  if (feeder_running)
    {
      pthread_mutex_lock (&feeder_lock);
      feeder_running = 0;
      pthread_cond_signal (&feeder_cond);
      pthread_mutex_unlock (&feeder_lock);
      pthread_join (feeder, NULL);
    }
  if (mainloop)
    {
      pthread_mutex_lock (&own_lock);
      pa_threaded_mainloop_lock (mainloop);
      teardown ();
      pa_threaded_mainloop_unlock (mainloop);
      pa_threaded_mainloop_stop (mainloop);
      pa_threaded_mainloop_free (mainloop);
      mainloop = NULL;
      pthread_mutex_unlock (&own_lock);
    }
  state = AP_CLOSED;
}

ap_state_t
ap_state (void)
{
  return state;
}

int
ap_is_open (void)
{
  return mainloop != NULL;
}

void
ap_lock (void)
{
  pthread_mutex_lock (&own_lock);
  if (mainloop)
    pa_threaded_mainloop_lock (mainloop);
}

void
ap_unlock (void)
{
  if (mainloop)
    pa_threaded_mainloop_unlock (mainloop);
  pthread_mutex_unlock (&own_lock);
}

int64_t
ap_underflows (ae_stream s)
{
  return underflows[s];
}

void
ap_flush (ae_stream s)
{
  if (streams[s] && pa_stream_get_state (streams[s]) == PA_STREAM_READY)
    {
      pa_operation *o = pa_stream_flush (streams[s], NULL, NULL);
      if (o)
        pa_operation_unref (o);
    }
}

int64_t
ap_latency (ae_stream s)
{
  pa_usec_t usec;
  int negative = 0;
  if (!streams[s] || pa_stream_get_state (streams[s]) != PA_STREAM_READY
      || pa_stream_get_latency (streams[s], &usec, &negative) < 0 || negative)
    return 0;
  return (int64_t) (usec * AE_RATE / PA_USEC_PER_SEC);
}

#else /* !HAVE_PULSE */

ap_state_t
ap_open (ae_engine *e, char *err, size_t errlen)
{
  (void) e;
  snprintf (err, errlen, "pip-tui was built without libpulse");
  return AP_FAILED;
}

void ap_close (void) {}
ap_state_t ap_state (void) { return AP_CLOSED; }
int ap_is_open (void) { return 0; }
void ap_lock (void) { pthread_mutex_lock (&own_lock); }
void ap_unlock (void) { pthread_mutex_unlock (&own_lock); }
void ap_wake_feeder (void) {}
int64_t ap_underflows (ae_stream s) { (void) s; return 0; }
void ap_flush (ae_stream s) { (void) s; }
int64_t ap_latency (ae_stream s) { (void) s; return 0; }

#endif
