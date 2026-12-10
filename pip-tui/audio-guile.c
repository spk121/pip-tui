/* audio-guile.c -- the Guile bindings of pip-tui's audio engine

   These are the procedures with names starting with % that
   (pip-tui audio) wraps.  Times here are in frames at 48 kHz; the
   module converts them from seconds.

   Every call into the engine holds the engine lock of audio-engine.h,
   which audio-pulse.c provides.  So does the finalizer of samples,
   which Guile may run on another thread.

   Until %audio-open connects the engine to the sound server, the
   program drives it by hand with %audio-feed and %audio-render, as the
   tests do; while it is connected, they refuse.  */

#include <libguile.h>
#include <float.h>
#include <pthread.h>
#include <string.h>

#include "audio-engine.h"
#include "audio-chiptune.h"
#include "audio-pulse.h"
#include "visibility.h"

static ae_engine *engine;
static SCM sample_type;
static SCM tune_type;

#define LOCK() ap_lock ()
#define UNLOCK() ap_unlock ()

static SCM sym_music, sym_voice, sym_ambient, sym_effects;
static SCM sym_finished, sym_stopped, sym_skipped, sym_failed;
static SCM sym_music_started, sym_music_ended, sym_voice_started, sym_voice_ended;
static SCM sym_closed, sym_connecting, sym_ready;

static void
refuse_if_open (const char *who)
{
  if (ap_is_open ())
    scm_misc_error (who, "the audio engine is connected to the sound server",
                    SCM_EOL);
}

static ae_stream
scm_to_stream (SCM s, const char *who)
{
  if (scm_is_eq (s, sym_music))
    return AE_MUSIC;
  if (scm_is_eq (s, sym_voice))
    return AE_VOICE;
  if (scm_is_eq (s, sym_ambient))
    return AE_AMBIENT;
  if (scm_is_eq (s, sym_effects))
    return AE_EFFECTS;
  scm_wrong_type_arg_msg (who, 1, s, "music, voice, ambient or effects");
  return AE_MUSIC;
}

static ae_player_id
scm_to_player (SCM s, const char *who)
{
  if (scm_is_eq (s, sym_music))
    return AE_PLAYER_MUSIC;
  if (scm_is_eq (s, sym_voice))
    return AE_PLAYER_VOICE;
  scm_wrong_type_arg_msg (who, 1, s, "music or voice");
  return AE_PLAYER_MUSIC;
}

static int
scm_to_slot (SCM s)
{
  return (int) scm_to_signed_integer (s, 0, AE_LOOP_SLOTS - 1);
}

/* The most frames a time may be: about 3000 years, so that sums of
   times cannot overflow.  */
#define MAX_FRAMES (INT64_C (1) << 52)

/* N, a number of frames from 0 to MAX_FRAMES: a time, or the length of
   a fade or a ramp.  */
static int64_t
frames_arg (SCM n, int pos, const char *who)
{
  int64_t f = scm_to_int64 (n);
  if (f < 0 || f > MAX_FRAMES)
    scm_out_of_range_pos (who, n, scm_from_int (pos));
  return f;
}

/* X, a real number from LO to HI.  NaN is in no range.  */
static double
real_arg (SCM x, double lo, double hi, int pos, const char *who)
{
  double d;
  if (!scm_is_real (x))
    scm_wrong_type_arg (who, pos, x);
  d = scm_to_double (x);
  if (!(d >= lo && d <= hi))
    scm_out_of_range_pos (who, x, scm_from_int (pos));
  return d;
}

/* A gain: finite, and not negative.  */
static float
gain_arg (SCM x, int pos, const char *who)
{
  return (float) real_arg (x, 0.0, FLT_MAX, pos, who);
}

/* S, a string with no NUL, which C would cut short, in the locale's
   encoding.  Free it after use.  */
static char *
c_string_arg (SCM s, int pos, const char *who)
{
  size_t n;
  if (!scm_is_string (s))
    scm_wrong_type_arg (who, pos, s);
  n = scm_c_string_length (s);
  for (size_t i = 0; i < n; i++)
    if (SCM_CHAR (scm_c_string_ref (s, i)) == 0)
      scm_misc_error (who, "the string has a NUL in it: ~S", scm_list_1 (s));
  return scm_to_locale_string (s);
}

/****************************************************************/
/* Tunes */

static void
finalize_tune (SCM obj)
{
  ae_tune *t = scm_foreign_object_ref (obj, 0);
  if (t)
    {
      ae_tune_unref (t);
      scm_foreign_object_set_x (obj, 0, NULL);
    }
}

static ae_tune *
scm_to_tune (SCM obj)
{
  scm_assert_foreign_object_type (tune_type, obj);
  return scm_foreign_object_ref (obj, 0);
}

static SCM
g_tune_new (void)
{
  ae_tune *t = ae_tune_new ();
  if (!t)
    scm_misc_error ("make-tune", "out of memory", SCM_EOL);
  return scm_make_foreign_object_1 (tune_type, t);
}

/* PARAMS is a list: attack, decay, sustain and release in seconds; the
   initial, attack, sustain and release frequencies; the attack and
   sustain levels; the duty; 1 for a sine wave or 0 for a square one;
   and #t for noise.  */
static SCM
g_tune_note (SCM tune, SCM voice, SCM start, SCM params)
{
  static const char who[] = "%tune-note!";
  ae_tune *t = scm_to_tune (tune);
  ae_note n;
  double v[11];
  SCM p = params;
  if (scm_ilength (params) != 13)
    scm_wrong_type_arg_msg (who, 4, params, "a list of 13 note parameters");
  for (int i = 0; i < 11; i++, p = scm_cdr (p))
    {
      /* A stage is at most a day long, so that the length of the note
         in frames fits; a frequency is finite; a level and the duty
         are from 0 to 1.  */
      double hi = i < 4 ? 86400.0 : i < 8 ? DBL_MAX : 1.0;
      v[i] = real_arg (scm_car (p), 0.0, hi, 4, who);
    }
  n.voice = (int) scm_to_signed_integer (voice, 0, AE_TUNE_VOICES - 1);
  n.start = frames_arg (start, 3, who);
  n.attack = v[0];
  n.decay = v[1];
  n.sustain = v[2];
  n.release = v[3];
  n.f_initial = v[4];
  n.f_attack = v[5];
  n.f_sustain = v[6];
  n.f_release = v[7];
  n.a_attack = v[8];
  n.a_sustain = v[9];
  n.duty = v[10];
  n.wave = scm_to_signed_integer (scm_car (p), 0, 1) ? AE_WAVE_SINE : AE_WAVE_SQUARE;
  n.noise = scm_is_true (scm_cadr (p));
  return scm_from_bool (ae_tune_add (t, &n));
}

static SCM
g_tune_commit (SCM tune, SCM frame)
{
  ae_tune *t = scm_to_tune (tune);
  ae_tune_commit (t, frames_arg (frame, 2, "%tune-commit!"));
  ap_wake_feeder ();
  return SCM_UNSPECIFIED;
}

static SCM
g_tune_end (SCM tune, SCM frame)
{
  ae_tune *t = scm_to_tune (tune);
  ae_tune_end (t, frames_arg (frame, 2, "%tune-end!"));
  ap_wake_feeder ();
  return SCM_UNSPECIFIED;
}

static SCM
g_tune_commit_point (SCM tune)
{
  return scm_from_int64 (ae_tune_commit_point (scm_to_tune (tune)));
}

static SCM
g_tune_length (SCM tune)
{
  int64_t n = ae_tune_length (scm_to_tune (tune));
  return n < 0 ? SCM_BOOL_F : scm_from_int64 (n);
}

/****************************************************************/
/* Samples */

static void
finalize_sample (SCM obj)
{
  ae_sample *s = scm_foreign_object_ref (obj, 0);
  if (s)
    {
      LOCK ();
      ae_sample_unref (s);
      UNLOCK ();
      scm_foreign_object_set_x (obj, 0, NULL);
    }
}

static ae_sample *
scm_to_sample (SCM obj)
{
  scm_assert_foreign_object_type (sample_type, obj);
  return scm_foreign_object_ref (obj, 0);
}

static SCM
g_sample_load (SCM path)
{
  char err[256];
  char *p = c_string_arg (path, 1, "%sample-load");
  ae_sample *s = ae_sample_load (p, err, sizeof err);
  free (p);
  if (!s)
    scm_misc_error ("sample-load!", "~A: ~A",
                    scm_list_2 (path, scm_from_locale_string (err)));
  return scm_make_foreign_object_1 (sample_type, s);
}

static SCM
g_file_duration (SCM path)
{
  int64_t frames;
  int rate;
  char *p = c_string_arg (path, 1, "%file-duration");
  int ok = ae_file_length (p, &frames, &rate);
  free (p);
  if (!ok)
    return SCM_BOOL_F;
  return scm_divide (scm_from_int64 (frames), scm_from_int (rate));
}

static SCM
g_sample_from_tune (SCM tune)
{
  ae_sample *s = ae_sample_from_tune (scm_to_tune (tune));
  if (!s)
    scm_misc_error ("sample-render!", "the tune has no end, or there is no memory",
                    SCM_EOL);
  return scm_make_foreign_object_1 (sample_type, s);
}

static SCM
g_sample_frames (SCM obj)
{
  return scm_from_int64 (ae_sample_length (scm_to_sample (obj)));
}

/****************************************************************/
/* The engine, driven by hand */

static SCM
g_reset (void)
{
  ae_engine *fresh;
  refuse_if_open ("%audio-reset!");
  /* Make the new engine first, so that the old is kept if it fails:
     every call takes ENGINE to be one.  */
  fresh = ae_engine_new ();
  if (!fresh)
    scm_misc_error ("%audio-reset!", "out of memory", SCM_EOL);
  LOCK ();
  ae_engine_free (engine);
  engine = fresh;
  UNLOCK ();
  return SCM_UNSPECIFIED;
}

static SCM
g_render (SCM stream, SCM n)
{
  ae_stream s = scm_to_stream (stream, "%audio-render");
  int64_t count = frames_arg (n, 2, "%audio-render");
  SCM bv;
  refuse_if_open ("%audio-render");
  bv = scm_c_make_bytevector (sizeof (float) * AE_CHANNELS * count);
  LOCK ();
  ae_render (engine, s, (float *) SCM_BYTEVECTOR_CONTENTS (bv), count);
  UNLOCK ();
  return bv;
}

static SCM
g_feed (void)
{
  /* The feeder takes no engine lock.  */
  refuse_if_open ("%audio-feed");
  return scm_from_bool (ae_feed (engine));
}

static SCM
g_take_events (void)
{
  SCM events = SCM_EOL;
  ae_event ev;
  for (;;)
    {
      int got;
      LOCK ();
      got = ae_take_event (engine, &ev);
      UNLOCK ();
      if (!got)
        break;
      if (ev.kind == AE_EVENT_STARTED)
        events = scm_cons (scm_list_2 (ev.player == AE_PLAYER_MUSIC
                                       ? sym_music_started : sym_voice_started,
                                       scm_from_int (ev.id)),
                           events);
      else
        {
          SCM reason = ev.reason == AE_FINISHED ? sym_finished
            : ev.reason == AE_STOPPED ? sym_stopped
            : ev.reason == AE_SKIPPED ? sym_skipped : sym_failed;
          events = scm_cons (scm_list_3 (ev.player == AE_PLAYER_MUSIC
                                         ? sym_music_ended : sym_voice_ended,
                                         scm_from_int (ev.id), reason),
                             events);
        }
    }
  return scm_reverse_x (events, SCM_EOL);
}

/****************************************************************/
/* Effects and loops */

static SCM
g_effect_play (SCM sample, SCM at, SCM gain, SCM pan)
{
  static const char who[] = "%effect-play";
  ae_sample *s = scm_to_sample (sample);
  /* A negative time is as soon as possible.  */
  int64_t a = scm_to_int64 (at);
  float g = gain_arg (gain, 3, who);
  float p = (float) real_arg (pan, -1.0, 1.0, 4, who);
  if (a > MAX_FRAMES)
    scm_out_of_range_pos (who, at, scm_from_int (2));
  LOCK ();
  ae_effect_play (engine, s, a, g, p);
  UNLOCK ();
  return SCM_UNSPECIFIED;
}

static SCM
g_effects_time (void)
{
  int64_t t;
  LOCK ();
  t = ae_effects_time (engine);
  UNLOCK ();
  return scm_from_int64 (t);
}

static SCM
g_loop_start (SCM slot, SCM sample, SCM gain, SCM fade)
{
  int i = scm_to_slot (slot);
  ae_sample *s = scm_to_sample (sample);
  float g = gain_arg (gain, 3, "%loop-start");
  int64_t f = frames_arg (fade, 4, "%loop-start");
  LOCK ();
  ae_loop_start (engine, i, s, g, f);
  UNLOCK ();
  return SCM_UNSPECIFIED;
}

static SCM
g_loop_stop (SCM slot, SCM fade)
{
  int i = scm_to_slot (slot);
  int64_t f = frames_arg (fade, 2, "%loop-stop");
  LOCK ();
  ae_loop_stop (engine, i, f);
  UNLOCK ();
  return SCM_UNSPECIFIED;
}

static SCM
g_loop_volume (SCM slot, SCM gain, SCM ramp)
{
  int i = scm_to_slot (slot);
  float g = gain_arg (gain, 2, "%loop-volume");
  int64_t r = frames_arg (ramp, 3, "%loop-volume");
  LOCK ();
  ae_loop_volume (engine, i, g, r);
  UNLOCK ();
  return SCM_UNSPECIFIED;
}

static SCM
g_loop_playing (SCM slot)
{
  int i = scm_to_slot (slot), playing;
  LOCK ();
  playing = ae_loop_playing (engine, i);
  UNLOCK ();
  return scm_from_bool (playing);
}

/****************************************************************/
/* Music and voice */

static SCM
id_or_false (int id)
{
  return id ? scm_from_int (id) : SCM_BOOL_F;
}

/* What scm_to_source allocates.  */
typedef struct {
  char *path;
  char **argv;
} source_mem;

static void
free_source_mem (void *data)
{
  source_mem *m = data;
  free (m->path);
  if (m->argv)
    {
      for (int i = 0; m->argv[i]; i++)
        free (m->argv[i]);
      free (m->argv);
    }
  m->path = NULL;
  m->argv = NULL;
}

/* SRC, a file name, a tune, or a command as a list of strings, as a
   source.  Call it inside a dynwind context, which frees *MEM however
   it is left.  */
static ae_source
scm_to_source (SCM src, source_mem *mem, const char *who)
{
  ae_source s = { NULL, NULL, NULL };
  mem->path = NULL;
  mem->argv = NULL;
  scm_dynwind_unwind_handler (free_source_mem, mem, SCM_F_WIND_EXPLICITLY);
  if (scm_is_string (src))
    s.path = mem->path = c_string_arg (src, 2, who);
  else if (SCM_IS_A_P (src, tune_type))
    s.tune = scm_to_tune (src);
  else if (scm_is_pair (src) && scm_ilength (src) > 0)
    {
      long n = scm_ilength (src);
      SCM l = src;
      for (long i = 0; i < n; i++, l = scm_cdr (l))
        if (!scm_is_string (scm_car (l)))
          scm_wrong_type_arg_msg (who, 2, src, "a command as a list of strings");
      /* Filled in one by one, so that what is freed is what was made.  */
      mem->argv = scm_calloc (sizeof (char *) * (size_t) (n + 1));
      l = src;
      for (long i = 0; i < n; i++, l = scm_cdr (l))
        mem->argv[i] = c_string_arg (scm_car (l), 2, who);
      s.argv = mem->argv;
    }
  else
    scm_wrong_type_arg_msg (who, 2, src, "a file name, a tune or a command");
  return s;
}

static SCM
g_player_play (SCM player, SCM src, SCM start, SCM fade)
{
  ae_player_id p = scm_to_player (player, "%player-play");
  int64_t st = frames_arg (start, 3, "%player-play");
  int64_t f = frames_arg (fade, 4, "%player-play");
  source_mem mem;
  ae_source s;
  int id;
  scm_dynwind_begin (0);
  s = scm_to_source (src, &mem, "%player-play");
  LOCK ();
  id = ae_player_play (engine, p, &s, st, f);
  ap_flush (p == AE_PLAYER_MUSIC ? AE_MUSIC : AE_VOICE);
  UNLOCK ();
  ap_wake_feeder ();
  scm_dynwind_end ();
  scm_remember_upto_here_1 (src);
  return id_or_false (id);
}

static SCM
g_player_queue (SCM player, SCM src, SCM start)
{
  ae_player_id p = scm_to_player (player, "%player-queue");
  int64_t st = frames_arg (start, 3, "%player-queue");
  source_mem mem;
  ae_source s;
  int id;
  scm_dynwind_begin (0);
  s = scm_to_source (src, &mem, "%player-queue");
  LOCK ();
  id = ae_player_queue (engine, p, &s, st);
  UNLOCK ();
  ap_wake_feeder ();
  scm_dynwind_end ();
  scm_remember_upto_here_1 (src);
  return id_or_false (id);
}

static SCM
g_player_skip (SCM player, SCM fade)
{
  ae_player_id p = scm_to_player (player, "%player-skip");
  int64_t f = frames_arg (fade, 2, "%player-skip");
  int id;
  LOCK ();
  id = ae_player_skip (engine, p, f);
  ap_flush (p == AE_PLAYER_MUSIC ? AE_MUSIC : AE_VOICE);
  UNLOCK ();
  ap_wake_feeder ();
  return id_or_false (id);
}

static SCM
g_player_stop (SCM player, SCM fade)
{
  ae_player_id p = scm_to_player (player, "%player-stop");
  int64_t f = frames_arg (fade, 2, "%player-stop");
  LOCK ();
  ae_player_stop (engine, p, f);
  ap_flush (p == AE_PLAYER_MUSIC ? AE_MUSIC : AE_VOICE);
  UNLOCK ();
  ap_wake_feeder ();
  return SCM_UNSPECIFIED;
}

static SCM
g_player_volume (SCM player, SCM gain, SCM ramp)
{
  ae_player_id p = scm_to_player (player, "%player-volume");
  float g = gain_arg (gain, 2, "%player-volume");
  int64_t r = frames_arg (ramp, 3, "%player-volume");
  LOCK ();
  ae_player_volume (engine, p, g, r);
  UNLOCK ();
  return SCM_UNSPECIFIED;
}

static SCM
g_player_position (SCM player)
{
  ae_player_id p = scm_to_player (player, "%player-position");
  int id, playing;
  int64_t frame;
  LOCK ();
  playing = ae_player_position (engine, p, &id, &frame);
  if (playing)
    {
      /* What is heard is behind what is rendered by what the server
         holds, though not before the source's first frame.  */
      int64_t first = frame;
      ae_player_first_frame (engine, p, &first);
      frame -= ap_latency (p == AE_PLAYER_MUSIC ? AE_MUSIC : AE_VOICE);
      if (frame < first)
        frame = first;
    }
  UNLOCK ();
  return playing ? scm_cons (scm_from_int (id), scm_from_int64 (frame)) : SCM_BOOL_F;
}

static SCM
g_player_underruns (SCM player)
{
  ae_player_id p = scm_to_player (player, "%player-underruns");
  int64_t n;
  LOCK ();
  n = ae_player_underruns (engine, p);
  UNLOCK ();
  return scm_from_int64 (n);
}

static SCM
g_voice_duck (SCM level, SCM ramp)
{
  float l = (float) real_arg (level, 0.0, 1.0, 1, "%voice-duck");
  int64_t r = frames_arg (ramp, 2, "%voice-duck");
  LOCK ();
  ae_voice_duck (engine, l, r);
  UNLOCK ();
  return SCM_UNSPECIFIED;
}

/****************************************************************/
/* The sound server */

static SCM
state_symbol (ap_state_t st)
{
  switch (st)
    {
    case AP_CONNECTING: return sym_connecting;
    case AP_READY: return sym_ready;
    case AP_FAILED: return sym_failed;
    default: return sym_closed;
    }
}

static SCM
g_open (void)
{
  char err[256] = "";
  ap_state_t st = ap_open (engine, err, sizeof err);
  if (st == AP_FAILED)
    return scm_list_2 (sym_failed, scm_from_locale_string (err));
  return state_symbol (st);
}

static SCM
g_close (void)
{
  ap_close ();
  /* Stop the music and voice, and with no feeder thread now, carry out
     the stops here, so that a command that plays is killed rather than
     left blocked on its pipe.  */
  LOCK ();
  ae_player_stop (engine, AE_PLAYER_MUSIC, 0);
  ae_player_stop (engine, AE_PLAYER_VOICE, 0);
  ae_feed (engine);
  UNLOCK ();
  return SCM_UNSPECIFIED;
}

static SCM
g_state (void)
{
  return state_symbol (ap_state ());
}

static SCM
g_underflows (SCM stream)
{
  ae_stream s = scm_to_stream (stream, "%audio-underflows");
  int64_t n;
  LOCK ();
  n = ap_underflows (s);
  UNLOCK ();
  return scm_from_int64 (n);
}

/****************************************************************/

void pip_audio_init (void);

BIDI_HELPER_DLL_EXPORT void
pip_audio_init (void)
{
  engine = ae_engine_new ();
  if (!engine)
    scm_misc_error ("pip_audio_init", "out of memory", SCM_EOL);

  sample_type = scm_make_foreign_object_type (scm_from_utf8_symbol ("audio-sample"),
                                              scm_list_1 (scm_from_utf8_symbol ("ptr")),
                                              finalize_sample);
  tune_type = scm_make_foreign_object_type (scm_from_utf8_symbol ("audio-tune"),
                                            scm_list_1 (scm_from_utf8_symbol ("ptr")),
                                            finalize_tune);
  sym_music = scm_from_utf8_symbol ("music");
  sym_voice = scm_from_utf8_symbol ("voice");
  sym_ambient = scm_from_utf8_symbol ("ambient");
  sym_effects = scm_from_utf8_symbol ("effects");
  sym_finished = scm_from_utf8_symbol ("finished");
  sym_stopped = scm_from_utf8_symbol ("stopped");
  sym_skipped = scm_from_utf8_symbol ("skipped");
  sym_failed = scm_from_utf8_symbol ("failed");
  sym_music_started = scm_from_utf8_symbol ("audio-music-started");
  sym_music_ended = scm_from_utf8_symbol ("audio-music-ended");
  sym_voice_started = scm_from_utf8_symbol ("audio-voice-started");
  sym_voice_ended = scm_from_utf8_symbol ("audio-voice-ended");
  sym_closed = scm_from_utf8_symbol ("closed");
  sym_connecting = scm_from_utf8_symbol ("connecting");
  sym_ready = scm_from_utf8_symbol ("ready");

  scm_c_define ("%audio-rate", scm_from_int (AE_RATE));
  scm_c_define_gsubr ("%audio-open", 0, 0, 0, g_open);
  scm_c_define_gsubr ("%audio-close", 0, 0, 0, g_close);
  scm_c_define_gsubr ("%audio-state", 0, 0, 0, g_state);
  scm_c_define_gsubr ("%audio-underflows", 1, 0, 0, g_underflows);
  scm_c_define_gsubr ("%audio-reset!", 0, 0, 0, g_reset);
  scm_c_define_gsubr ("%audio-render", 2, 0, 0, g_render);
  scm_c_define_gsubr ("%audio-feed", 0, 0, 0, g_feed);
  scm_c_define_gsubr ("%audio-take-events", 0, 0, 0, g_take_events);
  scm_c_define_gsubr ("%sample-load", 1, 0, 0, g_sample_load);
  scm_c_define_gsubr ("%sample-frames", 1, 0, 0, g_sample_frames);
  scm_c_define_gsubr ("%file-duration", 1, 0, 0, g_file_duration);
  scm_c_define_gsubr ("%sample-from-tune", 1, 0, 0, g_sample_from_tune);
  scm_c_define_gsubr ("%tune-new", 0, 0, 0, g_tune_new);
  scm_c_define_gsubr ("%tune-note!", 4, 0, 0, g_tune_note);
  scm_c_define_gsubr ("%tune-commit!", 2, 0, 0, g_tune_commit);
  scm_c_define_gsubr ("%tune-end!", 2, 0, 0, g_tune_end);
  scm_c_define_gsubr ("%tune-commit-point", 1, 0, 0, g_tune_commit_point);
  scm_c_define_gsubr ("%tune-length", 1, 0, 0, g_tune_length);
  scm_c_define_gsubr ("%effect-play", 4, 0, 0, g_effect_play);
  scm_c_define_gsubr ("%effects-time", 0, 0, 0, g_effects_time);
  scm_c_define_gsubr ("%loop-start", 4, 0, 0, g_loop_start);
  scm_c_define_gsubr ("%loop-stop", 2, 0, 0, g_loop_stop);
  scm_c_define_gsubr ("%loop-volume", 3, 0, 0, g_loop_volume);
  scm_c_define_gsubr ("%loop-playing?", 1, 0, 0, g_loop_playing);
  scm_c_define_gsubr ("%player-play", 4, 0, 0, g_player_play);
  scm_c_define_gsubr ("%player-queue", 3, 0, 0, g_player_queue);
  scm_c_define_gsubr ("%player-skip", 2, 0, 0, g_player_skip);
  scm_c_define_gsubr ("%player-stop", 2, 0, 0, g_player_stop);
  scm_c_define_gsubr ("%player-volume", 3, 0, 0, g_player_volume);
  scm_c_define_gsubr ("%player-position", 1, 0, 0, g_player_position);
  scm_c_define_gsubr ("%player-underruns", 1, 0, 0, g_player_underruns);
  scm_c_define_gsubr ("%voice-duck", 2, 0, 0, g_voice_duck);
}
