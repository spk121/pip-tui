/* audio-pulse.h -- the audio engine's connection to PulseAudio

   ap_open starts PulseAudio's threaded main loop, which renders the
   four streams with ae_render, and the feeder thread, which calls
   ae_feed.  Until then, and after ap_close, nothing drives the engine
   but the program, as the tests do.

   ap_lock and ap_unlock are the engine lock of audio-engine.h: the
   main loop's lock while it runs, or a mutex of its own otherwise.  */

#ifndef PIPTUI_AUDIO_PULSE_H
#define PIPTUI_AUDIO_PULSE_H

#include <stddef.h>
#include <stdint.h>

#include "audio-engine.h"

typedef enum {
  AP_CLOSED,
  AP_CONNECTING,
  AP_READY,
  AP_FAILED
} ap_state_t;

/* Connect E to the sound server.  Return the state reached: AP_READY,
   or AP_FAILED with the reason in ERR.  */
ap_state_t ap_open (ae_engine *e, char *err, size_t errlen);
void ap_close (void);
ap_state_t ap_state (void);
int ap_is_open (void);

void ap_lock (void);
void ap_unlock (void);

/* Tell the feeder that there may be work: a command, or room in a
   ring buffer.  */
void ap_wake_feeder (void);

/* The number of times the server ran out of a stream's frames.  */
int64_t ap_underflows (ae_stream s);

/* Drop the frames of stream S that the server holds but has not
   played, so that a cut is heard at once.  With the engine lock.  */
void ap_flush (ae_stream s);

/* How many frames of stream S are written but not yet heard.  With
   the engine lock.  */
int64_t ap_latency (ae_stream s);

#endif
