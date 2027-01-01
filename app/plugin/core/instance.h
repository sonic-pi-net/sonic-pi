// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//
// One Sonic Pi inside a plugin: an engine the host renders (SuperSonic's
// scsynth on Clockwork, attached rather than booted on a device), the front
// that loads samples and synthdefs for it, and the language runtime, driven
// as the desktop app drives it. Nothing here is shared with another
// instance in the process: each has its own engine, front, runtime and
// threads.
//
// Threads: render() is the host's audio thread's alone. The rest is any
// thread but that one: new() and free() block (the runtime boots, the
// threads end), the verbs return at once. What the instance says arrives on
// its own threads through the listener.
#pragma once
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

typedef struct SpInstance SpInstance;

typedef struct SpInstanceConfig {
    uint32_t    struct_bytes;   /* sizeof(SpInstanceConfig) */
    double      sample_rate;
    uint32_t    max_frames;     /* the most frames one render will ask for */
    const char* resources;      /* synthdefs/, samples/, buffers/ (the bundle's Resources) */
    double      time_origin_ntp; /* Time is an origin + frames rendered / sample_rate, live and offline, and no
                                  * clock is read after the start. 0: live. The origin is the wall clock as the
                                  * instance starts, and the Sonic Pi code runs on a thread of its own, woken as
                                  * the audio reaches its time. Non-zero: offline, from this origin. Each render
                                  * first runs the Sonic Pi code due up to the end of its buffer. Render may then
                                  * block, so it is for offline rendering and tests, not live audio. */
    uint64_t    group;          /* Instances with the same group are in one host. They keep one clock and start
                                 * from one timeline (Clockwork's clock_group), so `link` in each waits for the
                                 * same beat whether or not the host plays. 0: a live instance joins the
                                 * process's group; an offline instance joins none, and keeps the clock and
                                 * timeline it would have alone. */
} SpInstanceConfig;

/* NULL, with the reason in `why`, when it could not start. */
SpInstance* sp_instance_new(const SpInstanceConfig* config, char* why, uint32_t why_bytes);
void        sp_instance_free(SpInstance* instance);

/* How many synthdefs and samples the instance has asked for that have neither loaded nor failed. Any thread. */
uint32_t sp_instance_loading(SpInstance* instance);

/* The host's rate or largest buffer changed: not while render runs. 0 when the engine took it. */
int sp_instance_reconfigure(SpInstance* instance, double sample_rate, uint32_t max_frames);

/* `frames` frames into out[0..out_channels), from in[0..in_channels). The audio thread's. */
uint32_t sp_instance_render(SpInstance* instance, float* const* out, uint32_t out_channels,
                            const float* const* in, uint32_t in_channels, uint32_t frames);

/* The host's own transport at the next render's first frame, said before it on the audio thread. The instance's
 * tempo follows the host's, and (sp_instance_align_bars, on unless turned off) while the host plays its beat is the
 * host's: a program's `link` waits for the host's bar line, and with a longer quantum for that beat of the host's
 * song. A thread that is running when the host's beat jumps (the host starts, its playhead moves) is not moved: it
 * takes the host's beat when it next calls `link`. A program's `link_sync` waits for the host to play. */
typedef struct SpTransport {
    double  bpm;          /* its tempo; 0: it does not say */
    double  beat_in_bar;  /* where it is in its bar, in quarter notes; below 0: it does not say */
    int32_t playing;      /* 1 playing, 0 stopped; below 0: it does not say */
    int32_t meter_num;    /* its time signature; 0: it does not say */
    int32_t meter_den;
    double  block_time;   /* the host's own time for the next render's first frame: seconds on a clock that
                           * every instance in the group is given readings of. 0 or below: it does not say, and
                           * the engine reads the system's monotonic clock as it is called. Used only to tell
                           * which of the host's audio cycles a render is in, when an instance joins its
                           * group's clock. */
    double  song_beat;    /* where it is in its song, in quarter notes from the song's start; NaN: it does not
                           * say. With it the timeline's beat is the host's own number while the host plays, so a
                           * quantum longer than a bar (`link 8`) counts from the start of the host's song. */
} SpTransport;
void sp_instance_transport(SpInstance* instance, const SpTransport* transport);
/* Whether the host is exporting: rendering as fast as it can, not in time with an audio device. While it is, each
 * render of a live instance first runs the Sonic Pi code due up to the end of its buffer, and so may block. The
 * program carries on through a change either way. 0 as it starts. Call on the render thread, before the render. */
void sp_instance_exporting(SpInstance* instance, int on);
/* The host's MIDI. The instance has one port each way, `daw`, as Sonic Pi names it: a note the host hands in is the
 * cue "/midi:daw:<channel>/note_on" (and note_off, and the other channel messages), and what a program sends to
 * `daw`, or to every port, comes back to the host.
 *
 * In: one whole channel message (2 or 3 bytes, status first) for `frame` of the next render, from the render's
 * thread and before it. 1 when taken; 0 for bytes that are not one (system exclusive is not carried) or more than
 * the engine holds between renders.
 *
 * Out: after a render, copies up to `capacity` of the events a program sent that are due in that render into
 * `events`, in time order, each with its frame in the render, and returns how many it copied. Call again until it
 * returns fewer than `capacity`. Call on the render thread. Neither call allocates or waits. */
/* The clock group of the live instances in a process (SpInstanceConfig::group), and of what else in the process
 * keeps their time: any number but 0. */
enum { SP_HOST_GROUP = 1 };

typedef struct SpMidi
{
    uint32_t frame;
    uint8_t bytes[3];
    uint8_t length;
} SpMidi;
int sp_instance_midi_in(SpInstance* instance, const uint8_t* bytes, uint32_t length, uint32_t frame);
uint32_t sp_instance_midi_out(SpInstance* instance, SpMidi* events, uint32_t capacity);
/* Call after sp_instance_midi_out when the host has no MIDI output to send its events to (Ableton Live gives an Audio
 * Unit none), with the number of events dropped. Adds them to the instance's dropped count; within about 100 ms the
 * instance logs one line about it, from a thread other than the render thread. Call on the render thread: it only
 * adds to a counter. */
void sp_instance_midi_dropped(SpInstance* instance, uint32_t count);
/* The name of the host's port, in and out, as a program names it (port: "daw"). Any thread. */
const char* sp_midi_port(void);

/* Whether the instance's beat follows the host's (1, as it starts) or only its tempo (0). Any thread. */
void sp_instance_align_bars(SpInstance* instance, int on);
/* The global time warp, in milliseconds: every sound from then on is that much later, or, below 0, earlier: the
 * runtime's threads then run that much ahead of the audio. Any thread. */
void sp_instance_time_warp(SpInstance* instance, double ms);
/* Volume (0 to 1, after the main limiter) and Drive (a gain into it, 1 leaving the mix as it is), as the editor's strip
 * sets them: the studio's mixer at once, and again on a runtime started again. Any thread. */
void sp_instance_volume(SpInstance* instance, double volume);
void sp_instance_drive(SpInstance* instance, double gain);
/* For tests: makes the language runtime's module read outside its memory and trap, as a memory bug in mruby could.
 * RuntimeHost then boots a new runtime and calls runtimeStopped() (core/instance.cpp). Any thread. */
void sp_instance_break_runtime(SpInstance* instance);
/* For tests: makes the engine's module trap during its next block (clockwork_embed_test_trap), as a memory bug in
 * scsynth could. The instance then attaches a new engine (restartEngine in core/instance.cpp). Any thread. */
void sp_instance_break_engine(SpInstance* instance);

/* A program as a new run, in `group` (0: none in particular). */
void sp_instance_run(SpInstance* instance, const char* code, int group);
/* As sp_instance_run, with a label (UTF-8) saying whose the run is: kept with the run's job and said to an editor
 * that opens later (SP_SAYS_OWNER). The label is the page's own: the instance does not read it. */
void sp_instance_run_as(SpInstance* instance, const char* code, int group, const char* label);
/* A buffer the host's transport starts and stops: its number, its code as it is to run, the group its runs go in
 * and the group that one hangs from, and the seconds its sounds take to fade when the host stops. */
typedef struct SpArmed {
    int buffer;
    int group;
    int parent;
    double fade;
    const char* code;
} SpArmed;
/* The armed buffers, in place of any said before: each runs when the host begins to play, and counts
 * its time from that moment, so its sounds are on the host's beats from there (what was due before the word of it
 * came goes out at once); its group stops when the host stops. The instance keeps its own copy, and
 * needs no editor for any of it. Any thread. */
void sp_instance_armed(SpInstance* instance, const SpArmed* armed, unsigned count);
/* Every run stops where it stands; what sounds fades out. With midi_all_notes_off (the page's "Send All Notes Off
 * on Stop" setting), also send All Notes Off to the host's MIDI port on all 16 channels. */
void sp_instance_stop(SpInstance* instance, int midi_all_notes_off);
/* A run (by its job) or a group stops, its sounds faded over `fade` seconds; the rest play on. */
void sp_instance_stop_run(SpInstance* instance, int job, double fade);
void sp_instance_stop_group(SpInstance* instance, int group, double fade);
/* A group sits under another: stopping the parent stops it too. */
void sp_instance_group_under(SpInstance* instance, int group, int parent);

/* What the instance says, each a kind and its bytes:
 *   SP_SAYS_RECORD  # one of the runtime's records for the page (OSC: /sonic-pi/<kind> ...)
 *   SP_SAYS_LOG     # a line of the instance's own for the System log's Host tab (UTF-8)
 *   SP_SAYS_STATE   1 byte: 1 while something runs, 0 once everything has ended
 *   SP_SAYS_RUN     4 bytes: a run's job id (int32), as it starts; -1 when it did not
 *   SP_SAYS_ERROR   a line the player must see (UTF-8): a sample or synth that would not load
 *   SP_SAYS_TABLE   the process table as it stands (doubles, the page's PROCESS_FIELDS a row), when it changed
 *   SP_SAYS_EARLIER what came before, for an editor that asked (sp_instance_earlier): the kind it was said as (1
 *                   byte), then the number and what was said, as above
 *   SP_SAYS_ENGINE  # a line of the engine's, for the SuperSonic tab (UTF-8)
 *   SP_SAYS_RUNTIME # a line of the runtime's, for the Runtime tab (UTF-8)
 *   SP_SAYS_LOADS   # what the runtime asked to load or free: address, number and name, tab-separated (UTF-8)
 *   SP_SAYS_TEMPO   two doubles: the tempo the instance now keeps (its host's), and 1 while the host plays, else 0
 *   SP_SAYS_CLOCK   one double: the instance's time (NTP seconds), as it moves and to an editor that asked. It is
 *                   the audio rendered so far, not the wall clock: the page times what it shows by it
 *   SP_SAYS_WARP    one double: the global time warp in milliseconds, sent when an editor calls
 *                   sp_instance_earlier. The instance keeps the warp while no editor is open
 *   SP_SAYS_ARMED   8 bytes: the job id (int32; -1 when it did not start) and the buffer (int32) of an armed
 *                   buffer's run, as the host's transport starts it
 *   SP_SAYS_OWNER   a labelled run's job id (int32) and its label (UTF-8), for an editor that asked
 *                   (sp_instance_earlier), ahead of the table. 15 is the editor's own (lib.rs SAYS_LICENCE)
 * #: the message starts with its number, a little-endian u64, counting what this instance has said that way. */
enum { SP_SAYS_RECORD = 1, SP_SAYS_LOG = 2, SP_SAYS_STATE = 3, SP_SAYS_RUN = 4, SP_SAYS_ERROR = 5, SP_SAYS_TABLE = 6,
       SP_SAYS_EARLIER = 7, SP_SAYS_ENGINE = 8, SP_SAYS_RUNTIME = 9, SP_SAYS_LOADS = 10, SP_SAYS_TEMPO = 11, SP_SAYS_WARP = 12, SP_SAYS_CLOCK = 13,
       SP_SAYS_ARMED = 14, SP_SAYS_OWNER = 16 };
typedef void (*SpInstanceListener)(void* ctx, uint32_t kind, const uint8_t* bytes, uint32_t size);

/* One listener at a time; NULL stops it. Returns once no call to the last one is under way. */
void sp_instance_listen(SpInstance* instance, SpInstanceListener listener, void* ctx);

/* What came before, to the listener as SP_SAYS_EARLIER: the last lines of the Log pane and the System log, the cues,
 * and the starts of the threads still running, in the order said. For an editor that has just opened. */
void sp_instance_earlier(SpInstance* instance);

/* The instance's number in this process (1, 2, ... as they are made), as the plugin's file log tags its lines. */
unsigned sp_instance_number(const SpInstance* instance);

/* A copy of the instance's engine for its page (Clockwork's clockwork_client_copy, read by js/lib/copy.js): `parts`
 * as CLOCKWORK_COPY_*, `wants` three u32 a want (source, slot, frames). The bytes written, or 0 when `out` holds
 * too few; with `out` NULL, the bytes it takes. On the page's thread, one call at a time. */
uint32_t sp_instance_copy(SpInstance* instance, uint32_t parts, const uint32_t* wants, uint32_t count,
                          void* out, uint32_t bytes);

#ifdef __cplusplus
}
#endif
