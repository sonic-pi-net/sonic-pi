// SPDX-License-Identifier: AGPL-3.0-or-later
// The runtime's C API: the functions a host calls to drive one runtime. Two files implement it, and a program links
// one of the two:
//
//   sp_host.c     calls mruby directly. The wasm modules are built from it, and so are the native builds that the
//                 sanitizers and the fuzzers run.
//   sp_module.c   forwards each call into the host module (sp_host.c and mruby compiled to WebAssembly, translated
//                 to C by wasm2c and compiled as native code), so mruby reads and writes only the module's memory.
//                 Native hosts ship this one.
//
// Each function is documented at its definition in sp_host.c. A runtime belongs to one thread: sp_open() makes the
// new runtime the calling thread's current runtime, and every function below acts on the calling thread's current
// runtime.
#ifndef SP_HOST_H
#define SP_HOST_H
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

typedef struct sp_host sp_host;

// ── Opening and closing a runtime ──────────────────────────────────────────────────────────────────────────────
sp_host *sp_open(void);
void sp_use(sp_host *h);
void sp_close(sp_host *h);
void sp_abandon(sp_host *h);
int sp_init(void);
const char *sp_version(void);

// ── Random tables, synths and samples ──────────────────────────────────────────────────────────────────────────
int sp_install_table(const char *source, const uint8_t *bytes, int len);
const char *sp_install_synth(const char *json);
int sp_set_samples_dir(const char *dir);
int sp_install_sample(const char *path, int num_frames, int num_chans, int sample_rate, const double *onsets, int num_onsets);
const char *sp_synthdef_for(const char *name, int fx);
// A sample file's buffer number in the engine, numbering it if it has none: for a host that loads a sample before
// a program asks for it. -1 on failure. Numbering one may free others to make room for it (sp_sample_room), by
// words to the host in the outbox, which this call empties first.
int sp_buffer_for(const char *file);
// How many bytes of samples the host's engine can hold at once, as 32-bit float frames. From this call on a load
// that would take the runtime's samples past it first frees the least recently played that are not sounding, each
// by a word to the host (/sonic-pi/sample_free), until it fits (scheduler.rb EngineIds). 0, and until it is called:
// no figure, and the runtime frees nothing by itself.
void sp_sample_room(double bytes);
// The engine has refused the load of buffer `bufnum` because its area for samples is full, whatever the runtime's
// sum said. Frees the least recently played sample that is not sounding and is not that buffer's, by a word to the
// host in the outbox, which this call empties first. 1 if one was freed, and the host asks for its load again; 0 if
// there was none to free. `now` is the host's clock, as sp_tick takes it: what has stopped sounding by then can go,
// though the runtime has not been ticked since.
int sp_make_sample_room(int bufnum, double now);

// ── Tracing one program ────────────────────────────────────────────────────────────────────────────────────────
const char *sp_trace(const char *code, const char *file);

// ── Live session ───────────────────────────────────────────────────────────────────────────────────────────────
int sp_live_boot(void);
int sp_run(const char *code, double now);
int sp_run_group(const char *code, double now, int group);
void sp_stop_group(int group, double fade, double now);
void sp_stop_subtree(int uid, double fade, double now);
void sp_stop_run(int job, double fade, double now);
void sp_group_under(int group, int parent);
double sp_tick(double now);
void sp_live_stop_after(double seconds);
void sp_set_link_bpm(double bpm, double at);
void sp_set_link_grid(double bpm, double at, double beat);
void sp_set_link_playing(int playing, double now, double since);
void sp_cue(const char *address, const char *nums, double now);
void sp_gamepad(const char *address, const char *vals, double now);
// A report from the engine about one of its nodes: /n_go, /n_end, /n_on, /n_off or /n_move, or
// /supersonic/node/refused when the engine failed to make the node (SP_NODE_REFUSED). The engine sends them to a client
// that has sent /notify. `id` is the node's id in the engine, and `at` is the time the engine wrote the report, on
// the session's clock. The runtime records the report on the node it made with that id.
enum { SP_NODE_GO = 0, SP_NODE_END = 1, SP_NODE_ON = 2, SP_NODE_OFF = 3, SP_NODE_MOVE = 4, SP_NODE_REFUSED = 5 };
void sp_node_event(int kind, int id, double at);
// The host's engine reports its nodes and the host passes every report in (sp_node_event). From this call on a
// sound is over a fixed delay after the engine's report of its end (Scheduler#sound_end). Without it, as for a
// host with no engine, a sound is over at the end the runtime works out from its envelope. sp_live_boot turns it
// off again.
void sp_follow_node_reports(int on);
double sp_set_time_warp(double seconds);
// The host's Volume (0 to 1) and Drive (a gain, 1 leaving the mix as it is): the studio's mixer at once. Each fills
// the outbox: drain it after.
void sp_set_volume(double volume);
void sp_set_drive(double gain);
double sp_sched_ahead(void);
void sp_hold(double seconds);
const double *sp_process_table(double now);
int sp_process_table_len(void);
double sp_table_changes_at(double now);
void sp_stop_job(int job);
void sp_stop_all(void);
void sp_silence(double fade, double since, double now);
void sp_engine_lost(void);
const uint8_t *sp_out_ptr(void);
int sp_out_len(void);
void sp_gc_when_idle(void);
int sp_gc_step(void);
double sp_gc_interrupted(void);
// Evaluates Ruby code in the runtime. Hosts use it to apply settings ("SonicPi.sched_ahead = 0.1"). Returns NULL on
// success, otherwise the error message.
const char *sp_eval(const char *code);

// ── Memory sandbox (sp_module.c) ───────────────────────────────────────────────────────────────────────────────
// Returns 1 if sp_module.c implements this API, so the runtime runs inside the host module. Returns 0 if sp_host.c
// is linked directly.
int sp_fenced(void);
// Sets the memory limit of the calling thread's runtime, in bytes. When a program needs more, mruby raises
// NoMemoryError and the runtime keeps running. Does nothing if sp_fenced() is 0.
void sp_limit_memory(uint64_t bytes);
// Returns the reason the calling thread's runtime trapped, or NULL if it has not. The module traps when it reads or
// writes outside its memory, nests calls too deep or executes an `unreachable` instruction. That happens only if
// mruby has a bug. After a trap, every function above returns the value it returns for a thread with no runtime,
// and does not enter the module. The host should close the runtime and open a new one. Always NULL if sp_fenced()
// is 0.
const char *sp_fault(void);
// Returns the number of bytes of memory the calling thread's runtime has now. Returns 0 if sp_fenced() is 0.
uint64_t sp_memory(void);
// For tests: makes the calling thread's runtime trap by reading far outside its memory, as a memory bug in mruby
// could. Does nothing if sp_fenced() is 0, because the host process itself would then make the read.
void sp_test_fault(void);

// ── File access, implemented by the host ───────────────────────────────────────────────────────────────────────
// lib/sonic_pi/native.rb calls these functions through SonicPi::Native. `host` is the pointer the host passed to
// sp_set_user(). sp_host_describe_sample() returns 1 and fills `facts`, or returns 0 if `path` is not a sound file
// the host can read. Each function that returns int32_t keeps its result in the host and returns the result's size
// in bytes, or -1 if `dir` is not a folder or the file cannot be read. sp_host_take() then copies the result to
// `into`. The host keeps one result at a time, so the runtime calls sp_host_take() before the next function.
void sp_set_user(void *host);
int sp_host_has_files(void *host);
int sp_host_describe_sample(void *host, const char *path, int64_t facts[3]);   // facts: frames, channels, sample rate
int32_t sp_host_list_sound_files(void *host, const char *dir, int recursive);  // paths, each NUL-terminated
int32_t sp_host_list_synthdefs(void *host, const char *dir);                   // .scsyndef paths in dir and subfolders
int32_t sp_host_expand_path(void *host, const char *path);                     // the normalised path (~ expanded)
int32_t sp_host_sample_onsets(void *host, const char *path);                   // onset times in seconds, as doubles
void sp_host_take(void *host, void *into, int32_t size);

#ifdef __cplusplus
}
#endif
#endif
