// SPDX-License-Identifier: AGPL-3.0-or-later
// Implements sp_host.h on top of the host module: sp_host.c and mruby compiled to WebAssembly, translated to C by
// wasm2c (scripts/build-runtime.sh --module) and compiled here as native code. A native host links this file in
// place of sp_host.c and mruby.
//
// mruby then reads and writes only the module's memory. The generated C bounds-checks every access to that memory,
// and the module can call no native code except its imports (the two "Imports" sections below). A memory-safety bug
// in mruby can then read or write only the module's memory, not the rest of the host process.
//
// Rules for this file:
//   - Treat every value from the module as untrusted. Convert a module pointer with at() or text(), which
//     range-check it against the module's memory. at() checks the pointer and its length together.
//   - When the module traps, only this runtime stops: the process keeps running. The module traps on an
//     out-of-bounds memory access, on calls nested deeper than SP_MODULE_CALL_DEPTH and on an `unreachable`
//     instruction. ENTER catches the trap and returns the function's failure value. After that, sp_fault() returns
//     the reason, no function enters the module again, and the host closes the runtime and opens a new one.
//   - sp_limit_memory() limits the module's memory. When a program needs more, mruby raises NoMemoryError.
#include "sp_module_config.h"

#include "sp_host.h"
#include "sp_module_gen.h"
#include "wasm-rt-impl.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#ifdef _WIN32
#include <windows.h>
#endif

// Default limit on the module's memory, in bytes. sp_limit_memory() changes it.
#define SP_MODULE_MEMORY_BYTES (256ull * 1024 * 1024)
#define PAGE_BYTES 65536ull

// wasm2c passes each import a context struct for its namespace ("env", "wasi_snapshot_preview1", "sp_host"). The
// structs defined here hold the sp_host that owns the module instance.
struct w2c_env { sp_host *h; };
// Every Emscripten module imports the same four WASI functions, and wasm2c gives them the same C names in every
// module. The plugin links this module and Clockwork's engine module into one binary, and its build.rs defines
// SP_SHARED_IMPORTS: Clockwork's sandbox_imports.c then defines those four for both modules, and we fill in its
// struct w2c_wasi__snapshot__preview1 (sandbox_imports.h) with this module's memory and the sp_host in ctx.
// Without SP_SHARED_IMPORTS (the runtime's checks in app/web, which have no engine) the four functions are
// defined below.
#ifdef SP_SHARED_IMPORTS
#include "sandbox_imports.h"
#define WASI_HOST(w) ((sp_host *)(w)->ctx)
// Output callback for Clockwork's fd_write. Copies the module's stdout and stderr text to the process's stdout and
// stderr, as this file's own fd_write does without SP_SHARED_IMPORTS.
static void write_output(void *ctx, int fd, const char *text, size_t len) {
  (void)ctx;
  fwrite(text, 1, len, fd == 1 ? stdout : stderr);
}
#else
struct w2c_wasi__snapshot__preview1 { sp_host *h; };
#define WASI_HOST(w) ((w)->h)
#endif
struct w2c_sp__host { sp_host *h; };

struct sp_host {
  w2c_spm module;                               // wasm2c's instance: memory, function table and globals
  struct w2c_env env;
  struct w2c_wasi__snapshot__preview1 wasi;
  struct w2c_sp__host calls;
  int live;                                     // 1 once wasm2c_spm_instantiate() has returned
  u32 inside;                                   // offset of the sp_host inside the module, from the module's sp_open()
  uint64_t cap;                                 // limit on the module's memory, in bytes (sp_limit_memory)
  void *user;                                   // pointer from sp_set_user(), passed to the sp_host_* functions
  const char *fault;                            // trap message once the module has trapped (sp_fault); else NULL
  double *table;                                // copy of the last process table (sp_process_table)
  size_t table_cap;
  int table_len;
  const uint8_t *out;                           // outbox pointer and length read by outbox(); valid while out_known
  int out_len, out_known;
};

static WASM_RT_THREAD_LOCAL sp_host *current;

// ── Module memory access ────────────────────────────────────────────────────────────────────────────────────────
// Returns a pointer to `len` bytes at offset `p` in the module's memory. Traps (WASM_RT_TRAP_OOB) if the range is
// not inside the memory.
static uint8_t *at(sp_host *h, u32 p, uint64_t len) {
  const wasm_rt_memory_t *m = &h->module.w2c_memory;
  if ((uint64_t)p > m->size || len > m->size - (uint64_t)p) wasm_rt_trap(WASM_RT_TRAP_OOB);
  return m->data + p;
}

// Returns the C string at offset `p` in the module's memory, or NULL if `p` is 0. Traps (WASM_RT_TRAP_OOB) if the
// string has no NUL before the end of the memory. The pointer is valid until the next call into the module.
static const char *text(sp_host *h, u32 p) {
  if (!p) return NULL;
  const wasm_rt_memory_t *m = &h->module.w2c_memory;
  if ((uint64_t)p >= m->size || !memchr(m->data + p, 0, (size_t)(m->size - p))) wasm_rt_trap(WASM_RT_TRAP_OOB);
  return (const char *)(m->data + p);
}

static u32 rd32(sp_host *h, u32 p) { u32 v; memcpy(&v, at(h, p, 4), 4); return v; }
static void wr32(sp_host *h, u32 p, u32 v) { memcpy(at(h, p, 4), &v, 4); }
static void wr64(sp_host *h, u32 p, u64 v) { memcpy(at(h, p, 8), &v, 8); }

// ── Imports: assert and abort, time, memory growth, stdout and stderr ───────────────────────────────────────────
// The Emscripten C library in the module imports thirteen functions: eight from "env" and five from
// "wasi_snapshot_preview1". They are its only access to the operating system.

static void trap_unreachable(void) { wasm_rt_trap(WASM_RT_TRAP_UNREACHABLE); }

void w2c_env_0x5F_assert_fail(struct w2c_env *e, u32 cond, u32 file, u32 line, u32 func) {
  const char *c = text(e->h, cond), *fl = text(e->h, file), *fn = text(e->h, func);
  fprintf(stderr, "sp_module: assertion failed in the module: %s (%s:%u, %s)\n", c ? c : "?", fl ? fl : "?", (unsigned)line, fn ? fn : "?");
  trap_unreachable();
}
void w2c_env_0x5Fabort_js(struct w2c_env *e) { (void)e; trap_unreachable(); }

// Reads the system clock: seconds and nanoseconds since 1970-01-01 UTC.
static void wall_clock(int64_t *sec, int64_t *nsec) {
#ifdef _WIN32
  FILETIME ft;
  GetSystemTimePreciseAsFileTime(&ft);
  uint64_t t = (((uint64_t)ft.dwHighDateTime << 32) | ft.dwLowDateTime) - 116444736000000000ull;   // 100 ns since 1601
  *sec = (int64_t)(t / 10000000ull);
  *nsec = (int64_t)(t % 10000000ull) * 100;
#else
  struct timespec ts;
  clock_gettime(CLOCK_REALTIME, &ts);
  *sec = (int64_t)ts.tv_sec;
  *nsec = (int64_t)ts.tv_nsec;
#endif
}

// Returns a monotonic clock reading in nanoseconds.
static uint64_t steady_clock(void) {
#ifdef _WIN32
  LARGE_INTEGER count, per_second;
  QueryPerformanceCounter(&count);
  QueryPerformanceFrequency(&per_second);
  // Convert the whole seconds and the remainder separately: c * 1000000000 would overflow 64 bits.
  uint64_t c = (uint64_t)count.QuadPart, f = (uint64_t)per_second.QuadPart;
  return (c / f) * 1000000000ull + (c % f) * 1000000000ull / f;
#else
  struct timespec ts;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  return (uint64_t)ts.tv_sec * 1000000000ull + (uint64_t)ts.tv_nsec;
#endif
}

// Converts `when` (seconds since 1970) to local time in `out` and sets `from_utc` to the local offset from UTC in
// seconds. Returns 0 if the conversion fails.
static int local_time(int64_t when, struct tm *out, int64_t *from_utc) {
#ifdef _WIN32
  __time64_t t = when;
  if (_localtime64_s(out, &t) != 0) return 0;
  struct tm as_utc = *out;
  *from_utc = (int64_t)_mkgmtime64(&as_utc) - when;
#else
  time_t t = (time_t)when;
  if (!localtime_r(&t, out)) return 0;
  *from_utc = (int64_t)out->tm_gmtoff;
#endif
  return 1;
}

static int utc_time(int64_t when, struct tm *out) {
#ifdef _WIN32
  __time64_t t = when;
  return _gmtime64_s(out, &t) == 0;
#else
  time_t t = (time_t)when;
  return gmtime_r(&t, out) != NULL;
#endif
}

f64 w2c_env_emscripten_date_now(struct w2c_env *e) {
  (void)e;
  int64_t sec, nsec;
  wall_clock(&sec, &nsec);
  return (f64)sec * 1000.0 + (f64)nsec / 1000000.0;
}

// Writes `t` at offset `p` in the layout of the module's struct tm: nine 32-bit ints, then tm_gmtoff at byte 36.
// With `local` 0 it writes only the first eight ints (tm_sec to tm_yday).
static void write_tm(sp_host *h, u32 p, const struct tm *t, int local, int64_t from_utc) {
  const int32_t v[9] = { t->tm_sec, t->tm_min, t->tm_hour, t->tm_mday, t->tm_mon, t->tm_year, t->tm_wday, t->tm_yday, t->tm_isdst };
  for (u32 i = 0; i < (local ? 9u : 8u); i++) wr32(h, p + 4 * i, (u32)v[i]);
  if (local) wr32(h, p + 36, (u32)(int32_t)from_utc);
}
void w2c_env_0x5Fgmtime_js(struct w2c_env *e, u64 when, u32 tm) {
  struct tm t;
  memset(&t, 0, sizeof t);
  if (utc_time((int64_t)when, &t)) write_tm(e->h, tm, &t, 0, 0);
}
void w2c_env_0x5Flocaltime_js(struct w2c_env *e, u64 when, u32 tm) {
  struct tm t;
  int64_t from_utc = 0;
  memset(&t, 0, sizeof t);
  if (local_time((int64_t)when, &t, &from_utc)) write_tm(e->h, tm, &t, 1, from_utc);
}
u64 w2c_env_0x5Fmktime_js(struct w2c_env *e, u32 tm) {
  struct tm t;
  memset(&t, 0, sizeof t);
  t.tm_sec = (int32_t)rd32(e->h, tm);
  t.tm_min = (int32_t)rd32(e->h, tm + 4);
  t.tm_hour = (int32_t)rd32(e->h, tm + 8);
  t.tm_mday = (int32_t)rd32(e->h, tm + 12);
  t.tm_mon = (int32_t)rd32(e->h, tm + 16);
  t.tm_year = (int32_t)rd32(e->h, tm + 20);
  t.tm_isdst = -1;
  const time_t when = mktime(&t);
  if (when == (time_t)-1) return (u64)(int64_t)-1;
  int64_t from_utc = 0;
  struct tm again;
  if (local_time((int64_t)when, &again, &from_utc)) write_tm(e->h, tm, &again, 1, from_utc);
  return (u64)(int64_t)when;
}
void w2c_env_0x5Ftzset_js(struct w2c_env *e, u32 timezone_p, u32 daylight_p, u32 std_name, u32 dst_name) {
  int64_t sec, nsec, from_utc = 0;
  struct tm t;
  wall_clock(&sec, &nsec);
  memset(&t, 0, sizeof t);
  local_time(sec, &t, &from_utc);
  wr32(e->h, timezone_p, (u32)(int32_t)-from_utc);
  wr32(e->h, daylight_p, 0);
  // The zone's name is not passed to the module: both names are "UTC". Times are computed from the offset.
  memcpy(at(e->h, std_name, 4), "UTC", 4);
  memcpy(at(e->h, dst_name, 4), "UTC", 4);
}

// emscripten_resize_heap: the module's allocator calls it when it needs the memory to be `wanted` bytes. It returns
// 0 if that is over the limit (h->cap) or the memory cannot grow; the module's malloc then fails and mruby raises
// NoMemoryError. Like Emscripten's JavaScript version, it grows the memory by a fifth of its size when `wanted` is
// less than that, so that the allocator does not call again for every page.
u32 w2c_env_emscripten_resize_heap(struct w2c_env *e, u32 wanted) {
  sp_host *h = e->h;
  wasm_rt_memory_t *m = &h->module.w2c_memory;
  if ((uint64_t)wanted > h->cap) return 0;
  uint64_t size = m->size + m->size / 5;
  if (size < wanted) size = wanted;
  if (size > h->cap) size = h->cap;
  const uint64_t pages = (size + PAGE_BYTES - 1) / PAGE_BYTES;
  if (pages <= m->pages) return 1;
  return wasm_rt_grow_memory(m, pages - m->pages) == (uint64_t)-1 ? 0 : 1;
}

#ifndef SP_SHARED_IMPORTS
u32 w2c_wasi__snapshot__preview1_clock_time_get(struct w2c_wasi__snapshot__preview1 *w, u32 id, u64 precision, u32 out) {
  (void)precision;
  if (id == 0) {
    int64_t sec, nsec;
    wall_clock(&sec, &nsec);
    wr64(w->h, out, (u64)sec * 1000000000ull + (u64)nsec);
  } else {
    wr64(w->h, out, steady_clock());
  }
  return 0;
}
// The module has no file system. Its only output is stdout (fd 1) and stderr (fd 2), which fd_write copies to the
// process's stdout and stderr. sp_host.c's report_exception() prints to stderr.
u32 w2c_wasi__snapshot__preview1_fd_close(struct w2c_wasi__snapshot__preview1 *w, u32 fd) { (void)w; (void)fd; return 0; }
#endif
u32 w2c_wasi__snapshot__preview1_fd_fdstat_get(struct w2c_wasi__snapshot__preview1 *w, u32 fd, u32 out) {
  if (fd > 2) return 8;                               // EBADF
  memset(at(WASI_HOST(w), out, 24), 0, 24);
  *at(WASI_HOST(w), out, 1) = 2;                      // a character device
  return 0;
}
#ifndef SP_SHARED_IMPORTS
u32 w2c_wasi__snapshot__preview1_fd_seek(struct w2c_wasi__snapshot__preview1 *w, u32 fd, u64 offset, u32 whence, u32 out) {
  (void)w; (void)fd; (void)offset; (void)whence; (void)out;
  return 70;                                          // ESPIPE
}
u32 w2c_wasi__snapshot__preview1_fd_write(struct w2c_wasi__snapshot__preview1 *w, u32 fd, u32 iov, u32 iovcnt, u32 written) {
  if (fd != 1 && fd != 2) return 8;                   // EBADF
  u32 total = 0;
  for (u32 i = 0; i < iovcnt; i++) {
    const u32 ptr = rd32(w->h, iov + 8 * i), len = rd32(w->h, iov + 8 * i + 4);
    if (len) fwrite(at(w->h, ptr, len), 1, len, fd == 1 ? stdout : stderr);
    total += len;
  }
  wr32(w->h, written, total);
  return 0;
}
#endif

// ── Imports: file access for SonicPi::Native ───────────────────────────────────────────────────────────────────
// The module's "sp_host" imports. Each calls the host's sp_host_* function of the same name (sp_host.h) with the
// pointer from sp_set_user(). A path argument is read in place in the module's memory: the module does not run
// during the call, so the string cannot change. A result is copied into the buffer the module allocated for it.
u32 w2c_sp__host_has_files(struct w2c_sp__host *c) { return (u32)sp_host_has_files(c->h->user); }
u32 w2c_sp__host_describe_sample(struct w2c_sp__host *c, u32 path, u32 facts) {
  int64_t found[3] = { 0, 0, 0 };
  const int ok = sp_host_describe_sample(c->h->user, text(c->h, path), found);
  if (ok) memcpy(at(c->h, facts, sizeof found), found, sizeof found);
  return (u32)ok;
}
u32 w2c_sp__host_list_sound_files(struct w2c_sp__host *c, u32 dir, u32 recursive) {
  return (u32)sp_host_list_sound_files(c->h->user, text(c->h, dir), (int)recursive);
}
u32 w2c_sp__host_list_synthdefs(struct w2c_sp__host *c, u32 dir) { return (u32)sp_host_list_synthdefs(c->h->user, text(c->h, dir)); }
u32 w2c_sp__host_expand_path(struct w2c_sp__host *c, u32 path) { return (u32)sp_host_expand_path(c->h->user, text(c->h, path)); }
u32 w2c_sp__host_sample_onsets(struct w2c_sp__host *c, u32 path) { return (u32)sp_host_sample_onsets(c->h->user, text(c->h, path)); }
void w2c_sp__host_take(struct w2c_sp__host *c, u32 into, u32 size) {
  if ((int32_t)size > 0) sp_host_take(c->h->user, at(c->h, into, size), (int32_t)size);
}

// ── Calls into the module ──────────────────────────────────────────────────────────────────────────────────────
static void record_trap(sp_host *h, wasm_rt_trap_t trap) {
  h->fault = wasm_rt_strerror(trap);
  h->out_known = 0;
  h->table_len = 0;
}

// ENTER(fail) starts every function that calls into the module. It returns `fail` if the calling thread has no
// runtime or the runtime has trapped. Otherwise it calls wasm_rt_impl_try(), which is a setjmp: a trap in the rest
// of the function jumps back to it, and ENTER then records the trap (record_trap) and returns `fail`.
#define ENTER(fail)                                                            \
  sp_host *h = current;                                                        \
  if (!h || h->fault) return fail;                                             \
  h->out_known = 0;                                                            \
  {                                                                            \
    const wasm_rt_trap_t trap_ = wasm_rt_impl_try();                           \
    if (trap_ != WASM_RT_TRAP_NONE) { record_trap(h, trap_); return fail; }    \
  }
#define NOTHING
#define M (&h->module)

// Copies `n` bytes into a block allocated with the module's malloc and returns the block's offset, or 0 if malloc
// fails. Free the block with drop().
static u32 put(sp_host *h, const void *bytes, size_t n) {
  if (n > 0xffffffffu) return 0;
  const u32 p = w2c_spm_malloc(&h->module, n ? (u32)n : 1);
  if (p && n) memcpy(at(h, p, n), bytes, n);
  return p;
}
static u32 put_text(sp_host *h, const char *s) { return put(h, s, strlen(s) + 1); }
static void drop(sp_host *h, u32 p) { if (p) w2c_spm_free(&h->module, p); }

static void release(sp_host *h) {
  if (current == h) current = NULL;
  if (h->live) wasm2c_spm_free(&h->module);
  free(h->table);
  free(h);
}

sp_host *sp_open(void) {
  sp_host *h = calloc(1, sizeof *h);
  if (!h) return NULL;
  h->cap = SP_MODULE_MEMORY_BYTES;
  h->env.h = h->calls.h = h;
#ifdef SP_SHARED_IMPORTS
  h->wasi.memory = &h->module.w2c_memory;
  h->wasi.line = write_output;
  h->wasi.ctx = h;
#else
  h->wasi.h = h;
#endif
  wasm_rt_init();
  const wasm_rt_trap_t trap = wasm_rt_impl_try();
  if (trap != WASM_RT_TRAP_NONE) { release(h); return NULL; }
  wasm2c_spm_instantiate(&h->module, &h->env, &h->calls, &h->wasi);
  h->live = 1;
  w2c_spm_0x5F_wasm_call_ctors(&h->module);
  h->inside = w2c_spm_sp_open(&h->module);
  if (!h->inside) { release(h); return NULL; }
  current = h;
  return h;
}

void sp_use(sp_host *h) { current = h; }

// Closes the mruby interpreter by calling the module's sp_close(), unless the runtime has trapped. Then frees the
// module instance and `h`.
void sp_close(sp_host *h) {
  if (!h) return;
  if (h->live && !h->fault) {
    const wasm_rt_trap_t trap = wasm_rt_impl_try();
    if (trap == WASM_RT_TRAP_NONE) w2c_spm_sp_close(&h->module, h->inside);
  }
  release(h);
}

void sp_abandon(sp_host *h) { if (h) release(h); }
int sp_init(void) { return sp_open() ? 0 : 1; }

int sp_fenced(void) { return 1; }
void sp_limit_memory(uint64_t bytes) { if (current) current->cap = bytes; }
const char *sp_fault(void) { return current ? current->fault : NULL; }
void sp_set_user(void *host) { if (current) current->user = host; }
uint64_t sp_memory(void) { return current && current->live ? current->module.w2c_memory.size : 0; }
void sp_test_fault(void) { ENTER(NOTHING); w2c_spm_sp_cue(M, 0xffffff00u, 0xffffff00u, 0.0); }

const char *sp_version(void) { ENTER(""); return text(h, w2c_spm_sp_version(M)); }

int sp_install_table(const char *source, const uint8_t *bytes, int len) {
  ENTER(1);
  if (len < 0) return 1;
  const u32 s = put_text(h, source), b = put(h, bytes, (size_t)len);
  const int r = s && b ? (int)w2c_spm_sp_install_table(M, s, b, (u32)len) : 1;
  drop(h, b); drop(h, s);
  return r;
}

const char *sp_install_synth(const char *json) {
  ENTER("no runtime");
  const u32 j = put_text(h, json);
  if (!j) return "no memory";
  const u32 result = w2c_spm_sp_install_synth(M, j);
  drop(h, j);
  return text(h, result);
}

int sp_set_samples_dir(const char *dir) {
  ENTER(1);
  const u32 d = put_text(h, dir);
  const int r = d ? (int)w2c_spm_sp_set_samples_dir(M, d) : 1;
  drop(h, d);
  return r;
}

int sp_install_sample(const char *path, int num_frames, int num_chans, int sample_rate, const double *onsets, int num_onsets) {
  ENTER(1);
  const int some = onsets && num_onsets > 0;
  const u32 p = put_text(h, path), o = some ? put(h, onsets, sizeof(double) * (size_t)num_onsets) : 0;
  const int r = p && (o || !some) ? (int)w2c_spm_sp_install_sample(M, p, (u32)num_frames, (u32)num_chans, (u32)sample_rate, o, some ? (u32)num_onsets : 0) : 1;
  drop(h, o); drop(h, p);
  return r;
}

const char *sp_synthdef_for(const char *name, int fx) {
  ENTER("");
  const u32 n = put_text(h, name);
  if (!n) return "";
  const u32 def = w2c_spm_sp_synthdef_for(M, n, (u32)fx);
  drop(h, n);
  const char *s = text(h, def);
  return s ? s : "";
}

int sp_buffer_for(const char *file) {
  ENTER(-1);
  const u32 f = put_text(h, file);
  const int r = f ? (int)w2c_spm_sp_buffer_for(M, f) : -1;
  drop(h, f);
  return r;
}

const char *sp_trace(const char *code, const char *file) {
  ENTER(NULL);
  const u32 c = put_text(h, code), f = put_text(h, file);
  const u32 json = c && f ? w2c_spm_sp_trace(M, c, f) : 0;
  drop(h, f); drop(h, c);
  return text(h, json);
}

const char *sp_eval(const char *code) {
  ENTER("no runtime");
  const u32 c = put_text(h, code);
  if (!c) return "no memory";
  const u32 error = w2c_spm_sp_eval(M, c);
  drop(h, c);
  return text(h, error);
}

int sp_live_boot(void) { ENTER(1); return (int)w2c_spm_sp_live_boot(M); }

int sp_run(const char *code, double now) {
  ENTER(-1);
  const u32 c = put_text(h, code);
  const int job = c ? (int)w2c_spm_sp_run(M, c, now) : -1;
  drop(h, c);
  return job;
}

int sp_run_group(const char *code, double now, int group) {
  ENTER(-1);
  const u32 c = put_text(h, code);
  const int job = c ? (int)w2c_spm_sp_run_group(M, c, now, (u32)group) : -1;
  drop(h, c);
  return job;
}

void sp_stop_group(int group, double fade, double now) { ENTER(NOTHING); w2c_spm_sp_stop_group(M, (u32)group, fade, now); }
void sp_stop_subtree(int uid, double fade, double now) { ENTER(NOTHING); w2c_spm_sp_stop_subtree(M, (u32)uid, fade, now); }
void sp_stop_run(int job, double fade, double now) { ENTER(NOTHING); w2c_spm_sp_stop_run(M, (u32)job, fade, now); }
void sp_group_under(int group, int parent) { ENTER(NOTHING); w2c_spm_sp_group_under(M, (u32)group, (u32)parent); }
double sp_tick(double now) { ENTER(-1.0); return w2c_spm_sp_tick(M, now); }
void sp_live_stop_after(double seconds) { ENTER(NOTHING); w2c_spm_sp_live_stop_after(M, seconds); }
void sp_set_link_bpm(double bpm, double at_time) { ENTER(NOTHING); w2c_spm_sp_set_link_bpm(M, bpm, at_time); }
void sp_set_link_grid(double bpm, double at_time, double beat) { ENTER(NOTHING); w2c_spm_sp_set_link_grid(M, bpm, at_time, beat); }
void sp_set_link_playing(int playing, double now, double since) { ENTER(NOTHING); w2c_spm_sp_set_link_playing(M, (u32)playing, now, since); }

void sp_cue(const char *address, const char *nums, double now) {
  ENTER(NOTHING);
  const u32 a = put_text(h, address), n = put_text(h, nums);
  if (a && n) w2c_spm_sp_cue(M, a, n, now);
  drop(h, n); drop(h, a);
}

void sp_gamepad(const char *address, const char *vals, double now) {
  ENTER(NOTHING);
  const u32 a = put_text(h, address), v = put_text(h, vals);
  if (a && v) w2c_spm_sp_gamepad(M, a, v, now);
  drop(h, v); drop(h, a);
}

double sp_set_time_warp(double seconds) { ENTER(0.0); return w2c_spm_sp_set_time_warp(M, seconds); }
double sp_sched_ahead(void) { ENTER(0.05); return w2c_spm_sp_sched_ahead(M); }
void sp_hold(double seconds) { ENTER(NOTHING); w2c_spm_sp_hold(M, seconds); }
void sp_set_volume(double volume) { ENTER(NOTHING); w2c_spm_sp_set_volume(M, volume); }
void sp_set_drive(double gain) { ENTER(NOTHING); w2c_spm_sp_set_drive(M, gain); }

// Copies the table out of the module's memory into h->table. sp_process_table_len() then returns the length that
// was range-checked here, not a value the module could change afterwards.
const double *sp_process_table(double now) {
  ENTER(NULL);
  h->table_len = 0;
  const u32 rows = w2c_spm_sp_process_table(M, now);
  const u32 n = w2c_spm_sp_process_table_len(M);
  if (!rows || !n || n > 0x7fffffffu / sizeof(double)) return h->table;
  const uint8_t *from = at(h, rows, (uint64_t)n * sizeof(double));
  if (n > h->table_cap) {
    double *grown = realloc(h->table, sizeof(double) * (size_t)n * 2);
    if (!grown) return h->table;
    h->table = grown;
    h->table_cap = (size_t)n * 2;
  }
  memcpy(h->table, from, sizeof(double) * (size_t)n);
  h->table_len = (int)n;
  return h->table;
}
int sp_process_table_len(void) { return current && !current->fault ? current->table_len : 0; }
double sp_table_changes_at(double now) { ENTER(-1.0); return w2c_spm_sp_table_changes_at(M, now); }

void sp_stop_job(int job) { ENTER(NOTHING); w2c_spm_sp_stop_job(M, (u32)job); }
void sp_stop_all(void) { ENTER(NOTHING); w2c_spm_sp_stop_all(M); }
void sp_silence(double fade, double since, double now) { ENTER(NOTHING); w2c_spm_sp_silence(M, fade, since, now); }
void sp_engine_lost(void) { ENTER(NOTHING); w2c_spm_sp_engine_lost(M); }
void sp_node_event(int kind, int id, double at) { ENTER(NOTHING); w2c_spm_sp_node_event(M, (u32)kind, (u32)id, at); }
void sp_follow_node_reports(int on) { ENTER(NOTHING); w2c_spm_sp_follow_node_reports(M, (u32)on); }
void sp_sample_room(double bytes) { ENTER(NOTHING); w2c_spm_sp_sample_room(M, bytes); }
int sp_make_sample_room(int bufnum, double now) { ENTER(0); return (int)w2c_spm_sp_make_sample_room(M, (u32)bufnum, now); }

// Reads the outbox's offset and length from the module, range-checks them together and keeps the result in h->out
// and h->out_len until the next call into the module (ENTER clears out_known). sp_out_ptr() and sp_out_len() then
// return a pointer and a length that were checked as a pair. Returns 0 if the module trapped.
static int outbox(sp_host *h) {
  if (h->out_known) return 1;
  const wasm_rt_trap_t trap = wasm_rt_impl_try();
  if (trap != WASM_RT_TRAP_NONE) { record_trap(h, trap); return 0; }
  const u32 p = w2c_spm_sp_out_ptr(&h->module);
  const int n = (int)w2c_spm_sp_out_len(&h->module);
  h->out_len = p && n > 0 ? n : 0;
  h->out = h->out_len ? at(h, p, (uint64_t)h->out_len) : NULL;
  h->out_known = 1;
  return 1;
}
const uint8_t *sp_out_ptr(void) { return current && !current->fault && outbox(current) ? current->out : NULL; }
int sp_out_len(void) { return current && !current->fault && outbox(current) ? current->out_len : 0; }

void sp_gc_when_idle(void) { ENTER(NOTHING); w2c_spm_sp_gc_when_idle(M); }
int sp_gc_step(void) { ENTER(0); return (int)w2c_spm_sp_gc_step(M); }
double sp_gc_interrupted(void) { ENTER(0.0); return w2c_spm_sp_gc_interrupted(M); }
