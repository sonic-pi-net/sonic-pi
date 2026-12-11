// SPDX-License-Identifier: AGPL-3.0-or-later
// sp-bench: a command that runs one Sonic Pi program as a live session and prints, as one line of JSON, how long
// the runtime took and a hash of everything it sent.
//
//   build/runtime/sp-bench ../../etc/examples/algomancer/blockgame.rb          # 60 seconds of music
//   build/runtime/sp-bench --seconds 300 --table-spacing 0 program.rb [asset root]
//   build/runtime/sp-bench --link-bpm 60 program.rb
//
// Before the program runs, Link's tempo is set to --link-bpm, 120 unless given: the tempo the web page and the plugin
// give a new session (START_BPM in app/src/main.js and in app/plugin/core/instance.cpp). A live session boots at 60
// (adapter.rb boot_native), so without this a program that sets no tempo would play at half the tempo it has in
// those two.
//
// The session runs on a stepped clock, as RuntimeHost does offline (runtime_host.cpp runDue): each tick is given the
// wake time the tick before it returned, so no time is waited for and the program does the same work on every run.
// After a tick the process table is read, as the plugin reads it: at most once in --table-spacing seconds of the
// session's clock (1/30 by default, RuntimeHost::TABLE_SPACING, which a live plugin keeps on the real clock), with
// a read that falls inside the spacing made when the spacing ends. --table-spacing 0 reads after every tick, as
// the plugin does offline, and --no-table never reads. After each tick the collector runs until it has caught up,
// as it does in the idle time between a plugin's ticks.
//
// What is sent is the same bytes on every run of one build, and "hash" is the FNV-1a hash of them all: two builds of
// the runtime that print the same hash for a program sent the same sounds at the same times. "table_hash" is the
// same for every value of every table read. The times are the only values that differ from run to run. They are
// measured around each call with the monotonic clock:
//
//   boot_ms          opening the runtime, installing the assets and booting the live session
//   head_ms          sp_run: compiling the program and running it up to its first sleep
//   tick_ms          the sum over every sp_tick; tick_median_us, tick_p99_us and tick_max_us describe one tick
//   table_ms         the sum over every read of the process table
//   collect_ms       the sum over every run of the collector; collect_max_us is the longest single step
//
// scripts/build-runtime.sh --bench builds it from the host module (sp_module.c), the runtime a native host ships.
// scripts/bench-runtime.rb runs programs through it and prints the results.
#define SP_PROGRAM "sp-bench"
#include "sp_assets.h"
#include "sp_host.h"
#include "sp_thread.h"

#ifndef _WIN32
#include <time.h>
#endif

#ifndef SP_ASSET_ROOT
#define SP_ASSET_ROOT "."
#endif

// Seconds on a clock that only moves forward.
static double clock_now(void) {
#ifdef _WIN32
  LARGE_INTEGER count, rate;
  QueryPerformanceCounter(&count);
  QueryPerformanceFrequency(&rate);
  return (double)count.QuadPart / (double)rate.QuadPart;
#else
  struct timespec t;
  clock_gettime(CLOCK_MONOTONIC, &t);
  return (double)t.tv_sec + (double)t.tv_nsec / 1e9;
#endif
}

// The durations of one kind of call, in seconds.
typedef struct { double *v; size_t n, cap; double total; } series;

static void add(series *s, double secs) {
  if (s->n == s->cap) {
    s->cap = s->cap ? s->cap * 2 : 4096;
    s->v = realloc(s->v, s->cap * sizeof *s->v);
    if (!s->v) die("out of memory");
  }
  s->v[s->n++] = secs;
  s->total += secs;
}

static int by_size(const void *a, const void *b) {
  double x = *(const double *)a, y = *(const double *)b;
  return x < y ? -1 : x > y;
}

// The duration that `part` of the series is no longer than (0.5 is the median, 1 the longest), in microseconds.
// Sorts the series.
static double at_part(series *s, double part) {
  if (!s->n) return 0;
  qsort(s->v, s->n, sizeof *s->v, by_size);
  size_t i = (size_t)(part * (double)(s->n - 1) + 0.5);
  return s->v[i] * 1e6;
}

// Everything the runtime sent: the outbox's bytes after each call that fills it (sp_host.c, "The audio stream").
// A frame is [u32 size, u32 kind] and `size` bytes of OSC; kind 1 is a sound.
enum { KINDS = 16 };
#define HASH_START 14695981039346656037ull
static uint64_t sent_hash = HASH_START, table_hash = HASH_START;
static uint64_t sent_bytes, sent_frames, sent_kind[KINDS], table_values;

static uint32_t le32(const uint8_t *p) { return (uint32_t)p[0] | (uint32_t)p[1] << 8 | (uint32_t)p[2] << 16 | (uint32_t)p[3] << 24; }

static uint64_t hash(uint64_t h, const void *bytes, size_t len) {
  const uint8_t *p = bytes;
  for (size_t i = 0; i < len; i++) h = (h ^ p[i]) * 1099511628211ull;
  return h;
}

static void drain(void) {
  const int len = sp_out_len();
  if (len <= 0) return;
  const uint8_t *p = sp_out_ptr();
  sent_hash = hash(sent_hash, p, (size_t)len);
  sent_bytes += (uint64_t)len;
  for (size_t off = 0; off + 8 <= (size_t)len;) {
    const uint32_t size = le32(p + off), kind = le32(p + off + 4);
    if (off + 8 + size > (size_t)len) die("the outbox ends inside a frame");
    sent_frames++;
    if (kind < KINDS) sent_kind[kind]++;
    off += 8 + size;
  }
}

static const char *program, *root;
static double horizon = 60.0;   // seconds of the session's clock to run for
static double link_bpm = 120.0; // Link's tempo when the program starts
static int read_table = 1;      // read the process table, as the plugin does
static double table_spacing = 1.0 / 30.0;
static long max_ticks = 50000000;

static series ticks, tables, collects;
static double collect_longest;

// The process table at `now`, and when it next changes with nothing run (RuntimeHost::tableMoved). Returns that
// time, or -1.
static double table(double now) {
  const double began = clock_now();
  const double *rows = sp_process_table(now);
  const int len = sp_process_table_len();
  const double at = sp_table_changes_at(now);
  add(&tables, clock_now() - began);
  if (rows && len > 0) {
    table_hash = hash(table_hash, rows, (size_t)len * sizeof *rows);
    table_values += (uint64_t)len;
  }
  table_hash = hash(table_hash, &at, sizeof at);
  return at;
}

static void collect(void) {
  const double began = clock_now();
  double step = began;
  int stepped = 0;
  while (sp_gc_step()) {
    const double now = clock_now();
    if (now - step > collect_longest) collect_longest = now - step;
    step = now;
    stepped = 1;
  }
  if (stepped) add(&collects, clock_now() - began);
}

static void bench(void *unused) {
  (void)unused;
  const double start = clock_now();
  if (sp_init() != 0) die("the runtime did not boot");
  sp_gc_when_idle();
  install_assets(root);
  if (sp_live_boot() != 0) die("the live session did not boot");
  sp_set_link_bpm(link_bpm, 0.0);
  const double booted = clock_now();

  long len;
  char *code = (char *)slurp(program, &len);
  const int job = sp_run(code, 0.0);
  const double head = clock_now() - booted;
  if (sp_fault()) die("the host module trapped while starting %s: %s", program, sp_fault());
  drain();
  free(code);

  // The loop of RuntimeHost::runDue. `now` is the session's clock; `next` is the wake time the last tick returned.
  // `table_at` is when the table next changes with nothing run, `table_read` when it was last read, and
  // `table_held` is set while a read waits for the spacing to end (RuntimeHost::tableMoved).
  double now = 0.0, next = 0.0, table_at = -1.0, table_read = -1.0;
  int running = job >= 0, table_held = 0;
  long count = 0;
  for (;;) {
    const double tick_at = next > now ? next : now;
    const double spaced = table_read < 0 ? 0.0 : table_read + table_spacing;
    double table_due = -1.0;
    if (table_held) table_due = spaced;
    else if (table_at >= 0) table_due = table_at > spaced ? table_at : spaced;
    if (table_due >= 0 && (!running || table_due < tick_at)) {
      if (table_due > horizon) break;
      if (table_due > now) now = table_due;
      table_at = table(now);
      table_read = now;
      table_held = 0;
      continue;
    }
    if (!running || tick_at > horizon || count == max_ticks) break;
    now = tick_at;
    const double began = clock_now();
    next = sp_tick(now);
    add(&ticks, clock_now() - began);
    drain();
    count++;
    if (read_table) {
      if (now >= spaced) {
        table_at = table(now);
        table_read = now;
        table_held = 0;
      } else {
        table_at = -1.0;
        table_held = 1;
      }
    }
    collect();
    if (sp_fault()) die("the host module trapped while running %s: %s", program, sp_fault());
    if (next < 0) running = 0;
  }
  const double wall = clock_now() - start;

  printf("{\"program\":\"");
  for (const char *c = program; *c; c++) {
    if (*c == '"' || *c == '\\') putchar('\\');
    putchar(*c);
  }
  printf("\",\"fenced\":%d,\"seconds\":%g,\"link_bpm\":%g,\"reached\":%.6f,\"job\":%d,\"ticks\":%zu,\"frames\":%llu,\"sounds\":%llu,\"bytes\":%llu,\"hash\":\"%016llx\"",
    sp_fenced(), horizon, link_bpm, now, job, ticks.n, (unsigned long long)sent_frames, (unsigned long long)sent_kind[1],
    (unsigned long long)sent_bytes, (unsigned long long)sent_hash);
  printf(",\"boot_ms\":%.3f,\"head_ms\":%.3f,\"tick_ms\":%.3f", (booted - start) * 1e3, head * 1e3, ticks.total * 1e3);
  printf(",\"tick_median_us\":%.1f,\"tick_p99_us\":%.1f,\"tick_max_us\":%.1f", at_part(&ticks, 0.5), at_part(&ticks, 0.99), at_part(&ticks, 1.0));
  printf(",\"tables\":%zu,\"table_values\":%llu,\"table_hash\":\"%016llx\"", tables.n, (unsigned long long)table_values, (unsigned long long)table_hash);
  printf(",\"table_ms\":%.3f,\"table_median_us\":%.1f,\"table_max_us\":%.1f", tables.total * 1e3, at_part(&tables, 0.5), at_part(&tables, 1.0));
  printf(",\"collects\":%zu,\"collect_ms\":%.3f,\"collect_max_us\":%.1f", collects.n, collects.total * 1e3, collect_longest * 1e6);
  printf(",\"memory\":%llu,\"wall_ms\":%.3f}\n", (unsigned long long)sp_memory(), wall * 1e3);
}

static void usage(void) {
  fprintf(stderr, "usage: sp-bench [--seconds N] [--link-bpm N] [--table-spacing N | --no-table] <program.rb> [asset root]\n");
  exit(2);
}

int main(int argc, char **argv) {
  int i = 1;
  for (; i < argc && argv[i][0] == '-'; i++) {
    if (strcmp(argv[i], "--seconds") == 0 && i + 1 < argc) horizon = atof(argv[++i]);
    else if (strcmp(argv[i], "--link-bpm") == 0 && i + 1 < argc) link_bpm = atof(argv[++i]);
    else if (strcmp(argv[i], "--table-spacing") == 0 && i + 1 < argc) table_spacing = atof(argv[++i]);
    else if (strcmp(argv[i], "--no-table") == 0) read_table = 0;
    else usage();
  }
  if (argc - i < 1 || argc - i > 2) usage();
  if (link_bpm < 20.0 || link_bpm > 999.0) die("--link-bpm takes a tempo from 20 to 999, as set_link_bpm! does");
  program = argv[i];
  root = argc - i > 1 ? argv[i + 1] : getenv("SP_RUNTIME_ASSETS");
  if (!root || !*root) root = SP_ASSET_ROOT;
  sp_thread *thread = sp_thread_start(bench, NULL);
  if (!thread) die("could not start the runtime's thread");
  sp_thread_join(thread);
  return 0;
}
