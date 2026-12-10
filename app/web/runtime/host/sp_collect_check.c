// SPDX-License-Identifier: AGPL-3.0-or-later
// Checks when the collector runs in a host's idle time (sp_gc_when_idle, sp_gc_step), through the calls a native
// host makes:
//
// 1. After a tick that allocates little, sp_gc_step() returns 0: idle time alone starts no collection. A
//    collection marks every object the runtime has, so one after every tick cost as much as the ticks.
// 2. A program that keeps making objects is collected in idle time, and the runtime's memory stops growing.
// 3. So is a program that keeps making long strings: few objects, many bytes.
//
// Each program runs as a live session on a stepped clock, so the counts are the same on every run.
//
// scripts/check-runtime-host.sh builds this check with the host module (sp_module.c) that a native host ships, and
// runs it.
//
//   sp-collect-check <app/web in a checkout of Sonic Pi>
#define SP_PROGRAM "sp-collect-check"
#include "sp_assets.h"
#include "sp_host.h"
#include "sp_thread.h"

static int failed = 0;

static void check(const char *what, int ok) {
  if (!ok) failed++;
  printf("%s  %s\n", ok ? "pass" : "FAIL", what);
  fflush(stdout);
}

static const char *root;

// The collector's steps taken in the idle time after one tick.
static long idle(void) {
  long steps = 0;
  while (sp_gc_step()) steps++;
  return steps;
}

// Runs `code` as a live session for `ticks` ticks, each at the wake time the tick before it returned, with the
// collector given the idle time after every tick. Returns the number of ticks that were followed by collection.
// Stores the runtime's memory after the tick halfway and after the last in `half` and `end`.
static long session(const char *code, int ticks, uint64_t *half, uint64_t *end) {
  if (sp_live_boot() != 0) die("the live session did not boot");
  idle();
  double now = 0.0;
  long collected = 0;
  if (sp_run(code, now) < 0) die("the program did not start");
  for (int i = 0; i < ticks; i++) {
    const double next = sp_tick(now);
    if (sp_fault()) die("the host module trapped: %s", sp_fault());
    if (idle() > 0) collected++;
    if (i == ticks / 2) *half = sp_memory();
    if (next < 0) die("the program ended after %d ticks", i);
    if (next > now) now = next;
  }
  *end = sp_memory();
  sp_stop_all();
  return collected;
}

static void checks(void *unused) {
  (void)unused;
  if (sp_init() != 0) die("the runtime did not boot");
  if (!sp_fenced()) die("this check needs the host module: sp_memory() is 0 without it");
  sp_gc_when_idle();
  install_assets(root);
  uint64_t half = 0, end = 0;

  long collected = session("live_loop :quiet do\n  play 60\n  sleep 0.5\nend\n", 8, &half, &end);
  check("after a tick that allocates little, idle time starts no collection", collected == 0);

  collected = session("live_loop :objects do\n  3000.times { [1, 2, 3] }\n  sleep 0.1\nend\n", 400, &half, &end);
  check("a program that keeps making objects is collected in idle time", collected > 0);
  check("and the runtime's memory is the same after 400 ticks as after 200", end == half);

  collected = session("live_loop :bytes do\n  8.times { 'x' * 900_000 }\n  sleep 0.1\nend\n", 400, &half, &end);
  check("a program that keeps making long strings is collected in idle time", collected > 0);
  check("and the runtime's memory is the same after 400 ticks as after 200", end == half);
}

int main(int argc, char **argv) {
  if (argc != 2) {
    fprintf(stderr, "usage: sp-collect-check <app/web in a checkout of Sonic Pi>\n");
    return 2;
  }
  root = argv[1];
  sp_thread *thread = sp_thread_start(checks, NULL);
  if (!thread) die("could not start the runtime's thread");
  sp_thread_join(thread);
  printf("%d of 5 checks failed\n", failed);
  return failed ? 1 : 0;
}
