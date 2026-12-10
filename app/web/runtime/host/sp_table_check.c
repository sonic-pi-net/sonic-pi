// SPDX-License-Identifier: AGPL-3.0-or-later
// Checks that calling sp_process_table() and sp_table_changes_at() does not change the bytes the runtime sends.
// RuntimeHost calls them up to 30 times a second to draw the Threads view. A host with no Threads view does not
// call them.
//
// Each session runs twice on a stepped clock, each time in a new runtime. The first run calls sp_process_table()
// and sp_table_changes_at() after every sp_run, sp_tick and stop, as RuntimeHost::tableMoved does. The second
// run does not call them until the end. The check compares the bytes sent in the two runs, and the table read at
// the end.
//
// 1. One program plays MANY sounds, more than MAX_SOUNDS (scheduler.rb: the number of sound rows in the table),
//    and sp_stop_run() stops it with a 1 s fade while all of them are sounding. The stop must fade all MANY.
//    This fails if process_table removes sounds from the scheduler's @sounds: the stop then fades MAX_SOUNDS.
// 2. Five runs with live loops, with_fx, sync and cue. They are stopped with sp_stop_run (with a fade, and again
//    seconds after a run has ended), sp_stop_job and sp_stop_all.
//
// scripts/check-runtime-host.sh builds this check with the host module (sp_module.c) that a native host ships, and
// runs it.
//
//   sp-table-check <app/web in a checkout of Sonic Pi>
#define SP_PROGRAM "sp-table-check"
#include "sp_assets.h"
#include "sp_host.h"
#include "sp_thread.h"

#define MANY 400

enum { RUN, STOP_RUN, STOP_JOB, STOP_ALL, END };
typedef struct {
  double at;          // on the session's clock
  int kind;
  int run;            // STOP_RUN, STOP_JOB: which of the session's runs, counted from 0 in the order started
  double fade;        // STOP_RUN: seconds
  const char *code;   // RUN
} step;

#define STOPS 8
typedef struct {
  const step *steps;
  int read;                 // 1: call sp_process_table() and sp_table_changes_at() after every step and tick
  uint8_t *sent;            // every outbox byte, in order
  size_t sent_len, sent_cap;
  long stop_sounds[STOPS];  // sound messages sent by each stop, in the order of the stops
  int stops;
  long reads;               // sp_process_table() calls before the end
  double *table;            // the table read at the end
  int table_len;
} session;

static const char *root;
static int failed = 0, checks = 0;

static void check(const char *what, int ok) {
  checks++;
  if (!ok) failed++;
  printf("%s  %s\n", ok ? "pass" : "FAIL", what);
  fflush(stdout);
}

static uint32_t le32(const uint8_t *p) {
  return (uint32_t)p[0] | (uint32_t)p[1] << 8 | (uint32_t)p[2] << 16 | (uint32_t)p[3] << 24;
}

// Appends the outbox to s->sent. Returns the number of sound messages in it (frames of kind 1).
static long take(session *s) {
  const int len = sp_out_len();
  if (len <= 0) return 0;
  const uint8_t *p = sp_out_ptr();
  if (s->sent_len + (size_t)len > s->sent_cap) {
    s->sent_cap = (s->sent_len + (size_t)len) * 2;
    s->sent = realloc(s->sent, s->sent_cap);
    if (!s->sent) die("out of memory");
  }
  memcpy(s->sent + s->sent_len, p, (size_t)len);
  s->sent_len += (size_t)len;
  long sounds = 0;
  for (int off = 0; off + 8 <= len;) {
    const uint32_t size = le32(p + off), kind = le32(p + off + 4);
    if (kind == 1) sounds++;
    off += 8 + (int)size;
  }
  return sounds;
}

// Runs the session's steps in a new runtime on this thread. Calls sp_tick() at each wake time the previous
// sp_tick() returned, and immediately after each run and stop, as RuntimeHost does.
static void play(void *arg) {
  session *s = arg;
  if (sp_init() != 0) die("the runtime did not boot");
  install_assets(root);
  if (sp_live_boot() != 0) die("the live session did not boot");
  take(s);
  int jobs[STOPS], runs = 0;
  double now = 0.0, wake = -1.0;   // wake < 0: no tick due
  long calls = 0;
  for (const step *st = s->steps;;) {
    if (++calls > 1000000) die("the session did not reach its end");
    const double tick_at = wake < 0 ? -1.0 : (wake > now ? wake : now);
    if (tick_at >= 0 && tick_at < st->at) {
      now = tick_at;
      wake = sp_tick(now);
      take(s);
    } else {
      now = st->at;
      if (st->kind == END) break;
      if (st->kind == RUN) {
        if (runs == STOPS) die("too many runs in one session");
        jobs[runs] = sp_run(st->code, now);
        if (jobs[runs] < 0) die("run %d did not start", runs);
        runs++;
        take(s);
      } else {
        if (s->stops == STOPS) die("too many stops in one session");
        if (st->kind == STOP_RUN) sp_stop_run(jobs[st->run], st->fade, now);
        else if (st->kind == STOP_JOB) sp_stop_job(jobs[st->run]);
        else sp_stop_all();
        s->stop_sounds[s->stops++] = take(s);
      }
      wake = now;
      st++;
    }
    if (sp_fault()) die("the host module trapped: %s", sp_fault());
    if (s->read) {
      sp_process_table(now);
      sp_table_changes_at(now);
      s->reads++;
    }
  }
  const double *rows = sp_process_table(now);
  s->table_len = sp_process_table_len();
  if (!rows || s->table_len <= 0) die("the table is empty at the end of the session: nothing to compare");
  s->table = malloc((size_t)s->table_len * sizeof *rows);
  if (!s->table) die("out of memory");
  memcpy(s->table, rows, (size_t)s->table_len * sizeof *rows);
}

static session played(const step *steps, int read) {
  session s;
  memset(&s, 0, sizeof s);
  s.steps = steps;
  s.read = read;
  sp_thread *thread = sp_thread_start(play, &s);
  if (!thread) die("could not start the runtime's thread");
  sp_thread_join(thread);
  if (read && s.reads < 50) die("only %ld table reads: expected at least 50", s.reads);
  if (s.sent_len < 4096) die("only %zu bytes sent: expected at least 4096", s.sent_len);
  return s;
}

static int same_bytes(const session *a, const session *b) {
  return a->sent_len == b->sent_len && memcmp(a->sent, b->sent, a->sent_len) == 0;
}

static int same_table(const session *a, const session *b) {
  return a->table_len == b->table_len && memcmp(a->table, b->table, (size_t)a->table_len * sizeof *a->table) == 0;
}

static char many_code[256];

static const char *PLAYS =
  "use_bpm 120\n"
  "live_loop :beat do\n"
  "  sample :bd_haus\n"
  "  cue :tick\n"
  "  sleep 0.5\n"
  "end\n"
  "live_loop :bass do\n"
  "  sync :tick\n"
  "  with_fx :reverb do\n"
  "    synth :tb303, note: (ring 40, 43, 47).tick, release: 0.3\n"
  "    sleep 0.25\n"
  "    play 52, release: 0.1\n"
  "  end\n"
  "end\n"
  "in_thread do\n"
  "  4.times { play 72, release: 0.2; sleep 1 }\n"
  "end\n";
static const char *HATS =
  "live_loop :hat do\n"
  "  sample :drum_cymbal_closed, amp: 0.3\n"
  "  sleep 0.25\n"
  "end\n"
  "3.times do\n"
  "  in_thread { play 80, release: 0.05 }\n"
  "  sleep 0.5\n"
  "end\n";
static const char *ONCE =
  "in_thread do\n"
  "  play 60\n"
  "  sleep 1\n"
  "  play 64\n"
  "end\n"
  "play 67\n";

int main(int argc, char **argv) {
  if (argc != 2) {
    fprintf(stderr, "usage: sp-table-check <app/web in a checkout of Sonic Pi>\n");
    return 2;
  }
  root = argv[1];

  // The sounds start 0.01 beats apart and last 100 s each, so all MANY are sounding at the stop.
  snprintf(many_code, sizeof many_code, "%d.times do\n  play 60, sustain: 100, amp: 0.01\n  sleep 0.01\nend\nsleep 1000\n", MANY);
  const step many[] = {
    { 0.0, RUN, 0, 0.0, many_code },
    { 20.0, STOP_RUN, 0, 1.0, NULL },
    { 21.5, END, 0, 0.0, NULL },   // after the fade: the table has the sounds as ended rows
  };
  session read = played(many, 1), unread = played(many, 0);
  char what[160];
  snprintf(what, sizeof what, "%d sounds, sp_stop_run with a fade: same bytes sent with table reads and without", MANY);
  check(what, same_bytes(&read, &unread));
  snprintf(what, sizeof what, "with table reads, sp_stop_run fades all %d sounds (faded %ld)", MANY, read.stop_sounds[0]);
  check(what, read.stop_sounds[0] == MANY);
  snprintf(what, sizeof what, "without table reads, sp_stop_run fades all %d sounds (faded %ld)", MANY, unread.stop_sounds[0]);
  check(what, unread.stop_sounds[0] == MANY);
  check("the table read at the end is the same with earlier reads and without", same_table(&read, &unread));

  const step mixed[] = {
    { 0.0, RUN, 0, 0.0, PLAYS },
    { 1.0, RUN, 0, 0.0, HATS },
    { 4.0, STOP_RUN, 0, 0.5, NULL },
    { 6.0, STOP_JOB, 1, 0.0, NULL },
    { 6.5, RUN, 0, 0.0, ONCE },
    { 12.0, STOP_RUN, 2, 0.5, NULL },   // ONCE ended more than LINGER seconds ago: its rows have left the table
    { 12.5, RUN, 0, 0.0, PLAYS },
    { 14.0, STOP_ALL, 0, 0.0, NULL },
    { 14.5, RUN, 0, 0.0, HATS },
    { 16.0, END, 0, 0.0, NULL },
  };
  read = played(mixed, 1);
  unread = played(mixed, 0);
  check("five runs with stops: same bytes sent with table reads and without", same_bytes(&read, &unread));
  check("the table read at the end is the same with earlier reads and without", same_table(&read, &unread));

  printf("%d of %d checks failed\n", failed, checks);
  return failed ? 1 : 0;
}
