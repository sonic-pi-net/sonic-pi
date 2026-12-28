// SPDX-License-Identifier: AGPL-3.0-or-later
// SonicPi::TimeState::Session: the scheduler and Time State for the runtime's Ruby. Each method is one call on the Rust
// (runtime/time-state/c/src/lib.rs says what they do). A thread is a number. A value is the bytes that TimeState.encode
// makes. A call that is refused raises TimeState::Refused, whose message is the name of the reason.
#include "sp_time_state.h"
#include <mruby/array.h>
#include <mruby/class.h>
#include <mruby/data.h>
#include <mruby/string.h>
#include <math.h>
#include <stddef.h>
#include <stdint.h>

typedef struct ts_session ts_session;
extern ts_session *ts_new(void);
extern void ts_free(ts_session *);
extern size_t ts_room(void);
extern int64_t ts_begin(ts_session *, double at, double bpm, double ahead);
extern int64_t ts_start(ts_session *, double at);
extern int64_t ts_next(ts_session *, double now);
extern double ts_due(ts_session *);
extern double ts_wakes(ts_session *, int64_t thread);
extern void ts_hold(ts_session *, double secs);
extern void ts_trim(ts_session *);
extern void ts_kill(ts_session *, int64_t thread);
extern int64_t ts_cue(ts_session *, const char *, size_t, const char *, size_t, double *at);
extern int64_t ts_tempo(ts_session *, double at, double bpm);
extern int64_t ts_daw(ts_session *, double now, double at, double beat, double bpm);
extern int64_t ts_plays(ts_session *, double now, double at, double beat, double bpm);
extern int64_t ts_stops(ts_session *, double now);
extern int64_t ts_stop(ts_session *);
extern int64_t ts_sleep(ts_session *, double beats);
extern int64_t ts_spawn(ts_session *, const char *, size_t, int32_t prio);
extern int64_t ts_again(ts_session *, const char *, size_t, int32_t prio);
extern int64_t ts_set(ts_session *, const char *, size_t, const char *, size_t, double bpm, double beat, double wall);
extern void ts_ask(ts_session *, const char *, size_t);
extern int64_t ts_get(ts_session *);
extern int64_t ts_sync(ts_session *);
extern int64_t ts_link(ts_session *, double bar, double phase);
extern int64_t ts_link_sync(ts_session *, double bar, double phase);
extern int64_t ts_bpm(ts_session *, double bpm);
extern int64_t ts_set_tempo(ts_session *, double bpm);
extern int64_t ts_density(ts_session *, double times);
extern int64_t ts_lead(ts_session *, double secs);
extern int64_t ts_set_lead(ts_session *, double secs);
extern int64_t ts_warp(ts_session *);
extern int64_t ts_unwarp(ts_session *, int64_t was);
extern int64_t ts_once(ts_session *, const char *, size_t, int32_t again);
extern int64_t ts_define(ts_session *, const char *, size_t, int64_t which, int32_t once);
extern int64_t ts_defined(ts_session *, const char *, size_t, int32_t *before);
extern int64_t ts_once_failed(ts_session *, const char *, size_t);
extern int64_t ts_where(ts_session *, double into[4]);
extern const char *ts_saw(ts_session *, size_t *len, double facts[4]);

static void free_session(mrb_state *mrb, void *p) { (void)mrb; ts_free(p); }
static const mrb_data_type session_type = { "SonicPi::TimeState::Session", free_session };

static ts_session *of(mrb_state *mrb, mrb_value self) { return mrb_data_get_ptr(mrb, self, &session_type); }
// The same, for a call that keeps something: NoMemoryError if there may not be the memory for it, with `bytes` of names
// and values given to it. Rust would trap. The calls that end or free something don't ask, so that they always work.
static ts_session *with_room(mrb_state *mrb, mrb_value self, size_t bytes) {
  // a name is copied up to four times
  mrb_free(mrb, mrb_malloc(mrb, ts_room() + 4 * bytes));
  return of(mrb, self);
}

// What a call gave. -1 is nobody, or a name that is taken.
static int64_t checked(mrb_state *mrb, int64_t r) {
  static const char *const why[] = { "past", "endless", "warped", "ahead", "too_far_back", "bad_number", "late", "wait", "misused" };
  if (r >= -1) return r;
  struct RClass *time_state = mrb_module_get_under(mrb, mrb_module_get(mrb, "SonicPi"), "TimeState");
  size_t i = (size_t)(-2 - r);
  mrb_raise(mrb, mrb_class_get_under(mrb, time_state, "Refused"), why[i < 9 ? i : 8]);
  return r;
}
static mrb_value number(mrb_state *mrb, int64_t r) {
  r = checked(mrb, r);
  return r < 0 ? mrb_nil_value() : mrb_int_value(mrb, (mrb_int)r);
}
static mrb_value truth(mrb_state *mrb, int64_t r) { return mrb_bool_value(checked(mrb, r) > 0); }

static mrb_value session_init(mrb_state *mrb, mrb_value self) {
  ts_session *s = ts_new();
  if (!s) mrb_raise(mrb, E_RUNTIME_ERROR, "no Time State");
  mrb_data_init(self, s, &session_type);
  return self;
}

// Methods that take floats and give a thread's number or nil (NUMBER), or whether the thread's turn is over (TRUTH).
#define CALL1(give, name) static mrb_value m_##name(mrb_state *mrb, mrb_value self) { \
  mrb_float a; mrb_get_args(mrb, "f", &a); return give(mrb, ts_##name(with_room(mrb, self, 0), a)); }
#define CALL2(give, name) static mrb_value m_##name(mrb_state *mrb, mrb_value self) { \
  mrb_float a, b; mrb_get_args(mrb, "ff", &a, &b); return give(mrb, ts_##name(with_room(mrb, self, 0), a, b)); }
#define CALL3(give, name) static mrb_value m_##name(mrb_state *mrb, mrb_value self) { \
  mrb_float a, b, c; mrb_get_args(mrb, "fff", &a, &b, &c); return give(mrb, ts_##name(with_room(mrb, self, 0), a, b, c)); }
#define CALL4(give, name) static mrb_value m_##name(mrb_state *mrb, mrb_value self) { \
  mrb_float a, b, c, d; mrb_get_args(mrb, "ffff", &a, &b, &c, &d); return give(mrb, ts_##name(with_room(mrb, self, 0), a, b, c, d)); }
CALL3(number, begin)
CALL1(number, start)
CALL2(number, tempo)
CALL4(number, daw)
CALL4(number, plays)
CALL1(number, stops)
CALL1(truth, sleep)
CALL2(truth, link)
CALL2(truth, link_sync)
CALL1(number, bpm)
CALL1(truth, set_tempo)
CALL1(number, density)
CALL1(number, lead)
CALL1(number, set_lead)

// next(now): the thread whose turn it is, or nil
static mrb_value m_next(mrb_state *mrb, mrb_value self) {
  mrb_float now;
  mrb_get_args(mrb, "f", &now);
  return number(mrb, ts_next(of(mrb, self), now));
}
static mrb_value m_due(mrb_state *mrb, mrb_value self) {
  double t = ts_due(of(mrb, self));
  return isnan(t) ? mrb_nil_value() : mrb_float_value(mrb, t);
}
// wakes(thread): when it is due, or nil if it isn't asleep
static mrb_value m_wakes(mrb_state *mrb, mrb_value self) {
  mrb_int id;
  mrb_get_args(mrb, "i", &id);
  double t = ts_wakes(of(mrb, self), id);
  return isnan(t) ? mrb_nil_value() : mrb_float_value(mrb, t);
}
static mrb_value m_hold(mrb_state *mrb, mrb_value self) {
  mrb_float secs;
  mrb_get_args(mrb, "f", &secs);
  ts_hold(of(mrb, self), secs);
  return mrb_nil_value();
}
static mrb_value m_trim(mrb_state *mrb, mrb_value self) { ts_trim(of(mrb, self)); return mrb_nil_value(); }
static mrb_value m_kill(mrb_state *mrb, mrb_value self) {
  mrb_int t;
  mrb_get_args(mrb, "i", &t);
  ts_kill(of(mrb, self), t);
  return mrb_nil_value();
}
static mrb_value m_stop(mrb_state *mrb, mrb_value self) { return number(mrb, ts_stop(of(mrb, self))); }
static mrb_value m_warp(mrb_state *mrb, mrb_value self) { return number(mrb, ts_warp(with_room(mrb, self, 0))); }
static mrb_value m_unwarp(mrb_state *mrb, mrb_value self) {
  mrb_int was;
  mrb_get_args(mrb, "i", &was);
  return number(mrb, ts_unwarp(of(mrb, self), was));
}

// cue(address, bytes, at): the time it was given
static mrb_value m_cue(mrb_state *mrb, mrb_value self) {
  const char *name, *val;
  mrb_int name_len, len;
  mrb_float at;
  mrb_get_args(mrb, "ssf", &name, &name_len, &val, &len, &at);
  double given = at;
  checked(mrb, ts_cue(with_room(mrb, self, (size_t)(name_len + len)), name, (size_t)name_len, val, (size_t)len, &given));
  return mrb_float_value(mrb, given);
}
// set(address, bytes, bpm, beat, wall): bpm 0.0 is Link's
static mrb_value m_set(mrb_state *mrb, mrb_value self) {
  const char *name, *val;
  mrb_int name_len, len;
  mrb_float bpm, beat, wall;
  mrb_get_args(mrb, "ssfff", &name, &name_len, &val, &len, &bpm, &beat, &wall);
  return number(mrb, ts_set(with_room(mrb, self, (size_t)(name_len + len)), name, (size_t)name_len, val, (size_t)len, bpm, beat, wall));
}
// spawn(name or nil, priority or nil): nil if a thread has that name
static mrb_value m_spawn(mrb_state *mrb, mrb_value self) {
  const char *name = NULL;
  mrb_int len = 0;
  mrb_value prio = mrb_nil_value();
  mrb_get_args(mrb, "s!|o", &name, &len, &prio);
  return number(mrb, ts_spawn(with_room(mrb, self, (size_t)len), name, (size_t)len, mrb_integer_p(prio) ? (int32_t)mrb_integer(prio) : -1));
}
// again(name, priority): the thread that goes on in its place
static mrb_value m_again(mrb_state *mrb, mrb_value self) {
  const char *name;
  mrb_int len, prio;
  mrb_get_args(mrb, "si", &name, &len, &prio);
  return number(mrb, ts_again(with_room(mrb, self, (size_t)len), name, (size_t)len, (int32_t)prio));
}

// get(addresses): whether there is anything. sync(addresses): whether its turn is over. saw says what it found.
static ts_session *asks(mrb_state *mrb, mrb_value self) {
  mrb_value list;
  mrb_get_args(mrb, "A", &list);
  size_t bytes = 0;
  // all of them checked first, so that an error leaves none behind for the next call
  for (mrb_int i = 0; i < RARRAY_LEN(list); i++) bytes += (size_t)RSTRING_LEN(mrb_ensure_string_type(mrb, RARRAY_PTR(list)[i]));
  ts_session *s = with_room(mrb, self, bytes);
  for (mrb_int i = 0; i < RARRAY_LEN(list); i++) {
    mrb_value a = RARRAY_PTR(list)[i];
    ts_ask(s, RSTRING_PTR(a), (size_t)RSTRING_LEN(a));
  }
  return s;
}
static mrb_value m_get(mrb_state *mrb, mrb_value self) { return truth(mrb, ts_get(asks(mrb, self))); }
static mrb_value m_sync(mrb_state *mrb, mrb_value self) { return truth(mrb, ts_sync(asks(mrb, self))); }

// saw -> [bytes, time, bpm, beat, wall], or nil
static mrb_value m_saw(mrb_state *mrb, mrb_value self) {
  size_t len = 0;
  double f[4];
  const char *p = ts_saw(of(mrb, self), &len, f);
  if (!p) return mrb_nil_value();
  mrb_value a = mrb_ary_new_capa(mrb, 5);
  mrb_ary_push(mrb, a, mrb_str_new(mrb, p, (mrb_int)len));
  for (int i = 0; i < 4; i++) mrb_ary_push(mrb, a, mrb_float_value(mrb, f[i]));
  return a;
}
// where -> [time, beat or nil, schedule-ahead, Link's BPM]
static mrb_value m_where(mrb_state *mrb, mrb_value self) {
  double w[4];
  checked(mrb, ts_where(of(mrb, self), w));
  mrb_value a = mrb_ary_new_capa(mrb, 4);
  for (int i = 0; i < 4; i++) mrb_ary_push(mrb, a, isnan(w[i]) ? mrb_nil_value() : mrb_float_value(mrb, w[i]));
  return a;
}

// once(name, again) -> 0 its block is this thread's to run, 1 defined, 2 in it already, 3 its turn is over
static mrb_value m_once(mrb_state *mrb, mrb_value self) {
  const char *name;
  mrb_int len;
  mrb_bool again;
  mrb_get_args(mrb, "sb", &name, &len, &again);
  return number(mrb, ts_once(with_room(mrb, self, (size_t)len), name, (size_t)len, again));
}
// define(name, which body, whether that ends a defonce's block)
static mrb_value m_define(mrb_state *mrb, mrb_value self) {
  const char *name;
  mrb_int len, which;
  mrb_bool once;
  mrb_get_args(mrb, "sib", &name, &len, &which, &once);
  return number(mrb, ts_define(with_room(mrb, self, (size_t)len), name, (size_t)len, which, once));
}
// defined(name) -> [which body a call of it runs now, whether that is from before this moment], or nil
static mrb_value m_defined(mrb_state *mrb, mrb_value self) {
  const char *name;
  mrb_int len;
  int32_t before = 0;
  mrb_get_args(mrb, "s", &name, &len);
  mrb_value which = number(mrb, ts_defined(with_room(mrb, self, (size_t)len), name, (size_t)len, &before));
  return mrb_nil_p(which) ? which : mrb_assoc_new(mrb, which, mrb_bool_value(before));
}
static mrb_value m_once_failed(mrb_state *mrb, mrb_value self) {
  const char *name;
  mrb_int len;
  mrb_get_args(mrb, "s", &name, &len);
  return number(mrb, ts_once_failed(of(mrb, self), name, (size_t)len));
}

void sp_define_time_state(mrb_state *mrb) {
  struct RClass *time_state = mrb_define_module_under(mrb, mrb_define_module(mrb, "SonicPi"), "TimeState");
  mrb_define_class_under(mrb, time_state, "Refused", E_STANDARD_ERROR);
  struct RClass *c = mrb_define_class_under(mrb, time_state, "Session", mrb->object_class);
  MRB_SET_INSTANCE_TT(c, MRB_TT_CDATA);
  static const struct { const char *name; mrb_func_t f; mrb_aspec args; } calls[] = {
    { "initialize", session_init, MRB_ARGS_NONE() },
    { "begin", m_begin, MRB_ARGS_REQ(3) }, { "start", m_start, MRB_ARGS_REQ(1) }, { "next", m_next, MRB_ARGS_REQ(1) },
    { "due", m_due, MRB_ARGS_NONE() }, { "wakes", m_wakes, MRB_ARGS_REQ(1) }, { "hold", m_hold, MRB_ARGS_REQ(1) },
    { "trim", m_trim, MRB_ARGS_NONE() }, { "kill", m_kill, MRB_ARGS_REQ(1) }, { "cue", m_cue, MRB_ARGS_REQ(3) },
    { "tempo", m_tempo, MRB_ARGS_REQ(2) }, { "daw", m_daw, MRB_ARGS_REQ(4) }, { "plays", m_plays, MRB_ARGS_REQ(4) },
    { "stops", m_stops, MRB_ARGS_REQ(1) }, { "stop", m_stop, MRB_ARGS_NONE() }, { "sleep", m_sleep, MRB_ARGS_REQ(1) },
    { "spawn", m_spawn, MRB_ARGS_ARG(1, 1) }, { "again", m_again, MRB_ARGS_REQ(2) }, { "set", m_set, MRB_ARGS_REQ(5) }, { "get", m_get, MRB_ARGS_REQ(1) },
    { "sync", m_sync, MRB_ARGS_REQ(1) }, { "saw", m_saw, MRB_ARGS_NONE() }, { "where", m_where, MRB_ARGS_NONE() },
    { "link", m_link, MRB_ARGS_REQ(2) }, { "link_sync", m_link_sync, MRB_ARGS_REQ(2) }, { "bpm", m_bpm, MRB_ARGS_REQ(1) },
    { "set_tempo", m_set_tempo, MRB_ARGS_REQ(1) }, { "density", m_density, MRB_ARGS_REQ(1) }, { "lead", m_lead, MRB_ARGS_REQ(1) },
    { "set_lead", m_set_lead, MRB_ARGS_REQ(1) }, { "warp", m_warp, MRB_ARGS_NONE() }, { "unwarp", m_unwarp, MRB_ARGS_REQ(1) },
    { "once", m_once, MRB_ARGS_REQ(2) }, { "define", m_define, MRB_ARGS_REQ(3) }, { "defined", m_defined, MRB_ARGS_REQ(1) }, { "once_failed", m_once_failed, MRB_ARGS_REQ(1) },
  };
  for (size_t i = 0; i < sizeof calls / sizeof *calls; i++) mrb_define_method(mrb, c, calls[i].name, calls[i].f, calls[i].args);
}
