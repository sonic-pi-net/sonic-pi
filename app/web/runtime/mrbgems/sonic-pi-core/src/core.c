// SPDX-License-Identifier: AGPL-3.0-or-later
// The runtime's native helpers, as an mrbgem so both the host and the wasm
// build carry them.
//
// SonicPi::Native.float_to_s(f): the shortest decimal that reads back as
// the same double, laid out the way CRuby's Float#to_s does. mruby 4.1 finds
// the same digits but switches to exponent form from 1e15 where CRuby waits
// for 1e16; this matches CRuby on 400,000 values. The round-trip search uses
// the C library's strtod and snprintf, which are correctly rounded.
//
// Float#round(digits), for 1 to 14 digits, as CRuby rounds (numeric.c rb_float_round and round_half_up), not as
// mruby does. CRuby rounds x * 10**digits, then moves the result one further from zero when (f + 0.5) / 10**digits
// is still <= x. Near 2**52 the + 0.5 rounds away, so 46.0.round(14) is 46.00000000000001 in CRuby and 46.0 in
// mruby. range rounds every step to 14 digits, so line, and every ring built from it, carries that in Sonic Pi.
// Every record for the page rounds its time and its beat, so a busy program calls this thousands of times a
// second. Every other call (no digits, digits outside 1..14, NaN or an infinity) goes to mruby's round, which
// stays as Float#__mruby_round.
#include <mruby.h>
#include <mruby/string.h>
#include <mruby/array.h>
#include <mruby/compile.h>
#include <mrc_ccontext.h>
#include <prism.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>

static mrb_value float_to_s(mrb_state *mrb, mrb_value self) {
  mrb_float f;
  mrb_get_args(mrb, "f", &f);
  char buf[64], out[64];
  if (isnan(f)) return mrb_str_new_cstr(mrb, "NaN");
  if (isinf(f)) return mrb_str_new_cstr(mrb, f > 0 ? "Infinity" : "-Infinity");
  if (f == 0.0) return mrb_str_new_cstr(mrb, signbit(f) ? "-0.0" : "0.0");
  int p;
  for (p = 1; p <= 17; p++) {
    snprintf(buf, sizeof buf, "%.*e", p - 1, f);
    if (strtod(buf, NULL) == f) break;
  }
  // buf is d.ddd…e±xx (or d e±xx); take the digits and the exponent. The separator between the digits is the
  // locale's (a comma in a German host's process), so take every digit and skip whatever separator it wrote.
  char digits[32];
  int nd = 0, exp = 0;
  const char *s = buf;
  if (*s == '-') s++;
  for (; *s && *s != 'e'; s++) if (*s >= '0' && *s <= '9') digits[nd++] = *s;
  digits[nd] = 0;
  if (*s == 'e') exp = atoi(s + 1);
  while (nd > 1 && digits[nd - 1] == '0') digits[--nd] = 0;
  const char *sign = f < 0 ? "-" : "";
  // CRuby: exponent form below 1e-4, from 1e16, and for a 16-digit integer part with nothing after the point
  if (exp < -4 || exp >= 16 || (exp == 15 && nd <= 16)) {
    if (nd > 1) snprintf(out, sizeof out, "%s%c.%se%c%02d", sign, digits[0], digits + 1, exp < 0 ? '-' : '+', abs(exp));
    else snprintf(out, sizeof out, "%s%c.0e%c%02d", sign, digits[0], exp < 0 ? '-' : '+', abs(exp));
  } else if (exp < 0) {
    snprintf(out, sizeof out, "%s0.", sign);
    for (int i = 0; i < -exp - 1; i++) strcat(out, "0");
    strcat(out, digits);
  } else if (nd <= exp + 1) {
    snprintf(out, sizeof out, "%s%s", sign, digits);
    for (int i = 0; i < exp + 1 - nd; i++) strcat(out, "0");
    strcat(out, ".0");
  } else {
    snprintf(out, sizeof out, "%s%.*s.%s", sign, exp + 1, digits, digits + exp + 1);
  }
  return mrb_str_new_cstr(mrb, out);
}

static mrb_value float_round(mrb_state *mrb, mrb_value self) {
  static const double TENS[] = { 1e0, 1e1, 1e2, 1e3, 1e4, 1e5, 1e6, 1e7, 1e8, 1e9, 1e10, 1e11, 1e12, 1e13, 1e14 };
  const mrb_value *argv;
  mrb_int argc;
  mrb_get_args(mrb, "*", &argv, &argc);
  const double x = mrb_float(self);
  if (argc != 1 || !mrb_integer_p(argv[0]) || mrb_integer(argv[0]) < 1 || mrb_integer(argv[0]) > 14 || !isfinite(x))
    return mrb_funcall_argv(mrb, self, mrb_intern_lit(mrb, "__mruby_round"), argc, argv);
  if (x == 0.0) return self;
  const int ndigits = (int)mrb_integer(argv[0]);
  int binexp;
  frexp(x, &binexp);
  /* CRuby's float_round_overflow: x has no digit as far along as ndigits, so rounding leaves it as it is */
  if (ndigits >= 17 - (binexp > 0 ? binexp / 4 : binexp / 3 - 1)) return self;
  /* CRuby's float_round_underflow: x is less than half of the last digit kept */
  if (ndigits < -(binexp > 0 ? binexp / 3 + 1 : binexp / 4)) return mrb_float_value(mrb, 0.0);
  const double s = TENS[ndigits];
  /* x * s to the nearest whole number, a half going away from zero, as C's round() gives it. A negative x that
     rounds to zero stays -0.0, as in CRuby. */
  double f = x * s;
  if (f > 0.0) {
    const double d = floor(f);
    f = d + (f - d >= 0.5);
  } else if (f < 0.0) {
    const double d = ceil(f);
    f = d - (d - f >= 0.5);
  }
  if (x > 0.0) {
    if ((f + 0.5) / s <= x) f += 1;
  } else if ((f - 0.5) / s >= x) {
    f -= 1;
  }
  return mrb_float_value(mrb, f / s);
}

/* Where a syntax error is: [line, column] of the parser's first error, or nil. mruby's eval says only the line
   (SyntaxError "line 4: ..."); its parser keeps the column, which the error card's caret needs. */
static mrb_value syntax_at(mrb_state *mrb, mrb_value self) {
  const char *code; mrb_int len;
  mrb_get_args(mrb, "s", &code, &len);
  mrb_ccontext *cxt = mrb_ccontext_new(mrb);
  cxt->capture_errors = TRUE;
  cxt->no_exec = TRUE;
  struct mrb_parser_state *p = mrb_parse_nstring(mrb, code, (size_t)len, cxt);
  mrb_value at = mrb_nil_value();
  if (p && p->nerr > 0) at = mrb_assoc_new(mrb, mrb_fixnum_value(p->error_buffer[0].lineno), mrb_fixnum_value(p->error_buffer[0].column));
  if (p) mrb_parser_free(p);
  mrb_ccontext_free(mrb, cxt);
  return at;
}

/* Where each list is written in a program, and each of its elements: for every [..] literal and every ring(..),
   knit(..) and bools(..) call with its brackets (the reader has already made (ring 1, 2) into ring(1, 2)), in the
   order the parser meets them, [start, length, n, then a start and a length for each of its n elements, ...], all
   in bytes. The compiler's own parser says, so a list is never mistaken for an index (a[0]), a string or a comment,
   and an element is whatever the parser took as one. Empty for a program that does not parse: compiling it says why. */
struct written_walk { mrb_state *mrb; mrb_value out; const uint8_t *src; };

static pm_visit_result_t written_visit(const pm_node_t *node, void *data) {
  struct written_walk *w = (struct written_walk *)data;
  const pm_node_list_t *elements = NULL;
  if (PM_NODE_TYPE_P(node, PM_ARRAY_NODE)) {
    const pm_array_node_t *list = (const pm_array_node_t *)node;
    if (list->opening_loc.length > 0) elements = &list->elements;   /* a = 1, 2 is a list with no brackets */
  } else if (PM_NODE_TYPE_P(node, PM_CALL_NODE)) {
    const pm_call_node_t *call = (const pm_call_node_t *)node;
    const uint8_t *name = w->src + call->message_loc.start;
    uint32_t n = call->message_loc.length;
    if (call->receiver == NULL && call->arguments != NULL && call->opening_loc.length > 0 && call->block == NULL &&
        ((n == 4 && (memcmp(name, "ring", 4) == 0 || memcmp(name, "knit", 4) == 0)) || (n == 5 && memcmp(name, "bools", 5) == 0)))
      elements = &call->arguments->arguments;
  }
  if (elements) {
    mrb_ary_push(w->mrb, w->out, mrb_fixnum_value(node->location.start));
    mrb_ary_push(w->mrb, w->out, mrb_fixnum_value(node->location.length));
    mrb_ary_push(w->mrb, w->out, mrb_fixnum_value((mrb_int)elements->size));
    for (size_t i = 0; i < elements->size; i++) {
      mrb_ary_push(w->mrb, w->out, mrb_fixnum_value(elements->nodes[i]->location.start));
      mrb_ary_push(w->mrb, w->out, mrb_fixnum_value(elements->nodes[i]->location.length));
    }
  }
  return PM_VISIT_DESCEND;
}

static mrb_value written_sites(mrb_state *mrb, mrb_value self) {
  const char *code; mrb_int len;
  mrb_get_args(mrb, "s", &code, &len);
  struct written_walk w = { mrb, mrb_ary_new(mrb), (const uint8_t *)code };
  mrc_ccontext *cc = mrc_ccontext_new(mrb);   /* the parser takes its memory from this state's allocator */
  pm_arena_t *arena = pm_arena_new();
  pm_parser_t *parser = pm_parser_new(arena, (const uint8_t *)code, (size_t)len, NULL);
  pm_node_t *root = pm_parse(parser);
  if (root && pm_parser_errors_size(parser) == 0) pm_visit_node(root, written_visit, &w);
  pm_parser_free(parser);
  pm_arena_free(arena);
  mrc_ccontext_free(cc);
  return w.out;
}

void mrb_sonic_pi_core_gem_init(mrb_state *mrb) {
  struct RClass *sonic_pi = mrb_define_module(mrb, "SonicPi");
  struct RClass *native = mrb_define_module_under(mrb, sonic_pi, "Native");
  mrb_define_module_function(mrb, native, "float_to_s", float_to_s, MRB_ARGS_REQ(1));
  mrb_define_module_function(mrb, native, "syntax_at", syntax_at, MRB_ARGS_REQ(1));
  mrb_define_module_function(mrb, native, "written_sites", written_sites, MRB_ARGS_REQ(1));
  mrb_define_alias(mrb, mrb->float_class, "__mruby_round", "round");
  mrb_define_method(mrb, mrb->float_class, "round", float_round, MRB_ARGS_ANY());
}

void mrb_sonic_pi_core_gem_final(mrb_state *mrb) {}
