// SPDX-License-Identifier: AGPL-3.0-or-later
// sp-trace: a command that runs one Sonic Pi program in the runtime and
// prints its trace as JSON. It links the host module (sp_module.c: mruby and
// the runtime's bytecode compiled to WebAssembly and translated to C by
// wasm2c), the same module that a native host ships, and installs the same
// assets as the web page. runtime/bin/trace.rb prints the same JSON under
// MRI. With ADAPTER set to sp-trace, scripts/check.rb runs the specs on the
// mruby that Sonic Pi ships, so a core method that mruby lacks fails a spec
// instead of failing only in the browser. scripts/build-runtime.sh --plain
// links this file with sp_host.c and mruby instead of the module
// (sp-trace-plain), for use under a debugger.
//
//   build/runtime/sp-trace specs/play/use_arg_checks.rb
//   ADAPTER="$PWD/build/runtime/sp-trace" ruby scripts/check.rb
//
// The assets are the oracle's copy of Sonic Pi (the random tables and the
// built-in sounds, installed by sp_assets.h); SP_RUNTIME_ASSETS, or a second
// argument, names another root.

// sp_host.h declares the runtime's C API. The web page calls the same functions in the wasm build, in the same order
// as trace() below (web/runtime.js loadRuntime). trace() runs on a thread from sp_thread_start() (sp_thread.h), which
// has the stack size the host module needs, as RuntimeHost's thread does.
#define SP_PROGRAM "sp-trace"
#include "sp_assets.h"
#include "sp_host.h"
#include "sp_thread.h"

#ifndef SP_ASSET_ROOT
#define SP_ASSET_ROOT "."
#endif

static const char *spec, *root;

static void trace(void *unused) {
  (void)unused;
  if (sp_init() != 0) die("the runtime did not boot");

  install_assets(root);

  long len;
  char *code = (char *)slurp(spec, &len);
  const char *json = sp_trace(code, spec);
  if (sp_fault()) die("the host module trapped while tracing %s: %s", spec, sp_fault());
  if (!json) die("no trace for %s", spec);
  // sp_trace answers with host_error rather than raising when the runtime
  // itself fell over; that is a broken run, not a trace to compare.
  if (strncmp(json, "{\"host_error\"", 13) == 0) die("%s", json);
  printf("%s\n", json);
  free(code);
}

int main(int argc, char **argv) {
  if (argc < 2 || argc > 3) {
    fprintf(stderr, "usage: sp-trace <program.rb> [asset root]\n");
    return 2;
  }
  spec = argv[1];
  root = argc > 2 ? argv[2] : getenv("SP_RUNTIME_ASSETS");
  if (!root || !*root) root = SP_ASSET_ROOT;
  sp_thread *thread = sp_thread_start(trace, NULL);
  if (!thread) die("could not start the trace thread");
  sp_thread_join(thread);
  return 0;
}
