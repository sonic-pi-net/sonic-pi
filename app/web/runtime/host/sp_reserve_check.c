// SPDX-License-Identifier: AGPL-3.0-or-later
// Checks that wasm2c's wasm_rt_allocate_memory(), as sp_module_rt.c compiles it, traps when it cannot reserve a
// module's memory. Upstream it calls abort(), which in a plugin ends the host's process. sp_open() (sp_module.c)
// instantiates the host module inside wasm_rt_impl_try(), so a trap makes it return NULL and the runtime reports
// that it could not start.
//
// scripts/check-runtime-host.sh builds this check with sp_module_rt.c and runs it.
#include <stdint.h>
#include <stdio.h>

#include "sp_module_config.h"

#include "wasm-rt.h"
#include "wasm-rt-exceptions.h"
#include "wasm-rt-impl.h"

// Calls wasm_rt_allocate_memory() for a 32-bit memory of `initial_pages` to `max_pages` 64 KiB pages, inside
// wasm_rt_impl_try() as sp_open() does. Returns 0 if the memory was allocated (it is freed again), 1 if the call
// trapped with WASM_RT_TRAP_EXHAUSTION and -1 if it trapped with any other code.
static int reserve(uint64_t initial_pages, uint64_t max_pages) {
  static wasm_rt_memory_t memory;
  const wasm_rt_trap_t trap = wasm_rt_impl_try();
  if (trap != WASM_RT_TRAP_NONE) return trap == WASM_RT_TRAP_EXHAUSTION ? 1 : -1;
  wasm_rt_allocate_memory(&memory, initial_pages, max_pages, false, 65536);
  wasm_rt_free_memory(&memory);
  return 0;
}

static int failed = 0;

static void check(const char *what, int got, int want) {
  if (got != want) failed++;
  printf("%s  %s", got == want ? "pass" : "FAIL", what);
  if (got != want) printf("  - returned %d, expected %d", got, want);
  printf("\n");
  fflush(stdout);
}

int main(void) {
  wasm_rt_init();
  check("wasm_rt_allocate_memory() allocates a memory of at most 16 pages", reserve(1, 16), 0);
  // 2^40 pages is 2^56 bytes, which no process can reserve.
  check("wasm_rt_allocate_memory() traps when it cannot reserve a memory of at most 2^40 pages", reserve(1, (uint64_t)1 << 40), 1);
  printf("%d of 2 checks failed\n", failed);
  return failed ? 1 : 0;
}
