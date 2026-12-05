// SPDX-License-Identifier: AGPL-3.0-or-later
// Compiles the wasm2c runtime with this tree's settings (sp_module_config.h). The host module's generated C calls it
// for memory, tables, traps and exceptions. Its sources are included from build/runtime/module/wasm-rt, where
// scripts/build-runtime.sh --module copies them from the WABT checkout that generated the C, so the runtime and the
// generated C always come from the same WABT version.
#include "sp_module_config.h"

#include "wasm-rt-impl.c"

// wasm_rt_allocate_memory() (wasm-rt-mem-impl.c) calls abort() when it cannot reserve or commit the module's memory:
// mmap() or mprotect() fails, or the size overflows. In a plugin, abort() ends the host's process. Compile that file
// with a trap in place of abort(). sp_open() (sp_module.c) instantiates the module inside wasm_rt_impl_try(), so the
// trap returns there, sp_open() returns NULL and the runtime reports that it could not start.
// wasm-rt-impl.c and wasm-rt-exceptions-impl.c keep their abort() calls. The one in WASM_RT_LONGJMP runs when a trap
// happens outside wasm_rt_impl_try(), where there is nothing to return to, and a trap in its place would call itself.
#define abort() wasm_rt_trap(WASM_RT_TRAP_EXHAUSTION)
#include "wasm-rt-mem-impl.c"
#undef abort

#include "wasm-rt-exceptions-impl.c"
