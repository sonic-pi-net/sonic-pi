// SPDX-License-Identifier: AGPL-3.0-or-later
// Compiles the wasm2c runtime with this tree's settings (sp_module_config.h). The host module's generated C calls it
// for memory, tables, traps and exceptions. Its sources are included from build/runtime/module/wasm-rt, where
// scripts/build-runtime.sh --module copies them from the WABT checkout that generated the C, so the runtime and the
// generated C always come from the same WABT version.
#include "sp_module_config.h"

#include "wasm-rt-impl.c"
#include "wasm-rt-mem-impl.c"
#include "wasm-rt-exceptions-impl.c"
