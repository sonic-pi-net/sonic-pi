#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
# Builds and runs runtime/host/runtime_host_check.cpp: the runtime in a native host (runtime/host/runtime_host.h),
# run the way a plugin or an app runs it, but with no audio engine. It checks samples by name, by path and from a
# folder, and several runtimes running at once on separate threads, that run_file cannot read a file, and that a
# sound the runtime does not make is never sent and has the runtime replaced. For the host module it checks that deep
# nesting raises SystemStackError or SyntaxError, that a program over the memory limit gets NoMemoryError, that a
# program of 1,048,576 bytes gets ArgumentError, and that a runtime which traps on an out-of-bounds read is
# replaced. Then builds and runs
# runtime/host/sp_instances_check.c, which calls the sp_host.h functions directly, with no RuntimeHost. It runs one
# runtime per thread on several threads and checks that each one traces and plays a live session exactly as it
# does with no other threads running. runtime/host/sp_collect_check.c checks when the collector runs in a host's
# idle time. runtime/host/sp_table_check.c checks that calling sp_process_table() does not change the bytes the
# runtime sends. Every one of these programs links the host module's C and runtime/host/sp_module.c, as native
# hosts do.
#
#   scripts/build-runtime.sh --native && scripts/check-runtime-host.sh
#
# Needs a C++20 compiler, and oscpack from the SuperSonic submodule (app/external/supersonic).
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
OUT="$ROOT/build/runtime"
HOST="$ROOT/runtime/host"
MODULE="$OUT/module"
MODULE_RT="$MODULE/wasm-rt"
OSC="$ROOT/../external/supersonic/clockwork/src/vendor/oscpack"
GEN="$OUT/sp-trace.objects"   # object files of the host module's C, compiled by build-runtime.sh --native
ls "$GEN"/sp_module_gen_*.o > /dev/null 2>&1 || { echo "no host module compiled: scripts/build-runtime.sh --native first" >&2; exit 1; }
for c in "$MODULE"/sp_module_gen_*.c; do
  o="$GEN/$(basename "$c" .c).o"
  { [ "$o" -nt "$c" ] && [ "$o" -nt "$HOST/sp_module_config.h" ]; } || { echo "$(basename "$o") is older than $(basename "$c") or sp_module_config.h: run scripts/build-runtime.sh --native first" >&2; exit 1; }
done
[ -f "$OSC/osc/OscTypes.cpp" ] || { echo "no oscpack at $OSC: git submodule update --init --recursive app/external/supersonic" >&2; exit 1; }

EXE=""
case "$(uname -s 2>/dev/null || echo)" in MINGW*|MSYS*|CYGWIN*) EXE=".exe";; esac

# Compile the host files that native hosts link with the generated C: sp_module.c (sp_host.h implemented over the
# module), sp_module_rt.c (wasm2c's runtime) and sp_thread.c (the runtime's thread). sp_host_none.c is for
# sp-instances-check below.
OBJ="$OUT/runtime-host-check.objects"
mkdir -p "$OBJ"
INC="-I$MODULE -I$MODULE_RT -I$HOST"
for c in sp_module sp_module_rt sp_thread sp_host_none; do
  "${CC:-cc}" -O1 $INC -c "$HOST/$c.c" -o "$OBJ/$c.o"
done
SEAM="$OBJ/sp_module.o $OBJ/sp_module_rt.o $OBJ/sp_thread.o"

"${CXX:-c++}" -std=c++20 -pthread -O1 -I"$HOST" -I"$OSC" \
  "$HOST/runtime_host_check.cpp" "$HOST/runtime_host.cpp" "$HOST/files.cpp" "$HOST/osc_codec.cpp" \
  "$OSC/osc/OscOutboundPacketStream.cpp" "$OSC/osc/OscReceivedElements.cpp" "$OSC/osc/OscTypes.cpp" \
  "$GEN"/sp_module_gen_*.o $SEAM -lm -o "$OUT/runtime-host-check$EXE"
"$OUT/runtime-host-check$EXE" "$ROOT"

# sp-reserve-check: sp_module_rt.c's wasm_rt_allocate_memory() traps when it cannot reserve a module's memory.
"${CC:-cc}" -O1 $INC "$HOST/sp_reserve_check.c" "$OBJ/sp_module_rt.o" -lm -o "$OUT/sp-reserve-check$EXE"
"$OUT/sp-reserve-check$EXE"

# sp-collect-check: when the collector runs in a host's idle time (sp_gc_step).
"${CC:-cc}" -pthread -O1 -I"$HOST" "$HOST/sp_collect_check.c" "$GEN"/sp_module_gen_*.o $SEAM "$OBJ/sp_host_none.o" \
  -lm -o "$OUT/sp-collect-check$EXE"
"$OUT/sp-collect-check$EXE" "$ROOT"

# sp-table-check: calling sp_process_table() does not change the bytes the runtime sends.
"${CC:-cc}" -pthread -O1 -I"$HOST" "$HOST/sp_table_check.c" "$GEN"/sp_module_gen_*.o $SEAM "$OBJ/sp_host_none.o" \
  -lm -o "$OUT/sp-table-check$EXE"
"$OUT/sp-table-check$EXE" "$ROOT"

# sp-instances-check links sp_host_none.o, so its runtimes have no file access.
"${CC:-cc}" -pthread -O1 -I"$HOST" "$HOST/sp_instances_check.c" "$GEN"/sp_module_gen_*.o $SEAM "$OBJ/sp_host_none.o" \
  -lm -o "$OUT/sp-instances-check$EXE"
"$OUT/sp-instances-check$EXE" "$ROOT/../../etc/buffers"
