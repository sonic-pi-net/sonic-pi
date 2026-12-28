#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
# Builds the runtime: mruby for the host and for wasm, the runtime's Ruby
# compiled to bytecode, the wasm module the page and Node load, the share
# link's codec as a separate wasm module, the host module (the runtime
# translated to C, which native hosts compile), and sp-trace, a command
# built from that C which runs one program and prints its trace.
#
#   scripts/build-runtime.sh            # everything
#   scripts/build-runtime.sh --wasm     # relink the wasm
#   scripts/build-runtime.sh --module   # build the host module and translate it to C (build/runtime/module)
#   scripts/build-runtime.sh --native   # compile sp-trace from the host module's C; needs no mruby and no Emscripten
#   scripts/build-runtime.sh --bench    # the same, and sp-bench, which times a program as a live session
#                                       # (scripts/bench-runtime.rb)
#   scripts/build-runtime.sh --plain    # build sp-trace-plain: sp-trace linked directly against the host mruby, for
#                                       # a debugger or a sanitizer; builds the host mruby first if it is missing
#   scripts/build-runtime.sh --bytecode # compile the runtime's Ruby to bytecode, which scripts/build-fuzz.sh links,
#                                       # and Time State with it; builds the host mruby first if it is missing, and
#                                       # needs no Emscripten
#   scripts/build-runtime.sh --share    # the share link's codec alone: what a native host's page needs of the wasm
#                                       # (app/plugin), with Emscripten and no mruby
#
# Needs rake, a C compiler, cmake, Emscripten (emcc on PATH), and the Rust that runtime/time-state/rust-toolchain.toml
# names: `rustup toolchain install` in that folder installs it.
#
# Native hosts (the plugin) do not link mruby. They compile the host module: sp_host.c and mruby built as
# WebAssembly, then translated to C by wasm2c (built here from runtime/wabt). mruby can then read and write only
# the module's linear memory (see runtime/host/sp_module.c). The generated C is the same on every platform.
# --native needs only that C and a C compiler, so a machine without Emscripten can run the specs against the
# runtime that native hosts ship (ADAPTER="$PWD/build/runtime/sp-trace" ruby scripts/check.rb). Build
# build/runtime/module with --module, or copy it from a machine that has built it.
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
MR="$ROOT/runtime/mruby"                 # mruby as upstream has it: the submodule, never changed in place
SRC="$ROOT/build/mruby-src"             # the copy the build patches and builds
PATCHES="$ROOT/runtime/mruby-patches"   # ours, over the pin
export MRUBY_CONFIG="$ROOT/runtime/build_config.rb"
export MRUBY_BUILD_DIR="$ROOT/build/mruby"
OUT="$ROOT/build/runtime"
mkdir -p "$OUT"

MODE="${1:-}"
case "$MODE" in ""|--wasm|--module|--native|--bench|--plain|--bytecode|--share) ;; *) echo "usage: $(basename "$0") [--wasm|--module|--native|--bench|--plain|--bytecode|--share]" >&2; exit 1;; esac

# The share link's codec (app/sharelink): the native app's own, so a link either writes the other reads, and both
# write the same link. A module of its own, loaded the first time a link is made or read (app/src/share.js).
build_share() {
  local SL
  SL="$(cd "$ROOT/../sharelink" && pwd)"
  emcc -Oz -g0 -c "$SL/zstd/zstd.c" -o "$OUT/sp_share_zstd.o"   # C, so apart from the C++ below
  emcc -std=c++17 -Oz -g0 -sUSE_ZLIB=1 \
    "$SL/sharelink.cpp" "$SL/sharelink_table1.cpp" "$SL/sharelink_table2.cpp" "$SL/sharelink_qr.cpp" "$SL/qrcodegen/qrcodegen.cpp" "$SL/sharelink_wasm.cpp" "$OUT/sp_share_zstd.o" -o "$OUT/sp_share.mjs" \
    -sMODULARIZE=1 -sEXPORT_ES6=1 -sENVIRONMENT=node,web,worker -sALLOW_MEMORY_GROWTH=1 \
    -sEXPORTED_FUNCTIONS=_sl_out_ptr,_sl_out_len,_sl_encode,_sl_decode,_sl_qr,_sl_to_digits,_sl_from_digits,_sl_table_json,_sl_codec_new,_sl_codec_free,_sl_codec_pack,_sl_codec_encode,_sl_codec_unpack,_sl_codec_decode,_malloc,_free \
    -sEXPORTED_RUNTIME_METHODS=HEAPU8
  ls -la "$OUT/sp_share.mjs" "$OUT/sp_share.wasm"
}
# --share is that and no more: it has nothing of mruby in it, so it asks for none.
if [ "$MODE" = "--share" ]; then build_share; exit 0; fi

EXE=""
case "$(uname -s 2>/dev/null || echo)" in MINGW*|MSYS*|CYGWIN*) EXE=".exe";; esac
HOST="$ROOT/runtime/host"
MODULE="$OUT/module"               # the host module: sp_module.wasm and its translation to C (sp_module_gen*)
MODULE_RT="$MODULE/wasm-rt"        # the wasm2c runtime the generated C needs; --module copies it from runtime/wabt
WABT="$ROOT/runtime/wabt"          # the WABT submodule, unmodified upstream; wasm2c is built from it
WABT_BUILD="$ROOT/build/wabt"

# Builds sp-trace: sp_trace_main.c linked with the host module's C, sp_module.c and sp_host_none.c. sp_host_none.c
# implements the sp_host_* file functions to report that there is no file access, so programs trace the same as on
# the web. SP_ASSET_ROOT is the folder sp-trace loads the random tables and built-in samples from when it is given
# no second argument and SP_RUNTIME_ASSETS is unset. We set it to this checkout, where the specs are run from.
build_native() {
  { ls "$MODULE"/sp_module_gen_*.c > /dev/null 2>&1 && [ -f "$MODULE_RT/wasm-rt.h" ]; } || { echo "no host module in $MODULE: run scripts/build-runtime.sh --module (needs Emscripten), or copy build/runtime/module from a machine that has built it" >&2; exit 1; }
  local OBJ="$OUT/sp-trace.objects" jobs
  jobs="$(sysctl -n hw.ncpu 2>/dev/null || nproc)"
  mkdir -p "$OBJ"
  local INC="-I$MODULE -I$MODULE_RT -I$HOST"
  # The generated C is large, so compile its files in parallel, one object per file, and skip a file whose object
  # is newer than the file, sp_module_config.h and sp_thread.h. sp_module.c and the other three host files are
  # compiled every time.
  printf '%s\n' "$MODULE"/sp_module_gen_*.c \
    | xargs -P "$jobs" -I{} sh -c 'o="$3/$(basename "$1" .c).o"; { [ "$o" -nt "$1" ] && [ "$o" -nt "$4/sp_module_config.h" ] && [ "$o" -nt "$4/sp_thread.h" ]; } || "${CC:-cc}" -O2 $2 -c "$1" -o "$o" || exit 255' _ {} "$INC" "$OBJ" "$HOST"
  for c in sp_module sp_module_rt sp_thread sp_host_none; do "${CC:-cc}" -O2 $INC -c "$HOST/$c.c" -o "$OBJ/$c.o"; done
  "${CC:-cc}" -O2 $INC -DSP_ASSET_ROOT="\"$ROOT\"" "$HOST/sp_trace_main.c" "$OBJ"/*.o -lm -o "$OUT/sp-trace$EXE"
  ls -la "$OUT/sp-trace$EXE"
  # sp-bench links the same objects, so it times the code sp-trace checks against the specs.
  if [ "$MODE" = "--bench" ]; then
    "${CC:-cc}" -O2 $INC -DSP_ASSET_ROOT="\"$ROOT\"" "$HOST/sp_bench_main.c" "$OBJ"/*.o -lm -o "$OUT/sp-bench$EXE"
    ls -la "$OUT/sp-bench$EXE"
  fi
}
# --native and --bench only build these commands: they exit here, before the steps that need mruby or Emscripten.
if [ "$MODE" = "--native" ] || [ "$MODE" = "--bench" ]; then build_native; exit 0; fi

[ -f "$MR/Rakefile" ] || { echo "no mruby: git submodule update --init --depth 1 runtime/mruby" >&2; exit 1; }

# mruby itself, from the pin with our patches over it (runtime/mruby-patches), in a copy the build owns: the
# submodule stays as upstream has it, and nothing that updates submodules can take a patch back out. The whole build
# always rebuilds it; --wasm and --native build whatever is missing, or was built from another pin or other patches,
# so a fresh checkout can go straight to either, and a checkout that has one can ask for the other. --native needs
# the host interpreter alone and asks for no Emscripten; --wasm needs the emscripten target too, which a --native
# build leaves out.
# What mruby is built from: the pin, our patches, the build config, and the gems it compiles in (runtime/mrbgems). A
# change to any of them builds mruby again. Before the gems and the config were part of it, an edited gem kept the
# mruby built before the edit, here and in every CI cache (sonic-pi-core's float printing, 2026-11-17).
FROM="$(git -C "$MR" rev-parse HEAD) $( { cat "$PATCHES"/*.patch "$ROOT/runtime/build_config.rb"; find "$ROOT/runtime/mrbgems" -type f | LC_ALL=C sort | while read -r f; do cat "$f"; done; } | { sha256sum 2>/dev/null || shasum -a 256; } | cut -d' ' -f1)"
HOST_MRBC="$MRUBY_BUILD_DIR/host/bin/mrbc"
# mruby's flags for a target (host or emscripten), read from the file its mruby-config is made from: a shell script
# elsewhere, but a .bat on Windows, which bash cannot run, so the file itself (its $(MRUBY_PACKAGE_DIR) that target's
# build, its quotes dropped: the words go to the compiler as they are)
mruby_flags_file() { echo "$MRUBY_BUILD_DIR/$1/lib/libmruby.flags.mak"; }
mruby_flag() { sed -n "s/^MRUBY_$2 = *//p" "$(mruby_flags_file "$1")" | sed -e "s|\$(MRUBY_PACKAGE_DIR)|$MRUBY_BUILD_DIR/$1|g" -e 's/"//g'; }
built() { [ "$(cat "$MRUBY_BUILD_DIR/$1/built-from" 2>/dev/null)" = "$FROM" ]; }   # a target, built from FROM
NEED_MRUBY=""
if [ -z "$MODE" ]; then
  NEED_MRUBY="host + emscripten"
elif { [ "$MODE" = "--plain" ] || [ "$MODE" = "--bytecode" ]; } && { ! built host || [ ! -x "$HOST_MRBC" ]; }; then
  NEED_MRUBY="host"
elif { [ "$MODE" = "--wasm" ] || [ "$MODE" = "--module" ]; } && { ! built host || ! built emscripten || [ ! -x "$HOST_MRBC" ] || [ ! -f "$(mruby_flags_file emscripten)" ]; }; then
  NEED_MRUBY="host + emscripten"
fi
if [ -n "$NEED_MRUBY" ]; then
  if [ "$(cat "$SRC/.patched-from" 2>/dev/null)" != "$FROM" ]; then
    echo "mruby: the pin, patched…"
    rm -rf "$SRC" && mkdir -p "$SRC"
    # The pin's files, its own submodule's (Prism's) too, times kept: what the patches leave alone is not rebuilt.
    # Only what git tracks, so nothing an earlier build left in the submodule; and no symbolic link, which Windows'
    # bash makes by copying what it points to and so cannot make before that is there (Prism's fuzz corpus, a link to
    # its fixtures, copied first, failed the build there). The build needs none.
    git -C "$MR" -c core.quotePath=false ls-files -s --recurse-submodules | awk -F'\t' '$1 !~ /^120000 / { print $2 }' \
      | tar -C "$MR" -cf - -T - | tar -C "$SRC" -xf -
    for p in "$PATCHES"/*.patch; do
      patch -s -p1 -N -d "$SRC" < "$p" || { echo "$(basename "$p") does not apply to mruby $(git -C "$MR" rev-parse --short HEAD)" >&2; exit 1; }
    done
    echo "$FROM" > "$SRC/.patched-from"
  fi
  echo "mruby ($NEED_MRUBY)…"
  [ "$NEED_MRUBY" = "host" ] && export SP_HOST_ONLY=1
  (cd "$SRC" && rake -j"$(sysctl -n hw.ncpu 2>/dev/null || nproc)" > "$OUT/mruby-build.log" 2>&1) || { tail -40 "$OUT/mruby-build.log"; exit 1; }
  echo "$FROM" > "$MRUBY_BUILD_DIR/host/built-from"
  if [ "$NEED_MRUBY" != "host" ]; then echo "$FROM" > "$MRUBY_BUILD_DIR/emscripten/built-from"; fi
fi
# The runtime's Ruby, in load order (runtime/load-order.txt), as one bytecode
# blob.
LIB="$ROOT/runtime/lib/sonic_pi"
grep -v -e '^#' -e '^$' "$ROOT/runtime/load-order.txt" | while IFS= read -r f; do cat "$ROOT/$f" || exit 1; done > "$OUT/runtime.rb"
"$MRUBY_BUILD_DIR/host/bin/mrbc" -B sp_runtime_irep -o "$OUT/runtime_irep.c" "$OUT/runtime.rb"
# A native host's runtime (runtime/host/runtime_host.h, in a plugin or an app): the same, with what a program can do
# where there are files (native.rb). The web's, and sp-trace's, carry none of it.
cat "$OUT/runtime.rb" "$LIB/native.rb" > "$OUT/runtime_native.rb"
"$MRUBY_BUILD_DIR/host/bin/mrbc" -B sp_runtime_irep -o "$OUT/runtime_native_irep.c" "$OUT/runtime_native.rb"

# The scheduler and Time State (runtime/time-state): a static library, for the host mruby or for the wasm. The wasm's has
# no system of its own and takes its memory from the module's malloc, so Emscripten links it as it does C.
TIME_STATE="$ROOT/build/time-state"
build_time_state() {   # host or wasm
  local target=()
  [ "$1" = "wasm" ] && target=(--target wasm32-unknown-unknown)
  # by path, from rustup: another Rust before it on PATH is not the pinned one, and has no wasm32 target
  local cargo=cargo rustc="${RUSTC:-rustc}"
  if command -v rustup > /dev/null; then
    cargo="$(cd "$ROOT/runtime/time-state" && rustup which cargo)" && rustc="$(cd "$ROOT/runtime/time-state" && rustup which rustc)" || exit 1
  fi
  (cd "$ROOT/runtime/time-state/c" && RUSTC="$rustc" CARGO_TARGET_DIR="$TIME_STATE" "$cargo" build --release --locked ${target[@]+"${target[@]}"}) || exit 1
}
TIME_STATE_WASM="$TIME_STATE/wasm32-unknown-unknown/release/libtime_state_c.a"
if [ -z "$MODE" ] || [ "$MODE" = "--wasm" ] || [ "$MODE" = "--module" ]; then build_time_state wasm; fi
if [ "$MODE" = "--bytecode" ]; then build_time_state host; fi

# The module's own stack. C calls inside it (the interpreter, the parser, a value asked for its text) nest as deep as
# the program makes them, and mruby stops each at a limit of its own (SystemStackError, "nesting too deep"). The stack
# has to hold that depth for the limit to be what stops it: the parser's is the deepest and needs between 512 KB and
# 1 MB, where Emscripten's default is 64 KB. The stack comes first in the memory, so one that does run out stops the
# runtime at once and cannot write over the data that would otherwise lie below it.
MODULE_STACK="-sSTACK_SIZE=4194304 -Wl,--stack-first"

if [ -z "$MODE" ] || [ "$MODE" = "--wasm" ]; then
  emcc $(mruby_flag emscripten CFLAGS) $(mruby_flag emscripten LDFLAGS) \
    "$ROOT/runtime/host/sp_host.c" "$ROOT/runtime/host/sp_time_state.c" "$OUT/runtime_irep.c" "$TIME_STATE_WASM" $(mruby_flag emscripten LIBS) \
    -O2 -g0 -o "$OUT/sp_runtime.mjs" $MODULE_STACK \
    -sMODULARIZE=1 -sEXPORT_ES6=1 -sENVIRONMENT=node,web,worker -sALLOW_MEMORY_GROWTH=1 \
    -sEXPORTED_FUNCTIONS=_sp_gamepad,_sp_set_outputs,_sp_node_event,_sp_follow_node_reports,_sp_init,_sp_install_table,_sp_install_synth,_sp_set_samples_dir,_sp_install_sample,_sp_trace,_sp_version,_sp_live_boot,_sp_run,_sp_tick,_sp_stop_all,_sp_silence,_sp_engine_lost,_sp_stop_job,_sp_run_group,_sp_stop_group,_sp_group_under,_sp_stop_subtree,_sp_stop_run,_sp_process_table,_sp_process_table_len,_sp_live_stop_after,_sp_set_link_bpm,_sp_set_link_grid,_sp_set_link_playing,_sp_set_time_warp,_sp_set_volume,_sp_set_drive,_sp_hold,_sp_sched_ahead,_sp_cue,_sp_out_ptr,_sp_out_len,_sp_buffer_for,_sp_synthdef_for,_malloc,_free \
    -sEXPORTED_RUNTIME_METHODS=ccall,cwrap,UTF8ToString,HEAPU8,HEAPF64
  ls -la "$OUT/sp_runtime.mjs" "$OUT/sp_runtime.wasm"

  build_share
fi

# wasm2c() prints the path of the built wasm2c binary, and fails if there is none. build_wasm2c builds it from the
# WABT submodule, unless build/wabt already has one built from the same commit. wasm2c is the only WABT tool we
# use. Its source includes picosha2.h from WABT's third_party/picosha2 submodule, so build_wasm2c fetches that
# submodule first.
wasm2c() { for c in "$WABT_BUILD/wasm2c$EXE" "$WABT_BUILD/Release/wasm2c$EXE"; do [ -x "$c" ] && { echo "$c"; return 0; }; done; return 1; }
build_wasm2c() {
  [ -f "$WABT/CMakeLists.txt" ] || { echo "no WABT: git submodule update --init --depth 1 runtime/wabt" >&2; exit 1; }
  local pin
  pin="$(git -C "$WABT" rev-parse HEAD)"
  if [ "$(cat "$WABT_BUILD/built-from" 2>/dev/null)" = "$pin" ] && wasm2c > /dev/null; then return 0; fi
  echo "wasm2c, from WABT $(git -C "$WABT" describe --tags 2>/dev/null || echo "$pin")…"
  [ -f "$WABT/third_party/picosha2/picosha2.h" ] || git -C "$WABT" submodule update --init --depth 1 third_party/picosha2
  { cmake -S "$WABT" -B "$WABT_BUILD" -DCMAKE_BUILD_TYPE=Release -DBUILD_TESTS=OFF -DBUILD_LIBWASM=OFF -DBUILD_FUZZ_TOOLS=OFF -DWITH_WASI=OFF \
      && cmake --build "$WABT_BUILD" --config Release --target wasm2c -j "$(sysctl -n hw.ncpu 2>/dev/null || nproc)"; } > "$OUT/wabt-build.log" 2>&1 \
    || { tail -40 "$OUT/wabt-build.log"; exit 1; }
  wasm2c > /dev/null || { echo "the WABT build left no wasm2c under $WABT_BUILD" >&2; exit 1; }
  echo "$pin" > "$WABT_BUILD/built-from"
}

# Builds the host module and translates it to C. The module differs from the web runtime (sp_runtime.wasm) in two
# ways. First, its bytecode includes native.rb (sample paths and load_synthdefs). Second, sp_host.c is
# compiled with SP_HOST_CALLS, which defines the SonicPi::Native methods that native.rb calls; they call the host
# through the module's "sp_host" imports. emcc also writes sp_module.mjs, the JavaScript a page would load the
# module with. Native hosts use sp_module.c instead, so we delete the .mjs. wasm2c then translates sp_module.wasm
# to C, split into 8 files so they can compile in parallel. We prepend #include "sp_module_config.h" to the two
# generated headers, so every file that includes them is compiled with our wasm2c settings
# (runtime/host/sp_module_config.h).
build_module() {
  build_wasm2c
  rm -rf "$MODULE" && mkdir -p "$MODULE"
  emcc $(mruby_flag emscripten CFLAGS) $(mruby_flag emscripten LDFLAGS) -DSP_HOST_CALLS \
    "$HOST/sp_host.c" "$HOST/sp_time_state.c" "$OUT/runtime_native_irep.c" "$TIME_STATE_WASM" $(mruby_flag emscripten LIBS) \
    -O2 -g0 -o "$MODULE/sp_module.mjs" $MODULE_STACK \
    -sMODULARIZE=1 -sEXPORT_ES6=1 -sALLOW_MEMORY_GROWTH=1 -sEXPORTED_FUNCTIONS=_malloc,_free \
    -sERROR_ON_UNDEFINED_SYMBOLS=0 -sWARN_ON_UNDEFINED_SYMBOLS=0   # sp_module.c implements the sp_host imports, not JavaScript
  rm "$MODULE/sp_module.mjs"
  "$(wasm2c)" "$MODULE/sp_module.wasm" --module-name=spm --num-outputs=8 -o "$MODULE/sp_module_gen.c"
  for h in "$MODULE/sp_module_gen.h" "$MODULE/sp_module_gen-impl.h"; do
    { echo '#include "sp_module_config.h"'; cat "$h"; } > "$h.new" && mv "$h.new" "$h"
  done
  # Copy the wasm2c runtime next to the generated C. Both must come from the same WABT version, and with the
  # runtime in this folder a machine that compiles the module needs no WABT checkout.
  mkdir "$MODULE_RT" && cp "$WABT"/wasm2c/wasm-rt* "$MODULE_RT/"
  ls -la "$MODULE/sp_module.wasm"
}
if [ -z "$MODE" ] || [ "$MODE" = "--module" ]; then build_module; fi
if [ -z "$MODE" ]; then build_native; fi

# --plain: sp-trace-plain is sp_trace_main.c linked with sp_host.c, the web runtime's bytecode (runtime_irep.c) and
# the host mruby, with no WebAssembly module. Use it with a debugger or a sanitizer. On sp-trace a debugger shows
# wasm2c's generated C instead of mruby's source, and a sanitizer cannot detect a bad access that stays inside the
# module's linear memory.
if [ "$MODE" = "--plain" ]; then
  build_time_state host
  "${CC:-cc}" $(mruby_flag host CFLAGS) -DSP_ASSET_ROOT="\"$ROOT\"" -O2 \
    "$HOST/sp_host.c" "$HOST/sp_time_state.c" "$HOST/sp_trace_main.c" "$HOST/sp_thread.c" "$OUT/runtime_irep.c" "$TIME_STATE/release/libtime_state_c.a" \
    $(mruby_flag host LDFLAGS) $(mruby_flag host LIBS) -o "$OUT/sp-trace-plain$EXE"
  ls -la "$OUT/sp-trace-plain$EXE"
fi
