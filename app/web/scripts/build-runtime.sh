#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
# Builds the runtime: mruby for the host and for wasm, the runtime's Ruby
# compiled to bytecode, the wasm module the page and Node load, the share
# link's codec as a wasm module of its own, and sp-trace, the same runtime as a
# native command.
#
#   scripts/build-runtime.sh            # everything
#   scripts/build-runtime.sh --wasm     # relink the wasm
#   scripts/build-runtime.sh --native   # relink sp-trace, building only the host mruby if it is missing
#   scripts/build-runtime.sh --bytecode # the host mruby if it is missing, and the runtime's bytecode: what a native
#                                       # host links (app/plugin), with no Emscripten and no sp-trace
#   scripts/build-runtime.sh --share    # the share link's codec alone: what a native host's page needs of the wasm
#                                       # (app/plugin), with Emscripten and no mruby
#
# Needs rake, a C compiler and Emscripten (emcc on PATH). --native wants no
# Emscripten: it links the runtime against the host's mruby, so the specs can
# be run through the interpreter Sonic Pi ships rather than through MRI
# (ADAPTER="$PWD/build/runtime/sp-trace" ruby scripts/check.rb), where a core
# method mruby lacks would otherwise only show up in the browser.
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
MR="$ROOT/runtime/mruby"                 # mruby as upstream has it: the submodule, never changed in place
SRC="$ROOT/build/mruby-src"             # the copy the build patches and builds
PATCHES="$ROOT/runtime/mruby-patches"   # ours, over the pin
export MRUBY_CONFIG="$ROOT/runtime/build_config.rb"
export MRUBY_BUILD_DIR="${SP_MRUBY_BUILD_DIR:-$ROOT/build/mruby}"   # SP_MRUBY_BUILD_DIR: another build of mruby beside the usual one
OUT="$ROOT/build/runtime"
mkdir -p "$OUT"

MODE="${1:-}"
case "$MODE" in ""|--wasm|--native|--bytecode|--share) ;; *) echo "usage: $(basename "$0") [--wasm|--native|--bytecode|--share]" >&2; exit 1;; esac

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
elif { [ "$MODE" = "--native" ] || [ "$MODE" = "--bytecode" ]; } && { ! built host || [ ! -x "$HOST_MRBC" ]; }; then
  NEED_MRUBY="host"
elif [ "$MODE" = "--wasm" ] && { ! built host || ! built emscripten || [ ! -x "$HOST_MRBC" ] || [ ! -f "$(mruby_flags_file emscripten)" ]; }; then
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
# Another build of mruby beside the usual one (SP_MRUBY_BUILD_DIR, with SP_MRUBY_ARCHS: the other architecture of a
# universal plugin) is only that: the runtime and sp-trace in build/runtime stay the usual build's.
# --bytecode goes on, for the bytecode from that mruby (a Windows plugin's, built with MSVC for each architecture).
if [ -n "${SP_MRUBY_BUILD_DIR:-}" ] && [ "$MODE" != "--bytecode" ]; then exit 0; fi

# The runtime's Ruby, in load order, as one bytecode blob.
LIB="$ROOT/runtime/lib/sonic_pi"
# the rules are Sonic Pi's own file, compiled in as it is: the server reads it, the runtime is built from it. And so
# is the naming of a game controller's cues (gamepad_cues.rb), which the server reads the same way
SERVER_LIB="$(cd "$ROOT/../../app/server/ruby/lib/sonicpi" && pwd)"
cat "$LIB/errors.rb" "$LIB/defaults.rb" "$SERVER_LIB/validation.rb" "$SERVER_LIB/gamepad_cues.rb" "$LIB/float_format.rb" "$LIB/ring.rb" "$LIB/rand.rb" "$LIB/rand_verbs.rb" "$LIB/note.rb" "$LIB/time_state.rb" "$LIB/preparser.rb" "$ROOT/runtime/data/synths.rb" "$ROOT/runtime/data/theory.rb" "$ROOT/runtime/data/lang.rb" "$ROOT/runtime/data/samples.rb" "$LIB/theory.rb" "$LIB/samples.rb" "$LIB/cue_history.rb" "$LIB/scheduler.rb" "$LIB/lang.rb" "$LIB/lang_more.rb" "$LIB/synth_meta.rb" "$LIB/adapter.rb" > "$OUT/runtime.rb"
"$MRUBY_BUILD_DIR/host/bin/mrbc" -B sp_runtime_irep -o "$OUT/runtime_irep.c" "$OUT/runtime.rb"
# A native host's runtime (runtime/host/runtime_host.h, in a plugin or an app): the same, with what a program can do
# where there are files (native.rb). The web's, and sp-trace's, carry none of it.
cat "$OUT/runtime.rb" "$LIB/native.rb" > "$OUT/runtime_native.rb"
"$MRUBY_BUILD_DIR/host/bin/mrbc" -B sp_runtime_irep -o "$OUT/runtime_native_irep.c" "$OUT/runtime_native.rb"

# The module's own stack. C calls inside it (the interpreter, the parser, a value asked for its text) nest as deep as
# the program makes them, and mruby stops each at a limit of its own (SystemStackError, "nesting too deep"). The stack
# has to hold that depth for the limit to be what stops it: the parser's is the deepest and needs between 512 KB and
# 1 MB, where Emscripten's default is 64 KB. The stack comes first in the memory, so one that does run out stops the
# runtime at once and cannot write over the data that would otherwise lie below it.
MODULE_STACK="-sSTACK_SIZE=4194304 -Wl,--stack-first"

if [ -z "$MODE" ] || [ "$MODE" = "--wasm" ]; then
  emcc $(mruby_flag emscripten CFLAGS) $(mruby_flag emscripten LDFLAGS) \
    "$ROOT/runtime/host/sp_host.c" "$OUT/runtime_irep.c" $(mruby_flag emscripten LIBS) \
    -O2 -g0 -o "$OUT/sp_runtime.mjs" $MODULE_STACK \
    -sMODULARIZE=1 -sEXPORT_ES6=1 -sENVIRONMENT=node,web,worker -sALLOW_MEMORY_GROWTH=1 \
    -sEXPORTED_FUNCTIONS=_sp_gamepad,_sp_init,_sp_install_table,_sp_install_synth,_sp_set_samples_dir,_sp_install_sample,_sp_trace,_sp_version,_sp_live_boot,_sp_run,_sp_tick,_sp_stop_all,_sp_silence,_sp_engine_lost,_sp_stop_job,_sp_run_group,_sp_stop_group,_sp_group_under,_sp_stop_subtree,_sp_stop_run,_sp_process_table,_sp_process_table_len,_sp_live_stop_after,_sp_set_link_bpm,_sp_set_link_grid,_sp_set_link_playing,_sp_set_time_warp,_sp_hold,_sp_sched_ahead,_sp_cue,_sp_out_ptr,_sp_out_len,_sp_buffer_for,_sp_synthdef_for,_malloc,_free \
    -sEXPORTED_RUNTIME_METHODS=ccall,cwrap,UTF8ToString,HEAPU8,HEAPF64
  ls -la "$OUT/sp_runtime.mjs" "$OUT/sp_runtime.wasm"

  build_share
fi

# The native command: the same host seam and the same bytecode, linked
# against the host's mruby. SP_ASSET_ROOT is where it looks for the random
# tables and the built-in sounds when it is not told; this checkout, since
# that is what the specs are run from.
if [ -z "$MODE" ] || [ "$MODE" = "--native" ]; then
  EXE=""
  case "$(uname -s 2>/dev/null || echo)" in MINGW*|MSYS*|CYGWIN*) EXE=".exe";; esac
  "${CC:-cc}" $(mruby_flag host CFLAGS) -DSP_ASSET_ROOT="\"$ROOT\"" -O2 \
    "$ROOT/runtime/host/sp_host.c" "$ROOT/runtime/host/sp_trace_main.c" "$OUT/runtime_irep.c" \
    $(mruby_flag host LDFLAGS) $(mruby_flag host LIBS) -o "$OUT/sp-trace$EXE"
  ls -la "$OUT/sp-trace$EXE"
fi
