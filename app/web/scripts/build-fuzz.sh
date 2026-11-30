#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
# Builds the runtime's fuzz targets into build/fuzz, with mruby built under ASan and UBSan with libFuzzer coverage
# (runtime/build_config.rb, "fuzz"):
#
#   fuzz_program  Sonic Pi programs on mruby and sp_host.c (runtime/fuzz/fuzz_program.c). Seeds: every program in
#                 specs, copied to build/fuzz/seeds (specs also holds each program's expected trace, which is not a
#                 program).
#   fuzz_host     RuntimeHost, the C++ class the plugin runs the runtime in (runtime/fuzz/fuzz_host.cpp). Seeds in
#                 build/fuzz/seeds-host.
#   fuzz_osc      osc_codec.cpp (runtime/fuzz/fuzz_osc.cpp). Seeds in build/fuzz/seeds-osc.
#
#   scripts/build-runtime.sh --native && scripts/build-fuzz.sh
#   build/fuzz/fuzz_program <a scratch corpus> build/fuzz/seeds runtime/fuzz/corpus -max_total_time=60
#
# --coverage builds build/fuzz/fuzz_program_coverage instead, which counts the lines a corpus reaches
# (scripts/fuzz-coverage.sh).
#
# Needs a clang with libFuzzer in CC and CXX (Apple's clang has none; Homebrew's llvm does). libFuzzer writes new
# inputs into the first directory it is given, so pass a scratch directory first and the corpus after.
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
SRC="$ROOT/build/mruby-src"
OUT="$ROOT/build/fuzz"
export MRUBY_CONFIG="$ROOT/runtime/build_config.rb"
export MRUBY_BUILD_DIR="$ROOT/build/mruby"
: "${CC:=clang}" "${CXX:=clang++}"
export CC LD="$CC"
[ -f "$SRC/Rakefile" ] && [ -f "$ROOT/build/runtime/runtime_irep.c" ] || { echo "no runtime: scripts/build-runtime.sh --native first" >&2; exit 1; }
mkdir -p "$OUT"
if [ "${1:-}" = "--coverage" ]; then
  BUILD=fuzz-coverage; ASK=SP_FUZZ_COVERAGE; BIN=fuzz_program_coverage; HARNESS="-fsanitize=fuzzer -fprofile-instr-generate -fcoverage-mapping"
else
  BUILD=fuzz; ASK=SP_FUZZ; BIN=fuzz_program; HARNESS="-fsanitize=fuzzer,address,undefined"
fi
JOBS="${JOBS:-$(sysctl -n hw.ncpu 2>/dev/null || nproc)}"
(cd "$SRC" && env SP_HOST_ONLY=1 "$ASK=1" rake -j"$JOBS" > "$OUT/mruby-build.log" 2>&1) || { tail -40 "$OUT/mruby-build.log"; exit 1; }

# the mutator's words are the dictionary's
sed -n 's/^\(".*"\)$/\1,/p' "$ROOT/runtime/fuzz/sonic-pi.dict" > "$OUT/words.inc"
rm -rf "$OUT/seeds" && mkdir -p "$OUT/seeds"
(cd "$ROOT/specs" && find . -name '*.rb' | while read -r f; do f="${f#./}"; cp "$f" "$OUT/seeds/${f//\//__}"; done)

FLAGS="$MRUBY_BUILD_DIR/$BUILD/lib/libmruby.flags.mak"
mruby_flag() { sed -n "s/^MRUBY_$1 = *//p" "$FLAGS" | sed -e "s|\$(MRUBY_PACKAGE_DIR)|$MRUBY_BUILD_DIR/$BUILD|g" -e 's/"//g'; }
# shellcheck disable=SC2046,SC2086
"$CC" $(mruby_flag CFLAGS) $HARNESS -I"$OUT" \
  "$ROOT/runtime/fuzz/fuzz_program.c" "$ROOT/runtime/host/sp_host.c" "$ROOT/build/runtime/runtime_irep.c" \
  $(mruby_flag LDFLAGS) $(mruby_flag LIBS) -o "$OUT/$BIN"
ls -la "$OUT/$BIN"
echo "$(find "$OUT/seeds" -type f | wc -l | tr -d ' ') seeds in $OUT/seeds"

# fuzz_host: RuntimeHost (runtime/host) linked with the fuzz build of mruby and runtime_native_irep.c, which includes
# native.rb (needed for load_synthdefs, sample paths and run_file). The C++ is compiled with the -D and -I flags from
# mruby's CFLAGS, as the plugin's build.rs does, because mruby's defines change the layout of mrb_state.
# fuzz_host_seeds is the same file built with SP_FUZZ_SEEDS, and writes the seed inputs.
if [ "$BUILD" = fuzz ]; then
  HOST="$ROOT/runtime/host"
  OSC="$ROOT/../external/supersonic/clockwork/src/vendor/oscpack"
  [ -f "$OSC/osc/OscTypes.cpp" ] || { echo "no oscpack at $OSC: check out the submodules" >&2; exit 1; }
  ETC="$(cd "$ROOT/../../etc" && pwd)"
  MRUBY_WORDS=$(mruby_flag CFLAGS | tr ' ' '\n' | grep -E '^-[DI]' | tr '\n' ' ')
  SAN="-fsanitize=address,undefined -fno-sanitize-recover=undefined -fno-omit-frame-pointer -g -O1"
  # shellcheck disable=SC2046,SC2086
  "$CC" $(mruby_flag CFLAGS) -c "$HOST/sp_host.c" -o "$OUT/host_sp_host.o"
  # shellcheck disable=SC2046,SC2086
  "$CC" $(mruby_flag CFLAGS) -c "$ROOT/build/runtime/runtime_native_irep.c" -o "$OUT/host_runtime_native_irep.o"
  # shellcheck disable=SC2046,SC2086
  "$CXX" -std=c++20 $SAN -fsanitize=fuzzer $MRUBY_WORDS -I"$HOST" -I"$OSC" -DSP_FUZZ_ETC="\"$ETC\"" \
    "$ROOT/runtime/fuzz/fuzz_host.cpp" "$HOST/runtime_host.cpp" "$HOST/files.cpp" "$HOST/osc_codec.cpp" \
    "$OSC/osc/OscOutboundPacketStream.cpp" "$OSC/osc/OscReceivedElements.cpp" "$OSC/osc/OscTypes.cpp" \
    "$OUT/host_sp_host.o" "$OUT/host_runtime_native_irep.o" $(mruby_flag LDFLAGS) $(mruby_flag LIBS) -o "$OUT/fuzz_host"
  # shellcheck disable=SC2086
  "$CXX" -std=c++20 -DSP_FUZZ_SEEDS $MRUBY_WORDS -I"$HOST" -I"$OSC" "$ROOT/runtime/fuzz/fuzz_host.cpp" -o "$OUT/fuzz_host_seeds"
  rm -rf "$OUT/seeds-host" && mkdir -p "$OUT/seeds-host"
  "$OUT/fuzz_host_seeds" "$OUT/seeds-host"
  ls -la "$OUT/fuzz_host"
  echo "$(find "$OUT/seeds-host" -type f | wc -l | tr -d ' ') seeds in $OUT/seeds-host"

  # fuzz_osc: osc_codec.cpp and oscpack only, no mruby
  # shellcheck disable=SC2086
  "$CXX" -std=c++20 $SAN -fsanitize=fuzzer -I"$HOST" -I"$OSC" "$ROOT/runtime/fuzz/fuzz_osc.cpp" "$HOST/osc_codec.cpp" \
    "$OSC/osc/OscOutboundPacketStream.cpp" "$OSC/osc/OscReceivedElements.cpp" "$OSC/osc/OscTypes.cpp" -o "$OUT/fuzz_osc"
  "$CXX" -std=c++20 -DSP_FUZZ_SEEDS -I"$HOST" -I"$OSC" "$ROOT/runtime/fuzz/fuzz_osc.cpp" "$HOST/osc_codec.cpp" \
    "$OSC/osc/OscOutboundPacketStream.cpp" "$OSC/osc/OscReceivedElements.cpp" "$OSC/osc/OscTypes.cpp" -o "$OUT/fuzz_osc_seeds"
  rm -rf "$OUT/seeds-osc" && mkdir -p "$OUT/seeds-osc"
  "$OUT/fuzz_osc_seeds" "$OUT/seeds-osc"
  echo "$(find "$OUT/seeds-osc" -type f | wc -l | tr -d ' ') seeds in $OUT/seeds-osc"
fi
