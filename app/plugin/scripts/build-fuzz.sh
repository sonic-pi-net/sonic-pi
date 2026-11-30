#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
# Builds the plugin's C++ fuzz targets (fuzz/state.cpp, fuzz/onsets.cpp) with libFuzzer, ASan and UBSan into
# target/fuzz, and writes seed inputs for all four targets into target/fuzz/seeds/<target>. cargo-fuzz builds the
# Rust targets (fuzz/Cargo.toml). Inputs that found a bug are kept in fuzz/corpus/<target>/regressions.
#
#   scripts/build-fuzz.sh
#   target/fuzz/state <a scratch corpus> target/fuzz/seeds/state fuzz/corpus/state/regressions -dict=fuzz/state.dict
#   cargo +nightly fuzz run --fuzz-dir fuzz licence <a scratch corpus> target/fuzz/seeds/licence -- -dict=fuzz/licence.dict
#
# libFuzzer writes new inputs into the first directory it is given, so pass a scratch directory first.
# Needs a clang with libFuzzer in CC and CXX (Apple's clang has none; Homebrew's llvm does).
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
OUT="$ROOT/target/fuzz"
: "${CC:=clang}" "${CXX:=clang++}"
AUBIO="$ROOT/../external/aubio-0.4.9/src"
HOST="$ROOT/../web/runtime/host"
CLOCKWORK="$ROOT/../external/supersonic/clockwork/src"
[ -f "$CLOCKWORK/clockwork_audio_file.h" ] || { echo "no Clockwork at $CLOCKWORK: check out the submodules" >&2; exit 1; }
SAN="-fsanitize=address,undefined -fno-sanitize-recover=undefined -g -O1"
mkdir -p "$OUT/aubio"

# Compile aubio as build.rs does (runtime()): every .c file except io/ and windll.c, with the same defines, plus
# libFuzzer coverage. The file names are unique, so each object is named after its source file.
# UBSan's function check is off for aubio only: onset/peakpicker.c calls fvec_peakpick(const fvec_t*, ...) through a
# pointer typed as taking fvec_t*, on every hop. That is undefined in C but works on every ABI we build for.
AUBIO_DEFINES="-DHAVE_STDLIB_H=1 -DHAVE_STDIO_H=1 -DHAVE_MATH_H=1 -DHAVE_STRING_H=1 -DHAVE_LIMITS_H=1 -DHAVE_STDARG_H=1 -DHAVE_ERRNO_H=1 -DHAVE_C99_VARARGS_MACROS=1"
find "$AUBIO" -name '*.c' -not -path "$AUBIO/io/*" -not -name windll.c | sort > "$OUT/aubio/sources"
# shellcheck disable=SC2086
xargs -P "${JOBS:-2}" -I{} sh -c 'o="$1/$(basename "$2" .c).o"; [ "$o" -nt "$2" ] || exec "$3" -std=c99 -w $4 -fsanitize=fuzzer-no-link -fno-sanitize=function $5 -I"$6" -c "$2" -o "$o"' \
  sh "$OUT/aubio" {} "$CC" "$SAN" "$AUBIO_DEFINES" "$AUBIO" < "$OUT/aubio/sources"
# link aubio as a static library, as cc does for the plugin, so unused objects (sampler.o needs aubio's file
# readers) are left out
rm -f "$OUT/libaubio.a"
# shellcheck disable=SC2046
ar rcs "$OUT/libaubio.a" $(sed -e "s|.*/||" -e "s|\.c$|.o|" -e "s|^|$OUT/aubio/|" "$OUT/aubio/sources")

# shellcheck disable=SC2086
"$CXX" -std=c++17 $SAN -fsanitize=fuzzer -I"$ROOT/core" "$ROOT/fuzz/state.cpp" "$ROOT/core/plugin.cpp" -o "$OUT/state"
# shellcheck disable=SC2086
"$CXX" -std=c++20 $SAN -fsanitize=fuzzer -I"$ROOT/core" -I"$HOST" -I"$AUBIO" -I"$CLOCKWORK" \
  "$ROOT/fuzz/onsets.cpp" "$ROOT/core/sound_files.cpp" "$OUT/libaubio.a" -o "$OUT/onsets"

# Seed inputs, rewritten on every build. The C++ targets write their own when built with SP_FUZZ_SEEDS.
rm -rf "$OUT/seeds"
mkdir -p "$OUT/seeds/state" "$OUT/seeds/onsets" "$OUT/seeds/licence" "$OUT/seeds/page_files"
"$CXX" -std=c++17 -DSP_FUZZ_SEEDS -I"$ROOT/core" "$ROOT/fuzz/state.cpp" "$ROOT/core/plugin.cpp" -o "$OUT/state-seeds"
"$OUT/state-seeds" "$OUT/seeds/state"
"$CXX" -std=c++20 -DSP_FUZZ_SEEDS -I"$ROOT/core" -I"$HOST" -I"$AUBIO" -I"$CLOCKWORK" "$ROOT/fuzz/onsets.cpp" -o "$OUT/onsets-seeds"
"$OUT/onsets-seeds" "$OUT/seeds/onsets"
# licence: test/test-licence.txt, and the same text quoted with "> " as in an email reply
cp "$ROOT/test/test-licence.txt" "$OUT/seeds/licence/as-is"
sed 's/^/> /' "$ROOT/test/test-licence.txt" > "$OUT/seeds/licence/quoted"
# page_files: paths the page requests, and paths that try to leave the page folder
i=0
for path in / /code.html /lib/main.js /lib/deep/style.css /%2541.txt /a%20b.txt /__engine/copy \
            /../above.txt /%2e%2e/beside.txt /lib/../../beside.txt //above.txt /C:/above.txt '/..\beside.txt'; do
  printf '%s' "$path" > "$OUT/seeds/page_files/$i"; i=$((i + 1))
done

for t in state onsets licence page_files; do
  echo "$t: $(find "$OUT/seeds/$t" -type f | wc -l | tr -d ' ') seeds"
done
ls -la "$OUT/state" "$OUT/onsets"
