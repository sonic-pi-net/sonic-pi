#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
# Builds the plugin's fuzz targets in C++ (fuzz/state.cpp, fuzz/onsets.cpp) under ASan and UBSan with libFuzzer, into
# target/fuzz, and gathers every target's seeds into target/fuzz/seeds/<target>: states as the plugin writes them,
# sounds, the test hosts' licence, and requests' paths. The targets in Rust (fuzz/Cargo.toml) are cargo-fuzz's to
# build. Each target keeps the inputs that once found something in fuzz/corpus/<target>/regressions.
#
#   scripts/build-fuzz.sh
#   target/fuzz/state <a scratch corpus> target/fuzz/seeds/state fuzz/corpus/state/regressions -dict=fuzz/state.dict
#   cargo +nightly fuzz run --fuzz-dir fuzz licence <a scratch corpus> target/fuzz/seeds/licence -- -dict=fuzz/licence.dict
#
# A libFuzzer binary given directories writes what it finds into the first, so give it a scratch one first.
# Needs a clang with libFuzzer: CC and CXX name it (Apple's has none; Homebrew's llvm does).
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

# aubio as build.rs compiles it (runtime()): every source but its own file readers (io/) and windll.c, with the
# same defines, here with the fuzzer's coverage. Their names are unique, so each object is named by its source's.
# All of UBSan but its function check: aubio's peak picker calls fvec_peakpick, which takes a const fvec_t*, through
# a pointer to a function taking an fvec_t* (onset/peakpicker.c), on every hop. Undefined in C, one ABI everywhere.
AUBIO_DEFINES="-DHAVE_STDLIB_H=1 -DHAVE_STDIO_H=1 -DHAVE_MATH_H=1 -DHAVE_STRING_H=1 -DHAVE_LIMITS_H=1 -DHAVE_STDARG_H=1 -DHAVE_ERRNO_H=1 -DHAVE_C99_VARARGS_MACROS=1"
find "$AUBIO" -name '*.c' -not -path "$AUBIO/io/*" -not -name windll.c | sort > "$OUT/aubio/sources"
# shellcheck disable=SC2086
xargs -P "${JOBS:-2}" -I{} sh -c 'o="$1/$(basename "$2" .c).o"; [ "$o" -nt "$2" ] || exec "$3" -std=c99 -w $4 -fsanitize=fuzzer-no-link -fno-sanitize=function $5 -I"$6" -c "$2" -o "$o"' \
  sh "$OUT/aubio" {} "$CC" "$SAN" "$AUBIO_DEFINES" "$AUBIO" < "$OUT/aubio/sources"
# a library, as cc makes one for the plugin: what nothing uses (aubio's sampler, which reads files) is left out
rm -f "$OUT/libaubio.a"
# shellcheck disable=SC2046
ar rcs "$OUT/libaubio.a" $(sed -e "s|.*/||" -e "s|\.c$|.o|" -e "s|^|$OUT/aubio/|" "$OUT/aubio/sources")

# shellcheck disable=SC2086
"$CXX" -std=c++17 $SAN -fsanitize=fuzzer -I"$ROOT/core" "$ROOT/fuzz/state.cpp" "$ROOT/core/plugin.cpp" -o "$OUT/state"
# shellcheck disable=SC2086
"$CXX" -std=c++20 $SAN -fsanitize=fuzzer -I"$ROOT/core" -I"$HOST" -I"$AUBIO" -I"$CLOCKWORK" \
  "$ROOT/fuzz/onsets.cpp" "$ROOT/core/sound_files.cpp" "$OUT/libaubio.a" -o "$OUT/onsets"

# The seeds, written afresh: the C++ targets write theirs (built with SP_FUZZ_SEEDS, as programs).
rm -rf "$OUT/seeds"
mkdir -p "$OUT/seeds/state" "$OUT/seeds/onsets" "$OUT/seeds/licence" "$OUT/seeds/page_files"
"$CXX" -std=c++17 -DSP_FUZZ_SEEDS -I"$ROOT/core" "$ROOT/fuzz/state.cpp" "$ROOT/core/plugin.cpp" -o "$OUT/state-seeds"
"$OUT/state-seeds" "$OUT/seeds/state"
"$CXX" -std=c++20 -DSP_FUZZ_SEEDS -I"$ROOT/core" -I"$HOST" -I"$AUBIO" -I"$CLOCKWORK" "$ROOT/fuzz/onsets.cpp" -o "$OUT/onsets-seeds"
"$OUT/onsets-seeds" "$OUT/seeds/onsets"
# the test hosts' licence, as it is and as an email quotes it
cp "$ROOT/test/test-licence.txt" "$OUT/seeds/licence/as-is"
sed 's/^/> /' "$ROOT/test/test-licence.txt" > "$OUT/seeds/licence/quoted"
# the paths a page asks for, and some it must not be given
i=0
for path in / /code.html /lib/main.js /lib/deep/style.css /%2541.txt /a%20b.txt /__engine/copy \
            /../above.txt /%2e%2e/beside.txt /lib/../../beside.txt //above.txt /C:/above.txt '/..\beside.txt'; do
  printf '%s' "$path" > "$OUT/seeds/page_files/$i"; i=$((i + 1))
done

for t in state onsets licence page_files; do
  echo "$t: $(find "$OUT/seeds/$t" -type f | wc -l | tr -d ' ') seeds"
done
ls -la "$OUT/state" "$OUT/onsets"
