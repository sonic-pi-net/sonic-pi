#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (c) 2026 Sam Aaron
#
# The Mac plugin checked as a DAW loads it, on a CI runner (.github/workflows/plugin.yml: the mac build and the
# release):
#
#   - pluginval (Tracktion's plugin checker) loads the VST3 at 44.1, 48 and 96 kHz with block sizes from 64 to 1024,
#     opening and closing its window, saving and restoring its state, and calling it from other threads. It checks for
#     crashes, hangs and wrong answers, not timing, so a slow runner doesn't change the result. Its version and the
#     zip's SHA-256 are fixed here, so a new pluginval release can't change the check. It exits non-zero when it finds
#     no plugin at the path.
#   - auval (Apple's Audio Unit checker) does the same for the Audio Unit. It only checks a component the system has
#     registered, so the bundle goes where a user's would and the registrar is restarted to find it.
#
#   scripts/ci-validate-mac.sh <dist dir>        e.g. dist, holding "Sonic Pi.vst3" and "Sonic Pi.component"
set -euo pipefail

dist="$1"
version=v1.0.4
sha256=3c4c533bda0c5059eea3ddaea752d757ee2025041f0f47e6bcb0e87f6082b29f
dir="${RUNNER_TEMP:?run on a GitHub runner}/pluginval"

curl -fsSL --retry 5 --retry-all-errors -o "$RUNNER_TEMP/pluginval.zip" \
  "https://github.com/Tracktion/pluginval/releases/download/$version/pluginval_macOS.zip"
echo "$sha256  $RUNNER_TEMP/pluginval.zip" | shasum -a 256 -c -
rm -rf "$dir"
unzip -q "$RUNNER_TEMP/pluginval.zip" -d "$dir"
"$dir/pluginval.app/Contents/MacOS/pluginval" --strictness-level 10 --random-seed 1 --verbose --validate "$dist/Sonic Pi.vst3"

mkdir -p "$HOME/Library/Audio/Plug-Ins/Components"
rm -rf "$HOME/Library/Audio/Plug-Ins/Components/Sonic Pi.component"
cp -R "$dist/Sonic Pi.component" "$HOME/Library/Audio/Plug-Ins/Components/"
killall -9 AudioComponentRegistrar 2>/dev/null || true
auval -v aumu SPpl SnPi
