#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (c) 2026 Sam Aaron
#
# pluginval on a Windows CI runner, as on the Mac: it checks for crashes, hangs and wrong answers, not timing. Its
# Windows build is x64 only, so on an Arm64 runner it runs under emulation and checks the x64 plugin; the arm64
# plugin only gets the offline tests. Run from Git's bash, because PowerShell doesn't wait for a GUI program to exit.
# It opens the plugin's editor, which needs WebView2 (ci-webview2.ps1).
# Each test gets 2 minutes, not the default 30 seconds: WebView2's first start on a runner has taken 20 seconds.
#
#   scripts/ci-pluginval-windows.sh <bundle>        e.g. "dist/Sonic Pi.vst3"
set -euo pipefail

bundle="$1"
version=v1.0.4
sha256=c08e61ce3b96db41636f8ec7e76f4c7e2c13ebdac7fa1b5a1f52b4f32ec715ab
dir="${RUNNER_TEMP:?run on a GitHub runner}/pluginval"

curl -fsSL --retry 5 --retry-all-errors -o "$RUNNER_TEMP/pluginval.zip" \
  "https://github.com/Tracktion/pluginval/releases/download/$version/pluginval_Windows.zip"
echo "$sha256  $RUNNER_TEMP/pluginval.zip" | sha256sum -c -
rm -rf "$dir"
unzip -q "$RUNNER_TEMP/pluginval.zip" -d "$dir"
"$dir/pluginval.exe" --strictness-level 10 --random-seed 1 --timeout-ms 120000 --verbose --validate "$bundle"
