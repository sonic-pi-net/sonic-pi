#!/bin/bash
# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (c) 2026 Sam Aaron
#
# Compiles the Mac test host (test/host.mm) to target/host, for scripts/build.sh --test and scripts/notice-check.sh.
# It needs VST3's interface headers, which scripts/build.sh fetches to target/vst3_pluginterfaces
# (VST3_PLUGINTERFACES_INCLUDE_DIR names another folder).
set -euo pipefail
HERE="$(cd "$(dirname "$0")/.." && pwd)"
VST3="${VST3_PLUGINTERFACES_INCLUDE_DIR:-$HERE/target/vst3_pluginterfaces}"
c++ -std=c++17 -fobjc-arc -O1 -I"$VST3" "$HERE/test/host.mm" -framework AppKit -framework WebKit -framework Carbon -framework AudioToolbox -o "$HERE/target/host"
