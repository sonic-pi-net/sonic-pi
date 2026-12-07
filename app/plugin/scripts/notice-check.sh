#!/bin/bash
# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (c) 2026 Sam Aaron
#
# Checks the notice the editor shows in place of its page when the page can't be shown (core/lib.rs notice,
# core/mac.mm), on a Mac. It copies the bundle without its page folder, opens that copy's editor in the test host
# (test/host.mm nopage) and checks what the host's view holds: the notice, filling the view, with the reason and
# the button that shows the log, and no web view. A user only sees the notice when something is wrong with their
# machine or their copy of the plugin, so nothing else would tell us if it stopped working.
#
# The checks read the view, the notice's text and the plugin's log. None of them measures time or sound, so a slow
# machine gives the same result. The host opens one off-screen window.
#
#   scripts/notice-check.sh <Sonic Pi.vst3>
#
# Run by scripts/build.sh --test and by the Plugin workflow's Mac build (.github/workflows/plugin.yml).
set -euo pipefail
HERE="$(cd "$(dirname "$0")/.." && pwd)"
BUNDLE="${1:?usage: scripts/notice-check.sh <Sonic Pi.vst3>}"
[ -f "$BUNDLE/Contents/Resources/page/code.html" ] || { echo "no page in $BUNDLE: build it first (scripts/build.sh)" >&2; exit 1; }

"$HERE/scripts/test-host.sh"
# realpath: the plugin names its bundle by the path the system gives for its binary, with no symbolic links in it
WORK="$(realpath "$(mktemp -d "${TMPDIR:-/tmp}/sonic-pi-notice.XXXXXX")")"
trap 'rm -rf "$WORK"' EXIT
COPY="$WORK/$(basename "$BUNDLE")"
ditto "$BUNDLE" "$COPY"
rm -rf "$COPY/Contents/Resources/page"
SONIC_PI_PLUGIN_LOG="$WORK/host.log" SONIC_PI_PLUGIN_PROBE=1 "$HERE/target/host" "$COPY" nopage "The interface's files are missing from $COPY."
