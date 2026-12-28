#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
# Makes the sessions tests/from_lean.rs runs: the Lean model in model/ makes up sessions and works out what must happen
# in each. They are the same every time, and 48 MB, so they aren't in git. Each kind is made by a few of them side by
# side. Needs Lean (model/README.md).
set -euo pipefail
here="$(cd "$(dirname "$0")/.." && pwd)"
lean="$here/model"
out="$here/tests/from-lean"
lake="${LAKE:-$(command -v lake || echo "$HOME/.elan/bin/lake")}"
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
cd "$lean"
"$lake" build TimeState export > "$tmp/build.log" 2>&1 || { tail -20 "$tmp/build.log" >&2; exit 1; }
jobs=()
make() {   # kind, how many, seed
  .lake/build/bin/export "$1" "$2" "$3" > "$tmp/$1.$3" 2> "$tmp/$1.$3.err" & jobs+=($!)
}
for seed in 1 2; do
  make lang 1500 $seed; make guards 1500 $seed; make tempo 1200 $seed; make ahead 1500 $seed; make rounding 900 $seed; make daw 1300 $seed
  make link 1500 $seed; make promises 320 $seed; make promises 320 $((seed + 2))
  make promises-killed 320 $seed; make promises-killed 320 $((seed + 2))
  make dying 1500 $seed; make dying-tempo 900 $seed
done
make numbers 4000 1
for j in "${jobs[@]}"; do wait "$j" || { cat "$tmp"/*.err >&2; exit 1; }; done
mkdir -p "$out"
for kind in lang guards tempo ahead rounding link daw promises promises-killed dying dying-tempo numbers; do
  cat "$tmp/$kind".[0-9] > "$out/$kind.txt"
  echo "$kind: $(cat "$tmp/$kind".*.err | tr '\n' ';')"
done
