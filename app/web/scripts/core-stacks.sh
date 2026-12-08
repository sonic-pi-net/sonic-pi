#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
# Prints the stacks in the core files in a folder, for the WebKit reload probes (.github/workflows/webkit-reload-probe.yml).
# The probes name each core file core.<crashed thread's name>.<pid>. Linux keeps the last 15 characters of a thread's
# name: "ffline renderer" is WebKit's "offline renderer". The program each core came from is the path the core file
# records (file's execfn). gdb prints the signal, the crashed thread's stack and every thread's stack. With
# DEBUGINFOD_URLS set, gdb fetches the program's and its libraries' debug symbols from that server.
#
#   scripts/core-stacks.sh <folder of core files> [most core files to read, 5]
set -u
shopt -s nullglob
cores=("$1"/core.*)
most=${2:-5}
echo "${#cores[@]} core files"
for core in "${cores[@]:0:$most}"; do
  exe=$(file "$core" | sed -n "s/.*execfn: '\([^']*\)'.*/\1/p")
  echo "=== $core (program: ${exe:-not recorded})"
  gdb -batch -nx -iex "set debuginfod enabled on" -ex "set pagination off" -ex "bt 60" -ex "info threads" \
    -ex "thread apply all bt 25" ${exe:+"$exe"} -c "$core" 2>&1 | head -n 800
done
