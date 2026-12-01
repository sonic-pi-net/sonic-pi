#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (c) 2026 Sam Aaron
#
# A release's installers are built and signed in CI, and a CI artifact on a public repository can be downloaded by
# anyone signed in to GitHub. So before upload they are encrypted here to the release key (.github/plugin-release.pub),
# as Clockwork's scripts/encrypt-crasher.sh does a fuzz crasher: a fresh AES key for the archive, that key sealed with
# RSA. Only the holder of the private key reads it. The attestation is made over the files themselves, before this,
# so after decrypting, `gh attestation verify <file> --repo sonic-pi-net/sonic-pi` shows each one is what CI built.
#
#   scripts/seal-release.sh <out> <file>...        # writes <out>.tar.enc and <out>.key.enc
#
# To read one, with the private key (kept off the repository, Sam's):
#
#   openssl pkeyutl -decrypt -inkey plugin-release.pem -in <out>.key.enc -out key.bin
#   openssl enc -d -aes-256-cbc -pbkdf2 -pass file:key.bin -in <out>.tar.enc | tar x
#
# The key pair was made once with:
#
#   openssl genpkey -algorithm RSA -pkeyopt rsa_keygen_bits:4096 -out plugin-release.pem
#   openssl pkey -in plugin-release.pem -pubout -out plugin-release.pub
set -euo pipefail

out="$1"
shift
[ $# -gt 0 ] || { echo "seal-release: no files to seal" >&2; exit 1; }
pub="$(cd "$(dirname "$0")/../../.." && pwd)/.github/plugin-release.pub"
[ -f "$pub" ] || { echo "seal-release: no release key at $pub" >&2; exit 1; }

key="$(mktemp)"
trap 'rm -f "$key"' EXIT
openssl rand -hex 32 > "$key"
# Each file by its name only, so the archive unpacks flat wherever it's opened. Each -C by its absolute path: tar
# takes a relative one from the folder the -C before it changed to.
args=()
for f in "$@"; do
  [ -f "$f" ] || { echo "seal-release: no file $f" >&2; exit 1; }
  args+=(-C "$(cd "$(dirname "$f")" && pwd)" "$(basename "$f")")
done
tar cf - "${args[@]}" | openssl enc -aes-256-cbc -pbkdf2 -pass "file:$key" -out "$out.tar.enc"
openssl pkeyutl -encrypt -pubin -inkey "$pub" -in "$key" -out "$out.key.enc"
echo "seal-release: $# file(s) sealed as $out.tar.enc + $out.key.enc"
