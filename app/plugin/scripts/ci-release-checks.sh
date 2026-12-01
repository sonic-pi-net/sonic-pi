#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (c) 2026 Sam Aaron
#
# The first step of a release job in CI (.github/workflows/plugin.yml): checks what a release needs before an hour of
# building, so a missing piece stops it at once.
#
#   - The tag the run was started by names the plugin's version: plugin-v<version>, or plugin-v<version>-<anything>
#     for a trial (plugin-v1.0.2-rc.1), where <version> is app/plugin/Cargo.toml's, the version the plugin tells a
#     host and the one in the installers' names. That version goes in PLUGIN_VERSION for the job's later steps.
#   - The release key is in the repository (.github/plugin-release.pub): the installers are uploaded only encrypted
#     to it (scripts/seal-release.sh).
#
#   scripts/ci-release-checks.sh <tag>        (from app/plugin)
set -euo pipefail

fail() { echo "ci-release-checks: $*" >&2; exit 1; }
tag="$1"
version="$(sed -n 's/^version = "\(.*\)"$/\1/p' Cargo.toml | head -n 1)"
[ -n "$version" ] || fail "no version in app/plugin/Cargo.toml"
case "$tag" in
  "plugin-v$version" | "plugin-v$version"-?*) ;;
  *) fail "the tag is $tag, but app/plugin/Cargo.toml says $version" ;;
esac
[ -s ../../.github/plugin-release.pub ] || fail "no release key at .github/plugin-release.pub: the installers can't be encrypted"
openssl pkey -pubin -in ../../.github/plugin-release.pub -noout 2>/dev/null || fail ".github/plugin-release.pub is not a public key"

echo "PLUGIN_VERSION=$version" >> "${GITHUB_ENV:?run in GitHub Actions}"
echo "releasing version $version from $tag"
