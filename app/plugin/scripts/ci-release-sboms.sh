#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (c) 2026 Sam Aaron
#
# The last step of a release in CI (.github/workflows/plugin.yml, the release-sboms job): keeps the release's SBOMs
# by attaching them to a draft GitHub release for the tag. A workflow artifact is deleted after 90 days and a
# release's files are not. The draft is published by hand when the plugin goes on sale, so a tagged build that is
# never sold leaves no public record:
#
#   gh release edit <tag> --draft=false --latest=false
#
#   scripts/ci-release-sboms.sh <tag> <dir>...
#
# Each <dir> holds the SBOMs one release job wrote (scripts/sbom.mjs). The engine module's two documents are in every
# job's set, copied from the same module, so a document of the same name must be the same file in each: the script
# exits with an error if two differ, and if a <dir> has no SBOM.
#
# Run again for the same tag it replaces the draft. It exits with an error, changing nothing, if the tag's release
# has been published. Needs gh, signed in with the right to write the repository's contents (GH_TOKEN, GH_REPO).
set -euo pipefail

fail() { echo "ci-release-sboms: $*" >&2; exit 1; }
[ $# -ge 2 ] || fail "usage: ci-release-sboms.sh <tag> <dir>..."
tag="$1"; shift
case "$tag" in plugin-v?*) ;; *) fail "the tag is $tag, not plugin-v<version>" ;; esac

gathered="$(mktemp -d)"
trap 'rm -rf "$gathered"' EXIT
for dir in "$@"; do
  found=0
  for f in "$dir"/*.cdx.json; do
    [ -f "$f" ] || continue
    found=1
    name="$(basename "$f")"
    if [ -f "$gathered/$name" ]; then
      cmp -s "$f" "$gathered/$name" || fail "$name in $dir differs from the copy in another folder"
    else
      cp "$f" "$gathered/$name"
    fi
  done
  [ "$found" = 1 ] || fail "$dir has no SBOM"
done
(cd "$gathered" && sha256sum -- *.cdx.json)

# gh finds a draft by its tag, which GitHub's own "release by tag" request does not.
if draft="$(gh release view "$tag" --json isDraft --jq .isDraft 2>/dev/null)"; then
  [ "$draft" = true ] || fail "the release for $tag has been published: its SBOMs are not replaced"
  gh release delete "$tag" --yes
fi
version="${tag#plugin-v}"
gh release create "$tag" --draft --verify-tag \
  --title "Sonic Pi Plugin $version" \
  --notes "The software bills of materials (SBOMs) of Sonic Pi Plugin $version, as CycloneDX documents." \
  "$gathered"/*.cdx.json
echo "draft release for $tag made with $(find "$gathered" -name '*.cdx.json' | wc -l | tr -d ' ') SBOMs"
