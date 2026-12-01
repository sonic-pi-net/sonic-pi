#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (c) 2026 Sam Aaron
#
# For the Mac release job in CI (.github/workflows/plugin.yml, release-mac): makes a keychain for this run only, in
# RUNNER_TEMP, holding the Developer ID identities release-mac.sh signs with, and notarytool's credentials as the
# keychain profile release-mac.sh notarises with. The release environment's secrets supply them, and only a
# plugin-v* tag, approved by a reviewer, can read those:
#
#   MAC_CERTIFICATES_P12       base64 of a .p12 with both identities, Developer ID Application and Developer ID
#                              Installer, each with its private key (Keychain Access: select both, Export Items)
#   MAC_CERTIFICATES_PASSWORD  the .p12's password
#   NOTARY_API_KEY             an App Store Connect API key's .p8 file, as it is (Users and Access, Integrations)
#   NOTARY_KEY_ID, NOTARY_ISSUER_ID   that key's ID and its issuer ID (environment variables, not secret)
#
# It prints the keychain's path, which release-mac.sh takes as SONIC_PI_NOTARY_KEYCHAIN. `--delete` removes the
# keychain again, as the job's last step does whether the release passed or not.
#
#   scripts/ci-mac-keychain.sh [--delete]
set -euo pipefail

kc="${RUNNER_TEMP:?run on a GitHub runner}/release.keychain-db"
profile="${SONIC_PI_NOTARY_PROFILE:-sonic-pi-notary}"
fail() { echo "ci-mac-keychain: $*" >&2; exit 1; }

if [ "${1:-}" = "--delete" ]; then
  security delete-keychain "$kc" 2>/dev/null || true
  rm -f "$RUNNER_TEMP/release.p12" "$RUNNER_TEMP/notary.p8"
  exit 0
fi
for v in MAC_CERTIFICATES_P12 MAC_CERTIFICATES_PASSWORD NOTARY_API_KEY NOTARY_KEY_ID NOTARY_ISSUER_ID; do
  [ -n "${!v:-}" ] || fail "$v is not set: the release environment needs it"
done

p12="$RUNNER_TEMP/release.p12"
p8="$RUNNER_TEMP/notary.p8"
trap 'rm -f "$p12" "$p8"' EXIT
# A password only this run knows: the keychain is unlocked for the release and deleted after it.
pw="$(openssl rand -hex 24)"
security create-keychain -p "$pw" "$kc"
security set-keychain-settings -lut 21600 "$kc"
security unlock-keychain -p "$pw" "$kc"
printf '%s' "$MAC_CERTIFICATES_P12" | base64 --decode > "$p12"
security import "$p12" -k "$kc" -P "$MAC_CERTIFICATES_PASSWORD" -f pkcs12 \
  -T /usr/bin/codesign -T /usr/bin/productbuild -T /usr/bin/pkgbuild > /dev/null
# Lets codesign and productbuild use the keys without a prompt nobody is there to answer.
security set-key-partition-list -S apple-tool:,apple:,codesign: -s -k "$pw" "$kc" > /dev/null
# On the search list, ahead of the login keychain, so `security find-identity` (mac-release-common.sh) finds them.
security list-keychains -d user -s "$kc" $(security list-keychains -d user | tr -d '"')

security find-identity -v -p codesigning "$kc" | grep -q '"Developer ID Application:' \
  || fail "the .p12 has no Developer ID Application identity with its private key"
security find-identity -v -p basic "$kc" | grep -q '"Developer ID Installer:' \
  || fail "the .p12 has no Developer ID Installer identity with its private key"

printf '%s\n' "$NOTARY_API_KEY" > "$p8"
xcrun notarytool store-credentials "$profile" --key "$p8" --key-id "$NOTARY_KEY_ID" --issuer "$NOTARY_ISSUER_ID" \
  --keychain "$kc" > /dev/null
echo "$kc"
