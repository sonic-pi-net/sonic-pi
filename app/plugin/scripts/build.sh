#!/bin/bash
# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (c) 2026 Sam Aaron
#
# Builds "Sonic Pi.vst3": the plugin, the web GUI it shows, and Sonic Pi's
# synthdefs, samples and random tables, which each instance loads its own.
# And "Sonic Pi.component", the same plugin as an Audio Unit, for the hosts
# that take no VST3 (Logic, GarageBand): the same binary and files in a
# bundle of its own.
#
#   scripts/build.sh [--test] [--test-key] [--install] [--universal]
#
# --universal  the plugin for both of a Mac's architectures (arm64 and x86_64) in one bundle, as a release is.
#              Without it the bundle is for this machine's architecture only, which is quicker to build.
# --test     cargo's tests (offline renders), then test/host.mm against the
#            VST3 and test/host_au.mm against the Audio Unit: off-screen
#            windows, rendered audio kept and measured
#            and scripts/notice-check.sh: the notice the editor shows when its
#            page can't be shown
# --install  copies the bundles to ~/Library/Audio/Plug-Ins/VST3 and
#            ~/Library/Audio/Plug-Ins/Components
#
# The plugin runs code only with a licence (core/licence.rs). A --test build also takes licences signed with the test
# key, so that the test hosts can be given one; it says so in its binary, and scripts/release-mac.sh refuses to
# release a bundle that does. A build without --test takes real licences only. --test-key is the same build without
# the tests being run: to try in a DAW with a licence signed by the test key.
#
# Needs the host module built first (in app/web: scripts/build-runtime.sh --module)
# and Sonic Pi's SuperSonic checked out (app/external/supersonic). The engine is built sandboxed, from the engine
# module: scripts/engine-module.sh builds it here, or takes the folder that SP_ENGINE_MODULE_DIR names.
set -euo pipefail
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
WEB="${SONIC_PI_WEB_ROOT:-$HERE/../web}"
ETC="${SONIC_PI_ETC:-$HERE/../../etc}"
PAGE="$WEB/build/plugin-web"   # the page as the plugin carries it: SuperSonic's client in it, nothing from a CDN
# VST3's interface headers, at the tag Clockwork pins (plugins/vst3/CMakeLists.txt): the first under the MIT licence.
VST3_TAG="v3.8.1_build_84"
VST3="${VST3_PLUGINTERFACES_INCLUDE_DIR:-$HERE/target/vst3_pluginterfaces}"
TEST=0; TEST_KEY=0; INSTALL=0; UNIVERSAL=0
for arg in "$@"; do
    case "$arg" in
        --test) TEST=1 ;;
        --test-key) TEST_KEY=1 ;;
        --install) INSTALL=1 ;;
        --universal) UNIVERSAL=1 ;;
        *) echo "unknown argument: $arg" >&2; exit 2 ;;
    esac
done
FEATURES=""; if [ "$TEST" = 1 ] || [ "$TEST_KEY" = 1 ]; then FEATURES="--features test-licence-key"; fi
# the page as the plugin carries it: the app, the examples and the tutorial. The website's own pages (the plugin's
# sales page, its terms, Learn, Support) are the site's and are left out (build-site.mjs --target plugin).
( cd "$WEB" && node scripts/build-web.mjs --out build/plugin-web --supersonic local --target plugin > /dev/null )
for theirs in plugin.html plugin-terms.html; do
    [ ! -e "$PAGE/$theirs" ] || { echo "the plugin's page has $theirs, which is the website's" >&2; exit 1; }
done
[ -f "$PAGE/code.html" ] || { echo "no built page at $PAGE" >&2; exit 1; }
[ -d "$ETC/synthdefs/compiled" ] || { echo "no Sonic Pi etc/ at $ETC (set SONIC_PI_ETC)" >&2; exit 1; }

if [ ! -f "$VST3/pluginterfaces/base/funknown.h" ]; then
    mkdir -p "$VST3"
    git clone --quiet --depth 1 --branch "$VST3_TAG" https://github.com/steinbergmedia/vst3_pluginterfaces.git "$VST3/pluginterfaces"
fi

# The engine module, and CLOCKWORK_SYS_CMAKE_ARGS with its folder (.cargo/config.toml's options plus
# -DCLOCKWORK_SANDBOX_DIR).
source "$HERE/scripts/engine-module.sh"

LIB="$HERE/target/release/libsonic_pi_plugin.dylib"
if [ "$UNIVERSAL" = 1 ]; then
    # The language runtime is the host module's C (app/web/build/runtime/module). build.rs compiles it once for
    # each target in the loop below. The engine's C and C++ are built for both architectures at once: add
    # CMAKE_OSX_ARCHITECTURES to the CMake arguments.
    export CLOCKWORK_SYS_CMAKE_ARGS="$CLOCKWORK_SYS_CMAKE_ARGS -DCMAKE_OSX_ARCHITECTURES=arm64;x86_64"
    # rustup's toolchain, which holds the standard library for both targets (a Rust from a package manager has it
    # for its own machine only)
    command -v rustup > /dev/null || { echo "a universal build needs rustup, with: rustup target add aarch64-apple-darwin x86_64-apple-darwin" >&2; exit 1; }
    # by their own paths: with a package manager's Rust first on PATH, `rustup run` still finds that one
    CARGO="$(rustup which cargo --toolchain stable)"
    RUSTC="$(rustup which rustc --toolchain stable)"
    for target in aarch64-apple-darwin x86_64-apple-darwin; do
        mkdir -p "$HERE/target/$target/release"
        ( cd "$HERE" && RUSTC="$RUSTC" "$CARGO" build --release --target "$target" $FEATURES \
            --message-format=json-render-diagnostics > "$HERE/target/$target/release/cargo-build.jsonl" )
    done
    LIB="$HERE/target/universal/libsonic_pi_plugin.dylib"
    mkdir -p "$HERE/target/universal"
    lipo -create "$HERE/target/aarch64-apple-darwin/release/libsonic_pi_plugin.dylib" \
                 "$HERE/target/x86_64-apple-darwin/release/libsonic_pi_plugin.dylib" -output "$LIB"
else
    mkdir -p "$HERE/target/release"
    ( cd "$HERE" && cargo build --release $FEATURES --message-format=json-render-diagnostics > "$HERE/target/release/cargo-build.jsonl" )
fi
# cargo writes its JSON messages to cargo-build.jsonl in each build's folder. scripts/sbom.mjs reads the OUT_DIR of
# the plugin's build script from them, to find compile_commands.json and the engine's CMake build, and checks the
# SBOM's component lists against both. cargo still prints compiler diagnostics to the terminal.

NAME="Sonic Pi"
VERSION="$(sed -n 's/^version = "\(.*\)"$/\1/p' "$HERE/Cargo.toml" | head -n 1)"   # the plugin's version is Cargo.toml's
[ -n "$VERSION" ] || { echo "no version in $HERE/Cargo.toml" >&2; exit 1; }
BUNDLE="$HERE/dist/$NAME.vst3"
rm -rf "$BUNDLE"
mkdir -p "$BUNDLE/Contents/MacOS" "$BUNDLE/Contents/Resources/page"
cp "$LIB" "$BUNDLE/Contents/MacOS/$NAME"
# The page, less what only the web's own engine and runtime use. In the plugin the sound is the plugin's and so is
# the runtime (web/runtime.js inPlugin), so the page never asks for the wasm engine, the wasm runtime, their random
# tables, or the engine's copies of the samples and synthdefs: 44 MB the bundle would otherwise carry twice.
# Also leave out the client's MIDI and game controller modules (engine/midi, engine/gamepad and their wasm files).
# The client only loads them when it is created with the midi or gamepad option, and bootPluginEngine
# (web/sonic_pi.js) sets neither: in a plugin, MIDI comes from and goes to the host. Keep the other wasm file beside
# the runtime, sp_share: the Share button makes its links with it.
rsync -a --exclude '*.map' --exclude '.DS_Store' \
    --exclude '/engine/samples' --exclude '/engine/synthdefs' --exclude '/engine/wasm/clockwork-scsynth*' \
    --exclude '/engine/midi' --exclude '/engine/gamepad' \
    --exclude '/engine/wasm/clockwork_midi_bg.wasm' --exclude '/engine/wasm/clockwork_gamepad_bg.wasm' \
    --exclude '/runtime/sp_runtime.wasm' --exclude '/buffers' \
    "$PAGE/" "$BUNDLE/Contents/Resources/page/"
rsync -a --include '*.scsyndef' --exclude '*' "$ETC/synthdefs/compiled/" "$BUNDLE/Contents/Resources/synthdefs/"
# Only the sounds the plugin loads: etc/samples and etc/buffers also hold the repository's README.md and the
# script that made the noise tables (generate_noise.py), which a bundle has no use for.
rsync -a --include '*.flac' --exclude '*' "$ETC/samples/" "$BUNDLE/Contents/Resources/samples/"
rsync -a --include '*.wav' --exclude '*' "$ETC/buffers/" "$BUNDLE/Contents/Resources/buffers/"
cat > "$BUNDLE/Contents/Info.plist" <<PLIST
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
  <key>CFBundleExecutable</key><string>$NAME</string>
  <key>CFBundleIdentifier</key><string>net.sonic-pi.plugin</string>
  <key>CFBundleName</key><string>$NAME</string>
  <key>CFBundlePackageType</key><string>BNDL</string>
  <key>CFBundleSignature</key><string>????</string>
  <key>CFBundleShortVersionString</key><string>$VERSION</string>
  <key>CFBundleVersion</key><string>$VERSION</string>
  <key>CFBundleSupportedPlatforms</key><array><string>MacOSX</string></array>
</dict>
</plist>
PLIST
printf 'BNDL????' > "$BUNDLE/Contents/PkgInfo"
codesign --force --deep --sign - "$BUNDLE"

# The Audio Unit: the VST3's bundle again (its files cloned, which takes no room on disk), with an Info.plist that
# names the component and its factory (au/shell.mm). The codes are what a host's project names the instrument by,
# so they never change; the version is a number, as an Audio Unit's is (0x00MMmmpp).
AU="$HERE/dist/$NAME.component"
rm -rf "$AU"
cp -Rc "$BUNDLE" "$AU"
rm -rf "$AU/Contents/_CodeSignature"
IFS=. read -r MAJOR MINOR PATCH <<< "${VERSION%%-*}"
AU_VERSION=$(( (MAJOR << 16) | (MINOR << 8) | PATCH ))
cat > "$AU/Contents/Info.plist" <<PLIST
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
  <key>CFBundleExecutable</key><string>$NAME</string>
  <key>CFBundleIdentifier</key><string>net.sonic-pi.plugin.au</string>
  <key>CFBundleName</key><string>$NAME</string>
  <key>CFBundlePackageType</key><string>BNDL</string>
  <key>CFBundleSignature</key><string>????</string>
  <key>CFBundleShortVersionString</key><string>$VERSION</string>
  <key>CFBundleVersion</key><string>$VERSION</string>
  <key>CFBundleSupportedPlatforms</key><array><string>MacOSX</string></array>
  <key>AudioComponents</key>
  <array>
    <dict>
      <key>type</key><string>aumu</string>
      <key>subtype</key><string>SPpl</string>
      <key>manufacturer</key><string>SnPi</string>
      <key>name</key><string>Sonic Pi: $NAME</string>
      <key>description</key><string>$NAME</string>
      <key>version</key><integer>$AU_VERSION</integer>
      <key>factoryFunction</key><string>SonicPiAUFactory</string>
      <key>sandboxSafe</key><true/>
      <key>tags</key><array><string>Synthesizer</string></array>
    </dict>
  </array>
</dict>
</plist>
PLIST
codesign --force --deep --sign - "$AU"
R="$BUNDLE/Contents/Resources"
echo "built $AU"
echo "built $BUNDLE ($(lipo -archs "$BUNDLE/Contents/MacOS/$NAME")): binary $(du -sh "$BUNDLE/Contents/MacOS" | cut -f1), page $(du -sh "$R/page" | cut -f1), synthdefs $(du -sh "$R/synthdefs" | cut -f1), samples $(du -sh "$R/samples" | cut -f1)"

if [ "$TEST" = 1 ]; then
    ( cd "$HERE" && cargo test --release $FEATURES -- --test-threads=1 )
    ( cd "$HERE/licence" && cargo test --quiet )
    # the test hosts' licence, signed with the test key (core/licence.rs): the plugin under test is licensed, as a
    # buyer's is. A copy, for the plugin keeps a licence entered in the file it is given
    LICENCE_DIR="$HERE/target/test-licence"
    rm -rf "$LICENCE_DIR" && mkdir -p "$LICENCE_DIR"
    cp "$HERE/test/test-licence.txt" "$LICENCE_DIR/licence.txt"
    export SONIC_PI_LICENCE_FILE="$LICENCE_DIR/licence.txt"
    "$HERE/scripts/test-host.sh"
    # the bundle's second plugin, Sonic Pi MIDI Out, where the engine built against has what it needs (build.rs,
    # midi_outlets): no window
    if grep -q "clockwork_clock_member_join" "${CLOCKWORK_SYS_SOURCE:-$HERE/../external/supersonic}/clockwork/src/clockwork_embed.h"; then
        c++ -std=c++17 -O1 -I"$VST3" "$HERE/test/outlet_host.cpp" -o "$HERE/target/outlet_host"
        "$HERE/target/outlet_host" "$BUNDLE/Contents/MacOS/$NAME"
    fi
    SONIC_PI_PLUGIN_LOG="$HERE/target/host.log" SONIC_PI_PLUGIN_PROBE=1 "$HERE/target/host" "$BUNDLE" "$AU"
    # the notice the editor shows when its page can't be shown, checked on a copy of the bundle without its page
    "$HERE/scripts/notice-check.sh" "$BUNDLE"
    c++ -std=c++17 -fobjc-arc -O1 "$HERE/test/host_au.mm" -framework AppKit -framework WebKit -framework AudioToolbox -framework CoreMIDI -o "$HERE/target/host_au"
    SONIC_PI_PLUGIN_LOG="$HERE/target/host_au.log" SONIC_PI_PLUGIN_PROBE=1 "$HERE/target/host_au" "$AU"
fi

if [ "$INSTALL" = 1 ]; then
    DEST="$HOME/Library/Audio/Plug-Ins/VST3"
    mkdir -p "$DEST"
    rm -rf "$DEST/$NAME.vst3"
    cp -R "$BUNDLE" "$DEST/"
    echo "installed $DEST/$NAME.vst3"
    DEST="$HOME/Library/Audio/Plug-Ins/Components"
    mkdir -p "$DEST"
    rm -rf "$DEST/$NAME.component"
    cp -R "$AU" "$DEST/"
    echo "installed $DEST/$NAME.component"
fi
