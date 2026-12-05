# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (c) 2026 Sam Aaron
#
# Sets CLOCKWORK_SYS_CMAKE_ARGS for a cargo build of the plugin on macOS or Linux: the CMake options in
# .cargo/config.toml, plus -DCLOCKWORK_SANDBOX_DIR=<the engine module's folder>. build.rs stops the build if that
# option is missing. Source this file before running cargo in app/plugin (scripts/build.sh does):
#
#   source scripts/engine-module.sh && cargo test --release --lib --test offline
#
# The engine module is Clockwork and the scsynth guest, compiled to WebAssembly and translated to C by wasm2c.
# SuperSonic's scripts/build-sandbox-module.sh builds it. clockwork-sys compiles that C into the plugin, as part of
# Clockwork's clockwork_sandboxed library, and the generated C checks every memory access against the module's
# memory. The C is the same on every platform.
#
# If SP_ENGINE_MODULE_DIR is set, it names a folder that build-sandbox-module.sh has already made (CI builds the
# module once, on Linux, and every build job downloads it as the `engine-module` artifact). Otherwise this file
# builds the module into target/engine-module, which needs emcc on the PATH, the nightly Rust that SuperSonic's web
# build uses, node and a C++ compiler. The first build takes several minutes. A later one rebuilds only the files
# that have changed. The build's output goes to target/engine-module.log.
#
# A module built here has no SBOMs, so scripts/sbom.mjs stops on a plugin built with it. CI's engine-module job
# builds the module with --sbom, which needs the Emscripten version that Clockwork's component list records.

_engine_here="$(cd "$(dirname "${BASH_SOURCE[0]:-$0}")/.." && pwd)"   # $0 is this file's path when zsh sources it
_engine_fail() { echo "engine-module: $1" >&2; unset -f _engine_fail; unset _engine_here _engine_dir _engine_args; return 1; }

_engine_dir="${SP_ENGINE_MODULE_DIR:-}"
if [ -z "$_engine_dir" ]; then
    mkdir -p "$_engine_here/target"
    if ! "${CLOCKWORK_SYS_SOURCE:-$_engine_here/../external/supersonic}/scripts/build-sandbox-module.sh" \
            "$_engine_here/target/engine-module" > "$_engine_here/target/engine-module.log" 2>&1; then
        tail -n 40 "$_engine_here/target/engine-module.log" >&2
        _engine_fail "the engine module did not build (the whole output is in target/engine-module.log)" || return 1
    fi
    # build-sandbox-module.sh prints the module's folder on its last line
    _engine_dir="$(tail -n 1 "$_engine_here/target/engine-module.log")"
fi
[ -f "$_engine_dir/clockwork_module.h" ] || { _engine_fail "no clockwork_module.h in $_engine_dir" || return 1; }
# clockwork-sys splits CLOCKWORK_SYS_CMAKE_ARGS at spaces, so a path with a space in it cannot be passed.
case "$_engine_dir" in *" "*) _engine_fail "the engine module's path has a space in it: $_engine_dir" || return 1 ;; esac

_engine_args="$(sed -n 's/^CLOCKWORK_SYS_CMAKE_ARGS = "\(.*\)"$/\1/p' "$_engine_here/.cargo/config.toml")"
[ -n "$_engine_args" ] || { _engine_fail "no CLOCKWORK_SYS_CMAKE_ARGS in .cargo/config.toml" || return 1; }
export CLOCKWORK_SYS_CMAKE_ARGS="$_engine_args -DCLOCKWORK_SANDBOX_DIR=$_engine_dir"
unset -f _engine_fail
unset _engine_here _engine_dir _engine_args
