//--
// This file is part of Sonic Pi: http://sonic-pi.net
// Full project source: https://github.com/samaaron/sonic-pi
// License: https://github.com/samaaron/sonic-pi/blob/main/LICENSE.md
//
// Copyright 2026 by Sam Aaron (http://sam.aaron.name).
// All rights reserved.
//
// Permission is granted for use, copying, modification, and
// distribution of modified versions of this work as long as this
// notice is included.
//++


// The files a native runtime host reads for the runtime (runtime_host.h): sound
// files in a folder, as Sonic Pi has always found them, paths spelled the one
// way the runtime keys them, and a file's bytes. Reading what is in a sound
// file (its frames, channels and rate, its onsets) is the host's own: it has
// a decoder, and this has none.
#pragma once

#include <cstdint>
#include <initializer_list>
#include <string>
#include <vector>

namespace SonicPi::files
{

// Whether a file name is one the language takes as a sample.
bool isSoundFile(const std::string& name);

// The sound files in `dir`, sorted, as full paths with "/" as the only
// separator (the one the runtime's Samples.dirname knows). Empty when the
// directory is not there.
std::vector<std::string> soundFilesIn(const std::string& dir, bool recursive = false);

// Whether a file name is a synthdef's (.scsyndef).
bool isSynthdefFile(const std::string& name);

// The synthdefs in `dir` and in every folder in it, as the engine's
// /d_loadDir finds them (the desktop's load_synthdefs), sorted, as
// soundFilesIn's paths are. Empty when the directory is not there.
std::vector<std::string> synthdefsIn(const std::string& dir);
bool isDirectory(const std::string& path);
bool isFile(const std::string& path);

// A path with "/" separators, for the runtime.
std::string runtimePath(const std::string& path);

// The user's home folder, used for ~ and for the plugin's licence and logs. Uses the same rules as Qt's
// QDir::homePath(), so the plugin and the desktop app pick the same folder: $HOME on macOS and Linux (see homeOf), and
// on Windows the first existing folder of USERPROFILE, HOMEDRIVE + HOMEPATH and HOME. Returns an empty string when
// none of these is set, where Qt returns "/", because the plugin can't write its licence and logs to "/". The
// result is cached.
const std::string& home();

// The home folder on macOS and Linux, given $HOME (`env`) and the home folder from the user's account entry
// (`account`, from getpwuid_r); either may be empty. Returns $HOME, as Qt does, except when $HOME is inside a macOS
// sandbox container (a path containing /Library/Containers/). Sandboxed plugin hosts (Logic, GarageBand) set $HOME
// there but still let the plugin read and write the whole disk, so we return `account` instead, if we can read that
// folder. Returns `account` when $HOME is empty.
std::string homeOf(const std::string& env, const std::string& account);

// Returns the first entry in `paths` that is an existing folder, or an empty string. home() uses it for Qt's order of
// fallbacks on Windows.
std::string firstFolder(std::initializer_list<std::string> paths);

// Replace a leading "~", "~/" or "~\" in `path` with `home`. Other paths, including "~user/…", come back unchanged.
std::string withHome(const std::string& path, const std::string& home = files::home());

// The whole file; empty when it cannot be read.
std::vector<uint8_t> readFile(const std::string& path);
std::string readTextFile(const std::string& path);

} // namespace SonicPi::files
