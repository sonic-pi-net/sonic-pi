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


#include "files.h"

#include <algorithm>
#include <cctype>
#include <filesystem>
#include <fstream>
#include <iterator>
#include <sstream>

namespace fs = std::filesystem;

namespace SonicPi::files
{

bool isSoundFile(const std::string& name)
{
    const auto dot = name.rfind('.');
    if (dot == std::string::npos) return false;
    std::string ext = name.substr(dot + 1);
    std::transform(ext.begin(), ext.end(), ext.begin(), [](unsigned char c) { return char(std::tolower(c)); });
    // the set Sonic Pi has always globbed for in a folder (SampleLoader#ls_samples)
    return ext == "wav" || ext == "wave" || ext == "aif" || ext == "aiff" || ext == "flac" || ext == "mp3" || ext == "ogg" || ext == "oga";
}

std::string runtimePath(const std::string& path)
{
    std::string p = path;
    std::replace(p.begin(), p.end(), '\\', '/');
    return p;
}

bool isDirectory(const std::string& path)
{
    std::error_code ec;
    return fs::is_directory(fs::path(path), ec);
}

bool isFile(const std::string& path)
{
    std::error_code ec;
    return fs::is_regular_file(fs::path(path), ec);
}

bool isSynthdefFile(const std::string& name)
{
    const auto dot = name.rfind('.');
    if (dot == std::string::npos) return false;
    std::string ext = name.substr(dot + 1);
    std::transform(ext.begin(), ext.end(), ext.begin(), [](unsigned char c) { return char(std::tolower(c)); });
    return ext == "scsyndef";
}

namespace
{
// Lists the files in `dir` (and its subfolders when `recursive`) whose names pass `keep`, sorted, with "/" as the
// separator. Skips subfolders we can't open and stops at any other error. This must not throw: the Native hooks in
// runtime_host.cpp call it from inside mruby, and an exception there terminates the process. That is why the loops
// call increment(ec) and not ++, which throws.
template <typename Keep>
std::vector<std::string> filesIn(const std::string& dir, bool recursive, Keep keep)
{
    std::vector<std::string> out;
    std::error_code ec;
    if (!fs::is_directory(fs::path(dir), ec)) return out;
    auto take = [&](const fs::directory_entry& e) {
        std::error_code own;
        if (e.is_regular_file(own) && keep(e.path().filename().string())) out.push_back(runtimePath(e.path().string()));
    };
    if (recursive)
    {
        fs::recursive_directory_iterator it(fs::path(dir), fs::directory_options::skip_permission_denied, ec);
        for (; !ec && it != fs::recursive_directory_iterator(); it.increment(ec)) take(*it);
    }
    else
    {
        fs::directory_iterator it(fs::path(dir), ec);
        for (; !ec && it != fs::directory_iterator(); it.increment(ec)) take(*it);
    }
    std::sort(out.begin(), out.end());
    return out;
}
}

std::vector<std::string> soundFilesIn(const std::string& dir, bool recursive)
{
    return filesIn(dir, recursive, isSoundFile);
}

std::vector<std::string> synthdefsIn(const std::string& dir)
{
    return filesIn(dir, true, isSynthdefFile);
}

std::vector<uint8_t> readFile(const std::string& path)
{
    std::ifstream f(path, std::ios::binary);
    if (!f) return {};
    return std::vector<uint8_t>((std::istreambuf_iterator<char>(f)), std::istreambuf_iterator<char>());
}

std::string readTextFile(const std::string& path)
{
    std::ifstream f(path, std::ios::binary);
    if (!f) return "";
    std::stringstream ss;
    ss << f.rdbuf();
    return ss.str();
}

} // namespace SonicPi::files
