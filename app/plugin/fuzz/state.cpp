// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//
// A libFuzzer target: the state a host keeps in a project (core/plugin.cpp readState), which a project file from
// anyone holds. An input is the bytes a host hands over, read as au/shell.mm reads a preset's data; vst3/shell.cpp
// reads a stream the same way, a length at a time. Under ASan and UBSan, and held to what plugin.h says of a state:
//
//   - what is not a state of ours is refused, and then nothing has changed;
//   - what is read is kept as it is written: written out (writeState) and read again, the plugin holds the same
//     size, zoom and storage, and writes the same bytes.
//
// The plugin's own plugin.cpp, with what it reaches beyond itself stubbed below. With no instance, the armed buffers
// in the storage go nowhere here: their JSON is instance.rs armed_from_json's.
//
//   scripts/build-fuzz.sh
//   target/fuzz/state <a scratch corpus> target/fuzz/seeds/state fuzz/corpus/state/regressions
//
// Built with SP_FUZZ_SEEDS defined, it is instead a program that writes the seeds into the directory it is given:
// states as the plugin writes them, of each version.
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <map>
#include <string>
#include <vector>

#include "plugin.h"

// What plugin.cpp reaches beyond itself: the instance (instance.h), the editor (lib.rs) and the bundle. None of it is
// reached while a state is read and written but armedFromStore's call, which needs an instance and finds none.
extern "C" {
SpInstance* sp_instance_new (const SpInstanceConfig*, char*, uint32_t) { return nullptr; }
void sp_instance_free (SpInstance*) {}
int sp_instance_reconfigure (SpInstance*, double, uint32_t) { return 0; }
void sp_instance_run (SpInstance*, const char*, int) {}
void sp_view_store_replaced (void*) {}
void sp_armed_from_store (SpInstance*, const char*, size_t) { std::abort (); }   // with no instance, never
void sp_host_note (const char*) {}
const char* sp_own_path () { return ""; }
}

namespace {

// Reads `size` bytes at `data` a length at a time, as au/shell.mm does.
bool readState (SpPlugin& plugin, const uint8_t* data, size_t size)
{
    size_t at = 0;
    return plugin.readState ([&] (void* out, uint32_t wanted) {
        if (wanted > size - at) return false;
        if (wanted) std::memcpy (out, data + at, wanted);
        at += wanted;
        return true;
    });
}

[[noreturn]] void broken (const char* why)
{
    std::fprintf (stderr, "state: %s\n", why);
    std::abort ();
}

// What a plugin holds of a state, by what it says of itself (not by the bytes it writes, which a write that lost
// something would lose the same way each time).
struct Held
{
    int32_t width = 0, height = 0, zoom = 0;
    std::map<std::string, std::string> store;
    bool operator!= (const Held& o) const { return width != o.width || height != o.height || zoom != o.zoom || store != o.store; }
};

Held held (SpPlugin& plugin)
{
    Held h;
    plugin.editorSize (h.width, h.height);
    h.zoom = plugin.zoom ();
    plugin.storeEach ([&] (const std::string& key, const std::string& value) { h.store[key] = value; });
    return h;
}

} // namespace

#ifndef SP_FUZZ_SEEDS

extern "C" int LLVMFuzzerTestOneInput (const uint8_t* data, size_t size)
{
    SpPlugin plugin ("VST");
    const Held before = held (plugin);
    if (!readState (plugin, data, size)) {
        if (held (plugin) != before) broken ("a state was refused, and something changed");
        return 0;
    }
    const std::vector<uint8_t> kept = plugin.writeState ();
    SpPlugin again ("VST");
    if (!readState (again, kept.data (), kept.size ())) broken ("a state the plugin wrote was refused");
    if (held (again) != held (plugin)) broken ("a state written and read again is not the one that was read");
    if (again.writeState () != kept) broken ("a state written and read again is written otherwise");
    return 0;
}

#else

namespace {

void put (std::vector<uint8_t>& out, uint32_t word)
{
    for (int i = 0; i < 4; ++i) out.push_back (uint8_t (word >> (8 * i)));
}

void write (const std::string& dir, const char* name, const std::vector<uint8_t>& bytes)
{
    const std::string path = dir + "/" + name;
    FILE* f = std::fopen (path.c_str (), "wb");
    if (!f || std::fwrite (bytes.data (), 1, bytes.size (), f) != bytes.size () || std::fclose (f) != 0) broken (path.c_str ());
}

} // namespace

int main (int argc, char** argv)
{
    if (argc != 2) {
        std::fprintf (stderr, "usage: %s <directory>\n", argv[0]);
        return 2;
    }
    const std::string dir = argv[1];
    // as the plugin writes them now (version 3): a new one, and one with the page's storage in it
    write (dir, "new", SpPlugin ("VST").writeState ());
    SpPlugin kept ("AU");
    kept.setEditorSize (1440, 900);
    kept.setZoom (130);
    kept.storePut ("sp-daw-armed", R"([{"buffer":2,"group":1002,"parent":999,"fade":0.05,"code":"live_loop :a do\n  play 60\n  sleep 1\nend\n"}])");
    kept.storePut ("sp-set:0", "use_bpm 120\nsample :bd_haus\n");
    kept.storePut ("sp-font-size", "16");
    kept.storePut ("", "");
    write (dir, "stored", kept.writeState ());
    // the versions before: 1 (the editor's size alone) and 2 (the storage, no zoom)
    std::vector<uint8_t> one, two;
    for (uint32_t w : { 0x6C705053u, 1u, 1100u, 760u }) put (one, w);
    write (dir, "version-1", one);
    for (uint32_t w : { 0x6C705053u, 2u, 1100u, 760u, 1u, 3u }) put (two, w);
    two.insert (two.end (), { 'k', 'e', 'y' });
    put (two, 5);
    two.insert (two.end (), { 'v', 'a', 'l', 'u', 'e' });
    write (dir, "version-2", two);
    return 0;
}

#endif
