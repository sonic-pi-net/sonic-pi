// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//
// libFuzzer target for SpPlugin::readState() in core/plugin.cpp, which reads the state a DAW saved in a project.
// vst3/shell.cpp (setState) and au/shell.mm (restoreClassInfo) pass it the bytes from the project file. The harness
// hands the input to readState() one length at a time, as au/shell.mm does. Runs under ASan and UBSan, and aborts if:
//
//   - readState() returns false but the plugin's size, zoom or storage changed;
//   - after readState() succeeds, writeState() then readState() on a second plugin gives a different size, zoom or
//     storage, or writeState() on the second plugin gives different bytes.
//
// plugin.cpp is linked unchanged; the functions it calls outside itself are stubbed below. With no instance,
// armedFromStore() returns early, so the armed buffers' JSON (instance.rs armed_from_json) isn't reached.
//
//   scripts/build-fuzz.sh
//   target/fuzz/state <a scratch corpus> target/fuzz/seeds/state fuzz/corpus/state/regressions
//
// Built with SP_FUZZ_SEEDS defined, the file is instead a program that writes seed inputs (states from writeState(),
// and version 1 and 2 states written by hand) into the directory given as its argument.
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <map>
#include <string>
#include <vector>

#include "plugin.h"

// Stubs for the functions plugin.cpp calls outside itself (instance.h, lib.rs). readState() and writeState() call none
// of them except sp_armed_from_store(), and that only when there is an instance, so its stub aborts.
extern "C" {
SpInstance* sp_instance_new (const SpInstanceConfig*, char*, uint32_t) { return nullptr; }
void sp_instance_free (SpInstance*) {}
int sp_instance_reconfigure (SpInstance*, double, uint32_t) { return 0; }
void sp_instance_run (SpInstance*, const char*, int) {}
void sp_view_store_replaced (void*) {}
void sp_armed_from_store (SpInstance*, const char*, size_t) { std::abort (); }   // called only with an instance
void sp_host_note (const char*) {}
const char* sp_own_path () { return ""; }
}

namespace {

// Calls plugin.readState() on the `size` bytes at `data`, handing them out one length at a time as au/shell.mm does.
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

// The size, zoom and storage, read through the plugin's getters. Comparing writeState() bytes alone would miss a
// writeState() that drops a field, because it drops it the same way both times.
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
    // version 3, from writeState(): a new plugin, and one with storage entries
    write (dir, "new", SpPlugin ("VST").writeState ());
    SpPlugin kept ("AU");
    kept.setEditorSize (1440, 900);
    kept.setZoom (130);
    kept.storePut ("sp-daw-armed", R"([{"buffer":2,"group":1002,"parent":999,"fade":0.05,"code":"live_loop :a do\n  play 60\n  sleep 1\nend\n"}])");
    kept.storePut ("sp-set:0", "use_bpm 120\nsample :bd_haus\n");
    kept.storePut ("sp-font-size", "16");
    kept.storePut ("", "");
    write (dir, "stored", kept.writeState ());
    // version 1 (editor size only) and version 2 (storage, no zoom), written by hand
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
