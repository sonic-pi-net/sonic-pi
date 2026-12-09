// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//
// libFuzzer target for RuntimeHost (runtime/host/runtime_host.h), the C++ class the plugin runs the runtime in
// (app/plugin/core/instance.cpp). Each input is a list of commands. Each command calls RuntimeHost the way
// instance.cpp does, with argument values taken from the input:
//
//   - run(), groupUnder(), stopGroup() and stopRun() with any group, parent and job ids and any finite fade.
//     instance.cpp gets these from the armed buffers in a saved project and from the page's messages (JSON numbers,
//     so always finite).
//   - cue() at the MIDI addresses instance.cpp uses, with 0 to 5 values of any OSC type.
//   - setLinkGrid() with a bpm from 0.001 to 1000 (the tempo range of a DAW), and setTimeWarp() with any finite ms
//     (the page's time warp field accepts any number).
//   - bufferLoaded() and synthdefLoaded() for loads that finish late or fail, stopAll() then silence() as
//     sp_instance_stop() does, and processTable().
//
// After every tick the harness reads the process table, as instance.cpp's Deps::ticked does.
//
// The programs are a fixed list; fuzz_program.c fuzzes program text. They play notes and samples, nest fx, sync on
// MIDI cues, and call load_synthdefs, sample and run_file on a test folder that has an unreadable subfolder and a
// symlink to its parent.
//
// Runs under ASan and UBSan. Fails if a command doesn't return (libFuzzer -timeout), or if a packet passed to
// Deps::send doesn't decode as OSC. RuntimeHost runs in stepped mode. Each Advance command moves time forward by at
// most 65 s, and an input plays at most kLongest (30 s) in all. An input costs about as much as the runtime's wakes,
// and a live loop at a DAW's fastest tempo (1000 bpm) sleeping 0.25 beats wakes every 15 ms: 120 s of that was about
// 74 s under ASan on an M-series Mac, past the minute -timeout allows, and 30 s of it is 14 s.
//
//   scripts/build-fuzz.sh && build/fuzz/fuzz_host <a scratch corpus> build/fuzz/seeds-host runtime/fuzz/corpus-host
//
// With FUZZ_HOST_TRACE set in the environment, each command is printed to stderr as it is made, for working out what
// a crash or timeout input does.
//
// The command format is in play() below; reads past the end of the input return zeros. After the last command the
// harness calls stopAll(). Built with SP_FUZZ_SEEDS defined, the file is instead a program that writes seed inputs
// into the directory given as its argument.
#include "osc_codec.h"
#include "runtime_host.h"

#include <algorithm>
#include <cmath>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <filesystem>
#include <fstream>
#include <future>
#include <mutex>
#include <optional>
#include <set>
#include <string>
#include <vector>

using namespace SonicPi;
namespace fs = std::filesystem;

namespace
{

[[noreturn]] void broken(const char* why)
{
    std::fprintf(stderr, "fuzz_host: %s\n", why);
    std::abort();
}

// ── The input ───────────────────────────────────────────────────────────────────────────────────────────────────

// Reads values from the input. Returns zeros once the input is used up.
struct In
{
    const uint8_t* p;
    size_t n, at = 0;
    bool more() const { return at < n; }
    void bytes(void* out, size_t k)
    {
        std::memset(out, 0, k);
        const size_t have = at < n ? std::min(k, n - at) : 0;
        if (have) std::memcpy(out, p + at, have);
        at += k;
    }
    template <typename T> T get() { T v; bytes(&v, sizeof v); return v; }
    uint8_t u8() { return get<uint8_t>(); }
    int32_t i32() { return get<int32_t>(); }
    double finite() { const double d = get<double>(); return std::isfinite(d) ? d : 0.0; }
    std::string text()
    {
        std::string s(u8() % 24, '\0');
        bytes(s.data(), s.size());
        return s;
    }
};

enum Op : uint8_t { Run, Nest, StopGroup, StopRun, Advance, Cue, Grid, Warp, Load, Stop, Table, Ops };

// ── Test folder for load_synthdefs, sample and run_file ─────────────────────────────────────────────────────────────

const fs::path& folder()
{
    static const fs::path root = [] {
        const fs::path r = fs::temp_directory_path() / "sonic-pi-fuzz-host";
        std::error_code ec;
        fs::permissions(r / "defs/locked", fs::perms::owner_all, ec);   // in case an earlier run was killed with it locked
        for (const char* d : { "sounds", "defs/deeper", "defs/locked" }) fs::create_directories(r / d, ec);
        const auto put = [&](const char* name, const char* text) { std::ofstream(r / name, std::ios::binary) << text; };
        put("sounds/kick.wav", "RIFF");
        put("sounds/snare.flac", "fLaC");
        put("defs/fuzzed.scsyndef", "SCgf");
        put("defs/deeper/other.scsyndef", "SCgf");
        put("defs/locked/hidden.scsyndef", "SCgf");
        put("code.rb", "play 70\nsleep 0.25\nplay 72\n");
        fs::create_directory_symlink("..", r / "defs/deeper/up", ec);
        fs::permissions(r / "defs/locked", fs::perms::none, ec);
        return r;
    }();
    return root;
}

std::vector<std::string> programs()
{
    const std::string r = folder().generic_string();
    return {
        "live_loop :a do\n  play 60, release: 0.1\n  sleep 0.5\nend\n",
        "live_loop :b do\n  v = sync \"/midi:daw:1/note_on\"\n  play v[0], amp: v[1]\nend\n",
        "with_fx :reverb do\n  sample :bd_haus\n  sleep 0.25\n  sample :loop_amen, onset: 2\nend\n",
        "sample \"" + r + "/sounds\", 0\nsleep 0.5\nsample \"" + r + "/sounds\", \"kick\"\n",
        "load_synthdefs \"" + r + "\"\nsynth :fuzzed, note: 50\n",
        "run_file \"" + r + "/code.rb\"\n",
        "in_thread do\n  4.times do\n    cue \"/cue/fuzz\", 1, 2\n    sleep 0.125\n  end\nend\nsync \"/cue/fuzz\"\nplay 64\n",
        "use_bpm 240\nlive_loop :c do\n  synth :tb303, note: 40, cutoff: rrand(60, 120)\n  sleep 1\nend\n",
        "time_warp 0.5 do\n  play 72\nend\nat [0, 0.25], [60, 64] do |n|\n  play n\nend\n",
        "live_loop :d do\n  use_real_time\n  n, v = sync \"/midi:daw:1/control_change\"\n  sample :bd_haus, amp: v.to_f / 127\nend\n",
        "load_synthdefs \"" + r + "/defs/locked\"\n",
        "with_fx :echo, phase: 0.25 do\n  live_loop :e do\n    sample \"" + r + "/sounds/kick.wav\"\n    sleep 0.25\n  end\nend\n",
    };
}

const char* const ADDRESSES[] = { "/midi:daw:1/note_on", "/midi:daw:1/control_change", "/midi:daw:16/pitch_bend", "/cue/fuzz", "/midi:daw:1/note_off", "" };

#ifndef SP_FUZZ_SEEDS

// ── AssetLoader stub with no engine: loads finish when a Load command says so, or at once if loadsAtOnce ──────────

struct Host final : AssetLoader
{
    std::mutex mutex;
    bool loadsAtOnce = true;
    std::set<int> buffersDone, buffersFailed;
    std::set<std::string> defsDone, defsFailed;
    std::vector<int> buffersAsked, jobs;
    std::vector<std::string> defsAsked;
    RuntimeHost runtime;

    void loadSynthDef(const std::string& name) override { std::lock_guard<std::mutex> lk(mutex); defsAsked.push_back(name); }
    void loadSynthDefUrl(const std::string& url) override { std::lock_guard<std::mutex> lk(mutex); defsAsked.push_back(url); }
    bool synthDefReady(const std::string& name) override { std::lock_guard<std::mutex> lk(mutex); return loadsAtOnce || defsDone.count(name); }
    bool synthDefFailed(const std::string& name) override { std::lock_guard<std::mutex> lk(mutex); return defsFailed.count(name) > 0; }
    void loadBuffer(int bufnum, const std::string&) override { std::lock_guard<std::mutex> lk(mutex); buffersAsked.push_back(bufnum); }
    void freeBuffer(int, const std::string&) override {}
    bool bufferReady(int bufnum) override { std::lock_guard<std::mutex> lk(mutex); return loadsAtOnce || buffersDone.count(bufnum); }
    bool bufferFailed(int bufnum) override { std::lock_guard<std::mutex> lk(mutex); return buffersFailed.count(bufnum) > 0; }

    // Blocks until the runtime thread has run every command posted so far.
    void settle()
    {
        std::promise<void> done;
        runtime.post([&] { done.set_value(); });
        done.get_future().wait();
    }
};

constexpr double kFrom = 1000.0;   // stepped mode's start time, NTP seconds
constexpr double kStopFade = 1.0;  // instance.cpp STOP_FADE
constexpr double kLongest = 30.0;  // seconds of music one input may play

void play(const uint8_t* data, size_t size)
{
    static const std::vector<std::string> PROGRAMS = programs();
    In in{ data, size };
    Host host;
    host.loadsAtOnce = in.u8() & 1;
    RuntimeHost::Deps deps;
    deps.stepped = true;
    deps.now = [] { return kFrom; };
    deps.loader = &host;
    deps.ticked = [&host] { (void)host.runtime.processTable(); };   // instance.cpp sends it on to the page
    deps.send = [](const std::vector<uint8_t>& bytes) {
        osc::Packet p;
        if (!osc::decode(bytes.data(), bytes.size(), p)) broken("a packet for the engine that is not OSC");
    };
    // describeSample and sampleOnsets stubs: every regular file is 1 s of 44.1 kHz stereo, with an onset every 0.25 s
    deps.describeSample = [](const std::string& path, SoundFacts& facts) {
        std::error_code ec;
        if (!fs::is_regular_file(path, ec)) return false;
        facts = { 44100, 2, 44100 };
        return true;
    };
    deps.sampleOnsets = [](const std::string& path) -> std::optional<std::vector<double>> {
        std::error_code ec;
        if (!fs::is_regular_file(path, ec)) return std::nullopt;
        return std::vector<double>{ 0.0, 0.25, 0.5, 0.75 };
    };
    std::string why;
    if (!host.runtime.start({ SP_FUZZ_ETC "/buffers", SP_FUZZ_ETC "/samples" }, std::move(deps), &why)) broken("the runtime did not start");

    static const bool tracing = std::getenv("FUZZ_HOST_TRACE") != nullptr;
    const auto trace = [](const char* format, auto... args) { if (tracing) std::fprintf(stderr, format, args...); };
    double now = kFrom;
    for (int commands = 0; in.more() && commands < 64; ++commands)
    {
        switch (in.u8() % Ops)
        {
        case Run:
        {
            const size_t program = in.u8() % PROGRAMS.size();
            const std::string& code = PROGRAMS[program];
            const int group = in.i32();
            const uint8_t ago = in.u8();   // top bit set: pass `at` up to 8 s in the past, as armedFollow() does
            trace("run program %zu group %d at %s%g\n", program, group, ago & 0x80 ? "now - " : "now ", ago & 0x80 ? (ago & 0x7f) / 16.0 : 0.0);
            const auto reply = [&host](int job) { std::lock_guard<std::mutex> lk(host.mutex); host.jobs.push_back(job); };
            if (ago & 0x80) host.runtime.run(code, group, reply, now - (ago & 0x7f) / 16.0);
            else host.runtime.run(code, group, reply);
            break;
        }
        case Nest:
        {
            const int group = in.i32(), parent = in.i32();
            trace("groupUnder %d %d\n", group, parent);
            host.runtime.groupUnder(group, parent);
            break;
        }
        case StopGroup:
        {
            const int group = in.i32();
            const double fade = in.finite();
            trace("stopGroup %d fade %g\n", group, fade);
            host.runtime.stopGroup(group, fade);
            break;
        }
        case StopRun:
        {
            int job = in.i32();
            {
                std::lock_guard<std::mutex> lk(host.mutex);
                if (!host.jobs.empty() && job >= 0) job = host.jobs[size_t(job) % host.jobs.size()];   // a non-negative id picks a job run() returned
            }
            const double fade = in.finite();
            trace("stopRun %d fade %g\n", job, fade);
            host.runtime.stopRun(job, fade);
            break;
        }
        case Advance:
            now = std::min(now + in.get<uint16_t>() / 1000.0, kFrom + kLongest);
            trace("advanceTo now + %g\n", now - kFrom);
            host.runtime.advanceTo(now);
            break;
        case Cue:
        {
            const char* address = ADDRESSES[in.u8() % (sizeof ADDRESSES / sizeof *ADDRESSES)];
            std::vector<osc::Value> values(in.u8() % 6);
            for (auto& v : values)
            {
                switch (in.u8() % 8)
                {
                case 0: v = osc::Value::int32(in.i32()); break;
                case 1: v = osc::Value::int64(in.get<int64_t>()); break;
                case 2: v = osc::Value::flt(in.get<float>()); break;
                case 3: v = osc::Value::dbl(in.get<double>()); break;
                case 4: v = osc::Value::str(in.text()); break;
                case 5: v = osc::Value::boolean(in.u8() & 1); break;
                case 6: { const std::string t = in.text(); v = osc::Value::blob(std::vector<uint8_t>(t.begin(), t.end())); break; }
                default: v = osc::Value::nil(); break;
                }
            }
            trace("cue %s with %zu values\n", address, values.size());
            host.runtime.cue(address, std::move(values));
            break;
        }
        case Grid:
        {
            const double bpm = 0.001 + in.get<uint32_t>() / 4294967296.0 * 999.999;
            const double origin = now - in.get<int16_t>() / 100.0;
            trace("setLinkGrid bpm %g beat 0 at now - %g\n", bpm, now - origin);
            host.runtime.setLinkGrid(bpm, origin);
            break;
        }
        case Warp:
        {
            const double ms = in.finite();
            trace("setTimeWarp %g ms\n", ms);
            host.runtime.setTimeWarp(ms);
            break;
        }
        case Load:
        {
            // Finish or fail one of the requested loads. bufferLoaded() and synthdefLoaded() are called after
            // releasing host.mutex, because the loader methods lock it.
            const uint8_t what = in.u8();
            const bool ok = !(what & 2);
            std::optional<int> buffer;
            std::optional<std::string> def;
            {
                std::lock_guard<std::mutex> lk(host.mutex);
                if ((what & 1) && !host.buffersAsked.empty())
                {
                    buffer = host.buffersAsked[(what >> 2) % host.buffersAsked.size()];
                    (ok ? host.buffersDone : host.buffersFailed).insert(*buffer);
                }
                else if (!(what & 1) && !host.defsAsked.empty())
                {
                    def = host.defsAsked[(what >> 2) % host.defsAsked.size()];
                    (ok ? host.defsDone : host.defsFailed).insert(*def);
                }
            }
            trace("load %s %s\n", buffer ? "buffer" : def ? "synthdef" : "(none asked)", ok ? "done" : "failed");
            if (buffer) host.runtime.bufferLoaded(*buffer, ok);
            if (def) host.runtime.synthdefLoaded(*def, ok);
            break;
        }
        case Stop:
            // the calls sp_instance_stop() in instance.cpp makes, minus the engine flush
            trace("stop\n");
            host.runtime.stopAll([&host, &now] { host.runtime.silence(kStopFade, now); });
            break;
        case Table:
            trace("processTable\n");
            host.runtime.post([&host] { host.runtime.processTable(); });
            break;
        }
        host.settle();
    }
    host.runtime.stopAll([&host, &now] { host.runtime.silence(kStopFade, now); });
    host.runtime.advanceTo(now + 2.0);
    host.runtime.stop();
}

#endif

} // namespace

#ifndef SP_FUZZ_SEEDS

extern "C" int LLVMFuzzerTestOneInput(const uint8_t* data, size_t size)
{
    if (size > 4096) return 0;
    play(data, size);
    return 0;
}

#else

// Writes the seed inputs: each program on its own; armed buffers 1002 and 1003 under group 999, run and then
// stopped; MIDI note and CC cues; a tempo change followed by Stop; late and failed loads.
int main(int argc, char** argv)
{
    if (argc != 2)
    {
        std::fprintf(stderr, "usage: %s <directory>\n", argv[0]);
        return 2;
    }
    const auto write = [&](const std::string& name, const std::vector<uint8_t>& bytes) {
        std::ofstream(fs::path(argv[1]) / name, std::ios::binary).write(reinterpret_cast<const char*>(bytes.data()), std::streamsize(bytes.size()));
    };
    const auto i32 = [](std::vector<uint8_t>& b, int32_t v) { for (int k = 0; k < 4; ++k) b.push_back(uint8_t(uint32_t(v) >> (8 * k))); };
    const auto f64 = [](std::vector<uint8_t>& b, double v) { uint8_t x[8]; std::memcpy(x, &v, 8); b.insert(b.end(), x, x + 8); };
    const auto advance = [](std::vector<uint8_t>& b, uint16_t ms) { b.push_back(Advance); b.push_back(uint8_t(ms)); b.push_back(uint8_t(ms >> 8)); };
    const size_t count = programs().size();
    for (size_t k = 0; k < count; ++k)
    {
        std::vector<uint8_t> b{ 1, Run, uint8_t(k) };
        i32(b, 0);
        b.push_back(0);
        advance(b, 2000);
        b.push_back(Table);
        write("program-" + std::to_string(k), b);
    }
    {
        // groupUnder(1002 and 1003, 999), run both, stopGroup(1002), then stopGroup(999)
        std::vector<uint8_t> b{ 1 };
        for (int buffer : { 1002, 1003 })
        {
            b.push_back(Nest); i32(b, buffer); i32(b, 999);
            b.push_back(Run); b.push_back(0); i32(b, buffer); b.push_back(0x84);
        }
        advance(b, 1500);
        b.push_back(StopGroup); i32(b, 1002); f64(b, 0.05);
        advance(b, 500);
        b.push_back(StopGroup); i32(b, 999); f64(b, 1.0);
        advance(b, 1500);
        write("armed", b);
    }
    {
        // note_on cues for 60, 64 and 67, then a CC, while programs 1 and 9 sync on them
        std::vector<uint8_t> b{ 1, Run, 1 };
        i32(b, 0);
        b.push_back(0);
        b.push_back(Run); b.push_back(9); i32(b, 0); b.push_back(0);
        for (int note : { 60, 64, 67 })
        {
            b.push_back(Cue); b.push_back(0); b.push_back(2);
            b.push_back(0); i32(b, note);
            b.push_back(0); i32(b, 100);
            advance(b, 250);
        }
        b.push_back(Cue); b.push_back(1); b.push_back(2);
        b.push_back(0); i32(b, 74);
        b.push_back(0); i32(b, 64);
        advance(b, 500);
        write("midi", b);
    }
    {
        // change the tempo while program 7 plays, then Stop
        std::vector<uint8_t> b{ 1, Run, 7 };
        i32(b, 0);
        b.push_back(0);
        advance(b, 1000);
        b.push_back(Grid); i32(b, int32_t(0x30000000)); b.push_back(0); b.push_back(0);
        advance(b, 2000);
        b.push_back(Stop);
        advance(b, 1500);
        write("tempo", b);
    }
    {
        // loadsAtOnce off: finish a buffer and a synthdef load late, and fail another buffer
        std::vector<uint8_t> b{ 0, Run, 2 };
        i32(b, 0);
        b.push_back(0);
        advance(b, 100);
        b.push_back(Load); b.push_back(1);
        b.push_back(Load); b.push_back(0);
        b.push_back(Load); b.push_back(3 | 4);
        advance(b, 1000);
        write("loads", b);
    }
    return 0;
}

#endif
