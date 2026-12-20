// SPDX-License-Identifier: AGPL-3.0-or-later
// Sonic Pi's runtime in a native host (runtime_host.h) with no engine: what it sends and what it asks to have loaded
// are kept and checked. Every runtime here is in stepped mode, so the check moves time itself and never waits on a
// clock. Covers samples by name, by path and from a folder (lib/sonic_pi/native.rb), several runtimes at once on
// their own threads, the bundle times a stepped runtime sends, and the host module's limits: programs that nest too
// deep, allocate past the memory limit or are too long to be a String, and a module trap, after which RuntimeHost
// boots a new runtime. Also that a program cannot read a file through run_file, and that RuntimeHost sends no sound
// the runtime does not make (isRuntimeSound) and replaces a runtime that sends one, as after a trap.
//
//   runtime-host-check <app/web>     (scripts/check-runtime-host.sh builds and runs it)
#ifndef _WIN32
#include <sys/resource.h>
#endif
#include "files.h"
#include "osc_codec.h"
#include "runtime_host.h"
#include "sp_host.h"

#include <algorithm>
#include <clocale>
#include <atomic>
#include <chrono>
#include <cmath>
#include <cstdio>
#include <filesystem>
#include <fstream>
#include <future>
#include <memory>
#include <mutex>
#include <set>
#include <string>
#include <thread>
#include <vector>

using namespace SonicPi;
namespace fs = std::filesystem;

namespace
{

int failures = 0, checks = 0;

void check(const std::string& what, bool ok, const std::string& detail = "")
{
    ++checks;
    if (!ok) ++failures;
    const bool say = !ok && !detail.empty();
    std::printf("%s  %s%s%s\n", ok ? "pass" : "FAIL", what.c_str(), say ? "  - " : "", say ? detail.c_str() : "");
    std::fflush(stdout);
}

// An /s_new's value for `key`, or -1.
double opt(const osc::Message& m, const std::string& key)
{
    for (size_t i = 4; i + 1 < m.args.size(); i += 2)
        if (m.args[i].type == osc::Value::String && m.args[i].s == key) return m.args[i + 1].number();
    return -1;
}

// The words RuntimeHost gives Deps::stopped when the runtime's outbox holds a sound the runtime does not make, and
// how many times any host in this check heard them.
const char* const REFUSED = "something other than a sound it makes";
std::atomic<int> refusedStops{ 0 };

// OSC bytes made by hand, for isRuntimeSound and RuntimeHost::sendFramesForTest: a string with its NULs, a
// big-endian u32, a message, a bundle and a frame of the runtime's outbox holding a sound.
void putString(std::vector<uint8_t>& b, const std::string& s)
{
    b.insert(b.end(), s.begin(), s.end());
    b.insert(b.end(), 4 - s.size() % 4, 0);
}

void putU32(std::vector<uint8_t>& b, uint32_t v)
{
    for (int shift = 24; shift >= 0; shift -= 8) b.push_back(uint8_t(v >> shift));
}

// A message to `address` with type tags `tags` (",si", say): the string "x" for each s and the four bytes of 1 for
// any other tag.
std::vector<uint8_t> oscMessage(const std::string& address, const std::string& tags)
{
    std::vector<uint8_t> m;
    putString(m, address);
    putString(m, tags);
    for (char t : tags.substr(1))
        if (t == 's') putString(m, "x");
        else putU32(m, 1);
    return m;
}

std::vector<uint8_t> oscBundle(const std::vector<std::vector<uint8_t>>& elements)
{
    std::vector<uint8_t> b;
    putString(b, "#bundle");
    putU32(b, 3900000000u);   // the time tag's seconds, then its fraction
    putU32(b, 0);
    for (const auto& e : elements)
    {
        putU32(b, uint32_t(e.size()));
        b.insert(b.end(), e.begin(), e.end());
    }
    return b;
}

// One frame of the runtime's outbox (sp_host.c frame): its size and kind 1, a sound, little-endian, then the sound
// record /sonic-pi/sound ,iib with no synthdef and no buffer to wait for and `bundle` as its blob.
std::vector<uint8_t> soundFrame(const std::vector<uint8_t>& bundle)
{
    std::vector<uint8_t> record;
    putString(record, "/sonic-pi/sound");
    putString(record, ",iib");
    putU32(record, uint32_t(-1));
    putU32(record, uint32_t(-1));
    putU32(record, uint32_t(bundle.size()));
    record.insert(record.end(), bundle.begin(), bundle.end());
    record.insert(record.end(), (4 - bundle.size() % 4) % 4, 0);
    std::vector<uint8_t> frame;
    for (const uint32_t v : { uint32_t(record.size()), 1u })
        for (int shift = 0; shift < 32; shift += 8) frame.push_back(uint8_t(v >> shift));
    frame.insert(frame.end(), record.begin(), record.end());
    return frame;
}

// The host's side, without an engine: everything asked for is loaded at once, and what is sent is kept.
struct Host final : AssetLoader
{
    std::mutex mutex;
    std::vector<osc::Message> sent;                       // every message of every bundle
    std::vector<std::pair<int, std::string>> buffers;     // what loadBuffer was asked for
    std::vector<std::string> freed;                       // the file of each freeBuffer call, in order
    uint64_t sampleRoom = 0;                              // copied to Deps::sampleRoom; 0 gives the runtime no figure
    std::vector<std::string> errors;                      // the runtime's error records
    std::vector<std::string> said;                        // every string in every other record (puts output among them)
    std::vector<std::pair<double, osc::Message>> timed;   // each bundled message with its bundle's time (NTP seconds)
    std::vector<std::vector<uint8_t>> raw;                // every packet sent, as bytes
    std::vector<std::string> lates;                       // what each sound said to have left late waited on (Deps::late)
    double steppedFrom = 0.0;                             // the runtime's starting time (NTP seconds)
    bool live = false;                                    // start the runtime in live mode (Deps::stepped = false)
    bool reports = false;                                 // copied to Deps::engineReportsNodes
    std::atomic<double> clock{ 0.0 };                     // what Deps::now returns in live mode (NTP seconds)
    uint64_t memoryLimit = 0;                             // copied to Deps::memoryLimit; 0 keeps the default
    std::vector<std::pair<std::string, bool>> stops;      // one entry per Deps::stopped call: its `why` and `again`
    std::atomic<bool> defsReady{ true };                  // false: no synthdef has loaded yet, so sounds wait
    std::atomic<bool> defsFailed{ false };                // true: every synthdef's load has failed
    std::atomic<bool> bufsReady{ true };                  // false: no buffer has loaded yet, so samples wait
    std::atomic<bool> bufsFailed{ false };                // true: every buffer's load has failed
    std::atomic<long> tables{ 0 };                        // how many times Deps::ticked has been called
    bool steadySet = false;                               // true: Deps::steady returns `steady` instead of the wall clock
    std::atomic<double> steady{ 0.0 };                    // seconds
    bool asksSettled = false;                             // true: Deps::askSettled is set, and counts here
    std::atomic<int> asks{ 0 };                           // how many times Deps::askSettled has been called
    std::atomic<int> lastAsk{ 0 };                        // the number the last call gave
    RuntimeHost runtime;

    void loadSynthDef(const std::string&) override {}
    void loadSynthDefUrl(const std::string&) override {}
    bool synthDefReady(const std::string&) override { return defsReady.load(); }
    bool synthDefFailed(const std::string&) override { return defsFailed.load(); }
    void loadBuffer(int bufnum, const std::string& file) override
    {
        std::lock_guard<std::mutex> lk(mutex);
        buffers.emplace_back(bufnum, file);
    }
    void freeBuffer(int, const std::string& file) override
    {
        std::lock_guard<std::mutex> lk(mutex);
        freed.push_back(file);
    }
    bool bufferReady(int) override { return bufsReady.load(); }
    bool bufferFailed(int) override { return bufsFailed.load(); }

    bool start(const std::string& etc, std::string* why)
    {
        RuntimeHost::Deps deps;
        deps.stepped = !live;
        deps.engineReportsNodes = reports;
        if (live) deps.now = [this] { return clock.load(); };
        else deps.now = [from = steppedFrom] { return from; };
        deps.memoryLimit = memoryLimit;
        deps.sampleRoom = sampleRoom;
        deps.stopped = [this](const std::string& why, bool again) {
            if (why.find(REFUSED) != std::string::npos) ++refusedStops;
            std::lock_guard<std::mutex> lk(mutex);
            stops.emplace_back(why, again);
        };
        deps.loader = this;
        deps.ticked = [this] { tables++; };
        if (steadySet) deps.steady = [this] { return steady.load(); };
        if (asksSettled) deps.askSettled = [this](int ask) { lastAsk = ask; asks++; };
        deps.send = [this](const std::vector<uint8_t>& bytes) {
            osc::Packet p;
            if (!osc::decode(bytes.data(), bytes.size(), p)) return;
            std::lock_guard<std::mutex> lk(mutex);
            raw.push_back(bytes);
            for (const auto& m : p.messages) timed.emplace_back(p.timeTag, m);
            for (auto& m : p.messages) sent.push_back(std::move(m));
        };
        deps.late = [this](double, const std::string& what) {
            std::lock_guard<std::mutex> lk(mutex);
            lates.push_back(what);
        };
        deps.record = [this](const osc::Message& m) {
            if (m.address != "/sonic-pi/error") {
                std::lock_guard<std::mutex> lk(mutex);
                for (const auto& v : m.args) if (v.type == osc::Value::String) said.push_back(v.s);
                return;
            }
            std::string text;
            for (const auto& v : m.args) text += (v.type == osc::Value::String ? v.s : v.inspect()) + " ";
            std::lock_guard<std::mutex> lk(mutex);
            errors.push_back(text);
        };
        // what is in a sound file, as a host with a decoder would say: here any sound file is a second of mono
        deps.describeSample = [](const std::string& path, SoundFacts& facts) {
            std::error_code ec;
            if (!fs::is_regular_file(path, ec)) return false;
            facts.frames = 44100;
            facts.channels = 1;
            facts.sampleRate = 44100;
            return true;
        };
        return runtime.start({ etc + "/buffers", etc + "/samples" }, std::move(deps), why);
    }

    // Whether a message that was sent passes `test`.
    template <typename Test>
    bool sent_one(Test test)
    {
        std::lock_guard<std::mutex> lk(mutex);
        for (const auto& m : sent)
            if (test(m)) return true;
        return false;
    }

    // Whether a sound was played from a buffer loaded from `file` (its full path, which is what the engine can load).
    bool playsFrom(const std::string& file)
    {
        std::lock_guard<std::mutex> lk(mutex);
        for (const auto& m : sent)
        {
            if (m.address != "/s_new") continue;
            const double buf = opt(m, "buf");
            for (const auto& b : buffers)
                if (b.second == file && b.first == int(buf)) return true;
        }
        return false;
    }

    std::vector<std::string> freedFiles()
    {
        std::lock_guard<std::mutex> lk(mutex);
        return freed;
    }

    // every file loadBuffer was asked for, in the order asked
    std::vector<std::string> asked()
    {
        std::lock_guard<std::mutex> lk(mutex);
        std::vector<std::string> out;
        for (const auto& b : buffers) out.push_back(b.second);
        return out;
    }

    std::string askedFor()
    {
        std::lock_guard<std::mutex> lk(mutex);
        std::string out;
        for (const auto& b : buffers) out += std::to_string(b.first) + ":" + b.second + " ";
        out += "| played from:";
        for (const auto& m : sent)
            if (m.address == "/s_new" && opt(m, "buf") >= 0) out += " " + std::to_string(int(opt(m, "buf"))) + " (" + m.strArg(0) + ")";
        return out;
    }
};


std::string quoted(const std::string& s) { return "\"" + s + "\""; }

// A stepped runtime: `code` run at kSteppedFrom, then time moved on a block at a time for `seconds`, with no waiting.
// What it sent is in the returned host.
constexpr double kSteppedFrom = 1000.0;          // NTP seconds; no real clock reads this
constexpr double kBlockSeconds = 512.0 / 48000.0;
std::unique_ptr<Host> stepped(const std::string& etc, const std::string& code, double seconds, uint64_t sampleRoom = 0)
{
    auto host = std::make_unique<Host>();
    host->steppedFrom = kSteppedFrom;
    host->sampleRoom = sampleRoom;
    std::string why;
    if (!host->start(etc, &why))
    {
        check("a stepped runtime starts", false, why);
        return host;
    }
    host->runtime.run(code, 0, nullptr);
    for (int block = 1; block * kBlockSeconds <= seconds; ++block)
        host->runtime.advanceTo(kSteppedFrom + block * kBlockSeconds);
    host->runtime.stop();
    return host;
}

// The bundle times of every /s_new playing `note`, in the order sent.
std::vector<double> timesOf(const Host& host, double note)
{
    std::vector<double> times;
    for (const auto& [time, m] : host.timed)
        if (m.address == "/s_new" && opt(m, "note") == note) times.push_back(time);
    return times;
}

std::string listed(const std::vector<std::string>& v)
{
    std::string out;
    for (const auto& x : v) out += (out.empty() ? "" : ", ") + x;
    return out.empty() ? "none" : out;
}

std::string listed(const std::vector<double>& v)
{
    std::string out;
    for (double x : v) out += std::to_string(x) + " ";
    return out;
}

} // namespace

int main(int argc, char** argv)
{
    if (argc != 2)
    {
        std::fprintf(stderr, "usage: runtime-host-check <app/web>\n");
        return 2;
    }
    const std::string web = argv[1];
    const std::string etc = fs::weakly_canonical(fs::path(web) / "../../etc").generic_string();
    // a folder of the player's own: two of the built-in samples, under names of their own
    const fs::path own = fs::path(web) / "build/runtime/check-own-samples";
    std::error_code ec;
    fs::create_directories(own, ec);
    fs::copy_file(fs::path(etc) / "samples/bd_haus.flac", own / "kick.flac", fs::copy_options::overwrite_existing, ec);
    fs::copy_file(fs::path(etc) / "samples/sn_dolf.flac", own / "snare.flac", fs::copy_options::overwrite_existing, ec);
    // and a second folder of four, for the checks of what is freed when the engine's sample room runs out: taken
    // from a folder, so that none of them is loaded before its run (RuntimeHost::preload). To this check's host
    // every sound file is a second of mono (Host::start), so each takes the same room and sounds for a second.
    const fs::path kit = fs::path(web) / "build/runtime/check-kit-samples";
    fs::create_directories(kit, ec);
    for (const auto& [from, to] : { std::pair{ "bd_haus", "haus" }, std::pair{ "sn_dolf", "dolf" }, std::pair{ "elec_blip", "blip" }, std::pair{ "loop_amen_full", "amen" } })
        fs::copy_file(fs::path(etc) / "samples" / (std::string(from) + ".flac"), kit / (std::string(to) + ".flac"), fs::copy_options::overwrite_existing, ec);
    const std::string kitDir = kit.generic_string();
    const std::string ownDir = own.generic_string();

    // A sound record as the runtime writes it (readSoundRecord): its parts from their places, and a bundle that claims
    // more than the record holds read as none, however much it claims: near 2^32 too, which a 32-bit sum wraps past
    // the check.
    {
        const auto record = [](int32_t def, int32_t buf, uint32_t claimed, size_t holds) {
            std::vector<uint8_t> r(36 + holds, 0xAB);
            const auto put = [&r](size_t at, uint32_t v) {
                r[at] = uint8_t(v >> 24); r[at + 1] = uint8_t(v >> 16); r[at + 2] = uint8_t(v >> 8); r[at + 3] = uint8_t(v);
            };
            put(24, uint32_t(def));
            put(28, uint32_t(buf));
            put(32, claimed);
            return r;
        };
        const auto fits = record(3, 7, 4, 4);
        const auto read = readSoundRecord(fits.data(), uint32_t(fits.size()));
        check("a sound record's parts are read from their places", read && read->def == 3 && read->buf == 7 && read->bundle.size() == 4);
        const auto claims = record(3, 7, 0xFFFFFFF0u, 4);
        const auto claimed = readSoundRecord(claims.data(), uint32_t(claims.size()));
        check("a sound record whose bundle claims nearly 4 GB of a 40-byte record has none", claimed && claimed->bundle.empty());
        check("a record too short for a sound's parts is none", !readSoundRecord(fits.data(), 35));
    }

    // isRuntimeSound: a sound's bundle as the runtime makes it passes, and nothing else a module whose memory has
    // gone wrong could put in its place does.
    {
        const auto sound = [](const std::vector<uint8_t>& b) { return isRuntimeSound(b.data(), b.size()); };
        std::string refused;
        for (const auto& [address, tags] : std::vector<std::pair<std::string, std::string>>{
                 { "/s_new", ",siiisfsi" }, { "/n_set", ",isf" }, { "/n_free", ",i" }, { "/g_freeAll", ",i" },
                 { "/n_run", ",ii" }, { "/g_new", ",iii" }, { "/n_order", ",iii" } })
            if (!sound(oscBundle({ oscMessage(address, tags) }))) refused += address + " ";
        check("a bundle of one message to any address the runtime sends to is a runtime sound", refused.empty(), refused);
        check("a message on its own, outside a bundle, is not a runtime sound", !sound(oscMessage("/s_new", ",siii")));
        check("a bundle holding /b_write is not a runtime sound", !sound(oscBundle({ oscMessage("/b_write", ",is") })));
        check("a bundle holding /clockwork/record/start is not a runtime sound",
              !sound(oscBundle({ oscMessage("/clockwork/record/start", ",s") })));
        check("a bundle inside a bundle is not a runtime sound", !sound(oscBundle({ oscBundle({ oscMessage("/s_new", ",siii") }) })));
        check("a bundle of two messages is not a runtime sound", !sound(oscBundle({ oscMessage("/n_free", ",i"), oscMessage("/n_free", ",i") })));
        check("a message with a blob in it is not a runtime sound", !sound(oscBundle({ oscMessage("/n_set", ",ib") })));
        auto longer = oscBundle({ oscMessage("/n_free", ",i") });
        longer.insert(longer.end(), 4, 0);
        check("a bundle with bytes after its message is not a runtime sound", !sound(longer));
        auto shorter = oscBundle({ oscMessage("/n_run", ",ii") });
        shorter.resize(shorter.size() - 4);
        check("a bundle whose message is shorter than its size says is not a runtime sound", !sound(shorter));
        auto unended = oscBundle({ oscMessage("/s_new", ",s") });
        std::fill(unended.end() - 4, unended.end(), uint8_t('x'));
        check("a message whose string has no NUL before its end is not a runtime sound", !sound(unended));
        check("no bytes are not a runtime sound", !sound({}));

        // and what a program sends, a synth, an fx, a control and a kill among it, is all one
        const auto played = stepped(etc,
            "s = play 60, amp: 0.5, sustain: 1\ncontrol s, amp: 0.2\nkill s\nwith_fx :reverb do\n  sample :bd_haus\nend\n", 0.5);
        std::string notOne;
        for (const auto& b : played->raw)
            if (!sound(b)) notOne += std::to_string(b.size()) + " bytes; ";
        check("every sound a program sends is a runtime sound, and its runtime is never stopped for one",
              played->raw.size() >= 4 && notOne.empty() && played->stops.empty(),
              std::to_string(played->raw.size()) + " sent; " + notOne + std::to_string(played->stops.size()) + " stops");
    }

    // files::home() uses the same rules as Qt's QDir::homePath(): $HOME on macOS and Linux, and on Windows the first
    // existing folder of USERPROFILE, HOMEDRIVE + HOMEPATH and HOME. When $HOME is inside a macOS sandbox container
    // (Logic and GarageBand set it there), it uses the home folder from the user's account entry (getpwuid_r).
    {
        const std::string readable = fs::temp_directory_path().string();
        const std::string container = readable + "/Library/Containers/com.apple.mobilelogic/Data";
        check("homeOf uses $HOME when it is set, as Qt does", files::homeOf("/Users/someone", readable) == "/Users/someone");
        check("homeOf uses the account entry's folder when $HOME is a sandbox container", files::homeOf(container, readable) == readable);
        check("homeOf returns a sandbox container $HOME when the account entry's folder can't be read",
              files::homeOf(container, readable + "/sp-no-such-home") == container);
        check("homeOf returns a sandbox container $HOME when there is no account entry", files::homeOf(container, "") == container);
        check("homeOf uses the account entry's folder when $HOME is unset", files::homeOf("", readable) == readable);
        check("homeOf is empty when neither is known", files::homeOf("", "").empty());
        check("firstFolder returns the first existing folder, skipping empty and missing paths",
              files::firstFolder({ "", readable + "/sp-no-such-home", readable, "/" }) == readable
                  && files::firstFolder({ "", readable + "/sp-no-such-home" }).empty());
        check("withHome expands ~ and ~/ only, leaving ~user and other paths unchanged",
              files::withHome("~", "/h") == "/h" && files::withHome("~/a/b.wav", "/h") == "/h/a/b.wav"
                  && files::withHome("~\\a.wav", "/h") == "/h\\a.wav" && files::withHome("~sam/a.wav", "/h") == "~sam/a.wav"
                  && files::withHome("/a/~/b.wav", "/h") == "/a/~/b.wav" && files::withHome("", "/h").empty());
    }

    // osc::ntpToTimetag at the edges. A timetag holds seconds below 2^32 (NTP's first era ends in February 2036).
    // It used to wrap a time at or past 2^32 to near 0, so the sound played at once, and convert a NaN or a time past
    // 2^64 with uint64_t(), which is undefined behaviour. Programs reach it: time_warp 1e300 do ... end.
    {
        const uint64_t latest = ~uint64_t(0);
        check("ntpToTimetag of 2^32 s or more is the latest timetag",
              osc::ntpToTimetag(4294967296.0) == latest && osc::ntpToTimetag(1e300) == latest && osc::ntpToTimetag(INFINITY) == latest);
        check("ntpToTimetag of NaN is 1 (immediately), as of 0 or less", osc::ntpToTimetag(NAN) == 1 && osc::ntpToTimetag(-1.0) == 1);
        check("a timetag in the last second before 2^32 s reads back as the same timetag or the latest",
              osc::ntpToTimetag(osc::timetagToNtp(0xFFFFFFFFFFFFFFF0ull)) == latest && osc::ntpToTimetag(osc::timetagToNtp(latest)) == latest);
    }

    // osc::encode sizes its buffer from the message. It gave an 8-byte value (a double, an int64, a timetag) room for
    // its bytes but not its type tag, which counts only at the top level, so a message with an array of a hundred
    // doubles didn't fit: encode gave nothing and the message was lost (found by fuzz_osc, 2 Dec 2026).
    {
        osc::Value tag, doubles, longs, tags;
        tag.type = osc::Value::TimeTag;
        tag.d = 3970000000.25;
        doubles.type = longs.type = tags.type = osc::Value::Array;
        for (int k = 0; k < 300; ++k)
        {
            doubles.a.push_back(osc::Value::dbl(k + 0.5));
            longs.a.push_back(osc::Value::int64(int64_t(k) << 40));
            tags.a.push_back(tag);
        }
        for (const auto& [what, array] : { std::pair{ "doubles", doubles }, std::pair{ "64-bit integers", longs }, std::pair{ "timetags", tags } })
        {
            const auto bytes = osc::encode(osc::Message("/many").add(array));
            osc::Message back;
            check("a message with an array of 300 " + std::string(what) + " is written and reads back",
                  !bytes.empty() && osc::decodeMessage(bytes.data(), bytes.size(), back) && back.args.size() == 1 && back.args[0].a.size() == 300);
        }
    }

    // A host whose process locale uses a decimal comma: a DAW on a German machine calls setlocale(LC_ALL, ""), and the
    // runtime runs in its process. Numbers must still print with a point, and a float the host hands in as a cue (a
    // MIDI value) must arrive as the same number. Before, 1.0 / 4 printed as 0.2,5 (SonicPi::Native.float_to_s kept
    // the locale's separator) and a cue's 0.25 arrived as 0 (cueValues wrote "0,25", which to_f reads as 0).
    {
        const char* german = std::setlocale(LC_ALL, "de_DE.UTF-8");
        if (!german) german = std::setlocale(LC_ALL, "de-DE.UTF-8");   // Windows's name for it
        if (!german) {
            std::printf("skip  no German locale on this machine: the decimal-comma checks did not run\n");
        } else {
            const auto printed = stepped(etc, "puts 1.0 / 4\nputs 2.5e-7\n", 1.0);
            const auto saidText = [](const Host& h) { std::string all; for (const auto& s : h.said) all += s + " | "; return all; };
            const auto has = [](const Host& h, const std::string& s) { return std::find(h.said.begin(), h.said.end(), s) != h.said.end(); };
            check("under a decimal-comma locale, 1.0 / 4 prints as 0.25 and 2.5e-7 as 2.5e-07",
                  has(*printed, "0.25") && has(*printed, "2.5e-07"), saidText(*printed));

            auto cued = std::make_unique<Host>();
            cued->steppedFrom = kSteppedFrom;
            std::string why;
            if (cued->start(etc, &why)) {
                cued->runtime.run("puts sync(\"/test/value\")\n", 0, nullptr);   // sync returns the cue's values as an array
                osc::Value quarter;
                quarter.type = osc::Value::Double;
                quarter.d = 0.25;
                cued->runtime.cue("/test/value", { quarter });
                for (int block = 1; block * kBlockSeconds <= 1.0; ++block) cued->runtime.advanceTo(kSteppedFrom + block * kBlockSeconds);
                cued->runtime.stop();
                check("under a decimal-comma locale, a host's cue of 0.25 arrives as 0.25", has(*cued, "[0.25]"), saidText(*cued));
            } else {
                check("a runtime starts under a decimal-comma locale", false, why);
            }
            std::setlocale(LC_ALL, "C");
        }
    }

    // Every check below uses stepped runtimes: the check moves their time itself, so nothing waits on a clock and
    // the result does not depend on the machine's speed.
    {
        const auto played = stepped(etc, "play 60\n", 1.0);
        check("a run's sound reaches the host", played->sent_one([](const osc::Message& m) {
            return m.address == "/s_new" && m.strArg(0) == "sonic-pi-beep" && opt(m, "note") == 60;
        }));

        // what each sound plays from: a buffer asked for by its file's path, which is what the engine can load
        const auto builtIn = stepped(etc, "sample :loop_amen\n", 1.0);
        check("a built-in sample plays from its file", builtIn->playsFrom(etc + "/samples/loop_amen.flac"), builtIn->askedFor());

        const auto byPath = stepped(etc, "sample " + quoted(ownDir + "/kick.flac") + "\n", 1.0);
        check("a sample of the player's own plays from its file", byPath->playsFrom(ownDir + "/kick.flac"), byPath->askedFor());

        const auto byPlace = stepped(etc, "sample " + quoted(ownDir) + ", 1\n", 1.0);
        check("a sample is taken from a folder by its place", byPlace->playsFrom(ownDir + "/snare.flac"), byPlace->askedFor());

        const auto byName = stepped(etc, "sample " + quoted(ownDir + "/") + ", \"kick\"\n", 1.0);
        check("a sample is taken from a folder by a name", byName->playsFrom(ownDir + "/kick.flac"), byName->askedFor());

        // A folder a program names is not loaded: only the files it plays from it are, each asked for as its sample
        // call runs (the runtime's schedule-ahead time before the sound is due). A program naming many folders of
        // samples used to have every one loaded whole before it ran, and filled the engine's sample memory.
        check("a sample taken from a folder loads that file alone", byPlace->asked() == std::vector<std::string>{ ownDir + "/snare.flac" }, byPlace->askedFor());
        check("a sample taken from a folder by a name loads that file alone", byName->asked() == std::vector<std::string>{ ownDir + "/kick.flac" }, byName->askedFor());
        const auto named = stepped(etc, "kit = " + quoted(ownDir) + "\ndefine(:drums) { " + quoted(ownDir + "/") + " }\n", 1.0);
        check("a folder a program names and never plays from loads nothing", named->asked().empty(), named->askedFor());
        // a file it names is one file, and is asked for before the run starts
        const auto namedFile = stepped(etc, "kick = " + quoted(ownDir + "/kick.flac") + "\n", 1.0);
        check("a sound file a program names is loaded before it runs", namedFile->asked() == std::vector<std::string>{ ownDir + "/kick.flac" }, namedFile->askedFor());

        check("a runtime given no figure for the engine's sample room frees nothing", builtIn->freedFiles().empty() && byPlace->freedFiles().empty());

        // The engine holds loaded samples in an area of a fixed size (Deps::sampleRoom). A load that would take the
        // samples the runtime has loaded past it frees the least recently played first, so a long session never
        // fills the area; a sample still sounding is never one of them, since freeing it would cut its sound off.
        {
            // what a sample takes in the engine: its frames as 32-bit floats
            const std::string k = quoted(kitDir);
            const auto play = [&](const std::string& name) { return "sample " + k + ", " + quoted(name) + "\n"; };
            const auto bytesOf = [&](const std::string& name) {
                const auto probe = stepped(etc, "i = sample_info(" + k + ", " + quoted(name) + ")\nputs \"bytes=#{i.num_frames * i.num_chans * 4}\"\n", 0.1);
                for (const auto& line : probe->said)
                    if (const auto at = line.find("bytes="); at != std::string::npos) return uint64_t(std::stoull(line.substr(at + 6)));
                return uint64_t(0);
            };
            const std::string haus = kitDir + "/haus.flac", dolf = kitDir + "/dolf.flac", blip = kitDir + "/blip.flac", amen = kitDir + "/amen.flac";
            const uint64_t one = bytesOf("haus");
            check("the runtime knows what a sample takes in the engine: a second of mono, as 32-bit floats", one == 44100 * 4, std::to_string(one));
            using Files = std::vector<std::string>;
            // a sample played at a tenth of its rate: ten seconds of sound
            const std::string slow = "sample " + k + ", \"amen\", rate: 0.1\n";

            // room for two: the third load frees the one played longest ago
            const uint64_t two = 2 * one;
            const auto third = stepped(etc, play("haus") + "sleep 4\n" + play("dolf") + "sleep 4\n" + play("blip") + "sleep 1\n", 10.0, two);
            check("a load past the engine's sample room frees the least recently played sample", third->freedFiles() == Files{ haus }, listed(third->freedFiles()));
            check("and every one of the three sounds was sent", third->playsFrom(haus) && third->playsFrom(dolf) && third->playsFrom(blip), third->askedFor());

            // played again since, the first is no longer the oldest
            const auto again = stepped(etc, play("haus") + "sleep 4\n" + play("dolf") + "sleep 4\n" + play("haus") + "sleep 4\n" + play("blip") + "sleep 1\n", 14.0, two);
            check("a sample played again is not the least recently played", again->freedFiles() == Files{ dolf }, listed(again->freedFiles()));

            // a freed sample loads again when it is next played
            const auto back = stepped(etc, play("haus") + "sleep 4\n" + play("dolf") + "sleep 4\n" + play("blip") + "sleep 4\n" + play("haus") + "sleep 1\n", 14.0, two);
            check("a freed sample is loaded again when it is next played", back->asked() == Files{ haus, dolf, blip, haus }, back->askedFor());
            check("and the next least recently played is freed for it", back->freedFiles() == Files{ haus, dolf }, listed(back->freedFiles()));

            // the oldest is still sounding: the next oldest goes instead
            const auto held = stepped(etc, slow + "sleep 2\n" + play("haus") + "sleep 2\n" + play("blip") + "sleep 1\n", 6.0, two);
            check("a sample still sounding is not freed: the next least recently played is", held->freedFiles() == Files{ haus }, listed(held->freedFiles()));

            // everything loaded is sounding: nothing is freed, and the load is asked for all the same
            const auto full = stepped(etc, slow + "sleep 0.5\n" + play("blip") + "sleep 0.5\n", 2.0, one);
            check("with every loaded sample sounding nothing is freed and the load is still asked for",
                  full->freedFiles().empty() && full->asked() == Files{ amen, blip }, listed(full->freedFiles()) + " | " + full->askedFor());

            // room enough: nothing is freed
            const auto roomy = stepped(etc, play("haus") + "sleep 4\n" + play("dolf") + "sleep 4\n" + play("blip") + "sleep 1\n", 10.0, 3 * one);
            check("loads within the engine's sample room free nothing", roomy->freedFiles().empty(), listed(roomy->freedFiles()));

            // what a host loads before a run (a sound file the program names) is in the engine too, and counts
            const auto ahead = stepped(etc, "a = " + quoted(haus) + "\nb = " + quoted(dolf) + "\nsleep 4\n" + play("blip") + "sleep 1\n", 6.0, two);
            check("a sample loaded before its run counts towards the room, and is freed as the least recently played",
                  ahead->asked() == Files{ haus, dolf, blip } && ahead->freedFiles() == Files{ haus }, ahead->askedFor() + " | freed " + listed(ahead->freedFiles()));

            // The engine's own word that its area is full, when the runtime's sum said the load would fit (the area
            // holds other things, and its free space can be in pieces): the host asks for room for the buffer whose
            // load was refused (makeSampleRoom) and the least recently played sample that is not sounding goes,
            // never that buffer's own; with none to free it says so.
            const auto roomAfter = [&](const std::vector<std::string>& forFiles, Files* freed) {
                Host host;
                host.steppedFrom = kSteppedFrom;
                std::string why;
                check("a stepped runtime starts", host.start(etc, &why), why);
                host.runtime.run(play("haus") + "sleep 4\n" + play("dolf") + "sleep 4\n", 0, nullptr);
                for (int block = 1; block * kBlockSeconds <= 10.0; ++block) host.runtime.advanceTo(kSteppedFrom + block * kBlockSeconds);
                std::vector<bool> made;
                for (const auto& file : forFiles)
                {
                    int bufnum = -1;   // a file never loaded here: a buffer that is none of the runtime's samples
                    {
                        std::lock_guard<std::mutex> lk(host.mutex);
                        for (const auto& b : host.buffers)
                            if (b.second == file) bufnum = b.first;
                    }
                    std::promise<bool> answer;
                    host.runtime.makeSampleRoom(bufnum, [&](bool did) { answer.set_value(did); });
                    made.push_back(answer.get_future().get());
                }
                host.runtime.stop();
                *freed = host.freedFiles();
                return made;
            };
            Files freedForOther, freedForNewest;
            const auto forOther = roomAfter({ blip, blip, blip }, &freedForOther);
            check("asked for room, the runtime frees its least recently played sample, then the next, then has none left",
                  forOther == std::vector<bool>{ true, true, false } && freedForOther == Files{ haus, dolf }, listed(freedForOther));
            const auto forNewest = roomAfter({ dolf, dolf }, &freedForNewest);
            check("room for a sample is never made by freeing that sample",
                  forNewest == std::vector<bool>{ true, false } && freedForNewest == Files{ haus }, listed(freedForNewest));
            for (const Host* h : { third.get(), again.get(), back.get(), held.get(), full.get(), roomy.get(), ahead.get() })
                for (const auto& e : h->errors) check("no error from a run that freed samples", false, e);
        }

        std::string all;
        for (const Host* h : { played.get(), builtIn.get(), byPath.get(), byPlace.get(), byName.get(), named.get(), namedFile.get() })
            for (const auto& e : h->errors) all += e;
        check("none of these runs raised an error", all.empty(), all);
    }

    // The scheduler keeps the sounds the Threads view shows until a moment after they end (scheduler.rb
    // forget_ended), and after every tick table_changes_at walks all it keeps. This host never reads the process
    // table (Deps::ticked only counts), like the host fuzzer before 9 Dec 2026: the scheduler kept every sound
    // played, so each tick walked more of them than the last and a live loop at 714 bpm took 81 s for 120 s of music.
    // The program reads the scheduler's list from inside, as nothing else shows its length.
    {
        const auto quick = stepped(etc,
            "live_loop :quick do\n"
            "  play 60, release: 0.01\n"
            "  sleep 0.05\n"
            "end\n"
            "in_thread do\n"
            "  sleep 20\n"
            "  puts \"kept #{@sched.instance_variable_get(:@sounds).size}\"\n"
            "end\n", 20.5);
        long kept = -1;   // -1: the program never said
        for (const auto& s : quick->said)
            if (s.rfind("\"kept ", 0) == 0) kept = std::strtol(s.c_str() + 6, nullptr, 10);   // puts text comes inspected, in quotes
        std::string errors;
        for (const auto& e : quick->errors) errors += e;
        // At most 41: the loop plays 20 sounds a second, forget_ended deletes a sound between SOUND_LINGER (1 s) and
        // SOUND_LINGER + FORGET_SPACING (2 s) after it ends, and one is sounding.
        check("with the process table never read, @sounds holds at most 2 s of sounds, not all 400 played",
              kept >= 0 && kept <= 41, "kept " + std::to_string(kept) + (errors.empty() ? "" : ", " + errors));
    }

    // Native.statement_lines (mrbgems/sonic-pi-core) in the host module: the lines of each statement of a program,
    // read from the compiler's parser. The page lights a statement's lines together when its sound plays. puts
    // records a string as Ruby writes it, in quotes.
    {
        const auto lines = stepped(etc,
            "puts SonicPi::Native.statement_lines(\"play 60 +\\n  2\\nplay 64, {\\n  amp: 1\\n}\\nsleep 1\").inspect\n"
            "puts SonicPi::Native.statement_lines(\"x = %w[a (b]\\ny = /[a(]/\\nplay 60\\nplay 62\").inspect\n"
            "puts SonicPi::Native.statement_lines(\"live_loop :a do\\n  play 60,\\n    amp: 1\\n  sleep 1\\nend\").inspect\n"
            "puts SonicPi::Native.statement_lines(\"play (60\\nsleep 1\").inspect\n", 0.5);
        std::string all;
        for (const auto& s : lines->said) all += s + " | ";
        const auto has = [&](const std::string& text) { return std::find(lines->said.begin(), lines->said.end(), text) != lines->said.end(); };
        check("statement_lines: a statement continued by an operator or by a hash in braces is one group of lines",
              has("\"[nil, [1, 2], [1, 2], [3, 4, 5], [3, 4, 5], [3, 4, 5], [6]]\""), all);
        check("statement_lines: a bracket in a percent literal or a regex joins no lines", has("\"[nil, [1], [2], [3], [4]]\""), all);
        check("statement_lines: a block's header is one group and each statement of its body another",
              has("\"[nil, [1], [2, 3], [2, 3], [4], [5]]\""), all);
        check("statement_lines: a program that does not parse gives an empty Array", has("\"[]\""), all);
    }

    // A program has the language and nothing of the machine: no files, directories, processes, sockets or
    // environment, as in the browser. mruby has gems for each, and a native build that takes them in hands them to
    // every program a stranger wrote (a DAW project's armed buffers run when the host plays).
    {
        const auto reach = stepped(etc,
            "found = []\n"
            "[:File, :FileTest, :IO, :Dir, :ENV, :Socket, :BasicSocket, :TCPSocket, :UDPSocket, :Process, :Signal].each { |c| found << c if Object.const_defined?(c) }\n"
            "[:open, :system, :exec, :spawn, :fork, :gets, :getc].each { |m| found << m if Object.new.respond_to?(m, true) }\n"
            "begin; `true`; found << :backticks; rescue NotImplementedError; end\n"   // mruby's own Kernel#` refuses
            "play 60\n"
            "raise found.inspect unless found.empty?\n", 1.0);
        std::string found;
        for (const auto& e : reach->errors) found += e;
        check("a program that looks for the machine still runs", reach->sent_one([](const osc::Message& m) {
            return m.address == "/s_new" && opt(m, "note") == 60;
        }));
        check("a program finds no file, directory, process, socket or environment to reach", found.empty(), found);
    }

    // Nor can a program read a file through its host. run_file read one (SonicPi::Native.read_file), and any file the
    // DAW could read: a project's armed buffers could have read the player's keys. run_file now says it is not
    // available, and the file it names does not run.
    {
        std::ofstream(own / "code.rb", std::ios::binary) << "play 72\n";
        const auto ran = stepped(etc,
            "raise 'SonicPi::Native.read_file is defined' if SonicPi::Native.respond_to?(:read_file)\n"
            "play 60\n"
            "run_file " + quoted(ownDir + "/code.rb") + "\n", 1.0);
        std::string errors;
        for (const auto& e : ran->errors) errors += e;
        check("SonicPi::Native has no read_file, and run_file says it is not available",
              errors.find("run_file is not available in this Sonic Pi") != std::string::npos, errors);
        check("the file run_file names does not run", ran->sent_one([](const osc::Message& m) {
            return m.address == "/s_new" && opt(m, "note") == 60;
        }) && !ran->sent_one([](const osc::Message& m) { return m.address == "/s_new" && opt(m, "note") == 72; }));
    }

    // A program can call what the runtime itself tells its host with (SonicPi::Native.host), with numbers of its
    // own. The host keeps the runtime's numbering of synthdefs, and kept it as a table as long as the largest
    // number said: one message naming synthdef two thousand million asked for tens of gigabytes and took the
    // process, a DAW, with it. Twenty million here is enough to see (half a gigabyte) without hurting the machine
    // that runs the check.
    {
#ifndef _WIN32
        auto peak = [] {
            struct rusage u {};
            getrusage(RUSAGE_SELF, &u);
#ifdef __APPLE__
            return double(u.ru_maxrss) / (1024.0 * 1024.0);    // bytes
#else
            return double(u.ru_maxrss) / 1024.0;               // kilobytes
#endif
        };
        const double before = peak();
        const auto numbered = stepped(etc,
            "SonicPi::Native.host('/sonic-pi/synthdef', 20_000_000, 'sonic-pi-beep')\n"
            "play 60\n", 1.0);
        const double grew = peak() - before;
        std::string errors;
        for (const auto& e : numbered->errors) errors += e;
        check("a program that numbers a synthdef twenty million reaches the host and raises nothing", errors.empty(), errors);
        check("the host does not grow by the size of a number a program gave it", grew < 100.0, std::to_string(int(grew)) + " MB more at its peak");
#else
        check("the host does not grow by the size of a number a program gave it (not measured on Windows)", true);
#endif
    }

    // Several at once, each started, run and stepped on a thread of its own: each plays its own note, and none
    // sends another's.
    {
        constexpr int kRuntimes = 4;
        std::vector<std::unique_ptr<Host>> hosts(kRuntimes);
        std::vector<std::thread> threads;
        for (int i = 0; i < kRuntimes; ++i)
            threads.emplace_back([&, i] {
                hosts[size_t(i)] = stepped(etc, "4.times { play " + std::to_string(60 + i) + "; sleep 0.05 }\nsample " +
                                                quoted(ownDir + "/kick.flac") + "\n", 1.0);
            });
        for (auto& th : threads) th.join();
        bool ownNotes = true, others = false;
        std::string detail;
        for (int i = 0; i < kRuntimes; ++i)
        {
            Host& h = *hosts[size_t(i)];
            ownNotes = ownNotes && timesOf(h, 60 + i).size() == 4;
            for (const auto& m : h.sent)
            {
                const double note = m.address == "/s_new" ? opt(m, "note") : -1;
                if (note >= 0 && note != 60 + i)
                {
                    others = true;
                    detail = "runtime " + std::to_string(i) + " sent note " + std::to_string(note);
                }
            }
        }
        check("four runtimes at once, each on its own thread, each play their own four notes", ownNotes);
        check("and none sends another's", !others, detail);
    }

    // ── Stepped mode: the caller moves time with advanceTo, and nothing waits on a clock ──
    {
        const auto near = [](double a, double b) { return std::abs(a - b) < 1e-6; };

        const auto beats = stepped(etc, "10.times { play 60; sleep 1 }\n", 12.0);
        const auto t60 = timesOf(*beats, 60);
        bool spaced = t60.size() == 10;
        for (size_t i = 1; spaced && i < t60.size(); ++i) spaced = near(t60[i] - t60[i - 1], 1.0);
        check("stepped: ten notes a second apart are sent with bundle times exactly 1 s apart", spaced, listed(t60));
        check("stepped: the first note's time is at or after the start time", !t60.empty() && t60[0] >= kSteppedFrom, listed(t60));

        const auto again = stepped(etc, "10.times { play 60; sleep 1 }\n", 12.0);
        check("stepped: the same code run twice sends byte-identical packets", !beats->raw.empty() && beats->raw == again->raw,
              std::to_string(beats->raw.size()) + " packets, then " + std::to_string(again->raw.size()));

        const auto fast = stepped(etc, "use_bpm 120\n4.times { play 62; sleep 1 }\n", 4.0);
        const auto t62 = timesOf(*fast, 62);
        bool halves = t62.size() == 4;
        for (size_t i = 1; halves && i < t62.size(); ++i) halves = near(t62[i] - t62[i - 1], 0.5);
        check("stepped: at 120 bpm a beat is 0.5 s", halves, listed(t62));

        // A game controller's message goes to the runtime as the engine said it, and the runtime names its cues
        // (RuntimeHost::gamepad; Sonic Pi's gamepad_cues.rb, the file the desktop app reads): the press wakes a sync
        // on the button's down, the release one on its up, and the devices one on the controllers there are.
        {
            auto pad = std::make_unique<Host>();
            pad->steppedFrom = kSteppedFrom;
            std::string why;
            if (pad->start(etc, &why)) {
                pad->runtime.run("puts sync(\"/gamepad:pad_1/button/south/down\")\nputs sync(\"/gamepad:pad_1/button/south/up\")\n"
                                 "puts sync(\"/gamepad/devices\")\n", 0, nullptr);
                const auto str = [](const char* text) { return osc::Value::str(text); };
                const auto num = [](int32_t n) { return osc::Value::int32(n); };
                int block = 1;
                const auto advance = [&] { for (int k = 0; k < 40; ++k, ++block) pad->runtime.advanceTo(kSteppedFrom + block * kBlockSeconds); };
                advance();
                pad->runtime.gamepad("/clockwork/gamepad/in/button", { str("pad_1"), str("south"), num(1), osc::Value::dbl(0.75), num(1) });
                advance();
                pad->runtime.gamepad("/clockwork/gamepad/in/button", { str("pad_1"), str("south"), num(0), osc::Value::dbl(0.25), num(-1) });
                advance();
                pad->runtime.gamepad("/clockwork/gamepad/devices", { num(1), str("pad_1"), num(1) });
                advance();
                pad->runtime.stop();
                std::string all;
                for (const auto& said : pad->said) all += said + " | ";
                const auto has = [&](const std::string& text) { return std::find(pad->said.begin(), pad->said.end(), text) != pad->said.end(); };
                check("a game controller's press, its release and the devices each wake the sync on the cue the runtime names",
                      has("[0.75]") && has("[0.25]") && has("[\"pad_1\"]"), all);
            } else {
                check("a runtime starts for the game controller check", false, why);
            }
        }
        // A host passes the engine's reports about a node to the runtime with the engine's times (RuntimeHost::nodeEvent),
        // and the runtime records them on the node. The program reads them back from the node play gave it, and puts
        // records a string as Ruby writes it, in quotes.
        {
            auto host = std::make_unique<Host>();
            host->steppedFrom = kSteppedFrom;
            std::string why;
            if (host->start(etc, &why)) {
                host->runtime.run("n = play 60, release: 0.2\nputs \"first #{n.engine_state}\"\nsleep 1\n"
                                  "puts \"then #{n.engine_state} #{(n.engine_ended_at - n.engine_started_at).round(3)}\"\n", 0, nullptr);
                int block = 1;
                const auto advance = [&] { for (int k = 0; k < 40; ++k, ++block) host->runtime.advanceTo(kSteppedFrom + block * kBlockSeconds); };
                advance();
                int64_t id = 0;
                {
                    std::lock_guard<std::mutex> lk(host->mutex);
                    for (const auto& m : host->sent)
                        if (m.address == "/s_new" && m.strArg(0) == "sonic-pi-beep") id = m.intArg(1);
                }
                host->runtime.nodeEvent(RuntimeHost::NodeReport::Go, int(id), kSteppedFrom + 0.5);
                host->runtime.nodeEvent(RuntimeHost::NodeReport::End, int(id), kSteppedFrom + 0.75);
                for (int i = 0; i < 4; ++i) advance();   // past the program's sleep
                host->runtime.stop();
                std::string all;
                for (const auto& line : host->said) all += line + " | ";
                const auto has = [&](const std::string& text) { return std::find(host->said.begin(), host->said.end(), text) != host->said.end(); };
                check("a node's reports from the engine reach the runtime with their times",
                      id != 0 && has("\"first pending\"") && has("\"then destroyed 0.25\""), all + "node " + std::to_string(id));
            } else {
                check("a runtime starts for the node report check", false, why);
            }
        }
        // Following the engine (Deps::engineReportsNodes), a with_fx is freed after the engine's report of its sound's
        // end, at a time counted from the time in the report. By then the program is over and the runtime has no
        // tick scheduled, so the report itself makes it look again (RuntimeHost::endsReported). Stepped, and live.
        for (const bool live : { false, true })
        {
            const std::string mode = live ? "live" : "stepped";
            auto host = std::make_unique<Host>();
            host->reports = true;
            host->live = live;
            host->steppedFrom = kSteppedFrom;
            host->clock = kSteppedFrom;
            std::string why;
            if (!host->start(etc, &why)) {
                check("a runtime starts for the check of following the engine, " + mode, false, why);
                continue;
            }
            // live, the runtime's thread takes a moment to act
            const auto within = [](const std::function<bool()>& done) {
                const auto giveUp = std::chrono::steady_clock::now() + std::chrono::seconds(10);
                while (!done() && std::chrono::steady_clock::now() < giveUp) std::this_thread::sleep_for(std::chrono::milliseconds(5));
                return done();
            };
            const auto moveTo = [&](double t) {
                if (live) { host->clock = t; host->runtime.timeMoved(t); }
                else host->runtime.advanceTo(t);
            };
            int64_t id = 0;
            const auto beep = [&] {
                std::lock_guard<std::mutex> lk(host->mutex);
                for (const auto& m : host->sent)
                    if (m.address == "/s_new" && m.strArg(0) == "sonic-pi-beep") id = m.intArg(1);
                return id != 0;
            };
            std::vector<double> frees;   // the time of each /n_free's bundle
            const auto freed = [&] {
                std::lock_guard<std::mutex> lk(host->mutex);
                frees.clear();
                for (const auto& [at, m] : host->timed)
                    if (m.address == "/n_free") frees.push_back(at);
                return frees.size();
            };
            host->runtime.run("with_fx :reverb, kill_delay: 0.5 do\n  play 60, release: 0.1\nend\n", 0, nullptr);
            moveTo(kSteppedFrom + 0.2);
            const bool played = within(beep);
            // three seconds on: long past the end the runtime would work out for the note itself (0.1 s)
            moveTo(kSteppedFrom + 3.0);
            std::this_thread::sleep_for(std::chrono::milliseconds(live ? 200 : 0));
            const size_t before = freed();
            const double ended = kSteppedFrom + 2.0;
            host->runtime.nodeEvent(RuntimeHost::NodeReport::End, int(id), ended);
            const bool after = within([&] { return freed() == 1; });
            host->runtime.stop();
            // the delay after the engine's end (0.25 s), the kill_delay and the default schedule-ahead
            const double want = ended + 0.25 + 0.5 + 0.05;
            check("following the engine, " + mode + ": a with_fx is not freed until the engine has reported its sound's end",
                  played && before == 0, played ? std::to_string(before) + " frees before the report" : "the note was never sent");
            check("following the engine, " + mode + ": the report frees the with_fx, with the runtime otherwise idle, at a time counted from the report's",
                  after && std::abs(frees[0] - want) < 1e-6,
                  after ? "freed " + std::to_string(frees[0] - ended) + " s after the engine's end, not " + std::to_string(want - ended)
                        : std::to_string(frees.size()) + " frees after the report");
        }
        // In native Sonic Pi, Node#ctl sends nothing when the node is destroyed. With Deps::engineReportsNodes set,
        // Scheduler#record_control sends no /n_set once the thread's time has reached Scheduler#sound_end for the
        // node: the End report's time + NODE_END_DELAY (0.25 s) + the schedule-ahead (0.05 s). The note is made for
        // 0.05 s after the run starts and the End report is 0.1 s after that, so sound_end is 0.45 s after the
        // start. The control at 0.2 s is sent and the control at 0.7 s is not.
        {
            auto host = std::make_unique<Host>();
            host->reports = true;
            host->steppedFrom = kSteppedFrom;
            std::string why;
            if (host->start(etc, &why)) {
                host->runtime.run("n = play 60, release: 0.1\nsleep 0.2\ncontrol n, note: 62\nsleep 0.5\ncontrol n, note: 64\n", 0, nullptr);
                int block = 1;
                const auto advanceTo = [&](double secs) { for (; block * kBlockSeconds < secs; ++block) host->runtime.advanceTo(kSteppedFrom + block * kBlockSeconds); };
                advanceTo(0.3);
                int64_t id = 0;
                double beepAt = 0.0;
                {
                    std::lock_guard<std::mutex> lk(host->mutex);
                    for (const auto& [at, m] : host->timed)
                        if (m.address == "/s_new" && m.strArg(0) == "sonic-pi-beep") { id = m.intArg(1); beepAt = at; }
                }
                host->runtime.nodeEvent(RuntimeHost::NodeReport::End, int(id), beepAt + 0.1);
                advanceTo(1.0);
                host->runtime.stop();
                std::vector<double> notes;
                {
                    std::lock_guard<std::mutex> lk(host->mutex);
                    for (const auto& m : host->sent) {
                        if (m.address != "/n_set" || m.intArg(0) != id) continue;
                        for (size_t i = 1; i + 1 < m.args.size(); i += 2)
                            if (m.args[i].type == osc::Value::String && m.args[i].s == "note") notes.push_back(m.args[i + 1].number());
                    }
                }
                check("following the engine: record_control sends no /n_set for a node once its sound_end has passed",
                      id != 0 && notes == std::vector<double>{ 62.0 }, "node " + std::to_string(id) + ", /n_set for notes " + listed(notes));
            } else {
                check("a runtime starts for the check of a control after a node's end", false, why);
            }
        }
        // In native Sonic Pi, Node#kill sends nothing when the node is destroyed, and kill logs "not killing sound N
        // (already killed)". With Deps::engineReportsNodes set, kill does the same once the thread's time has
        // reached Scheduler#sound_end for the node, which is 0.45 s after the run starts here. The kill is at 0.7 s.
        {
            auto host = std::make_unique<Host>();
            host->reports = true;
            host->steppedFrom = kSteppedFrom;
            std::string why;
            if (host->start(etc, &why)) {
                host->runtime.run("n = play 60, release: 0.1\nsleep 0.7\nkill n\n", 0, nullptr);
                int block = 1;
                const auto advanceTo = [&](double secs) { for (; block * kBlockSeconds < secs; ++block) host->runtime.advanceTo(kSteppedFrom + block * kBlockSeconds); };
                advanceTo(0.3);
                int64_t id = 0;
                double beepAt = 0.0;
                {
                    std::lock_guard<std::mutex> lk(host->mutex);
                    for (const auto& [at, m] : host->timed)
                        if (m.address == "/s_new" && m.strArg(0) == "sonic-pi-beep") { id = m.intArg(1); beepAt = at; }
                }
                host->runtime.nodeEvent(RuntimeHost::NodeReport::End, int(id), beepAt + 0.1);
                advanceTo(1.0);
                host->runtime.stop();
                size_t freed = 0;
                bool logged = false;
                {
                    std::lock_guard<std::mutex> lk(host->mutex);
                    for (const auto& m : host->sent) freed += m.address == "/n_free" && m.intArg(0) == id;
                    for (const auto& line : host->said) logged = logged || line.rfind("not killing sound ", 0) == 0;
                }
                check("following the engine: kill sends no /n_free for a node once its sound_end has passed, and logs that it is not killing it",
                      id != 0 && freed == 0 && logged, "node " + std::to_string(id) + ", " + std::to_string(freed) + " /n_free, logged: " + (logged ? "yes" : "no"));
            } else {
                check("a runtime starts for the check of a kill after a node's end", false, why);
            }
        }
        // nodeEvent(NodeReport::Refused, id, at) ends the sound with that id NODE_END_DELAY (0.25 s) after `at`, and
        // the runtime then frees the with_fx round it.
        {
            auto host = std::make_unique<Host>();
            host->reports = true;
            host->steppedFrom = kSteppedFrom;
            std::string why;
            if (host->start(etc, &why)) {
                host->runtime.run("with_fx :reverb, kill_delay: 0.5 do\n  play 60, release: 0.1\nend\n", 0, nullptr);
                int block = 1;
                const auto advance = [&] { for (int k = 0; k < 40; ++k, ++block) host->runtime.advanceTo(kSteppedFrom + block * kBlockSeconds); };
                advance();
                int64_t id = 0;
                size_t before = 0;
                {
                    std::lock_guard<std::mutex> lk(host->mutex);
                    for (const auto& m : host->sent) {
                        if (m.address == "/s_new" && m.strArg(0) == "sonic-pi-beep") id = m.intArg(1);
                        if (m.address == "/n_free") ++before;
                    }
                }
                const double refused = kSteppedFrom + 0.05;
                host->runtime.nodeEvent(RuntimeHost::NodeReport::Refused, int(id), refused);
                advance();
                host->runtime.stop();
                std::vector<double> frees;
                {
                    std::lock_guard<std::mutex> lk(host->mutex);
                    for (const auto& [at, m] : host->timed)
                        if (m.address == "/n_free") frees.push_back(at);
                }
                // the delay after the refusal (0.25 s), the kill_delay and the default schedule-ahead
                const double want = refused + 0.25 + 0.5 + 0.05;
                check("following the engine: NodeReport::Refused frees the with_fx round the refused synth, timed from the report's time",
                      id != 0 && before == 0 && !frees.empty() && std::abs(frees[0] - want) < 1e-6,
                      frees.empty() ? "no /n_free; node " + std::to_string(id) + ", " + std::to_string(before) + " /n_free before the report"
                                    : "freed " + std::to_string(frees[0] - refused) + " s after the refusal, not " + std::to_string(want - refused));
            } else {
                check("a runtime starts for the check of a refused node", false, why);
            }
        }
        // Regression test for a lost wake in live mode. timeMoved() loads m_wakeAt and then sets m_wakeSaid. If
        // arm() stores a later wake time between those two steps, m_wakeSaid stays true for a wake time that has
        // not been reached, and timeMoved() never wakes the thread for it. The test reproduces that state without
        // a race: it calls timeMoved() with a time ahead of Deps::now(), waits 300 ms for the runtime thread to
        // wake, find nothing due and block again, then moves Deps::now() past the wake time and calls timeMoved()
        // again. The loop must play its next note. It also checks overdue() before and after the clock moves.
        {
            Host live;
            live.live = true;
            live.clock = kSteppedFrom;
            std::string why;
            if (!live.start(etc, &why)) check("a live runtime starts", false, why);
            else
            {
                const auto notes = [&] {
                    std::lock_guard<std::mutex> lk(live.mutex);
                    return std::count_if(live.sent.begin(), live.sent.end(),
                                         [](const osc::Message& m) { return m.address == "/s_new" && opt(m, "note") == 60; });
                };
                const auto heard = [&](long n) {
                    const auto giveUp = std::chrono::steady_clock::now() + std::chrono::seconds(10);
                    while (notes() < n && std::chrono::steady_clock::now() < giveUp) std::this_thread::sleep_for(std::chrono::milliseconds(5));
                    return notes() >= n;
                };
                live.runtime.run("live_loop :wake do\n  play 60\n  sleep 1\nend\n", 0, nullptr);
                const bool first = heard(1);
                live.runtime.timeMoved(kSteppedFrom + 5.0);
                std::this_thread::sleep_for(std::chrono::milliseconds(300));
                const long before = notes();
                const double early = live.runtime.overdue();
                live.clock = kSteppedFrom + 5.0;
                const double late = live.runtime.overdue();
                live.runtime.timeMoved(kSteppedFrom + 5.0);
                const bool woke = heard(before + 1);
                live.runtime.stop();
                // The loop sleeps 1 beat (1 s), so its wake time is start + 1 s. With the clock at start + 5 s,
                // overdue() must return 4 s.
                check("live: overdue() is 0 before the wake time, and the clock minus the wake time after it",
                      early == 0.0 && std::abs(late - 4.0) < 1e-6, std::to_string(early) + " then " + std::to_string(late));
                check("live: timeMoved() wakes the runtime after an earlier timeMoved() call with a time ahead of the clock",
                      first && woke, first ? "no /s_new within 10 s of timeMoved()" : "the first /s_new was never sent");
            }
        }
        // The rate limit on Deps::ticked in live mode (RuntimeHost::tableMoved). Deps::ticked builds the whole process
        // table, so a loop that ticks every 10 ms must not make the host build it 100 times a second. The check sets
        // Deps::steady itself, so the result does not depend on the machine's speed:
        //   1. run() starts the loop: the first table change is passed on at once (1 call).
        //   2. With Deps::steady held at 0, the engine's clock moves 1 s in 100 steps of 10 ms, as a host's render
        //      calls move it, and the loop plays a note in each step. Every tick changes the table, and none of the
        //      changes is passed on (still 1 call).
        //   3. Deps::steady moves on by TABLE_SPACING and a posted command wakes the thread: the held change is
        //      passed on (2 calls). A second command with nothing changed since adds no call.
        {
            Host live;
            live.live = true;
            live.steadySet = true;
            live.clock = kSteppedFrom;
            std::string why;
            if (!live.start(etc, &why)) check("a live runtime starts for the table check", false, why);
            else
            {
                const auto notes = [&] {
                    std::lock_guard<std::mutex> lk(live.mutex);
                    return std::count_if(live.sent.begin(), live.sent.end(),
                                         [](const osc::Message& m) { return m.address == "/s_new" && opt(m, "note") == 60; });
                };
                const auto within10s = [](const std::function<bool()>& done) {
                    const auto giveUp = std::chrono::steady_clock::now() + std::chrono::seconds(10);
                    while (!done() && std::chrono::steady_clock::now() < giveUp) std::this_thread::sleep_for(std::chrono::milliseconds(2));
                    return done();
                };
                live.runtime.run("live_loop :fast do\n  play 60\n  sleep 0.01\nend\n", 0, nullptr);
                const bool started = within10s([&] { return live.tables.load() >= 1 && notes() >= 1; });
                bool played = started;
                for (int step = 1; step <= 100 && played; step++)
                {
                    live.clock = kSteppedFrom + step * 0.01;
                    live.runtime.timeMoved(kSteppedFrom + step * 0.01);
                    played = within10s([&] { return notes() >= 1 + step; });
                }
                const long held = live.tables.load();
                live.steady = RuntimeHost::TABLE_SPACING;
                live.runtime.post([] {});
                const bool passedOn = within10s([&] { return live.tables.load() >= 2; });
                live.runtime.post([] {});
                std::promise<void> ran;
                live.runtime.post([&ran] { ran.set_value(); });
                ran.get_future().wait();
                const long after = live.tables.load();
                live.runtime.stop();
                check("live: 100 ticks inside TABLE_SPACING call Deps::ticked once, for the first table change",
                      started && played && held == 1,
                      std::to_string(held) + " calls after " + std::to_string(notes()) + " notes");
                check("live: the held table change is passed on once TABLE_SPACING has ended, and only once",
                      passedOn && after == 2, std::to_string(after) + " calls");
            }
        }
        // A run waits for the engine's clock to settle (Deps::askSettled, clockSettled). The engine moves its clock
        // once, some blocks after it is anchored, and a run that takes its time before the move has every sound
        // after it off by the move. Nothing here waits on a clock: each step ends with a command the runtime's
        // thread answers, so the thread has carried out everything posted before it.
        {
            Host held;
            held.live = true;
            held.steadySet = true;
            held.asksSettled = true;
            held.clock = kSteppedFrom;
            std::string why;
            if (!held.start(etc, &why)) check("a live runtime starts for the settle check", false, why);
            else
            {
                const auto carriedOut = [&] {
                    std::promise<void> ran;
                    held.runtime.post([&ran] { ran.set_value(); });
                    ran.get_future().wait();
                };
                const auto timesOfNote = [&](int note) {
                    std::vector<double> at;
                    std::lock_guard<std::mutex> lk(held.mutex);
                    for (const auto& [time, m] : held.timed)
                        if (m.address == "/s_new" && opt(m, "note") == note) at.push_back(time);
                    return at;
                };
                std::vector<int> jobs;   // each run's job, in the order the runs were answered (the runtime's thread)
                const auto job = [&jobs](int id) { jobs.push_back(id); };

                held.runtime.run("play 60\n", 0, job);
                held.runtime.run("play 62\n", 0, job);
                carriedOut();
                check("settle: a run asks for the clock's settle once, and neither it nor a run behind it has started",
                      held.asks.load() == 1 && jobs.empty() && timesOfNote(60).empty() && timesOfNote(62).empty(),
                      std::to_string(held.asks.load()) + " asks, " + std::to_string(jobs.size()) + " runs answered");

                held.runtime.clockSettled(held.lastAsk.load() + 1);
                carriedOut();
                check("settle: an answer to another ask starts nothing", jobs.empty() && timesOfNote(60).empty());

                // the clock is half a second on by the time it settles: the runs count from there
                held.clock = kSteppedFrom + 0.5;
                held.runtime.clockSettled(held.lastAsk.load());
                carriedOut();
                const auto first = timesOfNote(60), second = timesOfNote(62);
                check("settle: the answer starts both runs in the order they came, from the clock's time at the answer",
                      jobs.size() == 2 && jobs[0] >= 0 && jobs[1] > jobs[0] && first.size() == 1 && second.size() == 1
                          && first[0] >= kSteppedFrom + 0.5 && second[0] >= kSteppedFrom + 0.5,
                      std::to_string(jobs.size()) + " runs answered; " + listed(first) + "| " + listed(second));

                // a run the host gives a time (its transport started then) is not held: what was due is sent at once
                const int asksBefore = held.asks.load();
                held.runtime.run("play 64\n", 0, job, kSteppedFrom + 0.5);
                carriedOut();
                check("settle: a run with a time of its own starts at once and asks nothing",
                      jobs.size() == 3 && timesOfNote(64).size() == 1 && held.asks.load() == asksBefore);

                // a Stop while a run waits: the run never starts, and is answered as one that did not
                held.runtime.run("play 65\n", 0, job);
                carriedOut();
                const int stoppedAsk = held.lastAsk.load();
                held.runtime.stopAll(nullptr);
                held.runtime.clockSettled(stoppedAsk);
                carriedOut();
                check("settle: a Stop drops a run that is waiting, answered -1, and the settle's answer starts nothing",
                      jobs.size() == 4 && jobs[3] == -1 && timesOfNote(65).empty() && held.asks.load() == asksBefore + 1);

                // no answer at all (an engine that renders nothing, or does not know the question): the run starts
                // once SETTLE_WAIT of Deps::steady has gone, and not before
                held.runtime.run("play 67\n", 0, job);
                carriedOut();
                held.steady = RuntimeHost::SETTLE_WAIT / 2;
                carriedOut();
                const bool waiting = jobs.size() == 4 && timesOfNote(67).empty();
                held.steady = RuntimeHost::SETTLE_WAIT;
                carriedOut();   // wakes the thread, which starts the run before it carries this out
                carriedOut();
                check("settle: with no answer the run starts once SETTLE_WAIT has gone, and not before",
                      waiting && jobs.size() == 5 && jobs[4] >= 0 && timesOfNote(67).size() == 1,
                      std::to_string(jobs.size()) + " runs answered");
// stepped, the clock is the count of what has been rendered, which no settle moves: nothing waits
Host offline;
offline.asksSettled = true;
offline.steppedFrom = kSteppedFrom;
if (!offline.start(etc, &why)) check("a stepped runtime starts for the settle check", false, why);
else
{
    int started = -2;
    offline.runtime.run("play 69\n", 0, [&started](int id) { started = id; });
    offline.runtime.advanceTo(kSteppedFrom);
    offline.runtime.stop();
    check("settle: stepped, a run starts at once and asks nothing", started >= 0 && offline.asks.load() == 0,
          "job " + std::to_string(started) + ", " + std::to_string(offline.asks.load()) + " asks");
}
                held.runtime.stop();
                std::string errors;
                for (const auto& e : held.errors) errors += e;
                check("settle: none of these runs raised an error", errors.empty(), errors);
            }
        }
        {
            const auto fast = stepped(etc, "live_loop :fast do\n  play 60\n  sleep 0.01\nend\n", 1.0);
            check("stepped: Deps::ticked is called after every tick, with no rate limit",
                  fast->tables.load() >= 100, std::to_string(fast->tables.load()) + " calls in 1 s of 10 ms ticks");
        }
        const auto cued = stepped(etc, "in_thread { sync :go; play 72 }\nplay 60\nsleep 2\ncue :go\n", 4.0);
        const auto first = timesOf(*cued, 60), synced = timesOf(*cued, 72);
        check("stepped: a thread waiting on sync plays at the time of the cue, 2 s after the first note",
              first.size() == 1 && synced.size() == 1 && near(synced[0] - first[0], 2.0), listed(first) + "| " + listed(synced));

        std::string all;
        for (const Host* h : { beats.get(), again.get(), fast.get(), cued.get() })
            for (const auto& e : h->errors) all += e;
        check("stepped: none of these runs raised an error", all.empty(), all);

        // A run stopped while its sounds wait on a synthdef, then a second run. The Stop drops the sounds it was
        // holding, and must still send what the runtime has down as made (the studio, the run's groups and mixer):
        // afterwards no message may name a node that no earlier message made.
        Host waits;
        waits.steppedFrom = kSteppedFrom;
        waits.defsReady = false;
        std::string why;
        if (!waits.start(etc, &why)) check("a stepped runtime starts", false, why);
        else
        {
            double at = kSteppedFrom;
            const auto on = [&](double seconds) { waits.runtime.advanceTo(at += seconds); };
            waits.runtime.run("play 60\n", 0, nullptr);
            on(0.1);
            waits.runtime.stopAll(nullptr);
            waits.runtime.silence(0.25, at);
            on(0.1);
            waits.defsReady = true;
            waits.runtime.synthdefLoaded("", true);
            on(0.1);
            waits.runtime.run("play 62\n", 0, nullptr);
            on(1.0);
            waits.runtime.stop();
            std::set<int> made{ 0 };   // the root group is the engine's own
            std::string unknown;
            std::vector<double> notes;
            for (const auto& m : waits.sent)
            {
                const auto id = [&](size_t i) { return i < m.args.size() ? int(m.args[i].number()) : -1; };
                std::vector<int> named;
                if (m.address == "/n_set") named = { id(0) };
                else if (m.address == "/n_order") for (size_t i = 1; i < m.args.size(); ++i) named.push_back(id(i));
                else if (m.address == "/n_free" || m.address == "/g_freeAll") for (size_t i = 0; i < m.args.size(); ++i) named.push_back(id(i));
                else if (m.address == "/g_new") named = { id(2) };
                else if (m.address == "/s_new") named = { id(3) };
                for (int n : named)
                    if (!made.count(n)) unknown += m.address + " " + std::to_string(n) + ", ";
                if (m.address == "/g_new") made.insert(id(0));
                if (m.address == "/s_new") { made.insert(id(1)); if (opt(m, "note") >= 0) notes.push_back(opt(m, "note")); }
            }
            check("stepped: after a Stop while a run's sounds wait on a load, no message names a node the engine was never sent", unknown.empty(), unknown);
            check("stepped: the stopped run's note is never sent, and the next run's is", notes == std::vector<double>{ 62.0 }, listed(notes));
        }
    }

    {
        // A sound held for a load that leaves after its time is said to be late, with what it waited on. One that
        // leaves after its time having waited on nothing (a run counted from a time already past, as a plugin's is
        // when its host's Play starts it) is not said to have waited on a load: every late sound once was.
        Host held;
        held.steppedFrom = kSteppedFrom;
        held.defsReady = false;
        std::string why;
        if (!held.start(etc, &why)) check("a stepped runtime starts", false, why);
        else
        {
            held.runtime.run("play 60\n", 0, nullptr);
            held.runtime.advanceTo(kSteppedFrom + 0.5);
            held.defsReady = true;
            held.runtime.synthdefLoaded("", true);
            held.runtime.advanceTo(kSteppedFrom + 0.6);
            held.runtime.stop();
            const bool said = !held.lates.empty() && std::all_of(held.lates.begin(), held.lates.end(), [](const std::string& w) { return w.rfind("synthdef ", 0) == 0; });
            check("stepped: a sound held for a synthdef and sent after its time is said to be late, with the synthdef it waited on", said, listed(held.lates));
        }
        // pump() sends a synth whose synthdef failed to load. scsynth then fails the /s_new and sends
        // /supersonic/node/refused with the node's id, and nodeEvent() passes that to the runtime.
        Host failed;
        failed.steppedFrom = kSteppedFrom;
        failed.defsReady = false;
        if (!failed.start(etc, &why)) check("a stepped runtime starts", false, why);
        else
        {
            failed.runtime.run("play 60\nsleep 0.1\nplay 62\n", 0, nullptr);
            failed.runtime.advanceTo(kSteppedFrom + 0.5);
            size_t before = 0;
            {
                std::lock_guard<std::mutex> lk(failed.mutex);
                for (const auto& m : failed.sent) before += m.address == "/s_new" && m.strArg(0) == "sonic-pi-beep";
            }
            failed.defsFailed = true;
            failed.runtime.synthdefLoaded("", false);
            failed.runtime.advanceTo(kSteppedFrom + 0.6);
            failed.runtime.stop();
            std::vector<double> notes;
            {
                std::lock_guard<std::mutex> lk(failed.mutex);
                for (const auto& m : failed.sent) if (m.address == "/s_new" && m.strArg(0) == "sonic-pi-beep") notes.push_back(opt(m, "note"));
            }
            check("stepped: synths whose synthdef failed to load are sent, in order, once the load has failed",
                  before == 0 && notes == std::vector<double>{ 60.0, 62.0 }, std::to_string(before) + " before; " + listed(notes));
        }
        // pump() sends a sample whose buffer failed to load. scsynth makes the sample player, which plays silence
        // for the sample's length and then ends, with /n_end as usual.
        Host noBuffer;
        noBuffer.steppedFrom = kSteppedFrom;
        noBuffer.bufsReady = false;
        if (!noBuffer.start(etc, &why)) check("a stepped runtime starts", false, why);
        else
        {
            const auto players = [&] {
                std::lock_guard<std::mutex> lk(noBuffer.mutex);
                size_t n = 0;
                for (const auto& m : noBuffer.sent) n += m.address == "/s_new" && m.strArg(0).find("_player") != std::string::npos;
                return n;
            };
            noBuffer.runtime.run("sample :loop_amen\n", 0, nullptr);
            noBuffer.runtime.advanceTo(kSteppedFrom + 0.5);
            const size_t before = players();
            noBuffer.bufsFailed = true;
            noBuffer.runtime.bufferLoaded(0, false);
            noBuffer.runtime.advanceTo(kSteppedFrom + 0.6);
            noBuffer.runtime.stop();
            check("stepped: a sample whose buffer failed to load is sent once the load has failed",
                  before == 0 && players() == 1, std::to_string(before) + " before, " + std::to_string(players()) + " after");
        }
        Host past;
        past.steppedFrom = kSteppedFrom;
        if (!past.start(etc, &why)) check("a stepped runtime starts", false, why);
        else
        {
            past.runtime.advanceTo(kSteppedFrom + 1.0);
            past.runtime.run("play 60\n", 0, nullptr, kSteppedFrom + 0.5);   // counted from half a second ago
            past.runtime.advanceTo(kSteppedFrom + 1.5);
            past.runtime.stop();
            bool sounded = false;
            for (const auto& m : past.sent) sounded = sounded || (m.address == "/s_new" && opt(m, "note") == 60.0);
            check("stepped: a run counted from a time already past plays, and no load is said to have held its sounds", sounded && past.lates.empty(), listed(past.lates));
        }
    }

    {
        // load_synthdefs on a folder with an unreadable subfolder. synthdefsIn() used to throw filesystem_error from
        // inside mruby, which terminated the process. It should load the readable synthdefs and skip the rest.
        const fs::path top = fs::path(web) / "build/runtime/check-unreadable";
        const fs::path locked = top / "locked";
        std::error_code ec;
        fs::permissions(locked, fs::perms::owner_all, ec);   // in case an earlier run crashed before restoring it
        fs::create_directories(top / "readable", ec);
        fs::create_directories(locked, ec);
        std::ofstream(top / "readable/kept.scsyndef") << "SCgf";
        std::ofstream(locked / "hidden.scsyndef") << "SCgf";
        fs::permissions(locked, fs::perms::none, ec);
        std::error_code opened;
        fs::directory_iterator probe(locked, opened);
        if (!opened)
            std::printf("skip  load_synthdefs with an unreadable subfolder: this user can open a folder with no permissions (root?)\n");
        else
        {
            auto host = stepped(etc, "load_synthdefs " + quoted(top.generic_string()) + "\n", 0.1);
            const std::string kept = (top / "readable/kept.scsyndef").generic_string();
            bool loaded = false;
            for (const auto& s : host->said) loaded = loaded || s.find(kept) != std::string::npos;
            check("load_synthdefs with an unreadable subfolder loads the readable synthdefs without errors", loaded && host->errors.empty(),
                  "errors: " + listed(host->errors));
        }
        fs::permissions(locked, fs::perms::owner_all, ec);
    }

    {
        // load_synthdef names a synthdef after its file, whichever separator the path uses. It took the name from
        // after the last "/", so a Windows path, which has none, made the whole path the name. Then with external
        // synths off, `synth :whoosh` said only "Unknown synth" and not that it was loaded and needed turning on
        // (the plugin's offline test a_loaded_synthdef_with_external_synths_off_says_what_to_turn_on, on Windows).
        auto host = stepped(etc, "load_synthdef " + std::string(R"("C:\\Users\\player\\synths\\whoosh.scsyndef")") + "\nsynth :whoosh\n", 0.5);
        bool named = false;
        for (const auto& e : host->errors) named = named || e.find("Enable external synths") != std::string::npos;
        check("load_synthdef with a Windows path names the synthdef after its file", named, "errors: " + listed(host->errors));
    }

    {
        // setTimeWarp() takes the Global Time Warp slider's range, -250..999 ms (app/web/app/src/index.html,
        // lk-warp-slider). A negative warp runs the threads that far ahead of the clock (Scheduler#lead), and the
        // page's text field used to pass any number through. A thread runs until its start plus its time passes the
        // lead, and at a lead of 1e297 s a double's step is so large that 0.5 s sleeps would take ~1e281 iterations
        // to get there: the runtime thread looped for ever (fuzz_host found it with -1.9e289 ms).
        // A negative warp starts a run `lead` later and runs its threads that far ahead, so its notes land where an
        // unwarped run's do: what -1e300 ms must show is that it ends. A positive warp moves the notes, so the clamp
        // shows there: +1e300 ms plays where +999 ms does, and +999 ms is 0.999 s later than 0 ms.
        const auto warpedTimes = [&](double ms) {
            auto host = std::make_unique<Host>();
            host->steppedFrom = kSteppedFrom;
            std::string why;
            if (!host->start(etc, &why)) { check("a stepped runtime starts", false, why); return std::vector<double>{}; }
            host->runtime.setTimeWarp(ms);
            host->runtime.run("live_loop :w do\n  play 60\n  sleep 0.5\nend\n", 0, nullptr);
            // advanceTo waits for the runtime thread, so it is called from a thread of its own, and waited for at
            // most 10 s
            auto moved = std::async(std::launch::async, [&] { host->runtime.advanceTo(kSteppedFrom + 2.0); });
            if (moved.wait_for(std::chrono::seconds(10)) != std::future_status::ready)
            {
                check("setTimeWarp(" + std::to_string(ms) + ") ends: a live loop's time still moves on", false);
                // the runtime thread is stuck in the loop and can't be joined, so exit here
                std::printf("%d of %d checks failed\n", failures, checks);
                std::fflush(stdout);
                std::_Exit(1);
            }
            host->runtime.stop();
            return timesOf(*host, 60.0);
        };
        check("setTimeWarp(-1e300) ends: a live loop's time still moves on", !warpedTimes(-1e300).empty());
        const auto huge = warpedTimes(1e300), slider = warpedTimes(999.0), plain = warpedTimes(0.0);
        check("setTimeWarp(1e300) plays every note where setTimeWarp(999) does", !huge.empty() && huge == slider,
              listed(huge) + "vs " + listed(slider));
        bool later = !slider.empty() && slider.size() == plain.size();
        for (size_t k = 0; later && k < slider.size(); ++k) later = std::fabs(slider[k] - plain[k] - 0.999) < 1e-6;
        check("setTimeWarp(999) plays every note 0.999 s after setTimeWarp(0) does", later, listed(slider) + "vs " + listed(plain));
    }

    {
        // groupUnder() with cycles: 5 under itself, and 6 under 7 then 7 under 6. The plugin takes group ids and parents
        // from the armed buffers in a saved project, so any values can arrive. Scheduler#group_under must refuse a
        // cycle, or Scheduler#within? loops forever in stop_group and in the process table.
        Host nested;
        nested.steppedFrom = kSteppedFrom;
        std::string why;
        if (!nested.start(etc, &why)) check("a stepped runtime starts", false, why);
        else
        {
            nested.runtime.groupUnder(5, 5);
            nested.runtime.groupUnder(6, 7);
            nested.runtime.groupUnder(7, 6);   // refused: 6 is already under 7
            nested.runtime.run("live_loop :a do\n  play 60\n  sleep 0.5\nend\n", 5, nullptr);
            nested.runtime.run("live_loop :b do\n  play 62\n  sleep 0.5\nend\n", 6, nullptr);
            nested.runtime.advanceTo(kSteppedFrom + 1.0);
            nested.runtime.stopGroup(9, 0.0);
            std::promise<void> answered;
            nested.runtime.post([&] {
                nested.runtime.processTable();
                answered.set_value();
            });
            const bool ends = answered.get_future().wait_for(std::chrono::seconds(10)) == std::future_status::ready;
            check("groupUnder() refuses cycles: stopGroup() and processTable() still return", ends);
            if (!ends)
            {
                // the runtime thread is stuck in the loop and can't be joined, so exit here
                std::printf("%d of %d checks failed\n", failures, checks);
                std::fflush(stdout);
                std::_Exit(1);
            }
            // 6 is under 7, so stopGroup(7) stops 6. 5 has no parent, so it plays until stopGroup(5).
            const auto heard = [&](double note) { return timesOf(nested, note).size(); };
            nested.runtime.stopGroup(7, 0.0);
            nested.runtime.advanceTo(kSteppedFrom + 2.0);
            const size_t a = heard(60), b = heard(62);
            nested.runtime.advanceTo(kSteppedFrom + 3.0);
            check("stopGroup(7) stops group 6 under it and leaves group 5 playing", heard(62) == b && heard(60) > a,
                  std::to_string(heard(62) - b) + " of 62 and " + std::to_string(heard(60) - a) + " of 60 after 7 stopped");
            nested.runtime.stopGroup(5, 0.0);
            nested.runtime.advanceTo(kSteppedFrom + 4.0);
            const size_t stoppedAt = heard(60);
            nested.runtime.advanceTo(kSteppedFrom + 5.0);
            check("stopGroup(5) stops group 5", heard(60) == stoppedAt, std::to_string(heard(60) - stoppedAt) + " of 60 after 5 stopped");
            nested.runtime.stop();
        }
    }

    // ── A sound the runtime does not make ──
    // A module whose memory has gone wrong (a memory bug in mruby) can put anything in its outbox. A /b_write there,
    // on its own, would have the engine's front write a buffer to any file the DAW can write. RuntimeHost must send
    // none of it and handle it as it handles a trap: Deps::stopped once, the old runtime's runs ended, and a new
    // runtime that runs the next program.
    {
        Host host;
        host.steppedFrom = kSteppedFrom;
        std::string why;
        if (!host.start(etc, &why)) check("a runtime starts for the check of a sound it did not make", false, why);
        else
        {
            host.runtime.run("live_loop :a do\n  play 60\n  sleep 0.1\nend\n", 0, nullptr);
            host.runtime.advanceTo(kSteppedFrom + 0.35);
            const size_t before = timesOf(host, 60).size();
            host.runtime.sendFramesForTest(soundFrame(oscMessage("/b_write", ",is")));
            host.runtime.advanceTo(kSteppedFrom + 0.7);
            check("a /b_write in the runtime's outbox is not sent",
                  !host.sent_one([](const osc::Message& m) { return m.address == "/b_write"; }));
            std::pair<std::string, bool> stop{ "Deps::stopped was not called", false };
            {
                std::lock_guard<std::mutex> lk(host.mutex);
                if (!host.stops.empty()) stop = host.stops.front();
            }
            check("Deps::stopped is called once, saying the runtime sent something other than a sound it makes",
                  host.stops.size() == 1 && stop.first.find(REFUSED) != std::string::npos, stop.first);
            check("the live loop that was running before sends no more notes", before >= 3 && timesOf(host, 60).size() == before,
                  std::to_string(before) + " notes before, " + std::to_string(timesOf(host, 60).size()) + " after");
            host.runtime.run("play 62\n", 0, nullptr);
            host.runtime.advanceTo(kSteppedFrom + 0.9);
            check("Deps::stopped reports a new runtime (again is true), and it runs the next program",
                  stop.second && timesOf(host, 62).size() == 1, "notes: " + std::to_string(timesOf(host, 62).size()));
            host.runtime.stop();
        }
    }

    // ── Host module: call depth, memory limit and traps ──
    check("sp_fenced() returns 1: this build runs the runtime in the host module", sp_fenced() == 1);
    if (sp_fenced())
    {
        const auto outputHas = [](Host& h, const std::string& part) {
            std::lock_guard<std::mutex> lk(h.mutex);
            return std::any_of(h.said.begin(), h.said.end(), [&](const std::string& s) { return s.find(part) != std::string::npos; });
        };
        const auto errorsOf = [](Host& h) {
            std::lock_guard<std::mutex> lk(h.mutex);
            return listed(h.errors);
        };
        // Deep nesting: mruby must raise SystemStackError (or SyntaxError from eval) before the module reaches
        // SP_MODULE_CALL_DEPTH and traps, so the program can rescue the error and the run continues. The runtime's
        // thread (sp_thread.h) has the stack that depth needs.
        const struct { const char* what; const char* code; const char* expect; } deep[] = {
            { "unbounded recursion through a block",
              "f = lambda { |n| [1].each { f.call(n + 1) } }\nbegin\n  f.call(0)\nrescue SystemStackError\n  puts 'too deep'\nend\nplay 60\n", "too deep" },
            { "inspect on an array nested 3,000 deep",
              "a = []\n3000.times { a = [a] }\nbegin\n  a.inspect\nrescue SystemStackError\n  puts 'too deep'\nend\nplay 60\n", "too deep" },
            { "eval of 3,000 nested brackets",
              "begin\n  eval('[' * 3000 + ']' * 3000)\nrescue SyntaxError => e\n  puts e.message\nend\nplay 60\n", "nesting too deep" },
        };
        for (const auto& d : deep)
        {
            auto host = stepped(etc, d.code, 0.2);
            check(std::string(d.what) + " raises an error the program rescues, and the run continues without a trap",
                  outputHas(*host, d.expect) && timesOf(*host, 60).size() == 1 && host->stops.empty(),
                  "errors: " + errorsOf(*host) + "; notes: " + std::to_string(timesOf(*host, 60).size()) + "; stopped " + std::to_string(host->stops.size()) + " times");
        }

        // With Deps::memoryLimit set to 64 MB, a program that keeps allocating gets NoMemoryError, memory() stays
        // at or below the limit, and the runtime runs the next program without trapping.
        {
            Host host;
            host.steppedFrom = kSteppedFrom;
            host.memoryLimit = 64ull << 20;
            std::string why;
            if (!host.start(etc, &why)) check("a runtime with a memory limit starts", false, why);
            else
            {
                host.runtime.run("a = []\n100_000.times { a << ('x' * 500_000) }\nplay 60\n", 0, nullptr);
                host.runtime.advanceTo(kSteppedFrom + 0.2);
                const uint64_t used = host.runtime.memory();
                check("with a 64 MB memory limit, a program that tries to allocate 50 GB gets NoMemoryError",
                      errorsOf(host).find("NoMemoryError") != std::string::npos && timesOf(host, 60).empty(), "errors: " + errorsOf(host));
                check("memory() is then above 0 and at most Deps::memoryLimit", used > 0 && used <= host.memoryLimit,
                      std::to_string(used >> 20) + " MB used, limit " + std::to_string(host.memoryLimit >> 20) + " MB");
                host.runtime.run("play 62\n", 0, nullptr);
                host.runtime.advanceTo(kSteppedFrom + 0.4);
                check("after NoMemoryError the next program runs, and the module has not trapped",
                      timesOf(host, 62).size() == 1 && host.stops.empty(),
                      "errors: " + errorsOf(host) + "; stopped " + std::to_string(host.stops.size()) + " times");
                host.runtime.stop();
            }
        }

        // mruby refuses a String of 1,048,576 bytes or more (MRB_STR_LENGTH_MAX in its string.c) with ArgumentError.
        // sp_host.c makes the String of a program's text, so a program that long must get that error as the run's
        // error. Raised outside a protected call, the error aborts the module, which traps.
        {
            Host host;
            host.steppedFrom = kSteppedFrom;
            std::string why;
            if (!host.start(etc, &why)) check("a runtime starts for the check of a 1,048,576-byte program", false, why);
            else
            {
                const std::string tail = "\nplay 60\n";
                host.runtime.run("#" + std::string((size_t{ 1 } << 20) - 1 - tail.size(), 'x') + tail, 0, nullptr);
                host.runtime.advanceTo(kSteppedFrom + 0.2);
                check("a program of 1,048,576 bytes gets ArgumentError (string too long), and plays nothing",
                      errorsOf(host).find("ArgumentError") != std::string::npos && errorsOf(host).find("string too long") != std::string::npos
                          && timesOf(host, 60).empty(),
                      "errors: " + errorsOf(host) + "; stopped " + std::to_string(host.stops.size()) + " times");
                host.runtime.run("play 62\n", 0, nullptr);
                host.runtime.advanceTo(kSteppedFrom + 0.4);
                check("after that error the next program runs, and the module has not trapped",
                      timesOf(host, 62).size() == 1 && host.stops.empty(),
                      "errors: " + errorsOf(host) + "; stopped " + std::to_string(host.stops.size()) + " times");
                host.runtime.stop();
            }
        }

        // breakForTest() makes the module read outside its memory and trap, as a memory bug in mruby could.
        // RuntimeHost must call Deps::stopped once with the trap's reason, end the old runtime's runs, boot a new
        // runtime, and run the next program in it.
        {
            Host host;
            host.steppedFrom = kSteppedFrom;
            std::string why;
            if (!host.start(etc, &why)) check("a runtime starts for the trap check", false, why);
            else
            {
                host.runtime.run("live_loop :a do\n  play 60\n  sleep 0.1\nend\n", 0, nullptr);
                host.runtime.advanceTo(kSteppedFrom + 0.35);
                const size_t before = timesOf(host, 60).size();
                host.runtime.breakForTest();
                host.runtime.advanceTo(kSteppedFrom + 0.7);
                std::pair<std::string, bool> stop{ "Deps::stopped was not called", false };
                {
                    std::lock_guard<std::mutex> lk(host.mutex);
                    if (!host.stops.empty()) stop = host.stops.front();
                }
                check("after breakForTest(), Deps::stopped is called once with an out-of-bounds trap as the reason",
                      host.stops.size() == 1 && stop.first.find("Out-of-bounds") != std::string::npos, stop.first);
                check("the live loop that was running before the trap sends no more notes",
                      before >= 3 && timesOf(host, 60).size() == before,
                      std::to_string(before) + " notes before, " + std::to_string(timesOf(host, 60).size()) + " after");
                host.runtime.run("play 62\n", 0, nullptr);
                host.runtime.advanceTo(kSteppedFrom + 0.9);
                check("Deps::stopped reports a new runtime (again is true), and it runs the next program",
                      stop.second && timesOf(host, 62).size() == 1,
                      "errors: " + errorsOf(host) + "; notes: " + std::to_string(timesOf(host, 62).size()));
                host.runtime.stop();
            }
        }
    }

    check("no runtime in this check was stopped for a sound it did not make, but the one that was made to send one",
          refusedStops.load() == 1, std::to_string(refusedStops.load()) + " stopped");

    // The module hands its host a path as an offset in its memory, and sp_module.c's text() turns offset 0 into a null
    // pointer. Only a module whose memory has gone wrong passes one. The host must answer as it does for a path it
    // cannot read, not make a string of it. This comes last: before the host checked for it, a null path crashed the
    // check.
    {
        RuntimeHost r;
        int64_t facts[3] = {};
        check("a null path is no sound file, no folder and no path to the host",
              sp_host_describe_sample(&r, nullptr, facts) == 0 && sp_host_list_sound_files(&r, nullptr, 1) == -1 &&
                  sp_host_list_synthdefs(&r, nullptr) == -1 && sp_host_expand_path(&r, nullptr) == -1 &&
                  sp_host_sample_onsets(&r, nullptr) == -1);
    }

    std::printf("%d of %d checks failed\n", failures, checks);
    return failures ? 1 : 0;
}
