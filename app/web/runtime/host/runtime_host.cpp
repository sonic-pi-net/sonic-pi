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

#include "runtime_host.h"
#include <chrono>
#include <cstdio>

#include <charconv>
#include <algorithm>
#include <cstdlib>
#include <cstring>
#include <iterator>
#include <map>
#include <regex>
#include <set>
#include <string_view>

#include "files.h"

#include "sp_host.h"   // the runtime's C API: each function acts on the calling thread's runtime
#include "sp_thread.h"

namespace SonicPi
{

namespace
{

constexpr double HOLD_SECS = 1.0;     // a gap this long is a hold, not jitter
constexpr int STEPPED_GC_STEPS = 4;   // stepped mode: steps of collection after each tick, a fixed number so a render is the same every time

// The five random tables, each the bytes of its wav file, named by the
// source a program asks for (rand.rb's Tables).
const struct { const char* source; const char* file; } TABLES[] = {
    { "white", "rand-stream.wav" },
    { "pink", "rand-stream-pink.wav" },
    { "light_pink", "rand-stream-light-pink.wav" },
    { "dark_pink", "rand-stream-dark-pink.wav" },
    { "perlin", "rand-stream-perlin.wav" },
};

uint32_t le32(const uint8_t* p) { return uint32_t(p[0]) | (uint32_t(p[1]) << 8) | (uint32_t(p[2]) << 16) | (uint32_t(p[3]) << 24); }
int32_t be32(const uint8_t* p) { return int32_t((uint32_t(p[0]) << 24) | (uint32_t(p[1]) << 16) | (uint32_t(p[2]) << 8) | uint32_t(p[3])); }


// A cue's values, each tagged with its kind for adapter.rb's host_values:
// i an integer, f a float, b a boolean, s a string; a unit separator between.
std::string cueValues(const std::vector<osc::Value>& args)
{
    std::string out;
    for (size_t k = 0; k < args.size(); k++)
    {
        if (k) out += '\x1f';
        const auto& v = args[k];
        switch (v.type)
        {
        case osc::Value::Int32:
        case osc::Value::Int64:
            out += "i" + std::to_string(v.i);
            break;
        case osc::Value::Float:
        case osc::Value::Double:
        {
            // std::to_chars, not snprintf: it never uses the locale, so a German host's process still writes 0.25
            // here, which adapter.rb's to_f reads (it would read "0,25" as 0)
            char buf[64];
            const auto written = std::to_chars(buf, buf + sizeof buf, v.d, std::chars_format::general, 17);
            out += 'f';
            out.append(buf, written.ptr);
            break;
        }
        case osc::Value::True:
            out += "b1";
            break;
        case osc::Value::False:
            out += "b0";
            break;
        default:
            out += "s" + (v.type == osc::Value::String ? v.s : v.inspect());
        }
    }
    return out;
}

// The addresses of the messages the runtime sends the engine: sp_host.c's native_s_new and the functions after it.
const std::string_view SOUND_ADDRESSES[] = { "/s_new", "/n_set", "/n_free", "/g_freeAll", "/n_run", "/g_new", "/n_order" };

// The OSC string at offset `at` of the `size` bytes at `p`, with `at` moved past its NULs. Nothing if it has no NUL
// before `size`, or if its NULs run past it.
std::optional<std::string_view> readOscString(const uint8_t* p, size_t size, size_t& at)
{
    if (at >= size) return std::nullopt;
    const auto* nul = static_cast<const uint8_t*>(std::memchr(p + at, 0, size - at));
    if (!nul) return std::nullopt;
    const size_t len = size_t(nul - (p + at));
    const size_t next = at + (len / 4 + 1) * 4;
    if (next > size) return std::nullopt;
    const std::string_view s(reinterpret_cast<const char*>(p + at), len);
    at = next;
    return s;
}

// What replaceStopped() says when readOutbox() refused the runtime's outbox (Deps::stopped and the log).
constexpr const char* REFUSED_SOUND = "it sent something other than a sound it makes";

// Native.expand_path: expand ~ to files::home(), use "/" as the separator, and drop any trailing slash.
std::string expandUserPath(std::string p)
{
    p = files::runtimePath(files::withHome(p));
    while (p.size() > 1 && p.back() == '/') p.pop_back();
    return p;
}

// What a program wrote between quotes, as Ruby reads it, when it can be a path: a doubled backslash is one backslash
// and a quote after a backslash is the quote. Between single quotes any other backslash is itself. Between double
// quotes any other escape (a newline's, a tab's) makes a character that paths are not written with: nullopt.
std::optional<std::string> literalText(const std::string& written, bool doubleQuoted)
{
    std::string text;
    for (size_t i = 0; i < written.size(); i++)
    {
        const char c = written[i];
        if (c != '\\' || i + 1 == written.size()) { text += c; continue; }
        const char next = written[++i];
        if (next == '\\' || next == (doubleQuoted ? '"' : '\'')) text += next;
        else if (doubleQuoted) return std::nullopt;
        else { text += c; text += next; }
    }
    return text;
}

} // namespace

std::optional<SoundRecord> readSoundRecord(const uint8_t* p, uint32_t size)
{
    if (size < 36) return std::nullopt;
    SoundRecord r;
    r.def = be32(p + 24);
    r.buf = be32(p + 28);
    const uint32_t bsize = uint32_t(be32(p + 32));
    // against what follows the parts, in 64 bits: `36 + bsize` in 32 would wrap past the check for a size near 2^32
    if (uint64_t(bsize) <= uint64_t(size) - 36) r.bundle.assign(p + 36, p + 36 + bsize);
    return r;
}

bool isRuntimeSound(const uint8_t* p, size_t size)
{
    // "#bundle" with its NUL, the time tag, and the size of the one element, which must be all the rest
    if (size < 20 || std::memcmp(p, "#bundle", 8) != 0) return false;
    const size_t n = uint32_t(be32(p + 16));
    if (n != size - 20) return false;
    const uint8_t* m = p + 20;
    size_t at = 0;
    const auto address = readOscString(m, n, at);
    if (!address || std::find(std::begin(SOUND_ADDRESSES), std::end(SOUND_ADDRESSES), *address) == std::end(SOUND_ADDRESSES))
        return false;
    const auto tags = readOscString(m, n, at);
    if (!tags || tags->empty() || tags->front() != ',') return false;
    for (const char t : tags->substr(1))
    {
        if (t == 'i' || t == 'f')
        {
            if (n - at < 4) return false;
            at += 4;
        }
        else if (t != 's' || !readOscString(m, n, at)) return false;
    }
    return at == n;
}

bool RuntimeHost::describeSample(const std::string& path, SoundFacts& facts)
{
    return m_deps.describeSample && m_deps.describeSample(path, facts);
}

// Caches each file's onsets in m_onsets until this RuntimeHost is destroyed. Returns nullptr if Deps::sampleOnsets is
// unset or returns nullopt.
const std::vector<double>* RuntimeHost::sampleOnsets(const std::string& path)
{
    auto it = m_onsets.find(path);
    if (it == m_onsets.end())
    {
        auto found = m_deps.sampleOnsets ? m_deps.sampleOnsets(path) : std::nullopt;
        if (!found) return nullptr;
        it = m_onsets.emplace(path, std::move(*found)).first;
    }
    return &it->second;
}

// ── File access for SonicPi::Native (sp_host.h) ─────────────────────────────
// The runtime calls these on the runtime thread, from inside a call into the runtime. hostDescribeSample() writes
// to `facts`. The others store their result (paths, text or onsets) in m_hostResult and return its size in bytes, or
// -1 on failure; the runtime then calls hostTake() to copy it.

bool RuntimeHost::hostDescribeSample(const char* path, int64_t facts[3])
{
    SoundFacts found;
    if (!describeSample(path, found)) return false;
    facts[0] = found.frames;
    facts[1] = found.channels;
    facts[2] = found.sampleRate;
    return true;
}

// Stores the paths in `found` in m_hostResult, each followed by a NUL. Returns the size in bytes.
int32_t RuntimeHost::storePathList(const std::vector<std::string>& found)
{
    m_hostResult.clear();
    for (const auto& f : found) m_hostResult.append(f).push_back('\0');
    return int32_t(m_hostResult.size());
}

int32_t RuntimeHost::hostListSoundFiles(const char* dir, bool recursive)
{
    if (!files::isDirectory(dir)) return -1;
    return storePathList(files::soundFilesIn(dir, recursive));
}

int32_t RuntimeHost::hostListSynthdefs(const char* dir)
{
    if (!files::isDirectory(dir)) return -1;
    return storePathList(files::synthdefsIn(dir));
}

// Stores expandUserPath(path) in m_hostResult and returns its size.
int32_t RuntimeHost::hostExpandPath(const char* path)
{
    m_hostResult = expandUserPath(path);
    return int32_t(m_hostResult.size());
}

int32_t RuntimeHost::hostSampleOnsets(const char* path)
{
    const std::vector<double>* found = sampleOnsets(path);
    if (!found) return -1;
    m_hostResult.assign(reinterpret_cast<const char*>(found->data()), found->size() * sizeof(double));
    return int32_t(m_hostResult.size());
}

void RuntimeHost::hostTake(void* into, int32_t size)
{
    if (size > 0) std::memcpy(into, m_hostResult.data(), std::min(size_t(size), m_hostResult.size()));
}

} // namespace SonicPi

// The sp_host_* functions declared in sp_host.h. `host` is the RuntimeHost that boot() passed to sp_set_user().
// callHost() returns `fallback` if `host` or `given` (the call's path, or where its result goes) is null, or if fn
// throws, so no C++ exception propagates into the C caller and no string is made from a null path. sp_module.c passes
// a null path for a module that gave offset 0, which only a module whose memory has gone wrong does.
using SonicPi::RuntimeHost;
template <typename Fn>
static int32_t callHost(void* host, const void* given, int32_t fallback, Fn fn) noexcept
{
    try { return host && given ? fn(*static_cast<RuntimeHost*>(host)) : fallback; } catch (...) { return fallback; }
}
extern "C" {
int sp_host_has_files(void* host) { return host ? 1 : 0; }
int sp_host_describe_sample(void* host, const char* path, int64_t facts[3]) { return callHost(host, path, 0, [&](RuntimeHost& r) { return r.hostDescribeSample(path, facts) ? 1 : 0; }); }
int32_t sp_host_list_sound_files(void* host, const char* dir, int recursive) { return callHost(host, dir, -1, [&](RuntimeHost& r) { return r.hostListSoundFiles(dir, recursive != 0); }); }
int32_t sp_host_list_synthdefs(void* host, const char* dir) { return callHost(host, dir, -1, [&](RuntimeHost& r) { return r.hostListSynthdefs(dir); }); }
int32_t sp_host_expand_path(void* host, const char* path) { return callHost(host, path, -1, [&](RuntimeHost& r) { return r.hostExpandPath(path); }); }
int32_t sp_host_sample_onsets(void* host, const char* path) { return callHost(host, path, -1, [&](RuntimeHost& r) { return r.hostSampleOnsets(path); }); }
void sp_host_take(void* host, void* into, int32_t size) { callHost(host, into, 0, [&](RuntimeHost& r) { r.hostTake(into, size); return 0; }); }
}

namespace SonicPi
{

// ── Lifecycle ───────────────────────────────────────────────────────────────

RuntimeHost::RuntimeHost() = default;

RuntimeHost::~RuntimeHost()
{
    stop();
}

// The current time, NTP seconds: the engine's clock, or in stepped mode the time last advanced to.
double RuntimeHost::now() const
{
    return m_deps.stepped ? m_steppedNow : m_deps.now();
}

bool RuntimeHost::start(const Paths& paths, Deps deps, std::string* err)
{
    m_deps = std::move(deps);
    if (m_deps.stepped && m_deps.now) m_steppedNow = m_deps.now();
    m_samplesDir = files::runtimePath(paths.samples);
    while (!m_samplesDir.empty() && m_samplesDir.back() == '/') m_samplesDir.pop_back();
    m_paths = paths;
    std::promise<std::string> booted;
    auto result = booted.get_future();
    auto* body = new std::function<void()>([this, &booted] { threadMain(&booted); });
    m_thread = sp_thread_start([](void* p) {
        const std::unique_ptr<std::function<void()>> run(static_cast<std::function<void()>*>(p));
        (*run)();
    }, body);
    if (!m_thread)
    {
        delete body;
        if (err) *err = "no thread for the language runtime";
        return false;
    }
    const std::string why = result.get();
    if (why.empty()) return true;
    if (err) *err = why;
    sp_thread_join(m_thread);
    m_thread = nullptr;
    return false;
}

// On the runtime's thread: its interpreter, the runtime in it, what the runtime needs to know of the files, and the
// live session.
bool RuntimeHost::boot(const Paths& paths, std::string* err)
{
    m_host = sp_open();
    if (!m_host)
    {
        if (err) *err = "the language runtime did not boot (mruby)";
        return false;
    }
    sp_set_user(this);
    if (m_deps.memoryLimit) sp_limit_memory(m_deps.memoryLimit);
    sp_gc_when_idle();
    m_version = sp_version();
    for (const auto& t : TABLES)
    {
        const auto bytes = files::readFile(paths.buffers + "/" + t.file);
        if (bytes.empty())
        {
            if (err) *err = std::string("random table missing: ") + paths.buffers + "/" + t.file;
            return false;
        }
        if (sp_install_table(t.source, bytes.data(), int(bytes.size())) != 0)
        {
            if (err) *err = std::string("random table refused: ") + t.file;
            return false;
        }
    }
    sp_set_samples_dir(m_samplesDir.c_str());
    m_sampleFiles = files::soundFilesIn(m_samplesDir);
    for (const auto& f : m_sampleFiles)
    {
        SoundFacts facts;
        if (!describeSample(f, facts)) continue;
        // onsets: the runtime carries a table for the built-in samples by name
        sp_install_sample(f.c_str(), int(facts.frames), facts.channels, facts.sampleRate, nullptr, 0);
    }
    if (sp_live_boot() != 0)
    {
        if (err) *err = "the live session did not boot";
        return false;
    }
    if (m_deps.engineReportsNodes) sp_follow_node_reports(1);
    sp_set_outputs(int(m_deps.outputs));   // the session takes it, so once there is one
    return true;
}

void RuntimeHost::stop()
{
    {
        std::lock_guard<std::mutex> lk(m_mutex);
        m_quit = true;
    }
    m_wake.release();
    if (m_thread) sp_thread_join(m_thread);
    m_thread = nullptr;
}

void RuntimeHost::post(std::function<void()> fn)
{
    {
        std::lock_guard<std::mutex> lk(m_mutex);
        m_commands.push_back(std::move(fn));
    }
    m_wake.release();
}

// The next tick is for the engine time `at`: the thread sleeps until timeMoved says the clock is there.
void RuntimeHost::arm(double at)
{
    m_tickAt = at;
    wakeFor();
}

void RuntimeHost::disarm()
{
    m_tickAt = NEVER;
    wakeFor();
}

// The thread is woken for whichever comes first: the next tick, or the table's next change.
void RuntimeHost::wakeFor()
{
    m_wakeAt.store(std::min(m_tickAt, m_tableAt.value_or(NEVER)));
    m_wakeSaid.store(false);
}

double RuntimeHost::steady() const
{
    if (m_deps.steady) return m_deps.steady();
    return std::chrono::duration<double>(std::chrono::steady_clock::now().time_since_epoch()).count();
}

bool RuntimeHost::tableSpacingEnded() const
{
    return !m_tableSentAt || steady() - *m_tableSentAt >= TABLE_SPACING;
}

void RuntimeHost::tableMoved()
{
    if (!m_deps.stepped)
    {
        if (!tableSpacingEnded())
        {
            // Clear m_tableAt so that threadMain() does not wake for it: the held call reads the table and sets it.
            m_tableHeld = true;
            m_tableAt.reset();
            wakeFor();
            return;
        }
        m_tableSentAt = steady();
        m_tableHeld = false;
    }
    if (m_deps.ticked) m_deps.ticked();
    const double at = sp_table_changes_at(m_deps.now ? now() : 0.0);
    m_tableAt = at >= 0 ? std::optional<double>(at) : std::nullopt;
    if (!m_deps.stepped) wakeFor();
}

void RuntimeHost::timeMoved(double now)
{
    if (now >= m_wakeAt.load(std::memory_order_relaxed) && !m_wakeSaid.exchange(true)) m_wake.release();
}

double RuntimeHost::overdue() const
{
    if (m_deps.stepped || !m_deps.now) return 0.0;
    const double at = m_wakeAt.load(std::memory_order_relaxed);
    return at < NEVER ? std::max(0.0, m_deps.now() - at) : 0.0;
}

// Returns false if the host module has not trapped (sp_fault() is null) and readOutbox() has refused nothing.
// Otherwise abandons the runtime with sp_abandon(), clears m_queue and the run state, boots a new runtime on this
// thread, calls Deps::state(false) and Deps::stopped(why, again), and returns true.
bool RuntimeHost::replaceStopped()
{
    const char* fault = sp_fault();
    if (!fault && m_refused.empty()) return false;
    const std::string why = fault ? fault : m_refused;
    m_refused.clear();
    sp_abandon(m_host);
    m_host = nullptr;
    m_queue.clear();
    m_synthdefs.clear();
    m_running = false;
    m_t0.reset();
    m_expectedWake.reset();
    m_tableAt.reset();
    m_nextWake.reset();
    m_tickAt = NEVER;
    m_stops = 0;
    m_lead = 0.0;
    disarm();
    std::string err;
    const bool again = boot(m_paths, &err);
    if (!again && m_host)
    {
        sp_close(m_host);
        m_host = nullptr;
    }
    if (m_deps.log) m_deps.log("runtime: stopped: " + why + (again ? "; another started in its place" : "; another did not start: " + err));
    if (m_deps.state) m_deps.state(false);
    if (m_deps.stopped) m_deps.stopped(why, again);
    return true;
}

void RuntimeHost::threadMain(std::promise<std::string>* booted)
{
    {
        std::string why;
        const bool ok = boot(m_paths, &why);
        booted->set_value(ok ? std::string() : why.empty() ? "the language runtime did not boot" : why);
        if (!ok)
        {
            sp_close(m_host);
            m_host = nullptr;
            return;
        }
    }
    // the runtime is this thread's until it ends here
    struct Close
    {
        sp_host*& host;
        ~Close() { sp_close(host); host = nullptr; }
    } close{ m_host };
    m_booted = true;
    for (;;)
    {
        std::deque<std::function<void()>> cmds;
        {
            std::lock_guard<std::mutex> lk(m_mutex);
            if (m_quit) return;
            cmds.swap(m_commands);
        }
        // Check for a trap after each command, so that the commands after it run in the new runtime.
        for (auto& c : cmds)
        {
            c();
            replaceStopped();
        }
        if (m_endsReported)
        {
            m_endsReported = false;
            endsReported();
            replaceStopped();
        }
        // Runs still waiting for the clock's settle after SETTLE_WAIT start without it.
        if (settleWaitEnded())
        {
            startHeld();
            replaceStopped();
        }
        // The tick that is due, by the engine's clock. Looked at here as well as in timeMoved: the clock may have
        // passed a wake time in the moment before it was armed.
        if (!m_deps.stepped && m_deps.now && m_deps.now() >= m_wakeAt.load())
        {
            // the table's own change first: a tick, if one is due too, says the table again after it
            if (m_tableAt && m_deps.now() >= *m_tableAt && m_deps.now() < m_tickAt) tableMoved();
            else if (m_running) tick();
            else disarm();   // nothing to tick: no wake left over to spin on
            replaceStopped();
            continue;
        }
        // Nothing to do until a command is posted or the clock reaches the wake time: the time the collector gets
        // (sp_gc_when_idle), a small step at a time, each ended by a look at whether the thread is wanted. A release
        // with nothing behind it (a wake time this thread got to first) costs one more turn of this loop.
        // A table change held back by TABLE_SPACING (tableMoved): pass it on now that the spacing has ended.
        if (m_tableHeld && tableSpacingEnded())
        {
            tableMoved();
            replaceStopped();
        }
        if (!cmds.empty()) continue;
        // Call wakeFor() before every wait, to clear m_wakeSaid. timeMoved() loads m_wakeAt and then sets
        // m_wakeSaid, on the render thread. If arm() stores a later wake time between those two steps, m_wakeSaid
        // ends up true for a wake time that has not been reached, and timeMoved() never releases m_wake for it.
        // timeMoved() releases m_wake every time it sets m_wakeSaid, and each release brings this thread back to
        // this line, so m_wakeSaid is always cleared again before the thread blocks.
        wakeFor();
        while (!m_wake.try_acquire())
        {
            if (m_tableHeld && tableSpacingEnded()) break;
            if (settleWaitEnded()) break;
            if (sp_gc_step()) continue;
            if (replaceStopped()) break;   // sp_gc_step() can trap the module too
            // With a table change held, wait only until TABLE_SPACING ends: if the host has stopped rendering, no
            // timeMoved() call arrives to wake this thread.
            // The same for runs held for the clock's settle: its answer is the engine's, and so never comes then.
            double wait = NEVER;
            if (m_tableHeld) wait = TABLE_SPACING - (steady() - *m_tableSentAt);
            if (!m_held.empty()) wait = std::min(wait, SETTLE_WAIT - (steady() - m_heldSince));
            if (wait < NEVER)
                (void)m_wake.try_acquire_for(std::chrono::duration<double>(wait));
            else
                m_wake.acquire();
            break;
        }
    }
}

// ── Commands ────────────────────────────────────────────────────────────────

void RuntimeHost::run(std::string code, int group, std::function<void(int)> reply, std::optional<double> at)
{
    post([this, code = std::move(code), group, reply = std::move(reply), at] { doRun(code, group, reply, at); });
}

// A run's clock starts now, whatever it names is loading (preload asked for it first): a sound of its whose load is
// not in by its time goes late, on its own (pump). Timing is never held for a load.
void RuntimeHost::doRun(const std::string& code, int group, std::function<void(int)> reply, std::optional<double> at)
{
    preload(code);
    // A run with a time of its own is on the host's timeline, and what was due before now goes out at once: held
    // for the settle it would only be later. Stepped, the clock is the count of what has been rendered, which no
    // settle moves. Any other run counts from the engine's clock, so from one that has settled.
    if (at || m_deps.stepped || !m_deps.askSettled)
    {
        startRun(code, group, reply, at);
        return;
    }
    m_held.push_back({ code, group, std::move(reply) });
    if (m_held.size() > 1) return;   // the question is asked already: its answer is for every run waiting
    m_heldSince = steady();
    m_deps.askSettled(++m_settleAsk);
}

void RuntimeHost::clockSettled(int ask)
{
    post([this, ask] {
        if (ask == m_settleAsk) startHeld();
    });
}

bool RuntimeHost::settleWaitEnded() const
{
    return !m_held.empty() && steady() - m_heldSince >= SETTLE_WAIT;
}

void RuntimeHost::startHeld()
{
    // taken first: a run that traps the runtime must not be started again by the next look at the list
    const std::vector<HeldRun> held = std::move(m_held);
    m_held.clear();
    for (const auto& run : held) startRun(run.code, run.group, run.reply, std::nullopt);
}

// The held runs that `which` picks never start: each is answered as a run that did not (-1).
void RuntimeHost::dropHeld(const std::function<bool(const HeldRun&)>& which)
{
    std::erase_if(m_held, [&](const HeldRun& run) {
        if (!which(run)) return false;
        if (run.reply) run.reply(-1);
        return true;
    });
}

void RuntimeHost::startRun(const std::string& code, int group, const std::function<void(int)>& reply, std::optional<double> at)
{
    // The runtime starts a run its lead after the time given (Scheduler#lead, for a warp below 0): a time the host
    // names is the run's own, so the lead comes off it here.
    const double now = at ? std::min(*at, this->now()) - m_lead : this->now();
    if (!m_t0) m_t0 = now;
    const int job = sp_run_group(code.c_str(), now, group);
    // the job is known before its first records are read: a record of the run's head (an error, a load_example) names it
    if (reply) reply(job);
    drain();
    if (job < 0) return;
    m_running = true;
    if (m_deps.state) m_deps.state(true);
    tick();
}

void RuntimeHost::advanceTo(double time)
{
    if (!m_deps.stepped) return;
    std::promise<void> done;
    post([this, time, &done] {
        runDue(time);
        if (time > m_steppedNow) m_steppedNow = time;
        pump();
        done.set_value();
    });
    done.get_future().wait();
}

void RuntimeHost::catchUp(double time)
{
    if (m_deps.stepped) return;
    std::promise<void> done;
    post([this, time, &done] {
        while (m_running && m_tickAt <= time)
        {
            tickLive(std::max(m_tickAt, now()));
            // The collector otherwise works while this thread waits (threadMain), and here it hardly does.
            for (int i = 0; i < STEPPED_GC_STEPS && sp_gc_step(); i++) {}
        }
        done.set_value();
    });
    done.get_future().wait();
}

// Stepped mode, on the runtime's thread: tick the runtime at each of its wake times up to `until`, in order. Each
// tick is given the wake time itself, so what a thread does is stamped with the time it asked for and not the time
// the caller happened to advance to.
void RuntimeHost::runDue(double until)
{
    for (;;)
    {
        // the table's own change (a sound ending with nothing run), where it comes before the next tick
        const double tickAt = m_running ? std::max(m_nextWake.value_or(m_steppedNow), m_steppedNow) : NEVER;
        if (m_tableAt && *m_tableAt < tickAt)
        {
            if (*m_tableAt > until) return;
            m_steppedNow = std::max(m_steppedNow, *m_tableAt);
            tableMoved();
            continue;
        }
        if (!m_running) return;
        const double at = tickAt;
        if (at > until) return;
        m_steppedNow = at;
        const double next = sp_tick(at);
        for (int i = 0; i < STEPPED_GC_STEPS && sp_gc_step(); i++) {}
        drain();
        tableMoved();
        if (next < 0)
        {
            m_running = false;
            m_nextWake.reset();
            if (m_deps.state) m_deps.state(false);
            return;
        }
        m_nextWake = next;
    }
}

void RuntimeHost::stopAll(std::function<void()> done)
{
    post([this, done = std::move(done)] {
        disarm();
        m_expectedWake.reset();
        dropHeld([](const HeldRun&) { return true; });
        sp_stop_all();
        // The sounds the queue held never go. Its structure does (the studio, a run's groups and mixer): the
        // runtime has them down as made, and the Stop's fade names them.
        std::erase_if(m_queue, [](const Sound& q) { return !q.structure; });
        drain();
        m_stops++;
        pump();
        m_running = false;
        tableMoved();
        if (m_deps.state) m_deps.state(false);
        if (done) done();
    });
}

void RuntimeHost::silence(double fade, double since)
{
    post([this, fade, since] {
        sp_silence(fade, since, now());
        drain();
    });
}

void RuntimeHost::stopJob(int job)
{
    post([this, job] {
        sp_stop_run(job, 0.0, now());
        drain();
        tableMoved();
        if (!m_running)
        {
            m_running = true;   // the frees at the fade's end are the runtime's to send
            if (m_deps.state) m_deps.state(true);
            tick();
        }
    });
}

void RuntimeHost::stopRun(int job, double fade)
{
    post([this, job, fade] {
        sp_stop_run(job, fade, now());
        drain();
        tableMoved();
        if (!m_running)
        {
            m_running = true;   // the frees at the fade's end are the runtime's to send
            if (m_deps.state) m_deps.state(true);
            tick();
        }
    });
}

void RuntimeHost::stopGroup(int group, double fade)
{
    post([this, group, fade] {
        // a held run in a group under this one is not found here (the nesting is the runtime's): it starts
        dropHeld([group](const HeldRun& run) { return run.group == group; });
        sp_stop_group(group, fade, now());
        drain();
        tableMoved();
        if (!m_running)
        {
            m_running = true;   // the frees at the fade's end are the runtime's to send
            if (m_deps.state) m_deps.state(true);
            tick();
        }
    });
}

void RuntimeHost::groupUnder(int group, int parent)
{
    post([group, parent] { sp_group_under(group, parent); });
}

void RuntimeHost::cue(std::string address, std::vector<osc::Value> args, std::optional<double> arrived)
{
    post([this, address = std::move(address), args = std::move(args), arrived] {
        const double now = this->now();
        sp_cue(address.c_str(), cueValues(args).c_str(), now, arrived.value_or(now));
        cued();
    });
}

void RuntimeHost::gamepad(std::string address, std::vector<osc::Value> args)
{
    post([this, address = std::move(address), args = std::move(args)] {
        sp_gamepad(address.c_str(), cueValues(args).c_str(), now());
        cued();
    });
}

// After a cue from outside, on the runtime's thread: its record is handed on, and what it woke runs.
void RuntimeHost::cued()
{
    drain();   // the cue's own record, before the tick empties the outbox to fill it again
    // a woken sync runs now; a program whose threads all wait on syncs has stopped ticking
    if (!m_running)
    {
        m_running = true;
        if (m_deps.state) m_deps.state(true);
    }
    tick();
}

void RuntimeHost::setLinkBpm(double bpm)
{
    post([this, bpm] {
        sp_set_link_bpm(bpm, now() + schedAhead());
        if (m_running) tick();   // a sleeping thread may now be due sooner
    });
}

void RuntimeHost::setLinkGrid(double bpm, double beatOrigin)
{
    post([this, bpm, beatOrigin] {
        // from a schedule-ahead after now, as a tempo change is: what is already on its way sounds as it was
        const double at = now() + schedAhead();
        sp_set_link_grid(bpm, at, (at - beatOrigin) * bpm / 60.0);
        if (m_running) tick();   // a sleeping thread may now be due sooner
    });
}

void RuntimeHost::setLinkPlaying(bool playing, std::optional<double> since)
{
    post([this, playing, since] {
        sp_set_link_playing(playing ? 1 : 0, now(), since.value_or(0.0));
        cued();   // a thread waiting for the host to play runs now
    });
}

void RuntimeHost::setTimeWarp(double ms)
{
    post([this, ms] {
        // the warp the runtime set, held to the slider's range, not the one asked for
        const double warp = sp_set_time_warp(ms / 1000.0);
        m_lead = warp < 0 ? -warp : 0.0;
        // the threads' wake times moved with it (Scheduler#lead): ask again when the next is due
        m_expectedWake.reset();
        if (m_running) tick();
    });
}

void RuntimeHost::setVolume(double volume)
{
    post([this, volume] {
        sp_set_volume(volume);
        drain();
    });
}

void RuntimeHost::setDrive(double gain)
{
    post([this, gain] {
        sp_set_drive(gain);
        drain();
    });
}

void RuntimeHost::hold(double seconds)
{
    post([this, seconds] {
        if (seconds <= 0) return;
        sp_hold(seconds);
        m_heldTotal += seconds;
        m_expectedWake.reset();
        if (m_running) tick();
    });
}

void RuntimeHost::engineLost()
{
    post([] { sp_engine_lost(); });
}

void RuntimeHost::nodeEvent(NodeReport report, int id, double at)
{
    static_assert(int(NodeReport::Go) == SP_NODE_GO && int(NodeReport::End) == SP_NODE_END && int(NodeReport::On) == SP_NODE_ON
                      && int(NodeReport::Off) == SP_NODE_OFF && int(NodeReport::Move) == SP_NODE_MOVE
                      && int(NodeReport::Refused) == SP_NODE_REFUSED,
                  "NodeReport is numbered as the runtime numbers a node's reports (sp_host.h)");
    post([this, report, id, at] {
        sp_node_event(int(report), id, at);
        if (report == NodeReport::End || report == NodeReport::Refused) m_endsReported = true;
    });
}

// Runs on the runtime's thread, once for all the End and Refused reports passed to nodeEvent() since it last ran.
// Either report can free a with_fx, end a run or change the process table, and a runtime with nothing scheduled has
// no tick due, so this calls tick(), as cued() does.
void RuntimeHost::endsReported()
{
    if (!m_running)
    {
        m_running = true;
        if (m_deps.state) m_deps.state(true);
    }
    tick();
}

void RuntimeHost::bufferLoaded(int, bool)
{
    post([this] { pump(); });
}

void RuntimeHost::synthdefLoaded(const std::string&, bool)
{
    post([this] { pump(); });
}

// ── The loop ────────────────────────────────────────────────────────────────

void RuntimeHost::tick()
{
    if (!m_running) return;
    if (m_deps.stepped)
    {
        // Something changed what is due (a run started, a cue arrived, the tempo moved): ask the runtime again now.
        m_nextWake.reset();
        runDue(m_steppedNow);
        return;
    }
    tickLive(now());
}

void RuntimeHost::tickLive(double now)
{
    disarm();
    // Time lost: the engine's clock is this far past the time this tick was for (this thread was held while the
    // audio went on, or the clock jumped). Over a second of it moves the schedule on by that much, so the music
    // carries on from where it was instead of racing through what it missed.
    const double lost = m_expectedWake ? now - *m_expectedWake : 0.0;
    m_expectedWake.reset();
    if (lost > HOLD_SECS)
    {
        sp_hold(lost);
        m_heldTotal += lost;
        if (m_deps.log) m_deps.log("runtime: held " + std::to_string(lost) + " s");
    }
    const auto began = std::chrono::steady_clock::now();
    const double interrupted = sp_gc_interrupted();
    const double next = sp_tick(now);
    drain();
    sayLongPass(std::chrono::duration<double>(std::chrono::steady_clock::now() - began).count(), sp_gc_interrupted() - interrupted);
    tableMoved();
    // Nothing scheduled, so nothing that could lose time: the last tick is forgotten.
    if (next < 0)
    {
        m_running = false;
        if (m_deps.state) m_deps.state(false);
        return;
    }
    m_expectedWake = std::max(next, now);
    arm(next);
}

// A pass that held the thread for longer than the host can spare (Deps::longPass) is said in the log, with the
// collector's part of it where mruby keeps that time: a line a second at most, with the count so far.
void RuntimeHost::sayLongPass(double secs, double collecting)
{
    if (m_deps.longPass <= 0 || secs < m_deps.longPass) return;
    m_longPasses++;
    const auto now = std::chrono::steady_clock::now();
    if (m_longPassSaid && now - *m_longPassSaid < std::chrono::seconds(1)) return;
    m_longPassSaid = now;
    char text[128];
    if (collecting > 0)
        std::snprintf(text, sizeof text, "runtime: a pass took %.1f ms (collector %.1f ms), %u so far", secs * 1000, collecting * 1000, m_longPasses);
    else
        std::snprintf(text, sizeof text, "runtime: a pass took %.1f ms, %u so far", secs * 1000, m_longPasses);
    if (m_deps.log) m_deps.log(text);
}

void RuntimeHost::drain()
{
    const int len = sp_out_len();
    if (len <= 0) return;
    // a copy: a record's handler may call the runtime, which empties its outbox
    readOutbox(std::vector<uint8_t>(sp_out_ptr(), sp_out_ptr() + len));
}

// The runtime's outbox, read: each sound checked (isRuntimeSound) and sent once what it needs has loaded, each record
// for the page passed on, each word to the host acted on. If a sound is not one the runtime makes, no sound of this
// outbox or of any after it is sent, and replaceStopped() then replaces the runtime as it does after a trap.
void RuntimeHost::readOutbox(const std::vector<uint8_t>& bytes)
{
    if (!m_refused.empty()) return;
    std::vector<Sound> sounds;
    // what to load first, then the sounds: a sound's synthdef is numbered by the word to load it
    for (size_t off = 0; off + 8 <= bytes.size();)
    {
        const uint32_t size = le32(bytes.data() + off);
        const uint32_t kind = le32(bytes.data() + off + 4);
        if (off + 8 + size > bytes.size()) break;
        const uint8_t* p = bytes.data() + off + 8;
        if (kind == 1 || kind == 4)   // a sound, or structure: a sound's frame the runtime must not have dropped
        {
            auto r = readSoundRecord(p, size);
            if (!r || !isRuntimeSound(r->bundle.data(), r->bundle.size()))
            {
                m_refused = REFUSED_SOUND;
                return;
            }
            Sound q;
            q.structure = kind == 4;
            q.buf = r->buf;
            q.bundle = std::move(r->bundle);
            q.starts = r->def >= 0;
            if (q.starts)
                if (const auto named = m_synthdefs.find(r->def); named != m_synthdefs.end()) q.name = named->second;
            sounds.push_back(std::move(q));
        }
        else if (kind == 3)
        {
            osc::Message m;
            if (osc::decodeMessage(p, size, m) && m_deps.record) m_deps.record(m);
        }
        else if (kind == 2)
        {
            osc::Message m;
            if (osc::decodeMessage(p, size, m)) handleHost(m);
        }
        off += 8 + size;
    }
    // each sound goes as it is, once what it needs has loaded; nothing overtakes one that waits (a control before
    // its synth, an fx's free before the fx), so they go as they were made, only later
    for (auto& q : sounds)
    {
        if (m_queue.empty() && ready(q)) sendSound(q);
        else
        {
            m_queue.push_back(std::move(q));
            pump();
        }
    }
}

void RuntimeHost::handleHost(const osc::Message& m)
{
    const int number = int(m.intArg(0));
    const std::string name = m.strArg(1);
    if (m_deps.host) m_deps.host(m.address, number, name);
    auto* loader = m_deps.loader;
    if (!loader) return;
    if (m.address == "/sonic-pi/synthdef")
    {
        if (number >= 0) m_synthdefs[number] = name;
        loader->loadSynthDef(name);
    }
    else if (m.address == "/sonic-pi/synthdef-url") loader->loadSynthDefUrl(name);
    else if (m.address == "/sonic-pi/sample") loader->loadBuffer(number, name);
    else if (m.address == "/sonic-pi/sample_free") loader->freeBuffer(number, name);
}

bool RuntimeHost::ready(const Sound& q)
{
    auto* loader = m_deps.loader;
    if (!loader) return true;
    return (q.name.empty() || loader->synthDefReady(q.name)) && (q.buf < 0 || loader->bufferReady(q.buf));
}

// True when the sound's synthdef and its buffer have each either loaded or failed to load.
bool RuntimeHost::settled(const Sound& q)
{
    auto* loader = m_deps.loader;
    if (!loader) return true;
    if (!q.name.empty() && !loader->synthDefReady(q.name) && !loader->synthDefFailed(q.name)) return false;
    return q.buf < 0 || loader->bufferReady(q.buf) || loader->bufferFailed(q.buf);
}

// Sends the queued sounds in order, each once settled(q) is true, with the time it was made for (late, when that
// has passed). A synth whose synthdef failed to load is sent too: scsynth fails its /s_new and sends
// /supersonic/node/refused with the node's id, which nodeEvent() passes to the runtime as NodeReport::Refused. A
// sample whose buffer failed to load makes a player that plays silence and ends with /n_end.
void RuntimeHost::pump()
{
    while (!m_queue.empty())
    {
        Sound& q = m_queue.front();
        if (!settled(q))
        {
            // held for this one's load, and everything behind it with it: the queue goes in order
            const std::string what = q.buf >= 0 && !(m_deps.loader && m_deps.loader->bufferReady(q.buf)) ? "buffer " + std::to_string(q.buf) : "synthdef " + q.name;
            for (Sound& held : m_queue)
                if (held.waitedOn.empty()) held.waitedOn = what;
            break;
        }
        Sound taken = std::move(q);
        m_queue.pop_front();
        sendSound(taken);
    }
}

// A timed bundle that was held for a load and leaves after its time (an immediate one has no time to be late for):
// said, never silently, with what it waited on. One that is late and waited on no load is not this function's to
// explain (a run counted from a time already past, a thread held up): the engine says LATE for every one it takes
// late. Until 20 November 2026 every late sound was said to have waited on its synthdef, loading or not.
void RuntimeHost::sendSound(Sound& q)
{
    if (!q.waitedOn.empty() && q.bundle.size() >= 16 && m_deps.late && m_deps.now)
    {
        const uint32_t secs = uint32_t(be32(&q.bundle[8]));
        if (secs != 0)
        {
            const double time = double(secs) + double(uint32_t(be32(&q.bundle[12]))) / 4294967296.0;
            const double now = this->now();
            if (time < now) m_deps.late(now - time, q.waitedOn);
        }
    }
    if (m_deps.send) m_deps.send(q.bundle);
}

// What a program names that it will need loaded, asked for before it runs so that its sounds find their samples in
// the engine when they are due (web/runtime.js programNeeds): any `:name` that is a built-in sample, and any string
// that is a sound file. A folder it names is not loaded: naming one says nothing of which of its files will be
// played, and a program that names its sample folders (ninety of them, in one player's) had every file of every
// one loaded and the engine's sample memory filled before it made a sound. A folder's files load as they are
// played, each asked for as its sample call runs, which is the schedule-ahead time before its sound is due; one
// not in by then sounds late, and says so. The synthdefs are all in the engine from boot.
void RuntimeHost::preload(const std::string& code)
{
    auto* loader = m_deps.loader;
    if (!loader) return;
    std::set<std::string> asked;
    auto ask = [&](const std::string& path) {
        if (asked.count(path)) return;
        asked.insert(path);
        const int bufnum = bufferFor(path);
        if (bufnum >= 0) loader->loadBuffer(bufnum, path);   // the loader knows what it has asked for already
    };
    if (!m_sampleFiles.empty())
    {
        static const std::regex sym(":([A-Za-z_][A-Za-z0-9_]*)");
        std::set<std::string> known;
        for (const auto& f : m_sampleFiles)
        {
            const auto slash = f.rfind('/');
            known.insert(slash == std::string::npos ? f : f.substr(slash + 1));
        }
        for (std::sregex_iterator it(code.begin(), code.end(), sym), end; it != end; ++it)
        {
            const std::string name = (*it)[1];
            for (const char* ext : { ".flac", ".wav", ".aiff", ".aif" })
            {
                const std::string file = name + ext;
                if (known.count(file)) ask(m_samplesDir + "/" + file);
            }
        }
    }
    // a string quoted either way; a backslash and the character after it are taken together, so a Windows path
    // written "C:\\Users\\me\\kick.flac" is one string
    static const std::regex str("\"((?:[^\"\\\\\n]|\\\\.){2,})\"|'((?:[^'\\\\\n]|\\\\.){2,})'");
    for (std::sregex_iterator it(code.begin(), code.end(), str), end; it != end; ++it)
    {
        const bool doubleQuoted = (*it)[1].matched;
        const auto text = literalText(doubleQuoted ? (*it)[1] : (*it)[2], doubleQuoted);
        if (!text) continue;
        const std::string& lit = *text;
        if (lit.find('#') != std::string::npos) continue;                                   // interpolated: not a path yet
        if (lit.find('/') == std::string::npos && lit.find('\\') == std::string::npos && lit[0] != '~') continue;
        const std::string path = expandUserPath(lit);
        if (files::isSoundFile(path) && files::isFile(path)) ask(path);
    }
}

// ── Queries, on the runtime's thread ────────────────────────────────────────

std::vector<double> RuntimeHost::processTable()
{
    const double* p = sp_process_table(m_deps.now ? now() : 0.0);
    const int n = sp_process_table_len();
    if (!p || n <= 0) return {};
    return std::vector<double>(p, p + n);
}

std::vector<int> RuntimeHost::liveRuns(const std::vector<double>& table)
{
    const size_t width = FieldCount;
    std::map<double, size_t> rows;
    for (size_t i = 0; i + width <= table.size(); i += width) rows[table[i + Uid]] = i;
    std::set<int> live;
    for (size_t i = 0; i + width <= table.size(); i += width)
    {
        const double kind = table[i + Kind], state = table[i + State];
        const bool alive = (kind >= 1 && kind <= 5 && state <= 2) || (kind == 6 && state < 3) || ((kind == 7 || kind == 8) && state == 0);
        if (!alive) continue;
        std::optional<size_t> at = i;
        for (int steps = 0; at && table[*at + Kind] != 0 && steps < 64; steps++)
        {
            auto it = rows.find(table[*at + Parent]);
            if (it == rows.end()) { at.reset(); break; }
            at = it->second;
        }
        if (at && table[*at + Kind] == 0) live.insert(int(table[*at + Job]));
    }
    return std::vector<int>(live.begin(), live.end());
}

double RuntimeHost::schedAhead()
{
    return sp_sched_ahead();
}

int RuntimeHost::bufferFor(const std::string& file)
{
    return sp_buffer_for(file.c_str());
}

std::string RuntimeHost::synthdefFor(const std::string& name, bool fx)
{
    const char* s = sp_synthdef_for(name.c_str(), fx ? 1 : 0);
    return s ? s : "";
}

uint64_t RuntimeHost::memory()
{
    std::promise<uint64_t> size;
    post([&size] { size.set_value(sp_memory()); });
    return size.get_future().get();
}

void RuntimeHost::breakForTest()
{
    post([] { sp_test_fault(); });
}

void RuntimeHost::sendFramesForTest(std::vector<uint8_t> frames)
{
    post([this, frames = std::move(frames)] { readOutbox(frames); });
}

void RuntimeHost::eval(const std::string& code)
{
    if (const char* error = sp_eval(code.c_str()); error && m_deps.log) m_deps.log(std::string("runtime: eval failed: ") + error);
}

} // namespace SonicPi
