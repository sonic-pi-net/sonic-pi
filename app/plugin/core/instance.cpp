// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//
// One Sonic Pi in a plugin (instance.h). The engine is attached, so the host's
// process call renders it; SuperSonic's front stands in front of it, reading
// and decoding the files scsynth's verbs name on a thread of its own; and the
// runtime is Sonic Pi's in a native host (app/web/runtime/host/runtime_host.h),
// loading what its sounds need through this instance.
#include "instance.h"

extern "C" void sp_log_line(unsigned instance, const char* text);   // log.rs: the plugin's file log
extern "C" const char* sp_log_format(void);                          // filelog.rs: "VST3", "AU", or "" in a test

#include <algorithm>
#include <charconv>
#include <cmath>
#include <cstddef>
#include <atomic>
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <deque>
#include <filesystem>
#include <functional>
#include <map>
#include <memory>
#include <mutex>
#include <optional>
#include <set>
#include <string>
#include <thread>
#include <vector>

#include <clockwork_client.h>
#include <clockwork_embed.h>
#include <clockwork_clock_state.h>
#include <clockwork_host_transport.h>
#include <clockwork_profile.h>
#include <lanes/lanes.h>
#include <supersonic_commands_api.h>

#include "files.h"
#include "osc_codec.h"
#include "runtime_host.h"
#include "sound_files.h"

using namespace SonicPi;

namespace {

// The host's MIDI: the name of the instance's one port each way, and where a message from it is heard.
constexpr const char* MIDI_PORT = "daw";
// The clock group of the live instances in a process (SpInstanceConfig::group, clockwork_embed.h): any number but 0.
constexpr uint64_t HOST_GROUP = SP_HOST_GROUP;
// The tempo an instance starts at and keeps until a host gives one: a DAW's usual, and the page's (app/web main.js
// START_BPM). The runtime starts at 60 (adapter.rb boot_native), so each new runtime is given this one.
constexpr double START_BPM = 120.0;
constexpr const char* MIDI_IN = "/clockwork/midi/in/";
// A game controller: what it did, and the controllers there are, as the engine says them.
constexpr const char* PAD_IN = "/clockwork/gamepad/in/";
constexpr const char* PAD_DEVICES = "/clockwork/gamepad/devices";
// The question a run waits on, and its answer: has the engine's clock settled (RuntimeHost::Deps::askSettled).
constexpr const char* SETTLED_WAIT = "/clockwork/clock/settled/wait";
constexpr const char* SETTLED_REPLY = "/clockwork/clock/settled/wait.reply";
constexpr double STOP_FADE = 1.0;      // seconds a Stop fades over (Scheduler#silence), as the desktop's
// How far ahead of its time a sound is handed to the engine: the host's largest buffer and AHEAD_MARGIN, AHEAD_LEAST
// at the least. The language thread is woken as the host renders, so a buffer's length can pass before it runs; the
// margin is for the pass itself. Measured on 20 November 2026 with a program of 200 messages a second, three minutes
// at each of 128, 512, 1024 and 2048 frames: no sound reached the engine late (test/ahead.rs). It was 0.2 s, the
// desktop's, until then.
constexpr double AHEAD_MARGIN = 0.015;
constexpr double AHEAD_LEAST = 0.025;
double schedAhead(double rate, uint32_t maxFrames)
{
    return std::max(AHEAD_LEAST, (rate > 0 ? maxFrames / rate : 0.0) + AHEAD_MARGIN);
}
// A pass of the language thread this long is said in the System log (RuntimeHost::Deps::longPass): a quarter of
// the least schedule-ahead time, under which a pass cannot make a sound late.
constexpr double LONG_PASS = AHEAD_LEAST / 4;
// logStalls() logs a render call, a gap between render calls, or a RuntimeHost::overdue() that exceeds both this
// and two buffer lengths. Two buffers, because a host with 4096-frame buffers normally leaves 93 ms between calls.
constexpr uint64_t STALL_NS = 100'000'000;

// The engine as the desktop app starts it (v6 EngineHost). The assets area its samples load into is given no size:
// it starts at the engine's own and SuperSonic's front makes it larger as samples load, so an instance takes the
// memory of the samples it holds. scsynth's options: with_fx blocks take a pair of buses each, and every node comes
// from the real-time pool (FreeVerb2 holds its delay lines there, so a fast line of reverbs needs room), 128 MB as
// v5 passed with -m.
constexpr const char* GUEST_OPTIONS =
    "numAudioBusChannels=1024\n"
    "realTimeMemorySize=131072\n"
    "numBuffers=4096\n"
    "maxNodes=4096\n";
// Added offline. scsynth seeds its random generators from the clock unless it is given a seed, so without this a
// noise synth renders differently on every run.
constexpr const char* OFFLINE_GUEST_OPTIONS = "randomSeed=1\n";
// The engine's outputs and inputs. The outputs are the most a host can take: the main pair, then 15 more pairs for
// sound_out to send to tracks of their own. The inputs are 8 pairs, for live_audio and sound_in to play a host's
// tracks from. A host that renders or sends fewer uses the first of them. The language runtime keeps its own busses
// past the two together (scheduler.rb, MIXER_BUS).
constexpr uint32_t OUTPUT_CHANNELS = 32;
constexpr uint32_t INPUT_CHANNELS = 16;
// Sonic Pi's scope slots (the web's TAPS_SLOTS): what with_fx :scope_out numbers its scopes from.
constexpr uint32_t SCOPE_SLOTS = 32;

// The engine's clock: NTP seconds, on the wall clock it is anchored to.
double ntpNow()
{
    using namespace std::chrono;
    const auto since = duration_cast<microseconds>(system_clock::now().time_since_epoch()).count();
    return double(since) / 1e6 + 2208988800.0;
}

// The engine, attached: nothing is opened, and the host's render ticks it.
// SuperSonic's front is in front of it on a handle of its own over the same
// memory, and one thread takes what the engine and the front say.
class Engine
{
public:
    // A message from the engine or from the front: its bytes, and the engine's time when it wrote the message
    // (ClockworkClientMessage::ntp, NTP 32.32). The time is 0 for an answer the front made.
    using Heard = std::function<void(const uint8_t*, uint32_t, uint64_t)>;

    ~Engine() { close(); }

    // The engine's clock is timeOrigin + frames rendered / rate (Clockwork's time_origin_ntp), live and offline: it
    // reads no wall clock, so how early or how unevenly a host renders moves nothing. `offline`: nothing runs on a
    // thread of its own, and the guest's random numbers are seeded, so every render is the same.
    // `group`: the instances that share a host (SpInstanceConfig::group); 0: none.
    bool attach(double rate, uint32_t maxFrames, double timeOrigin, bool offline, uint64_t group, Heard heard, std::string* why)
    {
        ClockworkProfile profile{};
        profile.struct_bytes = sizeof profile;
        clockwork_profile_plugin(&profile);
        // Sonic Pi's scope slots, as the web has them: a live loop's or a card's scope_out is any of 32
        profile.tap_slots = SCOPE_SLOTS;
        ClockworkEmbedConfig c{};
        c.struct_bytes = sizeof c;
        c.sample_rate = rate;
        c.output_channels = OUTPUT_CHANNELS;
        c.input_channels = INPUT_CHANNELS;
        c.max_render_frames = maxFrames;
        c.profile = &profile;
        const std::string options = std::string(GUEST_OPTIONS) + (offline ? OFFLINE_GUEST_OPTIONS : "");
        c.guest_config = options.c_str();
        c.time_origin_ntp = timeOrigin;
        // The instances in one host keep one clock and start from one timeline (clockwork_embed.h, clock_group).
        c.clock_group = group;
        // Game controllers: the machine's, heard by every instance. The engine answers their requests off the audio
        // thread, on a thread it starts (clockwork_embed.h). Not when rendering to a file, which hears no controller
        // and must come out the same every time.
        if (!offline) c.flags |= CLOCKWORK_EMBED_GAMEPAD;
        ClockworkStatus status = CLOCKWORK_OK;
        m_embed = clockwork_embed_attach(&c, &status);
        if (!m_embed)
        {
            *why = std::string("the engine did not start: ") + clockwork_client_status_text(status);
            return false;
        }
        // The host's MIDI is the instance's one port each way, as Sonic Pi names it.
        clockwork_embed_midi_ports(m_embed, MIDI_PORT, MIDI_PORT);
        ClockworkCore* core = clockwork_client_core(clockwork_embed_client(m_embed));
        ClockworkClient* own = clockwork_client_open_memory(clockwork_lanes_base(core),
                                                            clockwork_arena_header(core)->arena_bytes, &status);
        // Offline the front starts no threads: its file work and its replies are done in the render call
        // (service, collect), in one fixed order, so a load takes the same number of buffers on every run.
        m_offline = offline;
        m_front = own ? supersonic_commands_open(own, m_offline ? 0 : 1) : nullptr;
        if (!m_front)
        {
            *why = std::string("the engine's front did not start: ") + clockwork_client_status_text(status);
            close();
            return false;
        }
        // The page's copies (copy): a handle of their own, one handle for one thread
        m_reader = clockwork_client_open_memory(clockwork_lanes_base(core), clockwork_arena_header(core)->arena_bytes, &status);
        if (!m_reader)
        {
            *why = std::string("the engine cannot be read: ") + clockwork_client_status_text(status);
            close();
            return false;
        }
        m_heard = std::move(heard);
        m_rate = rate;
        m_maxFrames = maxFrames;
        m_group = group;
        m_quit = false;
        if (!m_offline) m_thread = std::thread([this] { replies(); });
        return true;
    }

    bool reconfigure(double rate, uint32_t maxFrames)
    {
        ClockworkEmbedConfig c{};
        c.struct_bytes = sizeof c;
        c.sample_rate = rate;
        c.output_channels = OUTPUT_CHANNELS;
        c.input_channels = INPUT_CHANNELS;
        c.max_render_frames = maxFrames;
        if (!m_embed || clockwork_embed_reconfigure(m_embed, &c) != CLOCKWORK_OK) return false;
        format(rate, maxFrames);
        return true;
    }

    // Sets the sample rate and buffer size that restart() attaches the next engine with.
    void format(double rate, uint32_t maxFrames)
    {
        m_rate = rate;
        m_maxFrames = maxFrames;
    }

    // Closes the engine and attaches a new one, with the format, group and reply callback of the one it replaces and
    // its clock starting at timeOrigin. Used after the engine has trapped (fault). Call it only while the render
    // thread is not calling the engine (SpInstance::engineDown). On failure there is no engine: render() must not
    // be called again, and the functions for other threads do nothing.
    bool restart(double timeOrigin, std::string* why)
    {
        Heard heard = m_heard;
        close();
        return attach(m_rate, m_maxFrames, timeOrigin, m_offline, m_group, std::move(heard), why);
    }

    // Returns why the engine stopped (clockwork_embed_fault: its module trapped), or null while it runs. Called on
    // the render thread after each render.
    const char* fault() const { return m_embed ? clockwork_embed_fault(m_embed) : nullptr; }

    // For tests: makes the engine's module trap during its next block. Any thread.
    void breakForTest()
    {
        std::lock_guard<std::mutex> lk(m_embedMutex);
        if (m_embed) clockwork_embed_test_trap(m_embed);
    }

    double rate() const { return m_embed ? clockwork_embed_sample_rate(m_embed) : m_rate; }

    // The audio thread: the host's own time for the next render's first frame, where it gives one. It tells the
    // engine which of the host's audio cycles the render is in, when it joins its group's clock.
    void stamp(double seconds) { clockwork_embed_stamp(m_embed, seconds); }
    // The engine's time for the frame `frames` after the next it will render: 0 is that frame, a render's size is
    // the time the render ends at.
    double time(uint32_t frames) const { return m_embed ? clockwork_embed_time(m_embed, frames) : 0.0; }

    uint32_t render(float* const* out, uint32_t outChannels, const float* const* in, uint32_t inChannels, uint32_t frames)
    {
        return clockwork_embed_render(m_embed, out, outChannels, in, inChannels, frames);
    }

    // The audio thread: a note from the host for a frame of the next render, and after a render what was sent to
    // the host's port in it.
    bool midiIn(const uint8_t* bytes, uint32_t length, uint32_t frame)
    {
        return clockwork_embed_midi_in(m_embed, bytes, length, frame) == CLOCKWORK_OK;
    }
    uint32_t midiOut(ClockworkEmbedMidi* events, uint32_t capacity) { return clockwork_embed_midi_out(m_embed, events, capacity); }
#ifdef SP_MIDI_OUTLETS
    // What has become of the copies of this engine's MIDI sends for Clockwork's MIDI outlets (clockwork_embed.h,
    // "MIDI outlets"): how many were lost because an outlet held too many, how many an outlet missed because the
    // host was not rendering it, and how many outlets that is so of. The engine makes the copies: the instance
    // hands an outlet nothing. All 0 when there is no engine.
    ClockworkEmbedMidiStats midiStats() const
    {
        ClockworkEmbedMidiStats stats{};
        stats.struct_bytes = sizeof stats;
        if (m_embed) clockwork_embed_midi_stats(m_embed, &stats);
        return stats;
    }
#endif

    // The audio thread, before the render it is true at: the host's own transport, each part it says, for the
    // render's first frame. The engine's timeline takes them as it takes a Link peer's; what the host does not say
    // is left as it is.
    void tempo(double bpm) { clockwork_embed_tempo(m_embed, bpm, 0); }
    void meter(int32_t num, int32_t den) { clockwork_embed_meter(m_embed, num, den, 0); }
    void playing(bool on) { clockwork_embed_playing(m_embed, on ? 1 : 0, 0); }
    // Where the host is in its bar, in quarter notes: the timeline's bars are put on the host's.
    void beatInBar(double beat) { clockwork_embed_beat(m_embed, beat, CLOCKWORK_BEAT_REQUEST, 0); }
    // Where the host is in its song, in quarter notes: the timeline's beat is the host's, number and all.
    void songBeat(double beat) { clockwork_embed_beat(m_embed, beat, CLOCKWORK_BEAT_FORCE, 0); }

    // The session's timeline as the engine keeps it. Any thread.
    bool clock(ClockworkClientClock& out)
    {
        out.struct_bytes = sizeof out;
        std::lock_guard<std::mutex> lk(m_embedMutex);
        return m_embed && clockwork_client_clock(clockwork_embed_client(m_embed), &out) == CLOCKWORK_OK;
    }

    // A message or bundle for the engine, through the front: any thread but the audio thread's.
    void send(const uint8_t* data, uint32_t size)
    {
        std::lock_guard<std::mutex> lk(m_sendMutex);
        if (m_front) supersonic_commands_send(m_front, data, size, 1);
    }
    void send(const std::vector<uint8_t>& bytes) { send(bytes.data(), uint32_t(bytes.size())); }
    void send(const osc::Message& m) { send(osc::encode(m)); }

    // A copy of the engine for the page (clockwork_client_copy): with `out` null, the bytes it takes.
    uint32_t copy(uint32_t parts, const uint32_t* words, uint32_t count, void* out, uint32_t bytes)
    {
        static_assert(sizeof(ClockworkCopyWant) == 3 * sizeof(uint32_t), "a want is three u32 (copy.js encodeWants)");
        const auto* wants = reinterpret_cast<const ClockworkCopyWant*>(words);
        std::lock_guard<std::mutex> lk(m_readMutex);
        if (!m_reader) return 0;
        if (!out) return clockwork_client_copy_bytes(m_reader, parts, wants, count);
        return clockwork_client_copy(m_reader, parts, wants, count, out, bytes);
    }

    // The thread ends, then the front, then the engine: the front's handle is over the engine's memory.
    void close()
    {
        {
            std::lock_guard<std::mutex> lk(m_readMutex);
            if (m_reader) clockwork_client_close(m_reader);
            m_reader = nullptr;
        }
        if (m_thread.joinable())
        {
            m_quit = true;
            clockwork_client_wake(clockwork_embed_client(m_embed));
            m_thread.join();
        }
        {
            std::lock_guard<std::mutex> lk(m_sendMutex);
            if (m_front) supersonic_commands_close(m_front);
            m_front = nullptr;
        }
        // m_embedMutex: clock() and breakForTest() read m_embed on other threads, and restart() closes the engine
        // while those threads are running.
        std::lock_guard<std::mutex> lk(m_embedMutex);
        if (m_embed) clockwork_embed_close(m_embed);
        m_embed = nullptr;
    }

private:
    // Sleeps until the engine says something, then takes what it and the front have said.
    // Live: a thread of the engine's own waits for replies and hands them on.
    void replies()
    {
        ClockworkClient* waiter = clockwork_embed_client(m_embed);
        uint32_t seen = 0;
        while (!m_quit.load())
        {
            clockwork_client_wait(waiter, &seen, 100);
            collect();
            if (m_afterReplies) m_afterReplies();
        }
    }

    // Every reply waiting, handed on: from the engine and from the front.
    void collect()
    {
        std::lock_guard<std::mutex> one(m_collectMutex);
        collectHeld();
    }

public:
    // Offline only, on the thread that renders. Before a buffer: the file work asked for so far (reading and
    // decoding samples and synthdefs), done here and now. After it: the replies that buffer produced.
    void service()
    {
        if (m_offline && m_front) supersonic_commands_run_pending(m_front);
    }
    void collectOffline()
    {
        if (!m_offline) return;
        collect();
        if (m_afterReplies) m_afterReplies();
    }
    // Exporting, on the thread that renders: nothing else hands on the engine's replies while the lock is held, from
    // before the code due in a buffer runs until the buffer is rendered and the clock moved past it. Then
    // collectHeld() hands on what it produced, so that the code due in the next buffer has it, at one time on every
    // run. Live, the engine's own thread hands them on, and may be some buffers behind.
    std::unique_lock<std::mutex> holdReplies() { return std::unique_lock<std::mutex>(m_collectMutex); }
    // collect(), for a caller that holds m_collectMutex.
    void collectHeld()
    {
        ClockworkClientMessage got[64];
        for (;;)
        {
            // copied out under the lock (the bytes are the front's until its next poll), and handed on after:
            // what hears them may send, and the loader sends holding its own lock
            std::vector<std::pair<std::vector<uint8_t>, uint64_t>> batch;
            {
                std::lock_guard<std::mutex> lk(m_sendMutex);
                if (!m_front) return;
                const uint32_t n = supersonic_commands_poll(m_front, got, 64);
                for (uint32_t k = 0; k < n; k++)
                    batch.emplace_back(std::vector<uint8_t>(got[k].bytes, got[k].bytes + got[k].length), got[k].ntp);
            }
            for (const auto& [bytes, ntp] : batch) m_heard(bytes.data(), uint32_t(bytes.size()), ntp);
            if (batch.size() < 64) break;
        }
    }
    // Called after each batch of replies has been handed on, on the thread that collected them (the engine's own
    // when live, at least every 100 ms; the rendering thread when offline, after every buffer). Set before attach.
    void afterReplies(std::function<void()> work) { m_afterReplies = std::move(work); }

private:
    bool m_offline = false;
    std::function<void()> m_afterReplies;

    ClockworkEmbed* m_embed = nullptr;
    SupersonicCommands* m_front = nullptr;
    ClockworkClient* m_reader = nullptr;   // the page's copies, on the page's thread
    Heard m_heard;
    std::mutex m_collectMutex;
    std::mutex m_sendMutex;
    std::mutex m_readMutex;
    std::mutex m_embedMutex;   // m_embed, for clock(), breakForTest() and close()
    // The arguments of the last attach(), updated by reconfigure() and format(). restart() attaches with them.
    double m_rate = 0.0;
    uint32_t m_maxFrames = 0;
    uint64_t m_group = 0;
    std::thread m_thread;
    std::atomic<bool> m_quit{ false };
};

} // namespace


struct SpInstance final : AssetLoader
{
    enum class Load { Pending, Ready, Failed };

    std::string synthdefDir, samplesDir, buffersDir;
    Engine engine;
    RuntimeHost runtime;

    std::mutex listenMutex;   // held for each call to the listener
    SpInstanceListener listener = nullptr;
    void* listenerCtx = nullptr;

    // This instance's number in the process, for the plugin's file log (log.rs): 1, 2, ... as they are made.
    const unsigned number = nextNumber++;
    static inline std::atomic<unsigned> nextNumber{ 1 };

    // MIDI to the host, counted on the render thread: midiToHost adds up the events sp_instance_midi_out returns, and
    // midiDropped the ones the shell then dropped (sp_instance_midi_dropped). logMidiDropped logs the first drop, and
    // finish logs both totals.
    std::atomic<uint64_t> midiToHost{ 0 };
    std::atomic<uint64_t> midiDropped{ 0 };
    std::atomic<bool> loggedMidiDropped{ false };

    // The messages to the engine that SuperSonic refused because the engine's queue was full: heard() counts them
    // and logSendsDropped() shows the count. Both run on the Engine's reply thread (Engine::replies), or on the
    // render thread when offline. sendsDroppedShown is the count the last error gave, and sendsDroppedShownAt is the
    // audio time of that error (now()), or less than 0 before the first.
    uint32_t sendsDropped = 0, sendsDroppedShown = 0;
    // The id of the question the runtime last asked about the clock (Deps::askSettled): a refusal names no id.
    std::atomic<int> settleAsked{ 0 };
    double sendsDroppedShownAt = -1.0;

    // What an editor that opens later is told of what came before it (sp_instance_earlier): the Log pane's lines and
    // cues, the System log's, and the starts of the threads still running, so that their lines keep their names. Each
    // carries its place in what this instance has said (instance.h), as does everything said live that could be kept,
    // so a page told both shows each once. Said in that order: the numbers are taken and said under keptMutex.
    struct Kept { uint64_t seq; uint32_t kind; std::vector<uint8_t> bytes; };
    static constexpr size_t KEPT_MOST = 2000;
    std::mutex keptMutex;
    uint64_t nextSeq = 1;
    std::deque<Kept> kept;
    std::map<int64_t, Kept> running;   // the start of each thread still running, by its uid
    std::map<int64_t, Kept> scopes;    // and the last scope it made (its fx_scope_out's record), if it made one

    std::mutex loadMutex;
    std::map<std::string, Load> synthdefs;   // by name
    std::set<std::string> builtins;          // synthdefs/, loaded whole at the start
    struct PendingDef { std::string name, path; uint32_t askedAt; };
    std::deque<PendingDef> pendingDefs;      // /d_load, in the order asked
    std::map<int, Load> buffers;             // by bufnum
    std::map<int, std::string> bufferFiles;
    // rebuilds counts engine rebuilds; sp_instance_reconfigure increments it when the sample rate changes. Each load
    // records the count when it is sent: builtinsAskedAt for the /d_loadDir, PendingDef::askedAt for a /d_load,
    // bufferAskedAt for a /b_allocRead. If a rebuild interrupts a load, the front answers it with /fail ("the engine
    // was rebuilt while ... was loading"). doneOrFail resends a failed load whose count is older than rebuilds instead
    // of reporting it. The new engine keeps the synthdefs and samples committed before the rebuild, so the resend only
    // adds the rest. A load that fails after being sent since the latest rebuild is a real failure and is reported.
    uint32_t rebuilds = 0;
    uint32_t builtinsAskedAt = 0;
    std::map<int, uint32_t> bufferAskedAt;
    bool rebuilding = false;   // sp_instance_reconfigure is rebuilding the engine
    // The path of every synthdef sent with /d_load, by name. restartEngine() sends them to the new engine, which
    // /d_loadDir does not do for a synthdef outside synthdefs/. Protected by loadMutex.
    std::map<std::string, std::string> defPaths;

    // Restart after a trap. An engine whose module has trapped does not run again (Engine::fault).
    //   1. sp_instance_render sets engineDown when Engine::fault() is set after a render. While engineDown is set
    //      the render thread outputs silence and does not call the engine, and the instance's clock does not move.
    //   2. Live, the afterReplies callback sees engineDown and calls stopForRestart(), once (restartPosted).
    //      Offline, sp_instance_render calls it at the start of the next buffer.
    //   3. stopForRestart() stops every run, then calls restartEngine() on the runtime's thread.
    //   4. restartEngine() attaches a new engine, sends every load again and clears engineDown.
    // restartMutex stops sp_instance_reconfigure and restartEngine() changing the engine at the same time.
    std::atomic<bool> engineDown{ false };
    std::atomic<bool> restartPosted{ false };
    std::mutex restartMutex;
    // now() when restartEngine() last attached an engine, and 0 before the first time. The runtime's thread.
    double restartedAt = 0.0;
    // restartEngine() leaves the engine stopped if it traps again within this much rendered time of a restart.
    // Each restart loads every synthdef and sample again, so an engine that traps on one of those loads would
    // otherwise be restarted repeatedly.
    static constexpr double RESTART_SPACING = 10.0;

    // The :piano synth's sample table (buffers/piano-wavetable.wav). The engine has none of its own: the table is read
    // into PIANO_BUFFER as a sample is, handed to the piano with /supersonic/piano/wavetable, which copies it, and the
    // buffer is freed, as the desktop app does at boot (studio.rb load_piano_wavetable). Until it is in, the piano's
    // synthdef counts as loading (synthDefReady), so a note waits for it and is not played silent. A rebuilt engine
    // has no table, and is handed one again (pianoRebuilt). Every message a rebuild catches is answered (Clockwork's
    // docs/RESTARTS.md: /done, /fail, or /clockwork/error naming it), so only the answer to the hand-over sent last
    // says whether the table is in.
    static constexpr int PIANO_BUFFER = 99;   // below every number the runtime gives a sample (scheduler.rb EngineIds)
    static inline const std::string PIANO_SYNTHDEF = "sonic-pi-piano";
    enum class Piano { Reading, Handing, Ready, Failed };
    Piano piano = Piano::Reading;
    uint32_t pianoAskedAt = 0;   // rebuilds, when the table was last asked to be read
    int pianoHandsOut = 0;       // hand-overs sent and not yet answered

    std::vector<double> lastTable;           // the process table as last said (tableMutex): written on the runtime's thread, said again to an editor that opens
    std::mutex tableMutex;
    // Whose each run is, as the page that started it said (sp_instance_run_as): a label the instance only keeps,
    // for an editor that opens later to be told (SP_SAYS_OWNER). The newest MAX_OWNERS runs' labels: a run that
    // old and still going is told with no owner, as a run started with none is.
    static constexpr size_t MAX_OWNERS = 64;
    std::vector<std::pair<int32_t, std::string>> owners;   // (ownersMutex) in the order the runs started
    std::mutex ownersMutex;
    void sayOwner(int32_t job, const std::string& label)
    {
        std::vector<uint8_t> said(sizeof job + label.size());
        std::memcpy(said.data(), &job, sizeof job);
        if (!label.empty()) std::memcpy(said.data() + sizeof job, label.data(), label.size());
        say(SP_SAYS_OWNER, said.data(), said.size());
    }
    std::atomic<double> warpMs{ 0.0 };       // the global time warp, as last set (sp_instance_time_warp)
    // Volume and Drive as an editor last set them (sp_instance_volume, sp_instance_drive), for a runtime started again;
    // below 0 while no editor has
    std::atomic<double> volume{ -1.0 };
    std::atomic<double> driveGain{ -1.0 };
    std::atomic<bool> alignBars{ true };     // the instance's beat follows its host's, and not its tempo alone
    std::atomic<bool> hostSaid{ false };     // a host has said its transport, and the runtime has taken it
#ifdef SP_MIDI_OUTLETS
    uint64_t outletsDropped = 0;   // the engine's count as logOutlets last showed it
    uint64_t outletsMissed = 0;    // the engine's count as logOutlets last read it
    bool outletIdle = false;       // logOutlets has said that an outlet is not running, and not yet that it is again
#endif
    std::atomic<double> ahead{ AHEAD_LEAST };    // the schedule-ahead time the runtime has (setSchedAhead)
    std::atomic<bool> transportGiven{ false };   // sp_instance_transport has been called (the audio thread sets it)
    std::atomic<bool> playingGiven{ false };     // and the host has said whether it plays
    // The instance's time, NTP seconds: the time the audio rendered so far ends at. It starts at an origin (offline,
    // SpInstanceConfig::time_origin_ntp; live, the wall clock as the instance starts) and moves only as the host
    // renders, so a host that renders early, in bursts, or not at all for a while is all the same to it. Until
    // 0.1.0 a live instance read the wall clock here, and in a host that rendered a third of a second early
    // (REAPER, a track not armed) every sound reached the engine after its time. Written by render.
    std::atomic<double> renderedTo{ 0.0 };
    // It is clockBase + framesSinceBase / rate, as the engine's own clock is, so the two agree to the bit for any
    // sizes of buffer: summing each buffer's seconds drifts by a different amount for each size. A new rate starts
    // the count again from the time reached, as the engine's clock carries on from its value (reconfigure).
    double clockBase = 0.0;
    uint64_t framesSinceBase = 0;   // render's alone
    // The time the audio ends at, after a render of `frames`. Render's alone. The engine's clock is read, not worked
    // out again here: an engine that joins its clock group is put on the group's count of frames
    // (clockwork_embed.h), which is not the frames this instance has rendered.
    double timeAfter(uint32_t frames)
    {
        framesSinceBase += frames;
        if (const double time = engine.time(0); time != 0.0) return time;
        return clockBase + static_cast<double>(framesSinceBase) / engine.rate();
    }
    // The time the audio will end at once `frames` more are rendered, by the clock as it is now.
    double timeAhead(uint32_t frames) const
    {
        if (const double time = engine.time(frames); time != 0.0) return time;
        return clockBase + static_cast<double>(framesSinceBase + frames) / engine.rate();
    }
    bool exporting = false;   // sp_instance_exporting: the render thread's
    bool isOffline = false;
    bool offline() const { return isOffline; }
    double now() const { return renderedTo.load(std::memory_order_relaxed); }
    // The time the page was last told (SP_SAYS_CLOCK). The page keeps it going between tellings, so it is told again
    // once the time has moved a twentieth of a second, and not at all while the host renders nothing.
    std::atomic<double> clockSaid{ 0.0 };
    void sayClock(bool whatever)
    {
        const double t = now();
        if (!whatever && t - clockSaid.load(std::memory_order_relaxed) < 0.05) return;
        clockSaid.store(t, std::memory_order_relaxed);
        say(SP_SAYS_CLOCK, &t, sizeof t);
    }
    // The buffers the host's transport starts and stops (sp_instance_armed).
    struct Armed { int buffer, group, parent; double fade; std::string code; };
    std::mutex armedMutex;
    std::vector<Armed> armed;
    double hostBpm = 0;                      // as it was last heard (the engine's thread)
    bool hostPlaying = false;
    std::optional<bool> saidPlaying;         // what the runtime was last told of it, for a program's link_sync

    void say(uint32_t kind, const void* bytes, size_t size)
    {
        std::lock_guard<std::mutex> lk(listenMutex);
        if (listener) listener(listenerCtx, kind, static_cast<const uint8_t*>(bytes), uint32_t(size));
    }
    void say(uint32_t kind, const std::string& text) { say(kind, text.data(), text.size()); }

    // Said with its number first (a little-endian u64), and kept for a later editor unless `keep` says otherwise:
    // Keep::Line for the last KEPT_MOST, Keep::Start for as long as the thread `uid` runs, Keep::Scope with it (the
    // thread's scope: a live loop's, which the page draws beside the loop), Keep::End to let both go.
    enum class Keep { No, Line, Start, Scope, End };
    void sayNumbered(uint32_t kind, const uint8_t* bytes, size_t size, Keep keep, int64_t uid = 0)
    {
        std::lock_guard<std::mutex> lk(keptMutex);
        const uint64_t seq = nextSeq++;
        std::vector<uint8_t> said(8 + size);
        for (int i = 0; i < 8; ++i) said[size_t(i)] = uint8_t(seq >> (8 * i));
        if (size) std::memcpy(said.data() + 8, bytes, size);
        if (keep == Keep::Line)
        {
            kept.push_back({ seq, kind, std::vector<uint8_t>(bytes, bytes + size) });
            if (kept.size() > KEPT_MOST) kept.pop_front();
        }
        else if (keep == Keep::Start) running[uid] = { seq, kind, std::vector<uint8_t>(bytes, bytes + size) };
        else if (keep == Keep::Scope) scopes[uid] = { seq, kind, std::vector<uint8_t>(bytes, bytes + size) };
        else if (keep == Keep::End) { running.erase(uid); scopes.erase(uid); }
        say(kind, said.data(), said.size());
    }

    // A line for the System log, under `kind`'s tab (instance.h), and for the plugin's file log with its source
    void line(uint32_t kind, const std::string& source, const std::string& text)
    {
        sp_log_line(number, (source + text).c_str());
        sayNumbered(kind, reinterpret_cast<const uint8_t*>(text.data()), text.size(), Keep::Line);
    }
    void log(const std::string& text) { line(SP_SAYS_LOG, "", text); }
    void engineLine(const std::string& text) { line(SP_SAYS_ENGINE, "engine: ", text); }
    void runtimeLine(const std::string& text) { line(SP_SAYS_RUNTIME, "runtime: ", text); }
    // a line the player must see, in the file log too
    void error(const std::string& text)
    {
        sp_log_line(number, ("error: " + text).c_str());
        say(SP_SAYS_ERROR, text);
    }

    // Stall measurements for logStalls(), written by sp_instance_render(): the longest render call and the longest
    // gap between render calls since logStalls() last read them, and the duration of the last buffer.
    std::atomic<uint64_t> longestRenderNs{ 0 }, longestGapNs{ 0 }, bufferNs{ 0 };
    std::optional<std::chrono::steady_clock::time_point> renderEnded;   // render thread only
    static void keepLongest(std::atomic<uint64_t>& longest, std::chrono::steady_clock::duration took)
    {
        const uint64_t ns = static_cast<uint64_t>(std::chrono::duration_cast<std::chrono::nanoseconds>(took).count());
        if (ns > longest.load(std::memory_order_relaxed)) longest.store(ns, std::memory_order_relaxed);
    }
    // Used only by logStalls(): the longest value of each kind since the last log line, and when that line was logged
    uint64_t stalledRender = 0, stalledGap = 0, stalledRuntime = 0;
    std::optional<std::chrono::steady_clock::time_point> stallLogged;

    // Logs stalls that can cause a gap in the sound: a long render call, a long gap between render calls, and a
    // runtime thread that is overdue to wake (RuntimeHost::overdue). At most one line per kind per second, with
    // the longest value since the previous line. Engine::afterReplies calls it, so it never runs on the render
    // thread. Does nothing offline, where rendering is not in real time.
    void logStalls()
    {
        if (isOffline) return;
        stalledRender = std::max(stalledRender, longestRenderNs.exchange(0, std::memory_order_relaxed));
        stalledGap = std::max(stalledGap, longestGapNs.exchange(0, std::memory_order_relaxed));
        stalledRuntime = std::max(stalledRuntime, static_cast<uint64_t>(runtime.overdue() * 1e9));
        const auto now = std::chrono::steady_clock::now();
        if (stallLogged && now - *stallLogged < std::chrono::seconds(1)) return;
        const uint64_t least = std::max(STALL_NS, 2 * bufferNs.load(std::memory_order_relaxed));
        const auto ms = [](uint64_t ns) { return std::to_string((ns + 500'000) / 1'000'000); };
        if (stalledRender >= least) log("render call took " + ms(stalledRender) + " ms");
        if (stalledGap >= least) log(ms(stalledGap) + " ms between render calls");
        if (stalledRuntime >= least) runtimeLine("wake overdue by " + ms(stalledRuntime) + " ms");
        if (stalledRender >= least || stalledGap >= least || stalledRuntime >= least) stallLogged = now;
        stalledRender = stalledGap = stalledRuntime = 0;
    }

    // Logs one line the first time the shell drops MIDI because the host has no MIDI output
    // (sp_instance_midi_dropped). Engine::afterReplies calls it, so it never runs on the render thread.
    void logMidiDropped()
    {
        if (midiDropped.load(std::memory_order_relaxed) == 0 || loggedMidiDropped.exchange(true)) return;
        log(std::string(sp_log_format()) == "AU"
                ? "MIDI out isn't working: Ableton Live takes no MIDI from Audio Units, and this host may not either. Use the VST3 for MIDI out."
                : "MIDI out isn't working: the host hasn't connected the plugin's MIDI output.");
    }

    // Shows the player how many messages to the engine were dropped because the engine's queue was full (heard()
    // counts them): one error a second of audio at most, giving the drops since the last error and the drops since
    // the instance started. Engine::afterReplies calls it.
    void logSendsDropped()
    {
        if (sendsDropped == sendsDroppedShown) return;
        const double time = now();
        if (sendsDroppedShownAt >= 0.0 && time - sendsDroppedShownAt < 1.0) return;
        const uint32_t dropped = sendsDropped - sendsDroppedShown;
        error(std::to_string(dropped) + (dropped == 1 ? " message" : " messages")
              + " to SuperSonic dropped: its ring buffer was full (" + std::to_string(sendsDropped) + " since start)");
        sendsDroppedShown = sendsDropped;
        sendsDroppedShownAt = time;
    }

    // A program's MIDI, out through the engine, as the web's page sends it (main.js midiSend): the record's message
    // as "/clockwork/midi/out/<kind> <port> <channel> <values…>", for the engine to hold to the moment it should
    // sound ("/clockwork/schedule <time> <the message>"). The engine gives a send for the host's port back to the
    // host with its frame (sp_instance_midi_out). The record: uid, time, job, line, t, beat, path, [port, values…].
    void midiSend(const osc::Message& m)
    {
        static const std::map<std::string, const char*> verbs = {
            { "/note_on", "note_on" }, { "/note_off", "note_off" }, { "/control_change", "control_change" },
            { "/aftertouch", "poly_pressure" }, { "/program_change", "program_change" },
            { "/channel_pressure", "channel_pressure" }, { "/pitch_bend", "pitch_bend" },
            { "/clock", "clock" }, { "/start", "start" }, { "/stop", "stop" }, { "/continue", "continue" }, { "/raw", "raw" },
        };
        const osc::Value* list = m.arg(7);
        if (!list || list->type != osc::Value::Array || list->a.empty()) return;
        const std::string path = m.strArg(6);
        const double at = m.numArg(1);
        const auto& args = list->a;
        const std::string port = args[0].type == osc::Value::String ? args[0].s : std::to_string(args[0].i);
        const auto number = [&](size_t k) { return k < args.size() ? (args[k].type == osc::Value::Int32 || args[k].type == osc::Value::Int64 ? double(args[k].i) : args[k].d) : 0.0; };
        const auto sendAt = [&](double time, const char* verb, const std::vector<int32_t>& values) {
            midiAt(time, verb, port, values);
        };
        if (path == "/clock_beat")
        {
            // a beat of clock is 24 ticks across the beat
            const double beat = number(1) / 24.0;
            for (int i = 0; i < 24; ++i) sendAt(at + beat * i, "clock", {});
            return;
        }
        const auto verb = verbs.find(path);
        if (verb == verbs.end()) return;
        const std::string kind = verb->second;
        std::vector<int32_t> values;
        if (kind == "raw") for (size_t k = 1; k < args.size(); ++k) values.push_back(int32_t(number(k)));
        else if (kind != "clock" && kind != "start" && kind != "stop" && kind != "continue")
            // the channel as it is here, -1 for every channel, then the message's values
            for (size_t k = 1; k < args.size(); ++k) values.push_back(int32_t(std::lround(number(k))));
        sendAt(at, kind.c_str(), values);
    }

    // Schedule "/clockwork/midi/out/<verb> <port> <values…>" in the engine for `time` (NTP seconds). The engine
    // copies it to the MIDI outlets of this host that send its channel.
    void midiAt(double time, const char* verb, const std::string& port, const std::vector<int32_t>& values)
    {
        osc::Message out(std::string("/clockwork/midi/out/") + verb);
        out.addStr(port);
        for (int32_t v : values) out.addInt(v);
        const double secs = std::floor(time);
        const uint64_t timetag = (uint64_t(secs) << 32) | uint64_t(std::llround((time - secs) * 4294967296.0) & 0xFFFFFFFF);
        engine.send(osc::Message("/clockwork/schedule").add(osc::Value::int64(int64_t(timetag))).add(osc::Value::blob(osc::encode(out))));
    }

#ifdef SP_MIDI_OUTLETS
    // What the MIDI outlets of its host did with this instance's MIDI. Engine::afterReplies calls it.
    //
    // One the host is not rendering misses what it is sent, which is the host's or the player's doing and no fault
    // of the program's: a line in the log when it first misses a message, and another when no outlet is idle.
    // Messages lost because an outlet held too many are an error the player is shown: the drops since the last.
    void logOutlets()
    {
        const ClockworkEmbedMidiStats stats = engine.midiStats();
        if (!outletIdle && stats.outlet_missed > outletsMissed)
        {
            outletIdle = true;
            log("Sonic Pi Tap isn't running in your DAW, so it isn't sending MIDI. Check it's switched on.");
        }
        else if (outletIdle && stats.outlets_idle == 0)
        {
            outletIdle = false;
            log("Sonic Pi Tap is running again.");
        }
        outletsMissed = stats.outlet_missed;

        const uint64_t dropped = stats.outlet_dropped;
        if (dropped <= outletsDropped) return;
        const uint64_t more = dropped - outletsDropped;
        outletsDropped = dropped;
        error(std::to_string(more) + (more == 1 ? " MIDI message" : " MIDI messages")
              + " to a Sonic Pi Tap dropped: it holds 1024 at once");
    }
#endif

    // A message from one of the host's MIDI ports ("/clockwork/midi/in/<kind> <port> <channel> <values…> <when>")
    // is a cue at the address Sonic Pi knows it by, "/midi:<port>:<channel>/<kind>", its values the message's (the
    // web's live-worker.js midiIn). `when` is the frame the host gave the message for, on the engine's clock, and the
    // cue happens then: this is called once the whole buffer has been rendered.
    void midiIn(const osc::Message& m)
    {
        const std::string kind = m.address.substr(std::strlen(MIDI_IN));
        if (kind.empty() || kind == "clock_bpm" || m.args.size() < 2 || m.args[0].type != osc::Value::String
            || (m.args[1].type != osc::Value::Int32 && m.args[1].type != osc::Value::Int64))
            return;   // a tempo from a clock, or a message with no channel: no Sonic Pi address
        std::vector<osc::Value> values;
        std::optional<double> when;
        for (size_t k = 2; k < m.args.size(); ++k)
        {
            if (m.args[k].type == osc::Value::TimeTag) when = m.args[k].d;
            else values.push_back(m.args[k]);
        }
        runtime.cue("/midi:" + m.args[0].s + ":" + std::to_string(m.args[1].i) + "/" + kind, std::move(values), when);
    }

    // What a game controller did, as the engine said it, goes to the runtime as it came: the cues it names
    // ("/gamepad:<pad>/button/<name>/down" and the rest) are said in one place for every Sonic Pi (the server's
    // gamepad_cues.rb, compiled into the runtime), so nothing here names one. The time each message ends with is left
    // off: it is on the computer's clock, and the engine's, which cues are timed by, is a count of rendered frames.
    void padIn(const osc::Message& m)
    {
        std::vector<osc::Value> values;
        for (const auto& v : m.args)
            if (v.type != osc::Value::TimeTag) values.push_back(v);
        runtime.gamepad(m.address, std::move(values));
    }

    // A record (gui-stream.js reads it): kept if it is a line of the Log pane, a cue, a thread's start or end, or
    // a thread's scope. A scope is a synth record whose synth (its seventh argument: the thread's uid, the time, the
    // job and the line, then the sound's time and beat, come first) is the scope's.
    void record(const osc::Message& m)
    {
        const auto bytes = osc::encode(m);
        const std::string kind = m.address.rfind("/sonic-pi/", 0) == 0 ? m.address.substr(10) : "";
        if (kind == "midi") midiSend(m);
        const Keep keep = (kind == "output" || kind == "log" || kind == "cue") ? Keep::Line
                        : kind == "thread_start" ? Keep::Start
                        : kind == "thread_end" ? Keep::End
                        : (kind == "synth" && m.args.size() > 6 && m.args[6].type == osc::Value::String && m.args[6].s == "sonic-pi-fx_scope_out") ? Keep::Scope
                                               : Keep::No;
        sayNumbered(SP_SAYS_RECORD, bytes.data(), bytes.size(), keep, m.intArg(0));
    }

    // A thread that is stopped (a run's stop, a group's, Stop) sends no thread_end: only one that runs to its end
    // does (scheduler.rb). So what is kept for a running thread is also let go when the table no longer has the
    // thread running, sleeping or waiting, or an editor that opens later would be told of threads long stopped, and
    // the two maps would only grow. A thread's row has kind 1 to 5 and, while it goes, state 0 (running), 1 (sleeping)
    // or 2 (waiting) (web/runtime.js PROCESS_FIELDS). Called with tableMutex.
    void forgetStopped()
    {
        using F = RuntimeHost::Field;
        std::set<int64_t> going;
        for (size_t i = 0; i + F::FieldCount <= lastTable.size(); i += F::FieldCount)
            if (lastTable[i + F::Kind] >= 1 && lastTable[i + F::Kind] <= 5 && lastTable[i + F::State] <= 2) going.insert(int64_t(lastTable[i + F::Uid]));
        std::lock_guard<std::mutex> lk(keptMutex);
        std::erase_if(running, [&](const auto& k) { return !going.count(k.first); });
        std::erase_if(scopes, [&](const auto& k) { return !going.count(k.first); });
    }

    // What came before, for an editor that has just opened: SP_SAYS_EARLIER, each its kind (a byte), its number and
    // what was said, in the order said
    void earlier()
    {
        std::lock_guard<std::mutex> lk(keptMutex);
        std::vector<const Kept*> all;
        for (const auto& [uid, k] : running) all.push_back(&k);
        for (const auto& [uid, k] : scopes) all.push_back(&k);
        for (const auto& k : kept) all.push_back(&k);
        std::sort(all.begin(), all.end(), [](const Kept* a, const Kept* b) { return a->seq < b->seq; });
        for (const Kept* k : all)
        {
            std::vector<uint8_t> said(9 + k->bytes.size());
            said[0] = uint8_t(k->kind);
            for (int i = 0; i < 8; ++i) said[size_t(1 + i)] = uint8_t(k->seq >> (8 * i));
            if (!k->bytes.empty()) std::memcpy(said.data() + 9, k->bytes.data(), k->bytes.size());
            say(SP_SAYS_EARLIER, said.data(), said.size());
        }
    }


    bool start(const SpInstanceConfig& cfg, std::string* why)
    {
        sp_log_line(number, "starts");
        const std::string res = cfg.resources ? cfg.resources : "";
        synthdefDir = res + "/synthdefs";
        samplesDir = res + "/samples";
        buffersDir = res + "/buffers";
        isOffline = cfg.time_origin_ntp != 0.0;
        clockBase = isOffline ? cfg.time_origin_ntp : ntpNow();
        renderedTo.store(clockBase, std::memory_order_relaxed);
        // The engine sends a notice when its timeline moves, and a host whose first tempo is the timeline's starting
        // 120 moves nothing: no notice comes, and the runtime would stay at Sonic Pi's own 60. So until the runtime
        // has the host's timeline, look for it directly whenever replies are collected.
        engine.afterReplies([this] {
            // Live only. Offline, sp_instance_render calls stopForRestart() at the start of the next buffer.
            if (!isOffline && engineDown.load(std::memory_order_acquire) && !restartPosted.exchange(true)) stopForRestart();
            sayClock(false);
            if (transportGiven.load(std::memory_order_relaxed) && !hostSaid.load()) timelineMoved();
            logSendsDropped();
            logMidiDropped();
#ifdef SP_MIDI_OUTLETS
            logOutlets();
#endif
            logStalls();
        });
        // A live instance is in the group every instance in this process is in. An offline one is in the group it
        // was given, and in none when it was given none.
        const uint64_t group = cfg.group != 0 ? cfg.group : isOffline ? 0 : HOST_GROUP;
        if (!engine.attach(cfg.sample_rate, cfg.max_frames ? cfg.max_frames : 4096, clockBase, isOffline, group,
                           [this](const uint8_t* d, uint32_t n, uint64_t ntp) { heard(d, n, ntp); }, why))
            return false;
        // An engine that joins a group whose clock is running starts from the others' time, not from its own origin.
        if (const double time = engine.time(0); time != 0.0)
        {
            clockBase = time;
            renderedTo.store(clockBase, std::memory_order_relaxed);
        }

        // The timeline's moves (the host's tempo, its bars, playing or stopped) are said only to a client that
        // asked to hear them (heard: /clockwork/clock/notify/…).
        engine.send(osc::Message("/clockwork/clock/notify/subscribe"));
        // And what the host's MIDI port sends is said only to a client that asked to hear it (heard: MIDI_IN).
        engine.send(osc::Message("/clockwork/midi/notify/subscribe"));
        // And what a game controller does (heard: PAD_IN, PAD_DEVICES). An engine with none refuses the request.
        if (!isOffline) engine.send(osc::Message("/clockwork/gamepad/notify/subscribe"));
        // And each node's start, end, pause, resume and move (/n_go, /n_end, /n_off, /n_on, /n_move), and each node
        // scsynth fails to make (/supersonic/node/refused). scsynth sends these only to a client that has sent
        // /notify. nodeReport() reads them.
        engine.send(osc::Message("/notify").addInt(1));

        // Every built-in synthdef, as the desktop app starts with them: /d_loadDir through the front, which says
        // /done once they are all in. A sound that wants one before then waits for it.
        {
            std::lock_guard<std::mutex> lk(loadMutex);
            for (const auto& name : synthdefNames()) { builtins.insert(name); synthdefs[name] = Load::Pending; }
        }
        engine.send(osc::Message("/d_loadDir").addStr(synthdefDir));
        {
            std::lock_guard<std::mutex> lk(loadMutex);
            readPiano();
        }

        RuntimeHost::Deps deps;
        deps.now = [this] { return now(); };
        deps.stepped = offline();   // offline, render moves the runtime's time (sp_instance_render)
        deps.engineReportsNodes = true;   // heard() passes them in: a sound is over when the engine reports its end
        deps.send = [this](const std::vector<uint8_t>& b) { engine.send(b); };
        // A run waits for the engine to say its clock has settled (heard: SETTLED_WAIT).
        deps.askSettled = [this](int ask) {
            settleAsked.store(ask, std::memory_order_relaxed);
            engine.send(osc::Message(SETTLED_WAIT).add(osc::Value::int32(ask)));
        };
        deps.loader = this;
        deps.record = [this](const osc::Message& m) { record(m); };
        // what the runtime asks of its host, as the web's page hears it (main.js host): its tab in the System log
        deps.host = [this](const std::string& address, int which, const std::string& name) {
            if (address == "/sonic-pi/synthdef" || address == "/sonic-pi/sample" || address == "/sonic-pi/sample_free")
            {
                const std::string asked = address + "\t" + std::to_string(which) + "\t" + name;
                sp_log_line(number, ("runtime: " + address + " " + std::to_string(which) + " " + name).c_str());
                sayNumbered(SP_SAYS_LOADS, reinterpret_cast<const uint8_t*>(asked.data()), asked.size(), Keep::Line);
            }
            else runtimeLine(address + " " + std::to_string(which) + " " + name);
        };
        deps.late = [this](double secs, const std::string& what) {
            log("late by " + std::to_string(int(secs * 1000)) + " ms: a sound waited on " + what + " loading");
        };
        deps.state = [this](bool running) {
            const uint8_t b = running ? 1 : 0;
            say(SP_SAYS_STATE, &b, 1);
        };
        deps.longPass = LONG_PASS;
        deps.outputs = OUTPUT_CHANNELS;
        deps.log = [this](const std::string& s) { runtimeLine(s.rfind("runtime: ", 0) == 0 ? s.substr(9) : s); };
        // what runs, for the page's status (a card's Stop is live while its run is): after a tick, a stop or a job
        // ending, when it changed
        deps.ticked = [this] {
            auto table = runtime.processTable();
            std::lock_guard<std::mutex> lk(tableMutex);
            if (table == lastTable) return;
            lastTable = std::move(table);
            say(SP_SAYS_TABLE, lastTable.data(), lastTable.size() * sizeof(double));
            forgetStopped();
        };
        deps.stopped = [this](const std::string&, bool again) { runtimeStopped(again); };
        deps.describeSample = [](const std::string& path, SoundFacts& facts) { return sound_files::describe(path, facts); };
        deps.sampleOnsets = [](const std::string& path) { return sound_files::onsets(path); };
        if (!runtime.start({ buffersDir, samplesDir }, std::move(deps), why)) return false;
        // std::to_chars, not std::to_string: to_string uses the process locale, and in a German host's process it wrote
        // "0,200000", which Ruby reads as the array [0, 200000], so the first run raised a TypeError and never started.
        setSchedAhead(cfg.sample_rate, cfg.max_frames ? cfg.max_frames : 4096);
        runtime.setLinkBpm(START_BPM);   // until a host gives its tempo (timelineMoved)
        return true;
    }

    // The schedule-ahead time for a host of these buffers, to the runtime. A change while a program runs moves its
    // sounds by the difference; a host changes its buffers while it is not rendering.
    void setSchedAhead(double rate, uint32_t maxFrames)
    {
        const double secs = schedAhead(rate, maxFrames);
        ahead.store(secs);
        postSchedAhead(secs);
    }

    void postSchedAhead(double secs)
    {
        runtime.post([this, secs] {
            char ahead[32];
            const auto written = std::to_chars(ahead, ahead + sizeof ahead, secs);
            runtime.eval("SonicPi.sched_ahead = " + std::string(ahead, written.ptr));
        });
    }

    // RuntimeHost::Deps::stopped callback, called on the runtime's thread after the host module trapped or the runtime
    // sent something other than a sound it makes. `again` is true if RuntimeHost booted a new runtime. The old
    // runtime's runs are gone, so flush the engine's schedules and free all its nodes (as Stop does, but with no fade),
    // then send the user an error. For a new runtime, call
    // engineLost() so that it creates its groups and mixer again, and set sched_ahead, the time warp, Volume and Drive
    // and the host's tempo and play state on it. RuntimeHost has already logged the trap's reason to the Runtime tab (Deps::log).
    void runtimeStopped(bool again)
    {
        engine.send(osc::Message("/clockwork/sched/flush").addStr("synth"));
        engine.send(osc::Message("/clockwork/sched/flush").addStr("default"));
        engine.send(osc::Message("/g_freeAll").addInt(0));
        error(again ? "The language runtime stopped and has been started again. Code that was running has stopped."
                    : "The language runtime stopped and could not be started again. Close and reopen the plugin to continue.");
        {
            // every run has stopped, and a runtime started again numbers its runs from the start
            std::lock_guard<std::mutex> lk(ownersMutex);
            owners.clear();
        }
        if (!again) return;
        runtime.engineLost();
        postSchedAhead(ahead.load());
        runtime.setTimeWarp(warpMs.load());
        if (const double v = volume.load(); v >= 0) runtime.setVolume(v);
        if (const double g = driveGain.load(); g >= 0) runtime.setDrive(g);
        ClockworkClientClock c{};
        if (!engine.clock(c) || !(c.flags & SC_FLAG_HOST_TIMELINE)) { runtime.setLinkBpm(START_BPM); return; }
        runtime.setLinkGrid(c.bpm, c.beat_origin_ntp);
        if (playingGiven.load(std::memory_order_relaxed))
            runtime.setLinkPlaying(c.is_playing != 0, c.is_playing ? playBegan() : std::nullopt);
    }

    // Step 3 of the restart after a trap (engineDown). Stops every run, as Stop does, and then calls restartEngine()
    // on the runtime's thread. Nothing is sent to free the runs' nodes:
    // the trapped engine takes no messages and the new engine has none of those nodes.
    void stopForRestart()
    {
        runtime.stopAll([this] { restartEngine(); });
    }

    // Step 4 of the restart after a trap. Runs on the runtime's thread. Closes the trapped engine and attaches a new
    // one. The new engine has no synthdefs, samples, piano table or subscriptions, so this sends all of them again,
    // marking each load Pending so that a sound waits for its synthdef or sample as it does when the plugin starts.
    // Then it clears engineDown, the render thread starts calling the new engine, and runtime.engineLost() makes the
    // runtime create its groups and mixer again with the next sound. The host's tempo and play state reach the new
    // engine with the next sp_instance_transport call.
    void restartEngine()
    {
        bool again = false;
        {
            std::lock_guard<std::mutex> restart(restartMutex);
            const char* fault = engine.fault();
            const std::string reason = fault ? fault : "unknown reason";
            std::string why;
            if (restartedAt != 0.0 && now() - restartedAt < RESTART_SPACING)
                why = "it stopped again within " + std::to_string(int(RESTART_SPACING)) + " s of being started";
            else again = engine.restart(now(), &why);
            engineLine(again ? "stopped (" + reason + "): a new one has been started"
                             : "stopped (" + reason + ") and was not started again: " + why);
            if (again)
            {
                // The new engine's clock starts at now(), or at its clock group's time if the group's clock is running.
                clockBase = now();
                if (const double time = engine.time(0); time != 0.0) clockBase = time;
                framesSinceBase = 0;
                renderedTo.store(clockBase, std::memory_order_relaxed);
                restartedAt = clockBase;
                engine.send(osc::Message("/clockwork/clock/notify/subscribe"));
                engine.send(osc::Message("/clockwork/midi/notify/subscribe"));
                if (!isOffline) engine.send(osc::Message("/clockwork/gamepad/notify/subscribe"));
                engine.send(osc::Message("/notify").addInt(1));   // the new engine has no client asking for its reports
                {
                    std::lock_guard<std::mutex> lk(loadMutex);
                    ++rebuilds;
                    builtinsAskedAt = rebuilds;
                    for (const auto& name : builtins) synthdefs[name] = Load::Pending;
                    engine.send(osc::Message("/d_loadDir").addStr(synthdefDir));
                    pendingDefs.clear();
                    for (const auto& [name, path] : defPaths)
                    {
                        synthdefs[name] = Load::Pending;
                        pendingDefs.push_back({ name, path, rebuilds });
                        engine.send(osc::Message("/d_load").addStr(path));
                    }
                    for (auto& [bufnum, load] : buffers)
                    {
                        load = Load::Pending;
                        askForBuffer(bufnum);
                    }
                    pianoHandsOut = 0;
                    readPiano();
                }
                restartPosted.store(false);
                engineDown.store(false, std::memory_order_release);
            }
        }
        error(again ? "The audio stopped and has been started again. Code that was running has stopped."
                    : "The audio stopped and could not be started again. Close and reopen the plugin to continue.");
        if (again) runtime.engineLost();
    }

    // Ends in the order things depend on each other: the runtime (it sends to the engine), then the engine's
    // thread, front and engine. The engine's thread may call into the runtime until it ends; the runtime is
    // stopped by then, and is still there.
    void finish()
    {
        sp_instance_listen(this, nullptr, nullptr);
        runtime.stop();
        engine.close();
        // If the plugin crashes before this, the log has no "ends" line for this instance.
        std::string ends = "ends";
        if (const uint64_t sent = midiToHost.load(); sent > 0)
        {
            ends += ": " + std::to_string(sent) + " MIDI message" + (sent == 1 ? "" : "s") + " to the host";
            if (const uint64_t dropped = midiDropped.load(); dropped > 0)
                ends += ", " + std::to_string(dropped) + " dropped because the host has no MIDI output";
        }
        sp_log_line(number, ends.c_str());
    }

    std::vector<std::string> synthdefNames() const
    {
        std::vector<std::string> names;
        for (const auto& path : listDir(synthdefDir))
        {
            const auto slash = path.find_last_of('/');
            std::string file = slash == std::string::npos ? path : path.substr(slash + 1);
            const std::string ext = ".scsyndef";
            if (file.size() > ext.size() && file.compare(file.size() - ext.size(), ext.size(), ext) == 0)
                names.push_back(file.substr(0, file.size() - ext.size()));
        }
        return names;
    }

    static std::vector<std::string> listDir(const std::string& dir);

    // ── What the runtime needs loaded (its thread) ──────────────────────────

    void loadSynthDef(const std::string& name) override
    {
        std::lock_guard<std::mutex> lk(loadMutex);
        auto it = synthdefs.find(name);
        if (it != synthdefs.end() && it->second != Load::Failed) return;
        const std::string path = synthdefDir + "/" + name + ".scsyndef";
        if (!files::isFile(path))
        {
            synthdefs[name] = Load::Failed;
            // RuntimeHost::pump() still sends the synth, and scsynth replies "SynthDef not found" to each /s_new
            error("The synth " + name + " could not be loaded: nothing found at " + path);
            return;
        }
        synthdefs[name] = Load::Pending;
        defPaths[name] = path;
        pendingDefs.push_back({ name, path, rebuilds });
        engine.send(osc::Message("/d_load").addStr(path));
    }

    void loadSynthDefUrl(const std::string& url) override
    {
        // load_synthdef: a .scsyndef by its path, named for its file
        std::string file = url.substr(0, url.find_first_of("?#"));
        const auto slash = file.find_last_of("/\\");
        if (slash != std::string::npos) file = file.substr(slash + 1);
        std::string name = file.size() > 9 ? file.substr(0, file.size() - 9) : file;
        const std::string path = files::withHome(url);
        std::lock_guard<std::mutex> lk(loadMutex);
        if (!files::isFile(path))
        {
            synthdefs[name] = Load::Failed;
            error("load_synthdef: nothing found at " + url);
            return;
        }
        synthdefs[name] = Load::Pending;
        defPaths[name] = path;
        pendingDefs.push_back({ name, path, rebuilds });
        engine.send(osc::Message("/d_load").addStr(path));
    }

    bool synthDefReady(const std::string& name) override
    {
        std::lock_guard<std::mutex> lk(loadMutex);
        auto it = synthdefs.find(name);
        return it != synthdefs.end() && it->second == Load::Ready && (name != PIANO_SYNTHDEF || piano == Piano::Ready);
    }

    bool synthDefFailed(const std::string& name) override
    {
        std::lock_guard<std::mutex> lk(loadMutex);
        auto it = synthdefs.find(name);
        return (it != synthdefs.end() && it->second == Load::Failed) || (name == PIANO_SYNTHDEF && piano == Piano::Failed);
    }

    // ── The piano's table (loadMutex held, unless said) ─────────────────────

    void readPiano()
    {
        piano = Piano::Reading;
        pianoAskedAt = rebuilds;
        engine.send(osc::Message("/b_allocRead").addInt(PIANO_BUFFER).addStr(buffersDir + "/piano-wavetable.wav").addInt(0).addInt(0));
    }

    void handPiano()
    {
        piano = Piano::Handing;
        ++pianoHandsOut;
        engine.send(osc::Message("/supersonic/piano/wavetable").addInt(PIANO_BUFFER));
    }

    // The engine was rebuilt (sp_instance_reconfigure, once it has): the new one has no table. One that was in is
    // read again, as its buffer was freed; one being handed over is handed to the new engine. One being read is
    // handed over once read: a read the rebuild caught fails, and is read again (pianoRead).
    void pianoRebuilt()
    {
        if (piano == Piano::Ready) readPiano();
        else if (piano == Piano::Handing) handPiano();
    }

    // The table's file read into its buffer, or not (the engine's thread; takes loadMutex)
    void pianoRead(bool ok, const std::string& why)
    {
        {
            std::lock_guard<std::mutex> lk(loadMutex);
            if (piano != Piano::Reading) return;
            if (ok) return handPiano();
            if (pianoAskedAt < rebuilds) return readPiano();
            piano = Piano::Failed;
            engine.send(osc::Message("/b_free").addInt(PIANO_BUFFER));
        }
        pianoFailed(why);
    }

    // A hand-over answered: /done, /fail, or refused by a rebuild (the engine's thread; takes loadMutex)
    enum class Answer { Done, Failed, Refused };
    void pianoAnswered(Answer answer, const std::string& why)
    {
        {
            std::lock_guard<std::mutex> lk(loadMutex);
            if (pianoHandsOut > 0) --pianoHandsOut;
            // a later hand-over is still out, and its answer is the one that counts
            if (pianoHandsOut > 0 || piano != Piano::Handing) return;
            // refused while the engine is rebuilt: pianoRebuilt hands it to the new one
            if (answer == Answer::Refused && rebuilding) return;
            piano = answer == Answer::Done ? Piano::Ready : Piano::Failed;
            engine.send(osc::Message("/b_free").addInt(PIANO_BUFFER));
        }
        if (answer != Answer::Done) return pianoFailed(why);
        log("piano: its samples loaded");
        runtime.synthdefLoaded(PIANO_SYNTHDEF, true);   // the notes waiting for it go
    }

    void pianoFailed(const std::string& why)
    {
        error("The piano's samples could not be loaded: " + why);
        // pump() then sends the queued piano notes, and MdaPiano outputs silence because it has no samples
        runtime.synthdefLoaded(PIANO_SYNTHDEF, false);
    }

    void loadBuffer(int bufnum, const std::string& file) override
    {
        std::lock_guard<std::mutex> lk(loadMutex);
        auto it = buffers.find(bufnum);
        if (it != buffers.end() && it->second != Load::Failed) return;
        buffers[bufnum] = Load::Pending;
        bufferFiles[bufnum] = file;
        askForBuffer(bufnum);
    }

    // A sample as an error names it: one of Sonic Pi's as a program writes it (:bd_haus), another by its file's name.
    std::string sampleLabel(const std::string& file) const
    {
        const std::string name = file.substr(file.find_last_of('/') + 1);
        if (file.compare(0, samplesDir.size() + 1, samplesDir + "/") != 0) return name;
        return ":" + name.substr(0, name.find_last_of('.'));
    }

    // Sends /b_allocRead for bufferFiles[bufnum] and records the rebuild count. Call with loadMutex held.
    void askForBuffer(int bufnum)
    {
        const std::string& file = bufferFiles[bufnum];
        // the studio's random stream, which the runtime names by its file alone (rand_buf)
        const std::string path = file == "rand-stream.wav" ? buffersDir + "/rand-stream.wav" : file;
        bufferAskedAt[bufnum] = rebuilds;
        engine.send(osc::Message("/b_allocRead").addInt(bufnum).addStr(path).addInt(0).addInt(0));
    }

    void freeBuffer(int bufnum, const std::string&) override
    {
        std::lock_guard<std::mutex> lk(loadMutex);
        buffers.erase(bufnum);
        bufferFiles.erase(bufnum);
        bufferAskedAt.erase(bufnum);
        engine.send(osc::Message("/b_free").addInt(bufnum));
    }

    bool bufferReady(int bufnum) override
    {
        std::lock_guard<std::mutex> lk(loadMutex);
        auto it = buffers.find(bufnum);
        return it == buffers.end() || it->second == Load::Ready;   // never asked for here: loaded before
    }

    bool bufferFailed(int bufnum) override
    {
        std::lock_guard<std::mutex> lk(loadMutex);
        auto it = buffers.find(bufnum);
        return it != buffers.end() && it->second == Load::Failed;
    }

    // ── What the engine and the front say (the engine's thread) ─────────────

    // Which of the engine's reports about a node an address is, or none.
    static std::optional<RuntimeHost::NodeReport> nodeReport(const std::string& address)
    {
        using Report = RuntimeHost::NodeReport;
        if (address == "/supersonic/node/refused") return Report::Refused;   // scsynth failed to make the node
        if (address.rfind("/n_", 0) != 0) return std::nullopt;
        if (address == "/n_go") return Report::Go;
        if (address == "/n_end") return Report::End;
        if (address == "/n_on") return Report::On;
        if (address == "/n_off") return Report::Off;
        if (address == "/n_move") return Report::Move;
        return std::nullopt;
    }

    // `ntp` is the engine's time when it wrote the message (NTP 32.32), or 0 for an answer the front made.
    void heard(const uint8_t* data, uint32_t size, uint64_t ntp)
    {
        osc::Packet p;
        if (!osc::decode(data, size, p)) return;
        for (const auto& m : p.messages)
        {
            if (m.address == "/done" || m.address == "/fail") doneOrFail(m);
            // a report about a node goes to the runtime with the engine's time, in seconds as the runtime keeps time
            else if (const auto report = nodeReport(m.address))
                runtime.nodeEvent(*report, int(m.intArg(0)), double(ntp) / 4294967296.0);
            else if (m.address == "/clockwork/clock/notify/tempo" || m.address == "/clockwork/clock/notify/transport")
                timelineMoved();
            // The answer a run waits on (RuntimeHost::Deps::askSettled): the clock has settled. An engine that
            // refuses the question has no answer to wait for, so its refusal starts the run too.
            else if (m.address == SETTLED_REPLY) runtime.clockSettled(int(m.intArg(0)));
            else if ((m.address == "/clockwork/clock/unsupported" || m.address == "/clockwork/error") && m.strArg(0) == SETTLED_WAIT)
            {
                runtime.clockSettled(settleAsked.load(std::memory_order_relaxed));
                engineLine(m.address + " " + m.strArg(0) + " " + m.strArg(1));
            }
            else if (m.address.rfind(MIDI_IN, 0) == 0) midiIn(m);
            else if (m.address.rfind(PAD_IN, 0) == 0 || m.address == PAD_DEVICES) padIn(m);
            else if (m.address == "/clockwork/error" && m.strArg(1) == "ring full")
            {
                // /clockwork/error <address> "ring full" <generation>: SuperSonic had no room in the engine's queue
                // for a message this instance sent, and dropped it (Commands::sendOn; the reason is Clockwork's
                // CLOCKWORK_REFUSED_FULL). A program that floods the engine has thousands refused, so they are
                // counted here and logSendsDropped() shows the count.
                sendsDropped++;
                if (m.strArg(0) == "/supersonic/piano/wavetable") pianoAnswered(Answer::Refused, m.strArg(1));
            }
            else if (m.address == "/clockwork/error" || m.address == "/clockwork/debug")
            {
                std::string text;
                for (const auto& v : m.args) text += (text.empty() ? "" : " ") + (v.type == osc::Value::String ? v.s : v.inspect());
                engineLine(text);
                // /clockwork/error <address> <reason> <generation>: a message the engine had no instance for
                if (m.address == "/clockwork/error" && m.strArg(0) == "/supersonic/piano/wavetable")
                    pianoAnswered(Answer::Refused, m.strArg(1));
            }
        }
    }

    // The session's timeline moved (the host's tempo, its bars, playing or stopped): the runtime takes the grid as
    // the engine now keeps it, and the page hears the tempo.
    void timelineMoved()
    {
        ClockworkClientClock c{};
        if (!engine.clock(c)) return;
        // Only a host's own transport is followed. Until a host has said one the timeline is at its starting
        // state (120 bpm, as a Link session's), which is nobody's tempo: a host with no transport leaves Sonic Pi
        // at the tempo it started at (START_BPM).
        if (!(c.flags & SC_FLAG_HOST_TIMELINE)) return;
        runtime.setLinkGrid(c.bpm, c.beat_origin_ntp);
        const bool playing = c.is_playing != 0;
        const bool first = !hostSaid.exchange(true);
        // Whether it plays, for a program's link_sync, after the grid so a thread that was waiting wakes on the
        // host's beat. Only from a host that says: one that says a tempo alone is never known to play, and
        // link_sync there is link.
        if (playingGiven.load(std::memory_order_relaxed) && saidPlaying != playing)
        {
            saidPlaying = playing;
            runtime.setLinkPlaying(playing, playing ? playBegan() : std::nullopt);
        }
        // the host began to play, or stopped: the armed buffers go with it. Its first word is where it stands, and
        // starts nothing.
        if (!first && playing != hostPlaying) armedFollow(playing);
        if (first || c.bpm != hostBpm || playing != hostPlaying)
        {
            char text[96];
            std::snprintf(text, sizeof text, "the host's tempo: %.2f bpm, %s", c.bpm, playing ? "playing" : "stopped");
            line(SP_SAYS_LOG, "", text);
        }
        hostBpm = c.bpm;
        hostPlaying = playing;
        sayTempo(c.bpm, playing);
    }

    // When the host began to play, for an armed buffer's run, which counts its time from then: the moment less the
    // schedule-ahead time, as a sound is heard that long after its run's time. None when it began over a second
    // ago: the word of it came too late to be the start's.
    std::optional<double> playStart()
    {
        const auto began = playBegan();
        return began ? std::optional<double>(*began - ahead.load()) : std::nullopt;
    }

    // The moment the host began to play, as it sounded. None when it began over a second ago: the word of it came
    // too late to be the start's.
    std::optional<double> playBegan()
    {
        ClockworkClientClock c{};
        const double at = now();
        if (!engine.clock(c) || !(c.flags & SC_FLAG_HOST_TIMELINE) || !c.is_playing) return std::nullopt;
        if (c.is_playing_at_ntp > at || at - c.is_playing_at_ntp >= 1.0) return std::nullopt;
        return c.is_playing_at_ntp;
    }

    // A run, said to the page by its job. Its label, if it has one, is kept with its job once it has started.
    void run(const std::string& code, int group, std::optional<double> at, std::string label = {})
    {
        runtime.run(code, group, [this, label = std::move(label)](int job) {
            const int32_t id = job;
            if (job >= 0 && !label.empty())
            {
                std::lock_guard<std::mutex> lk(ownersMutex);
                if (owners.size() >= MAX_OWNERS) owners.erase(owners.begin());
                owners.emplace_back(id, label);
            }
            say(SP_SAYS_RUN, &id, sizeof id);
        }, at);
    }

    // The host began to play or stopped: each armed buffer runs from the moment it began, or its group stops.
    void armedFollow(bool playing)
    {
        std::vector<Armed> list;
        {
            std::lock_guard<std::mutex> lk(armedMutex);
            list = armed;
        }
        if (list.empty()) return;
        const auto at = playing ? playStart() : std::nullopt;
        for (const Armed& a : list)
        {
            if (!playing)
            {
                runtime.stopGroup(a.group, a.fade);
                continue;
            }
            runtime.groupUnder(a.group, a.parent);
            runtime.run(a.code, a.group, [this, buffer = a.buffer](int job) {
                const int32_t said[2] = { job, buffer };
                say(SP_SAYS_ARMED, said, sizeof said);
            }, at);
        }
        log(std::string("the host ") + (playing ? "plays: " : "stopped: ") + std::to_string(list.size()) + " armed buffer" + (list.size() == 1 ? "" : "s") + (playing ? " run" : " stopped"));
    }

    void sayTempo(double bpm, bool playing)
    {
        const double said[2] = { bpm, playing ? 1.0 : 0.0 };
        say(SP_SAYS_TEMPO, said, sizeof said);
    }

    void doneOrFail(const osc::Message& m)
    {
        const bool ok = m.address == "/done";
        const std::string cmd = m.strArg(0);
        if (!ok) engineLine("/fail " + cmd + " " + m.strArg(1));
        if (cmd == "/d_loadDir")
        {
            {
                std::lock_guard<std::mutex> lk(loadMutex);
                if (!ok && builtinsAskedAt < rebuilds)
                {
                    builtinsAskedAt = rebuilds;
                    engine.send(osc::Message("/d_loadDir").addStr(synthdefDir));
                    log("synthdefs: resending /d_loadDir after the engine was rebuilt");
                    return;
                }
                for (const auto& name : builtins) synthdefs[name] = ok ? Load::Ready : Load::Failed;
            }
            if (!ok) error("Sonic Pi's synths could not be loaded: " + m.strArg(1));
            log(ok ? "synthdefs: " + std::to_string(builtins.size()) + " loaded" : "synthdefs: none loaded");
            runtime.synthdefLoaded("", ok);
            return;
        }
        if (cmd == "/d_load")
        {
            std::string name;
            {
                std::lock_guard<std::mutex> lk(loadMutex);
                if (pendingDefs.empty()) return;
                PendingDef def = pendingDefs.front();
                pendingDefs.pop_front();
                if (!ok && def.askedAt < rebuilds)
                {
                    def.askedAt = rebuilds;
                    engine.send(osc::Message("/d_load").addStr(def.path));
                    pendingDefs.push_back(std::move(def));
                    return;
                }
                name = def.name;
                synthdefs[name] = ok ? Load::Ready : Load::Failed;
            }
            if (!ok) error("The synth " + name + " could not be loaded: " + m.strArg(1));
            runtime.synthdefLoaded(name, ok);
            return;
        }
        if (cmd == "/supersonic/piano/wavetable")
        {
            // /done /supersonic/piano/wavetable ; /fail /supersonic/piano/wavetable why bufnum
            pianoAnswered(ok ? Answer::Done : Answer::Failed, m.strArg(1));
            return;
        }
        if (cmd == "/b_allocRead")
        {
            // /done /b_allocRead bufnum ; /fail /b_allocRead why bufnum
            const int bufnum = int(ok ? m.intArg(1) : m.intArg(2));
            if (bufnum == PIANO_BUFFER) return pianoRead(ok, m.strArg(1));
            {
                std::lock_guard<std::mutex> lk(loadMutex);
                auto it = buffers.find(bufnum);
                if (it == buffers.end()) return;
                if (!ok && bufferAskedAt[bufnum] < rebuilds)
                {
                    askForBuffer(bufnum);
                    return;
                }
                it->second = ok ? Load::Ready : Load::Failed;
                // /fail's fourth argument is "full" when the frames do not fit the memory SuperSonic keeps for samples
                if (!ok) error("The sample " + sampleLabel(bufferFiles[bufnum]) + " could not be loaded: "
                               + (m.strArg(3) == "full" ? "the sample memory is full" : m.strArg(1)) + ".");
            }
            runtime.bufferLoaded(bufnum, ok);
        }
    }
};

std::vector<std::string> SpInstance::listDir(const std::string& dir)
{
    std::vector<std::string> out;
    std::error_code ec;
    for (const auto& e : std::filesystem::directory_iterator(dir, ec))
        if (e.is_regular_file(ec)) out.push_back(e.path().generic_string());
    return out;
}

extern "C" {

SpInstance* sp_instance_new(const SpInstanceConfig* config, char* why, uint32_t whyBytes)
{
    auto fail = [&](const std::string& reason) -> SpInstance* {
        if (why && whyBytes) std::snprintf(why, whyBytes, "%s", reason.c_str());
        return nullptr;
    };
    if (!config || config->struct_bytes < sizeof(SpInstanceConfig) || config->sample_rate <= 0)
        return fail("no configuration");
    auto instance = std::make_unique<SpInstance>();
    std::string reason;
    if (!instance->start(*config, &reason))
    {
        instance->finish();
        return fail(reason);
    }
    return instance.release();
}

void sp_instance_free(SpInstance* instance)
{
    if (!instance) return;
    instance->finish();
    delete instance;
}

int sp_instance_reconfigure(SpInstance* instance, double rate, uint32_t maxFrames)
{
    if (!instance) return 1;
    std::unique_lock<std::mutex> restart(instance->restartMutex);
    if (instance->engineDown.load(std::memory_order_acquire) || instance->engine.fault())
    {
        // The engine has trapped and restartEngine() has not attached a new one yet. clockwork_embed_reconfigure
        // fails on a trapped engine, so store the format: restartEngine() attaches the new engine with it. If the
        // engine trapped in the last buffer the host rendered, the render thread has not set engineDown yet, so set
        // it here: a host does not render during this call.
        instance->engine.format(rate, maxFrames);
        instance->engineDown.store(true, std::memory_order_release);
        restart.unlock();
        instance->setSchedAhead(rate, maxFrames);
        return 0;
    }
    // A new rate always rebuilds the engine: clockwork_embed_reconfigure keeps the instance only if the rate is
    // unchanged or the guest accepts the new one, and scsynth's dsp_reconfigure refuses every change. The rebuilt
    // engine has none of the groups and mixer nodes the runtime made, so call runtime.engineLost(), as the browser
    // does (sonic_pi.js). Synthdefs and samples are assets, so the new engine already has them. Increment rebuilds
    // before reconfiguring: the front can fail an in-flight load as soon as the old instance is gone, and doneOrFail
    // must already see the new count.
    const double before = instance->engine.rate();
    if (rate != before)
    {
        std::lock_guard<std::mutex> lk(instance->loadMutex);
        ++instance->rebuilds;
        instance->rebuilding = true;
    }
    const bool reconfigured = instance->engine.reconfigure(rate, maxFrames);
    if (rate != before)
    {
        // the piano's table is the engine instance's own, and a rebuilt one has none: handed over again
        std::lock_guard<std::mutex> lk(instance->loadMutex);
        instance->rebuilding = false;
        if (reconfigured) instance->pianoRebuilt();
    }
    if (!reconfigured) return 1;
    instance->setSchedAhead(instance->engine.rate(), maxFrames);
    if (instance->engine.rate() != before)
    {
        // the clock carries on from the time reached, counted in the new rate's frames
        instance->clockBase = instance->now();
        instance->framesSinceBase = 0;
        instance->runtime.engineLost();
    }
    // The engine's count of frames starts again with every reconfigure, its clock carrying on from the time reached.
    if (const double time = instance->engine.time(0); time != 0.0)
    {
        instance->clockBase = time;
        instance->framesSinceBase = 0;
    }
    return 0;
}

uint32_t sp_instance_loading(SpInstance* instance)
{
    std::lock_guard<std::mutex> lk(instance->loadMutex);
    uint32_t pending = 0;
    for (const auto& [name, load] : instance->synthdefs) pending += load == SpInstance::Load::Pending;
    for (const auto& [bufnum, load] : instance->buffers) pending += load == SpInstance::Load::Pending;
    pending += instance->piano == SpInstance::Piano::Reading || instance->piano == SpInstance::Piano::Handing;
    return pending;
}

// Fills the host's buffers with silence. sp_instance_render calls it instead of the engine while engineDown is set.
static uint32_t renderSilence(float* const* out, uint32_t outChannels, uint32_t frames)
{
    for (uint32_t channel = 0; out && channel < outChannels; channel++)
        if (out[channel]) std::fill_n(out[channel], frames, 0.0f);
    return frames;
}

uint32_t sp_instance_render(SpInstance* instance, float* const* out, uint32_t outChannels,
                            const float* const* in, uint32_t inChannels, uint32_t frames)
{
    if (!instance->offline())
    {
        // Live: the time is this buffer's end once it is rendered, and the runtime's thread is woken if the code
        // it next has to run is due by then.
        // Measure the gap since the previous render call and the duration of this one, for logStalls().
        const auto began = std::chrono::steady_clock::now();
        if (instance->renderEnded) SpInstance::keepLongest(instance->longestGapNs, began - *instance->renderEnded);
        if (instance->engineDown.load(std::memory_order_acquire))
        {
            instance->renderEnded = std::chrono::steady_clock::now();
            return renderSilence(out, outChannels, frames);
        }
        // Exporting, nothing holds the render to real time: the code due in this buffer is run before it, or its
        // sounds would be late by however far the audio had got.
        std::unique_lock<std::mutex> replies;
        if (instance->exporting)
        {
            replies = instance->engine.holdReplies();
            instance->runtime.catchUp(instance->timeAhead(frames));
        }
        const uint32_t done = instance->engine.render(out, outChannels, in, inChannels, frames);
        const double end = instance->timeAfter(frames);
        instance->renderedTo.store(end, std::memory_order_relaxed);
        if (replies)
        {
            instance->engine.collectHeld();
            replies.unlock();
            // A file loads on a thread of its own, in the time the disk takes, and a sound that wants it waits. Until
            // it is in, the export goes no faster than real time, so the sound is no later than it would be live.
            if (sp_instance_loading(instance)) std::this_thread::sleep_until(began + std::chrono::duration<double>(frames / instance->engine.rate()));
        }
        instance->runtime.timeMoved(end);
        instance->renderEnded = std::chrono::steady_clock::now();
        SpInstance::keepLongest(instance->longestRenderNs, *instance->renderEnded - began);
        instance->bufferNs.store(static_cast<uint64_t>(frames * 1e9 / instance->engine.rate()), std::memory_order_relaxed);
        // A trapped engine renders silence in every later call. Set engineDown as the last step of this call: once
        // it is set, restartEngine() can close the engine on the runtime's thread at any moment.
        if (instance->engine.fault()) instance->engineDown.store(true, std::memory_order_release);
        return done;
    }
    // Offline: run the Sonic Pi code due up to the end of this buffer first, so every sound in the buffer is in the
    // engine, with its exact time, before the buffer is rendered. This blocks while the code runs. The end is by the
    // clock as it is before the render.
    const double until = instance->timeAhead(frames);
    // After a trap in the previous buffer, post stopForRestart() here. advanceTo() returns after the runtime's thread
    // has run it, so this thread is not calling the engine while restartEngine() replaces it. engineDown is still
    // set afterwards only if restartEngine() did not attach a new engine.
    if (instance->engineDown.load(std::memory_order_acquire) && !instance->restartPosted.exchange(true)) instance->stopForRestart();
    instance->runtime.advanceTo(until);
    if (instance->engineDown.load(std::memory_order_acquire)) return renderSilence(out, outChannels, frames);
    // Then the file work that code asked for, the buffer, and the engine's replies to it, in that order every time.
    // A sound waiting on a load is sent by the next render's advanceTo, once the reply saying it is in has been heard.
    instance->engine.service();
    const uint32_t done = instance->engine.render(out, outChannels, in, inChannels, frames);
    if (instance->engine.fault()) instance->engineDown.store(true, std::memory_order_release);
    instance->engine.collectOffline();
    instance->renderedTo.store(instance->timeAfter(frames), std::memory_order_relaxed);
    return done;
}

void sp_instance_exporting(SpInstance* instance, int on)
{
    if (instance) instance->exporting = on != 0;
}

int sp_instance_midi_in(SpInstance* instance, const uint8_t* bytes, uint32_t length, uint32_t frame)
{
    if (instance->engineDown.load(std::memory_order_acquire)) return 0;
    return instance->engine.midiIn(bytes, length, frame) ? 1 : 0;
}

const char* sp_midi_port(void) { return MIDI_PORT; }

uint32_t sp_instance_midi_out(SpInstance* instance, SpMidi* events, uint32_t capacity)
{
    // The two are one layout: the engine's events are copied out as the instance's.
    static_assert(sizeof(SpMidi) == sizeof(ClockworkEmbedMidi) && offsetof(SpMidi, bytes) == offsetof(ClockworkEmbedMidi, bytes)
                  && offsetof(SpMidi, length) == offsetof(ClockworkEmbedMidi, length), "SpMidi is ClockworkEmbedMidi");
    if (instance->engineDown.load(std::memory_order_acquire)) return 0;
    const uint32_t n = instance->engine.midiOut(reinterpret_cast<ClockworkEmbedMidi*>(events), capacity);
    instance->midiToHost.fetch_add(n, std::memory_order_relaxed);
    return n;
}

void sp_instance_midi_dropped(SpInstance* instance, uint32_t count)
{
    if (instance && count) instance->midiDropped.fetch_add(count, std::memory_order_relaxed);
}

// Whether the host's song position counts its bars: its bar began a whole number of its bars from the start of its
// song. It does not once the meter has changed on the way (three bars of 3/4, then 4/4: a bar line at beat 9), and
// a beat number taken from it would then put a quantum's boundaries off the host's bar lines.
static bool countsBars(const SpTransport& t)
{
    if (!std::isfinite(t.song_beat) || !(t.beat_in_bar >= 0.0)) return false;
    const double bar = t.meter_num > 0 && t.meter_den > 0 ? t.meter_num * 4.0 / t.meter_den : 4.0;   // the timeline's own is 4/4
    const double bars = (t.song_beat - t.beat_in_bar) / bar;
    return std::abs(bars - std::round(bars)) < 1e-6;
}

void sp_instance_transport(SpInstance* instance, const SpTransport* transport)
{
    if (!transport) return;   // a host with no transport says nothing, and the timeline is left as it is
    // While engineDown is set, restartEngine() may be closing the engine and attaching a new one on the runtime's
    // thread, so this call, like sp_instance_render, does not touch it. The host gives its transport again with the
    // next buffer, and that reaches the new engine.
    if (instance->engineDown.load(std::memory_order_acquire)) return;
    instance->transportGiven.store(true, std::memory_order_relaxed);
    Engine& engine = instance->engine;
    if (transport->bpm > 0.0) engine.tempo(transport->bpm);
    if (transport->meter_num > 0 && transport->meter_den > 0) engine.meter(transport->meter_num, transport->meter_den);
    if (transport->playing >= 0)
    {
        instance->playingGiven.store(true, std::memory_order_relaxed);
        engine.playing(transport->playing != 0);
    }
    // The host's beat, only while the instance follows it (sp_instance_align_bars). Its own beat number where its
    // song position counts its bars, so a quantum longer than a bar (`link 8`) counts from the start of the host's
    // song. Else its place in the bar alone, and the timeline's bars are put on its bars.
    if (instance->alignBars.load(std::memory_order_relaxed))
    {
        if (countsBars(*transport)) engine.songBeat(transport->song_beat);
        else if (transport->beat_in_bar >= 0.0) engine.beatInBar(transport->beat_in_bar);
    }
    if (transport->block_time > 0.0) engine.stamp(transport->block_time);
}

void sp_instance_align_bars(SpInstance* instance, int on)
{
    instance->alignBars.store(on != 0, std::memory_order_relaxed);
}

void sp_instance_run(SpInstance* instance, const char* code, int group)
{
    instance->run(code ? code : "", group, std::nullopt);
}

void sp_instance_run_as(SpInstance* instance, const char* code, int group, const char* label)
{
    instance->run(code ? code : "", group, std::nullopt, label ? label : "");
}

void sp_instance_armed(SpInstance* instance, const SpArmed* armed, unsigned count)
{
    if (!instance) return;
    std::vector<SpInstance::Armed> list;
    for (unsigned i = 0; armed && i < count; i++)
        list.push_back({ armed[i].buffer, armed[i].group, armed[i].parent, armed[i].fade, armed[i].code ? armed[i].code : "" });
    std::lock_guard<std::mutex> lk(instance->armedMutex);
    instance->armed = std::move(list);
}

void sp_instance_time_warp(SpInstance* instance, double ms)
{
    if (!instance || !std::isfinite(ms)) return;
    instance->warpMs.store(ms);
    instance->runtime.setTimeWarp(ms);
}

void sp_instance_volume(SpInstance* instance, double volume)
{
    if (!instance || !std::isfinite(volume)) return;
    instance->volume.store(std::clamp(volume, 0.0, 1.0));
    instance->runtime.setVolume(volume);
}

void sp_instance_drive(SpInstance* instance, double gain)
{
    if (!instance || !std::isfinite(gain)) return;
    instance->driveGain.store(std::clamp(gain, 0.25, 4.0));
    instance->runtime.setDrive(gain);
}

void sp_instance_break_runtime(SpInstance* instance)
{
    if (instance) instance->runtime.breakForTest();
}

void sp_instance_break_engine(SpInstance* instance)
{
    if (instance) instance->engine.breakForTest();
}

void sp_instance_stop(SpInstance* instance, int midi_all_notes_off)
{
    // As the desktop's Stop: stop the runtime, flush the engine's schedule, then fade the runs out and free them
    // as the fade ends. The flush also drops the note offs of notes still playing, so with midi_all_notes_off,
    // schedule All Notes Off on all 16 channels at now + ahead (notes sent just before Stop have timestamps up to
    // `ahead` in the future, and All Notes Off timed for now would reach the host first).
    instance->runtime.stopAll([instance, midi_all_notes_off] {
        const double since = instance->now();
        instance->engine.send(osc::Message("/clockwork/sched/flush").addStr("synth"));
        instance->engine.send(osc::Message("/clockwork/sched/flush").addStr("default"));
        if (midi_all_notes_off) instance->midiAt(since + instance->ahead.load(), "control_change", "*", { -1, 123, 0 });
        instance->runtime.silence(STOP_FADE, since);
    });
}

void sp_instance_stop_run(SpInstance* instance, int job, double fade)
{
    instance->runtime.stopRun(job, fade);
}

void sp_instance_stop_group(SpInstance* instance, int group, double fade)
{
    instance->runtime.stopGroup(group, fade);
}

void sp_instance_group_under(SpInstance* instance, int group, int parent)
{
    instance->runtime.groupUnder(group, parent);
}

void sp_instance_listen(SpInstance* instance, SpInstanceListener listener, void* ctx)
{
    std::lock_guard<std::mutex> lk(instance->listenMutex);
    instance->listener = listener;
    instance->listenerCtx = ctx;
}

void sp_instance_earlier(SpInstance* instance)
{
    if (!instance) return;
    instance->earlier();
    // and the host's tempo as it stands, for an editor opened after the host said it
    ClockworkClientClock c{};
    if (instance->hostSaid.load() && instance->engine.clock(c)) instance->sayTempo(c.bpm, c.is_playing != 0);
    // its time, which the page times what it shows by
    instance->sayClock(true);
    // and its time warp: the instance kept it while it played on with no editor
    const double warp = instance->warpMs.load();
    instance->say(SP_SAYS_WARP, &warp, sizeof warp);
    // and what runs now: whose the labelled runs are, then the table. The table is said as it changes, and with no
    // editor open it is said to nobody (lib.rs post), so an editor that opened on a program already playing knew of
    // no run until the table next changed: its Stop unlit over the sound, and a card left playing at rest (10
    // December 2026). The owners come first: the page takes a card back as playing when the table says its run is
    // live (ui/deck.js), and must know whose the run is by then.
    {
        std::lock_guard<std::mutex> lk(instance->ownersMutex);
        for (const auto& [job, label] : instance->owners) instance->sayOwner(job, label);
    }
    {
        std::lock_guard<std::mutex> lk(instance->tableMutex);
        instance->say(SP_SAYS_TABLE, instance->lastTable.data(), instance->lastTable.size() * sizeof(double));
    }
}

unsigned sp_instance_number(const SpInstance* instance)
{
    return instance ? instance->number : 0;
}

uint32_t sp_instance_copy(SpInstance* instance, uint32_t parts, const uint32_t* wants, uint32_t count, void* out, uint32_t bytes)
{
    return instance ? instance->engine.copy(parts, wants, count, out, bytes) : 0;
}

// files::home() from the runtime host, so the Rust side keeps the licence and logs in the same home folder.
const char* sp_home_folder(void)
{
    return files::home().c_str();
}

} // extern "C"
