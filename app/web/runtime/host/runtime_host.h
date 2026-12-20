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

// The runtime in a native host's own process (a plugin, an app): mruby running
// the runtime's bytecode (the web build's bytecode plus
// lib/sonic_pi/native.rb). A shipped host links sp_module.c, so mruby and the
// bytecode are inside the host module and can read and write only the
// module's memory. RuntimeHost calls the runtime through the C API in
// sp_host.h, as the web build does, and drives it like the web's live loop
// (app/web/web/live-core.js). One thread owns the interpreter, which is
// opened there and is that thread's runtime (the seam's calls act on the
// calling thread's); every call in is posted to it. A process may hold
// several, each its own. The runtime's scheduler never sleeps: this thread
// does, until the wake time the runtime reports, then ticks it against the
// engine's clock and hands each sound's bundle to the engine once what it
// needs has loaded. Records for the GUI, and the runtime's word on what to
// load, leave through the callbacks. Nothing here knows the engine: the host
// sends the bundles, loads what is asked, and reads what is in a sound file.
//
// WHERE THIS IS NOT YET THE WEB'S: a run started with nothing playing waits,
// on the web, until what its first sounds need has loaded, and then starts
// whole (live-core.js #gate). Here timing is never held for a load: a sound
// whose load is not in by its time goes late, and says so.
#pragma once

#include <unordered_map>
#include <atomic>
#include <chrono>
#include <cstdint>
#include <deque>
#include <functional>
#include <future>
#include <map>
#include <mutex>
#include <optional>
#include <semaphore>
#include <string>
#include <vector>

#include "osc_codec.h"

struct sp_host;     // one runtime instance (sp_host.h)
struct sp_thread;   // the runtime's thread (sp_thread.h)

namespace SonicPi
{

// What is in a sound file, from its headers: the host reads it (it has the decoder).
struct SoundFacts
{
    int64_t frames = 0;
    int channels = 0;
    int sampleRate = 0;
};

// What the runtime's sounds need loaded, as the host loads them (the web's
// Bridge). Asked on the runtime's thread; the loads themselves finish on the
// engine's, which says so through RuntimeHost::bufferLoaded/synthdefLoaded.
struct AssetLoader
{
    virtual ~AssetLoader() = default;
    virtual void loadSynthDef(const std::string& name) = 0;             // a built-in, by name
    virtual void loadSynthDefUrl(const std::string& url) = 0;           // load_synthdef: a path or URL
    virtual bool synthDefReady(const std::string& name) = 0;
    virtual bool synthDefFailed(const std::string& name) = 0;
    virtual void loadBuffer(int bufnum, const std::string& file) = 0;
    virtual void freeBuffer(int bufnum, const std::string& file) = 0;
    virtual bool bufferReady(int bufnum) = 0;
    virtual bool bufferFailed(int bufnum) = 0;
};

// A sound as the runtime writes it into its outbox (/sonic-pi/sound ,iib: the synthdef's number, the buffer and the
// bundle, at fixed offsets), read from the `size` bytes at `p`: nothing for one too short to hold them, and an empty
// bundle for one whose bundle would run past the record's end. The host's one reading of it (RuntimeHost::drain),
// and what a check or a fuzzer hands bytes to.
struct SoundRecord
{
    int32_t def = -1;   // the synthdef it starts, by number; negative: it starts none
    int32_t buf = -1;
    std::vector<uint8_t> bundle;
};
std::optional<SoundRecord> readSoundRecord(const uint8_t* p, uint32_t size);

// Whether the `size` bytes at `p` are a sound's bundle as the runtime makes it (sp_host.c send_sound): "#bundle", a
// time tag and one message to an address the runtime sends to (/s_new, /n_set, /n_free, /g_freeAll, /n_run, /g_new,
// /n_order), whose arguments are only strings, int32s and float32s and fill it exactly. A runtime makes nothing else,
// so anything else in its outbox means the module's memory is no longer what mruby wrote there. RuntimeHost sends no
// sound that fails this: the engine's front reads and writes files for messages such as /b_write sent on their own.
bool isRuntimeSound(const uint8_t* p, size_t size);

class RuntimeHost
{
public:
    struct Deps
    {
        // The engine's clock, NTP seconds. The runtime thread reads no other: it sleeps until timeMoved says the
        // clock has reached its next wake time.
        std::function<double()> now;
        // Stepped mode. The runtime thread never waits on a clock: time moves only when the caller calls advanceTo,
        // and `now` is read once, at start, for the starting time. For offline rendering and tests, where the result
        // must not depend on how fast the machine runs.
        bool stepped = false;
        // The host's engine reports its nodes, and the host passes every report in (nodeEvent). A sound is then
        // over a fixed delay after the engine's report of its end (sp_follow_node_reports). Leave it unset for a
        // host with no engine: a sound is then over at the end the runtime works out from its envelope.
        bool engineReportsNodes = false;
        std::function<void(const std::vector<uint8_t>&)> send;          // a sound's bundle, for the engine
        // Asks the engine to say when its clock has settled (/clockwork/clock/settled/wait, with `ask` as the
        // question's id); the host passes the answer in with clockSettled(ask). The engine moves its clock once, some
        // blocks after it is anchored (its first block, a new device, the audio back), and a run that took its time
        // before the move would have every sound after it off by the move. So a run waits for the answer, and
        // starts all the same when none has come in SETTLE_WAIT. Unset (a host with no engine), stepped, or for a
        // run given a time of its own: the run starts at once.
        std::function<void(int ask)> askSettled;
        AssetLoader* loader = nullptr;
        std::function<void(const osc::Message&)> record;                // a record for the GUI (/sonic-pi/<kind>)
        std::function<void(const std::string&, int, const std::string&)> host;   // the runtime's load words
        std::function<void(double, const std::string&)> late;            // a timed sound left this long after its time: what it waited on
        std::function<void(bool)> state;                                 // a run started; everything ended
        std::function<void()> ticked;                                    // the process table may have moved
        // Monotonic seconds, for the rate limit on `ticked` (RuntimeHost::tableMoved). Unset: std::chrono::steady_clock.
        // A check sets it to control the time.
        std::function<double()> steady;
        std::function<void(const std::string&)> log;
        // Maximum size of the runtime's memory in bytes, set with sp_limit_memory(). 0 keeps sp_module.c's default
        // (SP_MODULE_MEMORY_BYTES).
        uint64_t memoryLimit = 0;
        // How many bytes of samples the engine can hold at once, as 32-bit float frames: its area for them, less
        // what else the host keeps there. A load that would take the runtime's samples past it first frees the
        // least recently played that are not sounding (scheduler.rb EngineIds), through AssetLoader::freeBuffer.
        // 0: the runtime is given no figure and frees nothing by itself.
        uint64_t sampleRoom = 0;
        // Called on the runtime's thread after replaceStopped() abandoned the runtime, because the host module trapped
        // or the runtime sent something other than a sound it makes (isRuntimeSound). `why` is sp_fault()'s reason,
        // or says the runtime sent something other than a sound it makes; `again` is true if a new runtime booted.
        // The old runtime's runs are gone but their nodes are still in the engine: clear the engine, call
        // engineLost(), then repeat the setLinkGrid(), setLinkPlaying() and setTimeWarp() calls for the new runtime.
        std::function<void(const std::string& why, bool again)> stopped;
        // A pass of the runtime's thread that takes this many seconds or more is said in the log; 0 says none. A
        // pass much shorter than the schedule-ahead time cannot make a sound late.
        double longPass = 0.0;
        // What is in a sound file (frames, channels, rate), from its headers; false when it is not one the host reads.
        std::function<bool(const std::string&, SoundFacts&)> describeSample;
        // A sound file's onsets in seconds, as the host's detector finds them; nullopt when it cannot read the file.
        std::function<std::optional<std::vector<double>>(const std::string&)> sampleOnsets;
    };

    // The process table's row (web/runtime.js PROCESS_FIELDS).
    enum Field { Uid = 0, Parent, Job, Kind, State, Line, Wake, Beat, Bpm, Active, Events, Redefs, Ended, Node, Group, FieldCount };

    RuntimeHost();
    ~RuntimeHost();

    // Where Sonic Pi's own files are: the random tables (etc/buffers) and the built-in samples (etc/samples).
    struct Paths
    {
        std::string buffers, samples;
    };

    // Starts the runtime's thread, which boots the interpreter, loads the
    // runtime, the random tables and the built-in samples' facts, and starts
    // the live session; returns once it has, false with `err` when it did
    // not. Every call in from here on is carried out on that thread.
    bool start(const Paths& paths, Deps deps, std::string* err);
    void stop();
    std::string version() const { return m_version; }
    const std::vector<std::string>& sampleFiles() const { return m_sampleFiles; }

    // ── Commands: any thread, carried out on the runtime's ────────────────
    // A program as a new job in `group` (0: none in particular); `reply`
    // gets the job id (-1: it did not start), on the runtime's thread.
    // `at`: the engine time the run counts from, where that is not now (a host's transport started then, and the
    // run is to be heard from that moment: what was due before now goes out at once).
    void run(std::string code, int group, std::function<void(int)> reply, std::optional<double> at = std::nullopt);
    // Every job stops where it stands, nothing more is sent; `done` runs
    // once that is so, for the host to empty the engine's schedule and then
    // call silence().
    void stopAll(std::function<void()> done);
    void silence(double fade, double since);
    void stopJob(int job);
    // A run stops by its job, a group as one (Scheduler#stop_run, #stop_group): what is under it now, its sounds
    // faded over `fade` seconds and freed as the fade ends. The others carry on.
    void stopRun(int job, double fade);
    void stopGroup(int group, double fade);
    // A group sits under another: stopping the parent stops it too (Scheduler#group_under).
    void groupUnder(int group, int parent);
    void cue(std::string address, std::vector<osc::Value> args);
    // What a game controller did, as the engine said it ("/clockwork/gamepad/in/button", ".../in/axis",
    // "/clockwork/gamepad/devices") with its values: the runtime names the cues (sp_gamepad), so a host does not.
    void gamepad(std::string address, std::vector<osc::Value> args);
    void setLinkBpm(double bpm);
    // The session's timeline as the host keeps it (a plugin's DAW, through the engine's clock): its tempo, and when
    // its beat 0 was, on the engine's clock. Said before the first run and whenever it moves.
    void setLinkGrid(double bpm, double beatOrigin);
    // Whether the host plays, and when it does, the moment it began to on the engine's clock (none: too long ago
    // to say). A program's link_sync waits for it; a change is the cue "/link/start" or "/link/stop".
    void setLinkPlaying(bool playing, std::optional<double> since);
    void setTimeWarp(double ms);
    // Volume (0 to 1) and Drive (a gain, 1 leaving the mix as it is), as the page's strip sets them: the studio's
    // mixer at once (sp_set_volume, sp_set_drive)
    void setVolume(double volume);
    void setDrive(double gain);
    void hold(double seconds);
    void engineLost();
    // A report from the engine about one of its nodes: /n_go, /n_end, /n_on, /n_off or /n_move, or
    // /supersonic/node/refused when the engine failed to make the node. The engine sends them to a client that has
    // sent /notify. `id` is the node's id in the engine, and `at` is the time the
    // engine wrote the report, in seconds on the engine's clock. The runtime records it on the node it made with
    // that id and sends nothing.
    enum class NodeReport { Go, End, On, Off, Move, Refused };
    void nodeEvent(NodeReport report, int id, double at);
    // The engine's answer to Deps::askSettled(ask): its clock has settled, or it cannot say (an engine that does not
    // know the question). The runs waiting on it start.
    void clockSettled(int ask);
    // The longest a run waits for that answer, in Deps::steady seconds. Longer than a settle takes with the largest
    // buffers a host uses (64 blocks of 4096 frames at 44.1 kHz is 6 s), so it ends only a wait nothing will answer:
    // an engine whose host renders nothing, or one that was replaced with the question in it.
    static constexpr double SETTLE_WAIT = 10.0;
    // The loader's word: what it was asked for has loaded, or could not.
    void bufferLoaded(int bufnum, bool ok);
    // The engine refused the load of buffer `bufnum` because its area for samples is full, whatever the runtime's
    // sum said (the area holds other things, and its free space can be in pieces). The runtime frees its least
    // recently played sample that is not sounding and is not that buffer's (AssetLoader::freeBuffer), and `done` is
    // called on the runtime's thread with whether there was one to free: true, the host asks for its load again;
    // false, the load has failed.
    void makeSampleRoom(int bufnum, std::function<void(bool)> done);
    void synthdefLoaded(const std::string& name, bool ok);
    // Anything else on the runtime's thread (the interpreter is its own).
    void post(std::function<void()> fn);
    // The shortest time, in Deps::steady seconds, between two Deps::ticked calls in live mode (tableMoved).
    static constexpr double TABLE_SPACING = 1.0 / 30.0;

    // ── On the runtime's thread only ──────────────────────────────────────
    // The process table as it stands: FieldCount doubles per row.
    // Stepped mode only: run everything due at or before `time` (NTP seconds), in order, each thread at its own wake
    // time, and return once it has all run and its sounds have been sent. Later calls must not go back in time.
    void advanceTo(double time);

    // Live (not stepped): the engine's clock has reached `now`. Any thread, the audio thread's included: it takes no
    // lock and allocates nothing, and wakes the runtime's thread only when its next wake time has come.
    void timeMoved(double now);

    // Live mode: returns Deps::now() - m_wakeAt in seconds when that is positive, which is how long the runtime
    // thread has been due to wake. Returns 0 if the wake time has not been reached or none is set. Any thread.
    double overdue() const;

    std::vector<double> processTable();
    // The runs with something of theirs live (web/runtime.js liveRuns).
    static std::vector<int> liveRuns(const std::vector<double>& table);
    double schedAhead();
    // Seconds the schedule has been moved on by holds (time lost: this thread held, the engine's clock jumped): a
    // job's start plus the holds since it ran is where its logical zero now stands on the engine's clock.
    double heldTotal() const { return m_heldTotal; }
    // The engine's buffer number for a sample file (claiming one), or -1.
    int bufferFor(const std::string& file);
    // The synthdef a built-in synth (fx: an fx) plays; "" when not built in.
    std::string synthdefFor(const std::string& name, bool fx);
    // The session's first run's start on the engine's clock, for a record's time.
    std::optional<double> t0() const { return m_t0; }
    // Ruby, run on the interpreter (a program's own tracks, say).
    void eval(const std::string& code);

    // Called by the sp_host_* functions in sp_host.h, which SonicPi::Native's file methods (describe_sample,
    // list_sound_files, ...) use. They run on the runtime's thread, during a call into the runtime. None hands the
    // runtime a file's contents: a program could then read any file the DAW can.
    bool hostDescribeSample(const char* path, int64_t facts[3]);
    int32_t hostListSoundFiles(const char* dir, bool recursive);
    int32_t hostListSynthdefs(const char* dir);
    int32_t hostExpandPath(const char* path);
    int32_t hostSampleOnsets(const char* path);
    void hostTake(void* into, int32_t size);
    bool running() const { return m_running; }
    // Returns sp_memory(): the current size of the host module's memory in bytes, or 0 in a build without the
    // module. Posts to the runtime's thread and blocks until it replies, so don't call it on that thread.
    uint64_t memory();
    // For tests: posts sp_test_fault(), which traps the host module with an out-of-bounds read, as a memory bug in
    // mruby could. The runtime's thread then calls replaceStopped(). No effect in a build without the module.
    void breakForTest();
    // For tests: posts `frames` to the runtime's thread to be read as the runtime's outbox is after each call, as if
    // the module had written them there.
    void sendFramesForTest(std::vector<uint8_t> frames);

private:
    struct Sound
    {
        std::vector<uint8_t> bundle;
        bool starts = false;
        std::string name;   // the synthdef, when it starts one
        int buf = -1;
        bool structure = false;   // never dropped by a Stop (Native.structure)
        std::string waitedOn;     // the load the queue was held for while this was in it (pump), or empty: it waited on none
    };

    bool boot(const Paths& paths, std::string* err);
    void threadMain(std::promise<std::string>* booted);
    bool replaceStopped();
    void doRun(const std::string& code, int group, std::function<void(int)> reply, std::optional<double> at = std::nullopt);
    void startRun(const std::string& code, int group, const std::function<void(int)>& reply, std::optional<double> at);
    // The runs waiting for the clock to settle (Deps::askSettled), in the order they came.
    struct HeldRun
    {
        std::string code;
        int group;
        std::function<void(int)> reply;
    };
    std::vector<HeldRun> m_held;
    int m_settleAsk = 0;        // the id of the question the held runs wait on: an answer to an earlier one starts nothing
    double m_heldSince = 0.0;   // steady() when the first of them was held
    void startHeld();
    void dropHeld(const std::function<bool(const HeldRun&)>& which);
    bool settleWaitEnded() const;
    void tick();
    double now() const;
    void runDue(double until);
    void drain();
    void readOutbox(const std::vector<uint8_t>& bytes);
    void cued();   // after a cue from outside: its record handed on, and what it woke run
    void sayLongPass(double secs, double collecting);
    bool ready(const Sound& q);
    bool settled(const Sound& q);
    void pump();
    void sendSound(Sound& q);
    void handleHost(const osc::Message& m);
    void preload(const std::string& code);
    void arm(double at);
    void disarm();
    // Call when the process table may have changed. Calls Deps::ticked, which reads the table, then calls
    // sp_table_changes_at() for the time the table next changes with nothing run (a sound ending, an ended thread
    // leaving the table) and stores it in m_tableAt, so that threadMain() calls tableMoved() again then.
    //
    // Live, Deps::ticked is called at most once per TABLE_SPACING. It builds the whole table, and a program that
    // ticks hundreds of times a second otherwise spends a large part of this thread's time building tables faster
    // than a page can draw them. A call inside the spacing sets m_tableHeld and returns, and threadMain() calls
    // tableMoved() again when the spacing has ended, so the newest table always reaches the host. The spacing is
    // measured with Deps::steady, not the engine's clock: a host that has stopped rendering must still get the table
    // after a Stop. Stepped, every call is passed on, so an offline render does not depend on the machine's speed.
    void tableMoved();
    double steady() const;
    bool tableSpacingEnded() const;
    void wakeFor();

public:
    // Wrappers for Deps::describeSample and Deps::sampleOnsets, used by hostDescribeSample(), hostSampleOnsets(),
    // boot() and preload().
    bool describeSample(const std::string& path, SoundFacts& facts);
    const std::vector<double>* sampleOnsets(const std::string& path);   // found once per file for the session

private:

    Deps m_deps;
    std::map<std::string, std::vector<double>> m_onsets;
    int32_t storePathList(const std::vector<std::string>& found);
    std::string m_hostResult;                         // result of the last host*() call, until hostTake() copies it
    std::string m_refused;                            // why readOutbox() refused the outbox, until replaceStopped()
    std::string m_version;
    std::vector<std::string> m_sampleFiles;
    std::string m_samplesDir;

    sp_thread* m_thread = nullptr;                    // the runtime's thread; sp_thread_start() sets its stack size
    Paths m_paths;
    std::mutex m_mutex;
    std::counting_semaphore<> m_wake{ 0 };            // a command was posted, or the clock reached m_wakeAt
    std::deque<std::function<void()>> m_commands;
    bool m_quit = false;
    // live: the engine time of the next tick (arm), or NEVER; and whether timeMoved has woken the thread for it
    static constexpr double NEVER = 1e300;
    std::atomic<double> m_wakeAt{ NEVER };
    std::atomic<bool> m_wakeSaid{ false };
    double m_lead = 0.0;                                                   // Scheduler#lead, as setTimeWarp last set it
    uint32_t m_longPasses = 0;                                             // sayLongPass
    std::optional<std::chrono::steady_clock::time_point> m_longPassSaid;

    // live-core.js's state, on the runtime's thread
    bool m_running = false;
    bool m_endsReported = false;                      // an end was passed in since the runtime last looked (endsReported)
    void endsReported();
    std::optional<double> m_t0;
    std::optional<double> m_expectedWake;             // live: the engine time the next tick is for
    double m_steppedNow = 0.0;                        // stepped mode: the time advanced to
    std::optional<double> m_tableAt;                  // when the process table is to be read again; none: not until something runs
    std::optional<double> m_tableSentAt;              // live: steady() at the last Deps::ticked call; none: not called yet
    bool m_tableHeld = false;                         // live: tableMoved() returned inside TABLE_SPACING without calling Deps::ticked
    double m_tickAt = NEVER;                          // live: when the next tick is due (NEVER: none)
    std::optional<double> m_nextWake;                 // stepped mode: when the runtime next wants a tick; none: now
    int m_stops = 0;
    std::deque<Sound> m_queue;
    // The runtime's numbering of synthdefs. Kept by number, not as a table as long as the largest: a program can
    // tell the host a number of its own (SonicPi::Native.host), and a table would be that many entries.
    std::unordered_map<int32_t, std::string> m_synthdefs;
    sp_host* m_host = nullptr;                        // this runtime, the thread's own while it runs
    bool m_booted = false;
    double m_heldTotal = 0.0;
};

} // namespace SonicPi
