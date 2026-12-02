#pragma once

#include <atomic>
#include <fstream>
#include <map>
#include <memory>
#include <string>
#include <thread>
#include <vector>
#include <kissnet.hpp>
#include <mutex>
#include <api/osc/osc_pkt.hh>


#if 0
#ifdef __unix__
#include <experimental/filesystem>
namespace fs = std::experimental::filesystem::v1;
#else
#include <filesystem>
namespace fs = std::filesystem;
#endif
#else
#include <ghc/filesystem.hpp>
namespace fs = ghc::filesystem;
#endif

#include <chrono>

namespace reproc
{
class process;
}

// shm_audio_buffer is exposed in the global namespace via using-declarations
// inside the header; include it here so SonicPiAPI's accessor signature has
// the full type. (A forward declaration would create a distinct global type
// that wouldn't match the namespaced original.)
#include "api/audio/shm_audio_buffer.hpp"
// server_shm.hpp exposes ring_view / node_tree_view (used by the SuperSonic
// observability accessors below). It does not depend on this header, so the
// include is acyclic.
#include "api/audio/server_shm.hpp"

namespace SonicPi
{

class AudioProcessor;
struct ProcessedAudio;
class OscSender;
class OscServer;

enum class APIInitResult
{
    Successful,
    TerminalError,
    HomePathNotWritableError
};

enum class APIBootResult
{
    Successful,
    TerminalError,
};

enum class BootDaemonInitResult
{
    Successful,
    TerminalError
};

enum class SonicPiPath
{
    RootPath,            // Sonic Pi Application root
    HomePath,            // User-writable home directory root (parent of UserPath).
    UserPath,            // User-writable folder for config/saves etc.
    RubyPath,            // Path to ruby executable
    BootDaemonPath,      // Path to the Boot Daemon script
    FetchUrlPath,        // Path to the fetch url script
    SamplePath,          // Path to the samples folder
    LogPath,             // Base log folder
    SpiderServerLogPath, // Log file for Spider Server output
    BootDaemonLogPath,   // Log file for Boot Daemon output
    SCSynthLogPath,      // Log file for SuperCollider scsynth's output
    SuperSonicLogPath,   // Log file for SuperSonic audio engine
    GUILogPath,          // Log file for GUI
    ClearLogsPath,       // Path to Ruby script for clearing log dir
    ConfigPath,          // Base config folder
    AudioSettingsConfigPath  // Path to toml config file for audio settings
};

// NOTE: These port names returned by ruby; they match the symbols and cannot be changed.
enum class SonicPiPortId
{
    Invalid,
    daemon,
    gui_listen_to_spider,
    gui_send_to_spider,
    scsynth,
    tau_osc_cues
};

// Log output of the API to the log files or the console?
enum class LogOption
{
    File,
    Console
};

using TimePoint = std::chrono::time_point<std::chrono::high_resolution_clock>;

struct CueInfo
{
    std::string time;
    std::string address;
    int id;
    std::string args;
    uint64_t index;
    TimePoint arrivalTime;
};

// This is the processed audio data from the thread
struct ProcessedAudio
{
    // Per-bucket display values (ballistics applied: instant attack,
    // timed release) and slowly-falling peak-hold markers. Buckets are
    // log-spaced in frequency between m_spectrumFreqMin/Max.
    std::vector<float> m_spectrumQuantized[2];
    std::vector<float> m_spectrumPeaks[2];
    float m_spectrumFreqMin = 30.0f;
    float m_spectrumFreqMax = 20000.0f;
    std::vector<float> m_samples[2];
    std::vector<float> m_monoSamples;
};

// Immutable per-frame snapshot shared between the audio-processor thread
// and the GUI without further copying.
using ProcessedAudioPtr = std::shared_ptr<const ProcessedAudio>;

enum class MessageType
{
    StartupError,
    RuntimeError,
    SyntaxError,
    Message,
    Info,
    InfoText,
    Multi
};

struct MessageData
{
    std::string text;
    int style = 0;
};

struct MessageInfo : MessageData
{
    MessageType type;
    int jobId = 0;
    std::string threadName;
    std::string runtime;
    std::string backtrace;
    int line = 0;
    // Byte-column span of the offending token on the error line; -1 when unavailable.
    int errorColStart = -1;
    int errorColEnd = -1;
    std::string errorLineString;
    std::string lineNumString;

    std::vector<MessageData> multi;
};

 struct ScsynthInfo
 {
   std::string text;
   int sampleRate = 0;
   int bufferSize = 0;
   std::vector<int> availableSampleRates;
   std::vector<int> availableBufferSizes;
   std::vector<std::string> availableDrivers;
   std::string currentDriver;
 };

// One plugin on a track, as /clockwork/track/list reports it.
struct TrackNodeInfo
{
    int handle = 0;          // names the instance in every later verb
    bool instrument = false; // takes notes and makes sound; else an effect
    bool bypass = false;
    int channel = 0;         // MIDI channel it listens on, 1..16; 0 is all
    std::string name;
    std::string vendor;
    std::string format;      // "vst3" or "clap"
    std::string path;
    int index = 0;           // which plugin in a bundle that holds several
    int latency = 0;         // frames the plugin reports it delays by
};

// One track: a named lane pair through the plugin host with a chain on it.
// Channels are the engine's 0-based; code that names the track adds one.
struct TrackInfo
{
    int id = 0;
    int slot = 0;
    std::string name;
    int sendChannel = 0;
    int returnChannel = 0;
    float gain = 1.0f;
    bool mute = false;
    int scopeSlot = -1;                 // scope stream carrying the track's return, or -1
    std::vector<TrackNodeInfo> nodes;   // chain order is signal order
    std::string timeline;               // which clock the track's plugins follow ("link", "midi:<port>")
};

// One Link Audio channel another peer announces, as
// /clockwork/clock/audio/channels.reply lists them. Live publishes several
// independently subscribable channels (Main, 1, 2, …) under one peer name.
struct LinkAudioChannelInfo
{
    std::string channelId;   // hex, stable for the channel's life
    std::string channelName;
    std::string peerId;
    std::string peerName;
};

// One active Link Audio subscription, as /clockwork/clock/audio/inputs.reply
// reports it. `state` is the engine's LinkAudioConnectionState: 0 not
// subscribed, 1 connecting, 2 connected, 3 dropout.
struct LinkAudioInputInfo
{
    std::string peerName;
    std::string channelName;
    int busIdx = -1;             // the input channel pair's first channel; -1 unknown
    int sampleRate = 0;          // Hz; 0 until the first buffer
    int numChannels = 0;         // source channels, 1 or 2; 0 until the first buffer
    float bufferedMs = 0.0f;
    int state = 0;
    float latencySeconds = 0.0f;
    // What reached the engine's audio thread: frames it found missing since
    // the audio began, times the stream was lost and found again, renders
    // that left it a source frame or more off where it belonged, and drift.
    int underruns = 0;
    int resyncs = 0;
    int warps = 0;
    int driftPpm = 0;
};

// One plugin installed on this machine, from /clockwork/track/plugins: what
// the engine found when asked to scan its folders. `path` and `index` are
// what track/plugin/add takes.
struct TrackPluginInfo
{
    std::string name;
    std::string vendor;
    std::string format;      // "vst3" or "clap"
    std::string path;
    int index = 0;
    bool instrument = false;
};

// One parameter of a plugin, from /clockwork/track/plugin/params. `value` is
// in the plugin's own range (min..max), which is what track/plugin/param
// takes; the plugin's own editor reports edits normalized 0..1.
struct TrackParamInfo
{
    uint32_t id = 0;
    std::string name;
    float min = 0.0f;
    float max = 1.0f;
    float value = 0.0f;
    int group = 0;
    std::string groupName;
    bool automatable = true;
};

struct AudioDevicesInfo {
    std::vector<std::string> devices;
    // Driver type (e.g. "ASIO", "Windows Audio", "DirectSound") for each
    // device, parallel to `devices`. Same length when present. Used by
    // the GUI to filter the Output dropdown by selected driver.
    std::vector<std::string> deviceTypes;
    std::string currentDevice;
    std::string mode;
    int sampleRate = 0;
};

struct AudioInputDevicesInfo {
    std::vector<std::string> devices;
    // Parallel driver-type array, see AudioDevicesInfo::deviceTypes.
    std::vector<std::string> deviceTypes;
    std::string currentDevice;
};

// Per-driver device table (/clockwork/device-table): the same devices as
// AudioDevicesInfo/AudioInputDevicesInfo but grouped by driver and NOT
// deduped across drivers, so a client can render any driver's device list
// directly. Absent entirely when the engine predates the message — clients
// then fall back to filtering the flat lists by deviceTypes.
struct AudioDeviceTableInfo {
    struct DriverDevices {
        std::string driver;                 // exact JUCE type name
        std::vector<std::string> outputs;
        std::vector<std::string> inputs;
        // Per-device capability flags, parallel to outputs/inputs.
        // Comma-separated tokens: "follows-default" (row tracks the OS/
        // session default; render as the driver's default entry),
        // "exclusive-duplex" (both sides live on one node; picking it
        // anywhere selects it everywhere), "synthetic" (engine-contributed
        // row, not a literal JUCE device — the engine translates picking
        // it into a system-mode request). "" = plain device. The GUI
        // renders rows and semantics from these instead of synthesizing
        // an "OS Default" entry client-side.
        std::vector<std::string> outputFlags;
        std::vector<std::string> inputFlags;
    };
    std::string currentDriver;
    std::string intendedDriver;             // "" = no pending pick
    std::vector<DriverDevices> drivers;
};

struct AudioDeviceConfigInfo {
    int sampleRate = 0;
    int bufferSize = 0;
    int outputChannels = 0;
    int inputChannels = 0;
    // DSP→speaker delay reported by the device; 0 when the engine predates
    // the field. Visualisations delay by this to align with audible sound.
    int outputLatencySamples = 0;
    std::vector<int> availableSampleRates;
    std::vector<int> availableBufferSizes;
    std::vector<std::string> availableDrivers;
    std::string currentDriver;
    // The engine's pending driver pick (switchDriver with no openable
    // device yet); empty when nothing is pending. hasIntendedDriver is
    // false when the report predates the field (older engine) — the GUI
    // then falls back to inferring pending intent locally.
    std::string intendedDriver;
    bool hasIntendedDriver = false;
};

// Carries the truthful outcome of a debounced /clockwork/devices/switch
// from the engine. Two failure shapes are surfaced separately:
//   - success == false: the entire switch failed (no device opened, or
//     the engine rolled back). `error` carries the engine/JUCE message
//     verbatim. `actualOutput` and `actualInput` reflect whatever the
//     engine fell back to.
//   - success == true with inputUnavailable == true: the output opened
//     fine but the requested input couldn't be opened — the engine
//     fell back to output-only. `inputUnavailableReason` carries
//     JUCE's verbatim error for the input open. `actualInput` is empty.
// The GUI shows a modal carrying the verbatim JUCE message and reverts
// the affected dropdown. Engine does not enrich, translate, or
// speculate about cause.
struct AudioSwitchOutcome {
    bool        success            = false;
    std::string requestedOutput;
    std::string requestedInput;
    std::string actualOutput;
    std::string actualInput;
    std::string error;                  // top-level swap error
    bool        inputUnavailable   = false;
    std::string inputUnavailableReason; // JUCE's verbatim input-open error
    // The rate and buffer the engine is at now, which need not be those asked
    // for (a device another program holds at its own rate refuses ours). 0: an
    // engine that does not say.
    int         actualSampleRate   = 0;
    int         actualBufferSize   = 0;
};

enum class MidiType
{
    Out,
    In
};

struct MidiInfo
{
    MidiType type;
    std::string portInfo;
};

enum class StatusType
{
    Ack,
    AllComplete,
    Exited
};

struct StatusInfo
{
    StatusType type;
    std::string id;
};

struct VersionInfo
{
    std::string version;
    int num;
    std::string latestVersion;
    int latestVersionNum;
    int lastCheckedDay;
    int lastCheckedMonth;
    int lastCheckedYear;
    std::string platform;
};

enum class BufferType
{
    Replace,
    ReplaceIndex,
    ReplaceLines,
    RunIndex
};

struct BufferInfo
{
    BufferType type;
    std::string id;
    int bufferIndex;
    std::string content;
    int line;
    int index;
    int lineNumber;

    // replace-lines
    int startLine;
    int finishLine;
    int pointLine;
    int pointIndex;
};

// Callbacks from the API into your application/UI.
// These are not on the UI thread, and marshalling is left up to the client
struct IAPIClient
{
    virtual void Report(const MessageInfo& info) = 0;
    virtual void Status(const StatusInfo& info) = 0;
    virtual void Cue(const CueInfo& info) = 0;
    virtual void Midi(const MidiInfo& info) = 0;
    // Connected game-controller list, one device per line as
    // "enabled<TAB>name" (empty = none). Default no-op so non-GUI
    // consumers don't need to react.
    virtual void GamepadDevices(const std::string& devices) {}
    // The engine's tracks, in display order, after any change to any of
    // them. The WHOLE list every time: it is shared state, and a client
    // that accumulated deltas would eventually disagree with the engine
    // about what is loaded. `laneBase` is 0 until the engine has lanes for
    // tracks at all.
    virtual void Tracks(int /*laneBase*/, const std::vector<TrackInfo>& /*tracks*/) {}
    // A track's gain or mute moved; cheaper than the whole list.
    virtual void TrackState(int /*id*/, float /*gain*/, bool /*mute*/) {}
    // The Link Audio channels other peers announce, and our active
    // subscriptions to them — the answers to /clockwork/clock/audio/
    // channels/get and inputs/get, which the GUI's streams panel polls.
    // Through here, not a socket of the panel's own: the engine serves one
    // command transport, and it is the API's.
    virtual void LinkAudioChannels(const std::vector<LinkAudioChannelInfo>& /*channels*/) {}
    virtual void LinkAudioInputs(const std::vector<LinkAudioInputInfo>& /*inputs*/) {}
    // The folders the engine looks in for plugins: the user's own, then the
    // platform's.
    virtual void TrackFolders(const std::vector<std::string>& /*extra*/,
                              const std::vector<std::string>& /*platform*/) {}
    // Every plugin the engine found in those folders, after a track/scan,
    // a page at a time: `total` in all, this page from `offset`. The
    // engine's plugin process does the looking: a scan runs each plugin's
    // own code, and no GUI should.
    virtual void TrackPlugins(uint32_t /*total*/, uint32_t /*offset*/,
                              const std::vector<TrackPluginInfo>& /*plugins*/) {}
    // One page of a plugin's parameters, `offset` into `total`. The list
    // comes in pages because a synth publishes thousands and the wire is
    // a datagram.
    virtual void TrackParams(int /*handle*/, uint32_t /*total*/, uint32_t /*offset*/,
                             const std::vector<TrackParamInfo>& /*params*/) {}
    // A hosted plugin's parameter moved. `own`: the plugin's OWN edit —
    // someone turned a knob in its floating editor — as against a set by
    // name from code, echoed so a panel drawing the parameter can follow.
    // `normalized` is 0..1, the form both plugin formats use for this.
    virtual void TrackParamEdit(int /*handle*/, uint32_t /*id*/, double /*normalized*/,
                                bool /*own*/) {}
    // A track verb failed in a way the user must see: a name already taken,
    // a plugin that would not load, a rig that saved or loaded wrong.
    virtual void TrackError(const std::string& /*verb*/, const std::string& /*detail*/, int /*handle*/) {}
    virtual void Version(const VersionInfo& info) = 0;
    virtual void AudioDataAvailable(ProcessedAudioPtr audio) = 0;
    virtual void Buffer(const BufferInfo& info) = 0;
    virtual void ActiveLinks(const int numLinks) = 0;
    virtual void BPM(const double bpm) = 0;
    // Mixer levels changed server-side (set_drive!/set_volume! from code,
    // or a GUI change round-tripping). Both are linear gains: drive 0..4
    // into the limiter, outputVolume 0..1 after it. Default no-op so
    // non-GUI consumers don't need to react.
    virtual void MixerSettings(double /*drive*/, double /*outputVolume*/) {}
    virtual void Scsynth(const ScsynthInfo& scsynthInfo) = 0;
    virtual void AudioDevices(const AudioDevicesInfo& devicesInfo) = 0;
    virtual void AudioInputDevices(const AudioInputDevicesInfo& devicesInfo) = 0;
    // Per-driver device table; only fires on engines that broadcast
    // /clockwork/device-table. Default no-op so non-GUI consumers (and
    // older clients) don't need to react.
    virtual void AudioDeviceTable(const AudioDeviceTableInfo& /*table*/) {}
    virtual void AudioDeviceConfig(const AudioDeviceConfigInfo& configInfo) = 0;
    virtual void SupersonicSetup(int sampleRate, int bufferSize) = 0;
    virtual void SpiderReady() = 0;
    // Per-job run lifecycle (/run/started, /run/ended). Default no-op
    // so non-GUI consumers don't need to react.
    virtual void RunStarted(int /*jobId*/, const std::string& /*workspace*/) {}
    virtual void RunEnded(int /*jobId*/) {}
    // Transient editor line flash (e.g. a live_loop header pulsing each
    // iteration). workspace names the buffer, line is 1-based. Default no-op.
    virtual void Flash(const std::string& /*workspace*/, int /*line*/) {}
    // A live_loop started or was re-run: its audio is tapped into scope
    // buffer scopeNum and its header sits at line (1-based) in workspace.
    // Ended fires when the loop's thread dies. Default no-ops.
    virtual void LiveLoopScope(int /*jobId*/, const std::string& /*name*/,
                               const std::string& /*workspace*/, int /*line*/,
                               int /*scopeNum*/) {}
    virtual void LiveLoopScopeEnded(int /*jobId*/, const std::string& /*name*/) {}
    // Truthful outcome of a debounced device-switch — see
    // AudioSwitchOutcome. Default no-op so non-GUI consumers don't
    // need to react.
    virtual void AudioSwitchDone(const AudioSwitchOutcome& /*outcome*/) {}
    // The engine's state and why it changed (/clockwork/statechange: "boot",
    // "rate-change", "snapshot", "swap-failed-rollback"). Default no-op.
    virtual void AudioStateChanged(const std::string& /*state*/, const std::string& /*reason*/) {}
    // Called with each /clockwork/audio/source: "device", "timer",
    // "requests", or "none" when no audio device could be opened (nothing
    // plays until one is connected). Called once with the snapshot the
    // engine sends on registration, then on every change. Default no-op.
    virtual void AudioSourceChanged(const std::string& /*source*/) {}
    // Immediate accept/reject for /clockwork/devices/reopen (the engine
    // debounces: in-flight or <3s cooldown → rejected). Default no-op.
    virtual void AudioDeviceReopenReply(bool /*accepted*/, const std::string& /*reason*/) {}
};

// Always UDP
enum class APIProtocol
{
    UDP = 0,
    TCP = 1
};

struct LogSource
{
    std::string name;
    fs::path path;
    bool hasLivePanel = false;
};

struct APISettings
{
    bool logSynths = true;
    bool logCues = false;
    bool checkArgs = true;
    bool enableExternalSynths = true;
    bool timingGuarantees = false;
    int defaultMidiChannel = 1;    // -1 for every channel

    void Preprocess(std::string& code) const
    {
        if (!logSynths)
        {
            code = "use_debug false #__nosave__ set by Qt GUI user preferences.\n" + code;
        }

        if (!logCues)
        {
            code = "use_cue_logging false #__nosave__ set by Qt GUI user preferences.\n" + code;
        }

        if (checkArgs)
        {
            code = "use_arg_checks true #__nosave__ set by Qt GUI user preferences.\n" + code;
        }

        if (enableExternalSynths)
        {
            code = "use_external_synths true #__nosave__ set by Qt GUI user preferences.\n" + code;
        }

        if (timingGuarantees)
        {
            code = "use_timing_guarantees true #__nosave__ set by Qt GUI user preferences.\n" + code;
        }

        code = "use_midi_defaults channel: \"" + (defaultMidiChannel== -1 ? "*" : std::to_string(defaultMidiChannel)) + "\" #__nosave__ set by Qt GUI user preferences.\n" + code;
    }
};

class SonicPiAPI
{
public:
    explicit SonicPiAPI(IAPIClient* pClient, APIProtocol protocol = APIProtocol::UDP, LogOption logOption = LogOption::File);
    virtual ~SonicPiAPI();

    // Saved audio-device preferences handed to the daemon at spawn so the
    // engine's first open is already the user's device — otherwise the GUI's
    // post-boot restore has to cold-swap to it, booting the studio twice.
    // Empty/zero fields (and the GUI's __system__/__none__/__disabled__
    // sentinels) are omitted from the spawn args and the engine boots on its
    // defaults exactly as before.
    struct AudioBootPrefs
    {
        std::string outputDevice;
        std::string inputDevice;
        int sampleRate = 0;
        int bufferSize = 0;
        std::string audioDriver;
    };

    // Start the ruby server, connect the ports, find the paths.
    virtual APIInitResult Init(const fs::path& rootPath);
    virtual APIBootResult Boot(bool noScsynthInputs = false);
    virtual APIBootResult Boot(bool noScsynthInputs,
                               const AudioBootPrefs& audioPrefs);

    // Rotate the previous session's logs into the history dir and
    // truncate them ready for this run.
    virtual void CycleLogs();

    virtual bool LinkEnable();
    virtual bool LinkDisable();

    // SuperSonic network visibility: 0=Off, 1=LoopbackOnly, 2=NetworkWide.
    // Master gate for Link mesh + (when publish is on) Link Audio.
    enum class LinkVisibility { Off = 0, LoopbackOnly = 1, NetworkWide = 2 };
    virtual bool SetLinkVisibility(LinkVisibility mode);

    // Link Audio publish opt-in. Default off; channels aren't advertised
    // or sent until the user enables this.
    virtual bool SetLinkAudioPublish(bool enabled);

    // Identifier broadcast to other Link peers (default "SuperSonic";
    // Sonic Pi sets it to "Sonic Pi" on boot).
    virtual bool SetLinkPeerName(const std::string& name);

    virtual bool SetLinkBPM(double bpm);
    virtual void SetGlobalTimeWarp(double time);

    // Wait for the server to be in a good state
    virtual bool PingUntilServerCreated();
    virtual bool WaitUntilReady();

    // Non-blocking snapshots of the boot state WaitUntilReady blocks on.
    virtual bool IsServerReady();
    virtual bool HasServerErrored();

    // Shut down the API, close the server, ports, osc, etc.
    virtual void Shutdown();

    // Helper to send a buffer string to Ruby
    virtual void Run(const std::string& buffer, const std::string& text);

    // Run a code string as its own job without touching any buffer.
    // The workspace tags the job so /run/started can be matched back.
    // silent skips run logging and the spider's pre-run GC (for low-latency
    // one-shot previews such as keyboard/audition notes).
    virtual void RunCode(const std::string& code, const std::string& workspace, bool silent = false);

    // Stop all music
    virtual void Stop();

    // Stop a single job by id (from RunStarted)
    virtual void StopJob(int jobId);

    virtual void BufferNewLineAndIndent(int point_line, int point_index, int first_line, const std::string& code, const std::string& fileName);

    // ** Audio processor

    // Enable audio processing
    virtual void AudioProcessor_Enable(bool enable);

    // Enable FFT generation
    virtual void AudioProcessor_EnableFFT(bool enable);

    // Set Max FFT buckets to generate
    virtual void AudioProcessor_SetMaxFFTBuckets(uint32_t buckets);

    // Engine sample rate — used to map FFT bins to frequencies for the
    // log-spaced spectrum buckets
    virtual void AudioProcessor_SetSampleRate(int sampleRate);

    // Force the audio processor to reconnect to the scope shared memory.
    // Call after a cold-swap device change so the scope picks up the
    // freshly-allocated scope buffer from the rebuilt World.
    virtual void AudioProcessor_ResetConnection();

    // Client has used last audio data
    virtual void AudioProcessor_ConsumedAudio();

    std::vector<LogSource> GetLogSources();

    // Reader onto one of the engine's audio taps (SCOPE_OUT_SLOT is the
    // master mix, flowing from boot). Used by the session recorder. Keeps
    // the mapping it reads alive across a cold swap; invalid if the audio
    // processor hasn't attached.
    virtual shm_audio_buffer_reader AudioProcessor_GetAudioBufferReader(unsigned int slot);

    // Reader onto scope stream slot `scope_num`. Slot 0 is the master scope
    // (full mix); higher slots are independent fx_scope_out taps (inline
    // live-loop scopes, cards, the Examples jukebox). Invalid reader if the
    // audio processor hasn't connected. Combine with AudioProcessor_GetSampleClock
    // to window the stream on what the listener is currently hearing.
    virtual shm_tap_stream_reader AudioProcessor_GetScopeReader(unsigned int scope_num);

    // Seqlock-consistent snapshot of the engine's sample clock (sample
    // position ↔ wall-clock DAC time). `valid` is false until the engine has
    // published and while disconnected.
    virtual sample_clock_view AudioProcessor_GetSampleClock();

    // Flat pointer to the engine's PerformanceMetrics region (a block of
    // contiguous uint32 fields) in the cross-process shm mapping, or
    // nullptr if the audio processor hasn't connected yet. Consumed by
    // the GUI metrics panel, which reads the fields by index each tick.
    virtual const std::atomic<uint32_t>* AudioProcessor_GetMetrics();

    // Passive views onto the engine's OSC/debug rings and node-tree mirror,
    // for the SuperSonic observability panel. Empty when not connected.
    virtual ring_view AudioProcessor_GetInRing();
    virtual ring_view AudioProcessor_GetOutRing();
    virtual ring_view AudioProcessor_GetDebugRing();
    virtual node_tree_view AudioProcessor_GetNodeTree();
    virtual native_stats AudioProcessor_GetNativeStats();
    virtual bool AudioProcessor_HasNativeStats();

    std::string GetLogs();

    const int GetGuid() const;

    virtual bool TestAudio();

    // Get a unique path
    virtual const fs::path& GetPath(SonicPiPath piPath);

    // Get a port value
    virtual const int& GetPort(SonicPiPortId port);

    virtual bool SendOSC(oscpkt::Message m);
    virtual bool SendDaemonOSC(oscpkt::Message m);
    virtual bool SupersonicSendOSC(oscpkt::Message m);
    virtual void RequestAudioDevices();
    // The Link Audio streams panel's two questions: the channels peers
    // announce, and the inputs subscribed. Asked through the daemon, whose
    // connection to the engine gets the answers (ours discards what comes
    // back) and relays them here. False when the daemon is not there to ask.
    virtual bool RequestLinkAudioChannels();
    virtual bool RequestLinkAudioInputs();
    virtual int GetToken() const;

    virtual void LoadWorkspaces();

    virtual void SaveWorkspaces(const std::map<uint32_t, std::string>& workspaces);

    virtual uint32_t MaxWorkspaces() const;

    virtual bool SaveAndRunBuffer(const std::string& name, const std::string& code);

    virtual const APISettings& GetSettings() const;
    virtual void SetSettings(const APISettings& settings);

private:
    fs::path FindHomePath() const;

    BootDaemonInitResult StartBootDaemon(bool noScsynthInputs,
                                         const AudioBootPrefs& audioPrefs);
    bool StartOscServer();
    void StopOscServer();

    bool InitializePaths(const fs::path& root);
    void EnsurePathsAreCanonical();

    std::error_code RunProcess(const std::vector<std::string>& args, std::string* pOutput = nullptr);
    std::shared_ptr<reproc::process> StartProcess(const std::vector<std::string>& args);



private:

    std::map<SonicPiPath, fs::path> m_paths;
    std::map<SonicPiPortId, int> m_ports;

    bool m_homeDirWriteable = false;
    std::streambuf* m_coutbuf = nullptr;
    std::ofstream m_stdlog;
    // Line-stamping wrapper around m_stdlog's buffer (see TimestampLineBuf)
    std::unique_ptr<std::streambuf> m_stampbuf;

    std::shared_ptr<reproc::process> m_bootDaemonProcess;

    std::mutex m_osc_mtx;
    bool m_shutdown_engaged = false;
    std::atomic<bool> m_keep_alive = { true };
    LogOption m_logOption;
    // The log files are rotated by the first Boot() only (see there).
    bool m_logsCycled = false;


    std::thread m_oscServerThread;
    std::thread m_pingerThread;
    std::thread m_bootDaemonSockPingLoopThread;

    std::shared_ptr<OscServer> m_spOscSpiderServer;
    std::shared_ptr<OscSender> m_spOscSpiderSender;
    std::shared_ptr<OscSender> m_spOscDaemonSender;
    std::shared_ptr<AudioProcessor> m_spAudioProcessor;
    int m_token;
    // SuperSonic's per-boot secret, from the daemon: presented when the
    // engine's shared memory is attached (AudioProcessor).
    std::array<uint8_t, 32> m_engineSecret{};

    IAPIClient* m_pClient = nullptr;
    APIProtocol m_protocol = APIProtocol::UDP;

    enum State
    {
        Reset,
        Initializing,
        Invalid,
        Created,
        Error
    };
    // Atomic: written by the pinger/boot thread, polled from the GUI thread
    // (IsServerReady/HasServerErrored and WaitUntilReady's sleep loop).
    std::atomic<State> m_state = State::Reset;
    uint64_t m_startServerTime;
    APISettings m_settings;
};

inline uint64_t timer_start()
{
    using namespace std::chrono;
    return duration_cast<microseconds>(high_resolution_clock::now().time_since_epoch()).count();
}

inline float timer_stop(uint64_t start)
{
    using namespace std::chrono;
    auto now = duration_cast<microseconds>(high_resolution_clock::now().time_since_epoch()).count();
    return float((now - start) / 1000000.0);
}

inline float time_to_float_seconds(const TimePoint& pt)
{
    return std::chrono::duration_cast<std::chrono::milliseconds>(pt.time_since_epoch()).count() / 1000.0f;
}

} // namespace SonicPi
