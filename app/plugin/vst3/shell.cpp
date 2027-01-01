// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//
// Sonic Pi as a VST3 instrument: each instance its own Sonic Pi (instance.h),
// rendered from process(), with the web GUI as its editor (lib.rs). The COM
// shape follows rerezzed/src/vst3_shell.cpp: interface headers only, one
// component that is also its own controller.
#include "pluginterfaces/base/funknown.h"
#include "pluginterfaces/base/ibstream.h"
#include "pluginterfaces/base/ipluginbase.h"
#include "pluginterfaces/vst/ivstaudioprocessor.h"
#include "pluginterfaces/vst/ivstcomponent.h"
#include "pluginterfaces/vst/ivsteditcontroller.h"
#include "pluginterfaces/vst/ivstevents.h"
#include "pluginterfaces/vst/ivstmidicontrollers.h"
#include "pluginterfaces/vst/ivstparameterchanges.h"
#include "pluginterfaces/vst/ivstprocesscontext.h"
#include "pluginterfaces/vst/vstspeaker.h"
#include "pluginterfaces/vst/vsttypes.h"
#include "pluginterfaces/gui/iplugview.h"
#include "pluginterfaces/gui/iplugviewcontentscalesupport.h"

#ifdef __APPLE__
#include <CoreFoundation/CoreFoundation.h>
#endif
#ifdef _WIN32
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#ifndef NOMINMAX
#define NOMINMAX
#endif
#include <windows.h>
#endif

#include <algorithm>
#include <atomic>
#include <cstring>
#include <string>
#include <vector>

#include "plugin.h"
#ifdef SP_MIDI_OUTLETS
#include <clockwork_embed.h>   // MIDI outlets
#endif
#include <cmath>

using namespace Steinberg;
using namespace Steinberg::Vst;

extern "C" {
void* sp_view_attach (void* parent, unsigned width, unsigned height, SpInstance* instance, void* host);
void  sp_log_enable (const char* format);   // filelog.rs: a host has loaded the plugin, so its lines go to the user's log folder
void  sp_view_resize (void* view, unsigned width, unsigned height);
void  sp_view_detach (void* view);
int   sp_host_key (void* view, int down, int key, int code, int mods);
void  sp_host_note (const char* text);
int   sp_parent_ready (void* parent);
#ifdef SP_MIDI_OUTLETS
// The outlet a window is for (outlet_view.rs, OutletHost). `state`: the channels it sends, bit 0 for channel 1; any
// thread, and in bit 16 whether its list is shown. `set`: the person turned a channel, 1 to 16, on or off; the main
// thread. `list`, `help`: the person showed or hid the list, or the help; the main thread. `watch`: the window is shown, or
// no longer. `seen`: what the Sonic Pis have sent since it was last asked (clockwork_midi_outlet_seen).
struct SpOutletHost
{
    void* ctx;
    uint32_t (*state) (void* ctx);
    void (*set) (void* ctx, int channel, int on);
    void (*list) (void* ctx, int shown);
    void (*help) (void* ctx, int shown);
    void (*watch) (void* ctx, int watched);
    uint32_t (*seen) (void* ctx, ClockworkEmbedMidi* seen, uint32_t capacity);
};
void* sp_outlet_view_attach (void* parent, unsigned width, unsigned height, SpOutletHost host);
void  sp_outlet_view_resize (void* view, unsigned width, unsigned height);
void  sp_outlet_view_detach (void* view);
#endif
}

namespace {

static const DECLARE_UID (kSonicPiUID, 0x2F6C1D84, 0x7A3B4E19, 0x9C05D6E2, 0x41B8F07A);
#ifdef SP_MIDI_OUTLETS
static const DECLARE_UID (kOutletUID, 0x8E41B6D0, 0x53CA4F27, 0xB19E07A4, 0x6D2F3C85);
#endif

inline bool sameIID (const void* a, const void* b)
{
    return std::memcmp (a, b, sizeof (TUID)) == 0;
}

// A host's event as the MIDI message it stands for: a note on, a note off, or a key's pressure. VST3 hands a plugin
// nothing else as an event (a controller or a bend comes only as a parameter). False for any other event.
inline bool eventToMidi (const Event& e, uint8_t bytes[3])
{
    const auto seven = [] (float v) { return static_cast<uint8_t> (v <= 0.f ? 0 : v >= 1.f ? 127 : static_cast<int> (v * 127.f + 0.5f)); };
    switch (e.type) {
        case Event::kNoteOnEvent:
            bytes[0] = static_cast<uint8_t> (0x90 | (e.noteOn.channel & 0x0F));
            bytes[1] = static_cast<uint8_t> (e.noteOn.pitch & 0x7F);
            // a note on is never velocity 0, which in MIDI is a note off
            bytes[2] = seven (e.noteOn.velocity) ? seven (e.noteOn.velocity) : uint8_t (1);
            return true;
        case Event::kNoteOffEvent:
            bytes[0] = static_cast<uint8_t> (0x80 | (e.noteOff.channel & 0x0F));
            bytes[1] = static_cast<uint8_t> (e.noteOff.pitch & 0x7F);
            bytes[2] = seven (e.noteOff.velocity);
            return true;
        case Event::kPolyPressureEvent:
            bytes[0] = static_cast<uint8_t> (0xA0 | (e.polyPressure.channel & 0x0F));
            bytes[1] = static_cast<uint8_t> (e.polyPressure.pitch & 0x7F);
            bytes[2] = seven (e.polyPressure.pressure);
            return true;
        default:
            return false;
    }
}

// A MIDI message a program sent as the event a host takes for it, at its frame of the buffer. Notes and a key's
// pressure are events of their own; a controller, a program change, a channel's pressure and a bend go as the
// legacy MIDI event, which most hosts pass on. False for what VST3 has no event for (MIDI clock, start, stop).
inline bool midiToEvent (const SpMidi& m, Event& e)
{
    if (m.length < 2) return false;
    std::memset (&e, 0, sizeof e);
    e.busIndex = 0;
    e.sampleOffset = static_cast<int32> (m.frame);
    const int16 channel = static_cast<int16> (m.bytes[0] & 0x0F);
    const uint8_t a = m.bytes[1] & 0x7F, b = m.length > 2 ? (m.bytes[2] & 0x7F) : 0;
    const auto legacy = [&] (uint8 control, uint8_t value, uint8_t value2) {
        e.type = Event::kLegacyMIDICCOutEvent;
        e.midiCCOut.controlNumber = control;
        e.midiCCOut.channel = static_cast<int8> (channel);
        e.midiCCOut.value = static_cast<int8> (value);
        e.midiCCOut.value2 = static_cast<int8> (value2);
    };
    switch (m.bytes[0] & 0xF0) {
        case 0x90:
            if (b == 0) {   // a note on of velocity 0 is a note off
                e.type = Event::kNoteOffEvent;
                e.noteOff.channel = channel; e.noteOff.pitch = a; e.noteOff.velocity = 0.f; e.noteOff.noteId = -1;
                return true;
            }
            e.type = Event::kNoteOnEvent;
            e.noteOn.channel = channel; e.noteOn.pitch = a; e.noteOn.velocity = b / 127.f; e.noteOn.noteId = -1;
            return true;
        case 0x80:
            e.type = Event::kNoteOffEvent;
            e.noteOff.channel = channel; e.noteOff.pitch = a; e.noteOff.velocity = b / 127.f; e.noteOff.noteId = -1;
            return true;
        case 0xA0:
            e.type = Event::kPolyPressureEvent;
            e.polyPressure.channel = channel; e.polyPressure.pitch = a; e.polyPressure.pressure = b / 127.f; e.polyPressure.noteId = -1;
            return true;
        case 0xB0: legacy (a, b, 0); return true;
        case 0xC0: legacy (kCtrlProgramChange, a, 0); return true;
        case 0xD0: legacy (kAfterTouch, a, 0); return true;
        case 0xE0: legacy (kPitchBend, a, b); return true;
        default: return false;
    }
}

inline void toStr128 (const char* s, String128 out)
{
    int i = 0;
    for (; s[i] && i < 127; ++i)
        out[i] = static_cast<char16> (static_cast<unsigned char> (s[i]));
    out[i] = 0;
}

class SonicPiProcessor;
// What the processor keeps for its host (plugin.h): its instance, the editor's size, the page's storage.
SpPlugin* pluginOf (SonicPiProcessor* processor);
void retainProcessor (SonicPiProcessor* processor);
void releaseProcessor (SonicPiProcessor* processor);

// A view a host shows that holds one of the plugin's pages: what the editor and the window of Sonic Pi Tap
// share. Its size is kept in points, as macOS has it, so a project's size is the same on either. A Windows host
// sizes a view in its window's pixels, which are the points times the window's scale: the host's, when it says it
// (IPlugViewContentScaleSupport), and until then the system's.
class PageView : public IPlugView
#ifdef _WIN32
               , public IPlugViewContentScaleSupport
#endif
{
public:
    PageView () : mRefCount (1)
    {
#ifdef _WIN32
        mScale = GetDpiForSystem () / 96.0;
#endif
    }
    // A view of one kind calls removed() in its own destructor: by this one its page is no longer its to hide.
    virtual ~PageView () { stopRetry (); }

    tresult PLUGIN_API queryInterface (const TUID iid, void** obj) override
    {
        if (!obj) return kInvalidArgument;
        if (sameIID (iid, FUnknown_iid) || sameIID (iid, IPlugView_iid))
            *obj = static_cast<IPlugView*> (this);
#ifdef _WIN32
        else if (sameIID (iid, IPlugViewContentScaleSupport_iid))
            *obj = static_cast<IPlugViewContentScaleSupport*> (this);
#endif
        else { *obj = nullptr; return kNoInterface; }
        addRef ();
        return kResultOk;
    }
    uint32 PLUGIN_API addRef () override { return static_cast<uint32> (++mRefCount); }
    uint32 PLUGIN_API release () override
    {
        const uint32 rc = static_cast<uint32> (--mRefCount);
        if (rc == 0) delete this;
        return rc;
    }

    tresult PLUGIN_API isPlatformTypeSupported (FIDString type) override
    {
#ifdef _WIN32
        return (type && std::strcmp (type, kPlatformTypeHWND) == 0) ? kResultTrue : kResultFalse;
#else
        return (type && std::strcmp (type, kPlatformTypeNSView) == 0) ? kResultTrue : kResultFalse;
#endif
    }

    tresult PLUGIN_API attached (void* parent, FIDString type) override
    {
        if (!parent || isPlatformTypeSupported (type) != kResultTrue) return kInvalidArgument;
        if (mParent) return kResultOk;
        mParent = parent;
        // wry needs the view to be in a window already, and hosts may attach first.
        if (!tryAttach ()) startRetry ();
        return kResultOk;
    }

    tresult PLUGIN_API removed () override
    {
        stopRetry ();
        hide ();
        mShown = false;
        mParent = nullptr;
        return kResultOk;
    }

    tresult PLUGIN_API onWheel (float) override { return kResultFalse; }
    tresult PLUGIN_API onKeyDown (char16, int16, int16) override { return kResultFalse; }
    tresult PLUGIN_API onKeyUp (char16, int16, int16) override { return kResultFalse; }
    tresult PLUGIN_API onFocus (TBool) override { return kResultOk; }

    tresult PLUGIN_API getSize (ViewRect* size) override
    {
        if (!size) return kInvalidArgument;
        size->left = 0; size->top = 0;
        size->right = px (mWidth); size->bottom = px (mHeight);
        return kResultOk;
    }

    tresult PLUGIN_API onSize (ViewRect* newSize) override
    {
        if (!newSize) return kInvalidArgument;
        mWidth  = pt (newSize->right - newSize->left);
        mHeight = pt (newSize->bottom - newSize->top);
        sized ((unsigned) (newSize->right - newSize->left), (unsigned) (newSize->bottom - newSize->top));
        return kResultOk;
    }

    tresult PLUGIN_API setFrame (IPlugFrame* frame) override { mFrame = frame; return kResultOk; }

#ifdef _WIN32
    // The host's scale for the window it shows the view in (a monitor's DPI): the view keeps its size in points
    // and asks the host for the pixels that now make.
    tresult PLUGIN_API setContentScaleFactor (ScaleFactor factor) override
    {
        if (factor <= 0 || factor == mScale) return kResultTrue;
        mScale = factor;
        sp_host_note (("content scale " + std::to_string (factor)).c_str ());
        ViewRect rect (0, 0, px (mWidth), px (mHeight));
        if (mFrame && mParent) mFrame->resizeView (this, &rect);
        return kResultTrue;
    }
#endif

protected:
    // The page, put in the host's view `parent` at a size in the host's units, taken out again, and told a new
    // size. show() is called once the host's view has a window, and hide() whether or not show() was.
    virtual void show (void* parent, unsigned width, unsigned height) = 0;
    virtual void hide () = 0;
    virtual void sized (unsigned width, unsigned height) = 0;

    // Points to the host's units and back: the same on macOS, pixels on Windows.
    int32 px (int32 points) const { return static_cast<int32> (points * mScale + 0.5); }
    int32 pt (int32 units) const { return static_cast<int32> (units / mScale + 0.5); }

    void* mParent = nullptr;
    IPlugFrame* mFrame = nullptr;   // the host's, while it shows the view (not held: VST3's rule)
    double mScale = 1.0;            // the host's pixels to a point: 1 on macOS
    int32 mWidth = 0;
    int32 mHeight = 0;

private:
    // True once there is nothing left to wait for, whether or not it worked.
    bool tryAttach ()
    {
        if (!sp_parent_ready (mParent)) return false;
        show (mParent, (unsigned) px (mWidth), (unsigned) px (mHeight));
        mShown = true;
        return true;
    }

#ifdef __APPLE__
    static void retry (CFRunLoopTimerRef, void* info)
    {
        auto* self = static_cast<PageView*> (info);
        if (self->mParent && !self->mShown && self->tryAttach ()) self->stopRetry ();
    }

    void startRetry ()
    {
        sp_host_note ("attached before the view had a window; waiting");
        CFRunLoopTimerContext ctx = { 0, this, nullptr, nullptr, nullptr };
        mRetry = CFRunLoopTimerCreate (kCFAllocatorDefault, CFAbsoluteTimeGetCurrent () + 0.05,
                                       0.05, 0, 0, &retry, &ctx);
        if (mRetry) CFRunLoopAddTimer (CFRunLoopGetMain (), mRetry, kCFRunLoopCommonModes);
    }

    void stopRetry ()
    {
        if (!mRetry) return;
        CFRunLoopTimerInvalidate (mRetry);
        CFRelease (mRetry);
        mRetry = nullptr;
    }
#else
    // A Windows host hands over a window that is already there (sp_parent_ready), so there is never a wait.
    void startRetry () { sp_host_note ("attached to a window that is not there"); }
    void stopRetry () {}
#endif

    std::atomic<int32> mRefCount;
    bool mShown = false;            // show() has been called for the view the host attached
#ifdef __APPLE__
    CFRunLoopTimerRef mRetry = nullptr;
#endif
};

// Sonic Pi's editor: the page a person codes in.
class SonicPiView : public PageView
{
public:
    explicit SonicPiView (SonicPiProcessor* processor) : mProcessor (processor)
    {
        retainProcessor (processor);
        pluginOf (processor)->editorSize (mWidth, mHeight);   // opened at the size it was left at
    }
    ~SonicPiView () override { removed (); releaseProcessor (mProcessor); }

    tresult PLUGIN_API onKeyDown (char16 key, int16 code, int16 mods) override
    {
        return sp_host_key (mView, 1, key, code, mods) ? kResultTrue : kResultFalse;
    }
    tresult PLUGIN_API onKeyUp (char16 key, int16 code, int16 mods) override
    {
        return sp_host_key (mView, 0, key, code, mods) ? kResultTrue : kResultFalse;
    }
    tresult PLUGIN_API onFocus (TBool state) override
    {
        sp_host_note (state ? "vst3 focus in" : "vst3 focus out");
        return kResultOk;
    }

    tresult PLUGIN_API canResize () override { return kResultTrue; }

    tresult PLUGIN_API checkSizeConstraint (ViewRect* rect) override
    {
        if (!rect) return kInvalidArgument;
        if (rect->right - rect->left < px (SpPlugin::kSmallestWidth)) rect->right = rect->left + px (SpPlugin::kSmallestWidth);
        if (rect->bottom - rect->top < px (SpPlugin::kSmallestHeight)) rect->bottom = rect->top + px (SpPlugin::kSmallestHeight);
        return kResultTrue;
    }

protected:
    void show (void* parent, unsigned width, unsigned height) override
    {
        SpPlugin* plugin = pluginOf (mProcessor);
        mView = sp_view_attach (parent, width, height, plugin->instance (), plugin);
        plugin->setEditor (mView);
        // a size asked for from inside (the page's grip): the host is asked for it, and sizes the view (onSize)
        plugin->setResizer ([this] (int32_t width, int32_t height) {
            if (!mFrame) return;
            ViewRect rect (0, 0, px (width), px (height));
            mFrame->resizeView (this, &rect);
        });
    }

    void hide () override
    {
        pluginOf (mProcessor)->setResizer (nullptr);
        if (mView) { pluginOf (mProcessor)->setEditor (nullptr); sp_view_detach (mView); mView = nullptr; }
    }

    void sized (unsigned width, unsigned height) override
    {
        if (mView) sp_view_resize (mView, width, height);
        pluginOf (mProcessor)->setEditorSize (mWidth, mHeight);
        // said, so the log shows who sized it: the person, or a host restoring a size of its own
        sp_host_note (("editor resized to " + std::to_string (mWidth) + "x" + std::to_string (mHeight)).c_str ());
    }

private:
    SonicPiProcessor* mProcessor;   // held: it owns the instance the editor talks to
    void* mView = nullptr;
};

// The plugin's stereo outputs: the main one, and 15 more that a host can turn on. Two of the engine's channels each
// (core/instance.cpp, OUTPUT_CHANNELS).
constexpr int32 kOutputs = 16;
// Its stereo inputs: the one it always had, and 7 more. Two of the engine's channels each (INPUT_CHANNELS).
constexpr int32 kInputs = 8;

class SonicPiProcessor : public IComponent, public IAudioProcessor, public IEditController,
                         public IProcessContextRequirements
{
public:
    SonicPiProcessor () : mRefCount (1) {}
    virtual ~SonicPiProcessor () = default;

    SpPlugin* plugin () { return &mPlugin; }

    tresult PLUGIN_API queryInterface (const TUID iid, void** obj) override
    {
        if (!obj) return kInvalidArgument;
        if (sameIID (iid, FUnknown_iid) || sameIID (iid, IPluginBase_iid) || sameIID (iid, IComponent_iid))
            *obj = static_cast<IComponent*> (this);
        else if (sameIID (iid, IAudioProcessor_iid))
            *obj = static_cast<IAudioProcessor*> (this);
        else if (sameIID (iid, IEditController_iid))
            *obj = static_cast<IEditController*> (this);
        else if (sameIID (iid, IProcessContextRequirements_iid))
            *obj = static_cast<IProcessContextRequirements*> (this);
        else { *obj = nullptr; return kNoInterface; }
        addRef ();
        return kResultOk;
    }
    uint32 PLUGIN_API addRef () override { return static_cast<uint32> (++mRefCount); }
    uint32 PLUGIN_API release () override
    {
        const uint32 rc = static_cast<uint32> (--mRefCount);
        if (rc == 0) delete this;
        return rc;
    }

    tresult PLUGIN_API initialize (FUnknown*) override
    {
        sp_log_enable ("VST3");
        return kResultOk;
    }
    tresult PLUGIN_API terminate () override { return kResultOk; }

    // Unanswered so a host asks this object for IEditController.
    tresult PLUGIN_API getControllerClassId (TUID) override { return kNotImplemented; }
    tresult PLUGIN_API setIoMode (IoMode) override { return kResultOk; }

    int32 PLUGIN_API getBusCount (MediaType type, BusDirection dir) override
    {
        // The stereo outputs (kOutputs: the main one, and the rest for sound_out to send to tracks of their own),
        // and the stereo inputs for live_audio (kInputs). A MIDI input and a MIDI output: Sonic Pi's port `daw`. (Ableton Live
        // refuses an instrument without a MIDI input: "plugin has instrument category, but no valid event input
        // bus".)
        if (type == kAudio) return dir == kOutput ? kOutputs : kInputs;
        return type == kEvent ? 1 : 0;
    }

    tresult PLUGIN_API getBusInfo (MediaType type, BusDirection dir, int32 index, BusInfo& bus) override
    {
        if (index < 0 || index >= getBusCount (type, dir)) return kInvalidArgument;
        std::memset (&bus, 0, sizeof (bus));
        bus.mediaType = type;
        bus.direction = dir;
        bus.busType   = kMain;
        bus.flags     = BusInfo::kDefaultActive;
        if (type == kAudio && dir == kOutput) {
            // The first is what a host plays on the plugin's own track. The others are off until the host turns them
            // on. Each is named by its two channels as a program numbers them, as a sound card's are: "Out 3/4" is
            // what `sound_out_stereo, output: 3` plays on.
            bus.channelCount = 2;
            if (index > 0) bus.flags = 0;
            const std::string name = "Out " + std::to_string (index * 2 + 1) + "/" + std::to_string (index * 2 + 2);
            toStr128 (name.c_str (), bus.name);
            return kResultOk;
        }
        if (type == kAudio && dir == kInput) {
            // An instrument's inputs are side inputs to its host, which need not connect any. The first is on as
            // it always was. Named as the outputs are: "In 3/4" is what `live_audio :name, input: 3` plays.
            bus.channelCount = 2;
            bus.busType = kAux;
            if (index > 0) bus.flags = 0;
            const std::string name = "In " + std::to_string (index * 2 + 1) + "/" + std::to_string (index * 2 + 2);
            toStr128 (name.c_str (), bus.name);
            return kResultOk;
        }
        if (type == kEvent) {
            bus.channelCount = 16;
            toStr128 (dir == kInput ? "MIDI In" : "MIDI Out", bus.name);
            return kResultOk;
        }
        return kInvalidArgument;
    }

    tresult PLUGIN_API getRoutingInfo (RoutingInfo&, RoutingInfo&) override { return kNotImplemented; }
    tresult PLUGIN_API activateBus (MediaType type, BusDirection dir, int32 index, TBool) override
    {
        return index < getBusCount (type, dir) && index >= 0 ? kResultOk : kInvalidArgument;
    }
    tresult PLUGIN_API setActive (TBool) override { return kResultOk; }
    // The state a host keeps in its project, the component's and the controller's alike (one object is both): the
    // plugin's own bytes (plugin.h). With the editor open, the page starts again on what came.
    tresult PLUGIN_API setState (IBStream* stream) override
    {
        const auto read = [stream] (void* out, uint32_t bytes) {
            int32 got = 0;
            return stream && stream->read (out, int32 (bytes), &got) == kResultOk && got == int32 (bytes);
        };
        if (!mPlugin.readState (read)) return kResultFalse;
        mPlugin.editorTakesState ();
        return kResultOk;
    }
    tresult PLUGIN_API getState (IBStream* stream) override
    {
        std::vector<uint8_t> state = mPlugin.writeState ();
        int32 put = 0;
        return stream && stream->write (state.data (), int32 (state.size ()), &put) == kResultOk && put == int32 (state.size ())
               ? kResultOk : kResultFalse;
    }

    tresult PLUGIN_API setBusArrangements (SpeakerArrangement* inputs, int32 numIns,
                                           SpeakerArrangement* outputs, int32 numOuts) override
    {
        // every bus is stereo, and a host may say fewer than there are
        if (numIns < 0 || numIns > kInputs || numOuts < 1 || numOuts > kOutputs) return kResultFalse;
        for (int32 i = 0; i < numIns; ++i)
            if (inputs[i] != SpeakerArr::kStereo) return kResultFalse;
        for (int32 i = 0; i < numOuts; ++i)
            if (outputs[i] != SpeakerArr::kStereo) return kResultFalse;
        return kResultTrue;
    }

    tresult PLUGIN_API getBusArrangement (BusDirection dir, int32 index, SpeakerArrangement& arr) override
    {
        if (index < 0 || index >= getBusCount (kAudio, dir)) return kInvalidArgument;
        arr = SpeakerArr::kStereo;   // the input and every output
        return kResultOk;
    }

    tresult PLUGIN_API canProcessSampleSize (int32 size) override
    {
        return size == kSample32 ? kResultTrue : kResultFalse;
    }
    uint32 PLUGIN_API getLatencySamples () override { return 0; }
    uint32 PLUGIN_API getTailSamples () override { return 0; }
    // The instance starts the first time the host says its rate, and keeps its runs when the rate changes.
    tresult PLUGIN_API setupProcessing (ProcessSetup& setup) override
    {
        if (setup.symbolicSampleSize != kSample32 || setup.sampleRate <= 0) return kResultFalse;
        const uint32_t frames = setup.maxSamplesPerBlock > 0 ? (uint32_t) setup.maxSamplesPerBlock : 4096;
        if (const bool exporting = setup.processMode == kOffline; exporting != mExporting) {
            mExporting = exporting;
            sp_host_note (exporting ? "VST3: the host is exporting" : "VST3: the host has finished exporting");
        }
        std::string why;
        if (!mPlugin.start (setup.sampleRate, frames, why)) return kResultFalse;
        mUnheard.assign (frames, 0.0f);
        mSilence.assign (frames, 0.0f);
        return kResultOk;
    }
    tresult PLUGIN_API setProcessing (TBool) override { return kResultOk; }

    // What process() reads of the host's transport: a host fills in no more than it is asked for.
    uint32 PLUGIN_API getProcessContextRequirements () override
    {
        return kNeedTempo | kNeedTimeSignature | kNeedTransportState | kNeedProjectTimeMusic | kNeedBarPositionMusic;
    }

    tresult PLUGIN_API process (ProcessData& data) override
    {
        if (data.numOutputs < 1 || !data.outputs || !data.outputs[0].channelBuffers32 || data.numSamples <= 0)
            return kResultOk;
        AudioBusBuffers& out = data.outputs[0];
        if (SpInstance* instance = mPlugin.instance ()) {
            // The host's transport at this buffer's first frame: its tempo, its time signature, whether it plays,
            // and where it is in its bar (from the bar line it last passed, where it says that).
            SpTransport transport {};
            transport.beat_in_bar = -1.0;
            transport.playing = -1;
            transport.song_beat = NAN;
            if (const ProcessContext* context = data.processContext) {
                if (context->state & ProcessContext::kTempoValid) transport.bpm = context->tempo;
                if (context->state & ProcessContext::kTimeSigValid) {
                    transport.meter_num = context->timeSigNumerator;
                    transport.meter_den = context->timeSigDenominator;
                }
                transport.playing = (context->state & ProcessContext::kPlaying) ? 1 : 0;
                if (context->state & ProcessContext::kProjectTimeMusicValid) {
                    transport.song_beat = context->projectTimeMusic;
                    const double fromBar = (context->state & ProcessContext::kBarPositionValid)
                                         ? context->projectTimeMusic - context->barPositionMusic
                                         : context->projectTimeMusic;
                    // a position before the project's start counts back from its first bar line
                    transport.beat_in_bar = fromBar >= 0.0 ? fromBar : 0.0;
                }
            }
            sp_instance_transport (instance, &transport);
            sp_instance_exporting (instance, mExporting || data.processMode == kOffline);
            // The host's notes, each for its frame of this buffer: cues at "/midi:daw:<channel>/note_on".
            if (data.inputEvents) {
                const int32 count = data.inputEvents->getEventCount ();
                for (int32 i = 0; i < count; ++i) {
                    Event e {};
                    uint8_t bytes[3] = {};
                    if (data.inputEvents->getEvent (i, e) != kResultOk || !eventToMidi (e, bytes)) continue;
                    const int32 at = e.sampleOffset < 0 ? 0 : e.sampleOffset >= data.numSamples ? data.numSamples - 1 : e.sampleOffset;
                    sp_instance_midi_in (instance, bytes, 3, static_cast<uint32_t> (at));
                }
            }
            // The host's inputs, those it has connected: what live_audio plays. Each gets its pair of the engine's
            // channels; the pairs of the others, up to the last one connected, are silence.
            const float* inputs[kInputs * 2];
            uint32_t heard = 0;
            const bool quiet = mSilence.size () >= static_cast<size_t> (data.numSamples);
            for (int32 b = 0; data.inputs && b < data.numInputs && b < kInputs; ++b) {
                const AudioBusBuffers& bus = data.inputs[b];
                const bool on = bus.numChannels == 2 && bus.channelBuffers32 && bus.channelBuffers32[0] && bus.channelBuffers32[1];
                if (!on && !quiet) break;
                inputs[b * 2]     = on ? bus.channelBuffers32[0] : mSilence.data ();
                inputs[b * 2 + 1] = on ? bus.channelBuffers32[1] : mSilence.data ();
                if (on) heard = static_cast<uint32_t> (b + 1) * 2;
            }
            // Every output the host has turned on gets its pair of the engine's channels; the engine renders the
            // pairs of the others, up to the last one that is on, into a buffer nobody hears.
            float* channels[kOutputs * 2];
            uint32_t rendered = 0;
            const int32 buses = data.numOutputs < kOutputs ? data.numOutputs : kOutputs;
            const bool spare = mUnheard.size () >= static_cast<size_t> (data.numSamples);
            for (int32 b = 0; b < buses; ++b) {
                const AudioBusBuffers& bus = data.outputs[b];
                const bool on = bus.numChannels == 2 && bus.channelBuffers32 && bus.channelBuffers32[0] && bus.channelBuffers32[1];
                if (!on && (b == 0 || !spare)) break;
                channels[b * 2]     = on ? bus.channelBuffers32[0] : mUnheard.data ();
                channels[b * 2 + 1] = on ? bus.channelBuffers32[1] : mUnheard.data ();
                if (on) rendered = static_cast<uint32_t> (b + 1) * 2;
            }
            if (rendered == 0) {   // a main output that is not a stereo pair: as before, whatever channels it has
                for (int32 c = 0; c < out.numChannels && c < 2; ++c) channels[rendered++] = out.channelBuffers32[c];
            }
            sp_instance_render (instance, channels, rendered, heard ? inputs : nullptr, heard, (uint32_t) data.numSamples);
            // Send the host the MIDI events a program sent to `daw` that are due in this buffer, each at its frame.
            // Always take the events, even when the host gives no outputEvents list: events left in the engine would
            // be sent late later.
            SpMidi sent[64];
            for (uint32_t n; (n = sp_instance_midi_out (instance, sent, 64)) > 0;) {
                if (!data.outputEvents) {
                    sp_instance_midi_dropped (instance, n);
                    continue;
                }
                for (uint32_t i = 0; i < n; ++i) {
                    Event e {};
                    if (midiToEvent (sent[i], e)) data.outputEvents->addEvent (e);
                }
            }
            for (int32 b = 0; b < static_cast<int32> ((rendered + 1) / 2); ++b) data.outputs[b].silenceFlags = 0;
            silent (data, static_cast<int32> ((rendered + 1) / 2));
            return kResultOk;
        }
        silent (data, 0);
        return kResultOk;
    }

    // Fills the host's output buses from `first` on with silence, and says so.
    static void silent (ProcessData& data, int32 first)
    {
        for (int32 b = first; b < data.numOutputs; ++b) {
            AudioBusBuffers& bus = data.outputs[b];
            if (!bus.channelBuffers32) continue;
            for (int32 channel = 0; channel < bus.numChannels; ++channel)
                if (float* o = bus.channelBuffers32[channel])
                    std::memset (o, 0, sizeof (float) * static_cast<size_t> (data.numSamples));
            bus.silenceFlags = (uint64 (1) << bus.numChannels) - 1;
        }
    }

    tresult PLUGIN_API setComponentState (IBStream*) override { return kResultOk; }
    int32 PLUGIN_API getParameterCount () override { return 0; }
    tresult PLUGIN_API getParameterInfo (int32, ParameterInfo&) override { return kInvalidArgument; }
    tresult PLUGIN_API getParamStringByValue (ParamID, ParamValue, String128) override { return kInvalidArgument; }
    tresult PLUGIN_API getParamValueByString (ParamID, TChar*, ParamValue&) override { return kNotImplemented; }
    ParamValue PLUGIN_API normalizedParamToPlain (ParamID, ParamValue norm) override { return norm; }
    ParamValue PLUGIN_API plainParamToNormalized (ParamID, ParamValue plain) override { return plain; }
    ParamValue PLUGIN_API getParamNormalized (ParamID) override { return 0.0; }
    tresult PLUGIN_API setParamNormalized (ParamID, ParamValue) override { return kInvalidArgument; }
    tresult PLUGIN_API setComponentHandler (IComponentHandler*) override { return kResultOk; }

    IPlugView* PLUGIN_API createView (FIDString name) override
    {
        return (name && std::strcmp (name, ViewType::kEditor) == 0) ? new SonicPiView (this) : nullptr;
    }

private:
    std::atomic<int32> mRefCount;
    SpPlugin mPlugin { "VST" };
    // What the engine renders for an output the host has turned off, when a later one is on: as long as the largest
    // buffer the host said it would ask for (setupProcessing).
    std::vector<float> mUnheard;
    // What the engine plays for an input the host has not connected, when a later one is: silence, as long.
    std::vector<float> mSilence;
    bool mExporting = false;   // the host set up processing as offline: it renders faster than real time
};

SpPlugin* pluginOf (SonicPiProcessor* processor) { return processor->plugin (); }
void retainProcessor (SonicPiProcessor* processor) { processor->addRef (); }
void releaseProcessor (SonicPiProcessor* processor) { processor->release (); }

#ifdef SP_MIDI_OUTLETS
class OutletProcessor;
SpOutletHost hostOf (OutletProcessor* processor);
void retainOutlet (OutletProcessor* processor);
void releaseOutlet (OutletProcessor* processor);
// What its window shows below its title, which sets the window's height.
enum class OutletShows { Channels, List, Help };
OutletShows shownBy (OutletProcessor* processor);
// What the processor calls, on the main thread, when that changes: its window while it has one.
void setWindowResizer (OutletProcessor* processor, std::function<void (OutletShows)> resizer);
void helpClosed (OutletProcessor* processor);

// The window of Sonic Pi Tap: its channels, as buttons, and a list of what the Sonic Pis send, which the person
// can hide, and a page of help (core/outlet_view.rs, outlet.html). It has a height for each of the three, and the
// host is asked for another when what it shows changes.
class OutletView : public PageView
{
public:
    explicit OutletView (OutletProcessor* processor) : mProcessor (processor)
    {
        retainOutlet (processor);
        mWidth = kWidth;
        mHeight = heightOf (shownBy (processor));
    }
    ~OutletView () override { removed (); releaseOutlet (mProcessor); }

    tresult PLUGIN_API canResize () override { return kResultFalse; }
    tresult PLUGIN_API checkSizeConstraint (ViewRect* rect) override
    {
        if (!rect) return kInvalidArgument;
        rect->right = rect->left + px (kWidth);
        rect->bottom = rect->top + px (heightOf (shownBy (mProcessor)));
        return kResultTrue;
    }

protected:
    void show (void* parent, unsigned width, unsigned height) override
    {
        mView = sp_outlet_view_attach (parent, width, height, hostOf (mProcessor));
        // the host sizes the view (onSize) when it takes the new size
        setWindowResizer (mProcessor, [this] (OutletShows shows) {
            if (!mFrame) return;
            ViewRect rect (0, 0, px (kWidth), px (heightOf (shows)));
            mFrame->resizeView (this, &rect);
        });
    }
    void hide () override
    {
        setWindowResizer (mProcessor, nullptr);
        helpClosed (mProcessor);   // a window opened again starts without its help
        if (mView) { sp_outlet_view_detach (mView); mView = nullptr; }
    }
    void sized (unsigned width, unsigned height) override
    {
        if (mView) sp_outlet_view_resize (mView, width, height);
    }

private:
    // points: what outlet.html fills with its channels alone, with its list below them, and with its help
    static constexpr int32 kWidth = 430;
    static int32 heightOf (OutletShows shows) { return shows == OutletShows::Help ? 430 : shows == OutletShows::List ? 380 : 196; }
    OutletProcessor* mProcessor;   // held: the window asks it for its channel
    void* mView = nullptr;
};

// "Sonic Pi Tap": one of Clockwork's MIDI outlets (clockwork_embed.h) as a VST3 of its own, in the same bundle as Sonic Pi so that a
// host loads both into one process. It makes no sound. Its sixteen parameters are the MIDI channels, each on or off:
// the ones it sends of what the Sonic Pis in the host send. It is an instrument with a MIDI input, which it does not
// read, because that is what Ableton Live asks of a plugin before it lists the plugin's MIDI output for other tracks.
class OutletProcessor : public IComponent, public IAudioProcessor, public IEditController
{
public:
    OutletProcessor () : mRefCount (1)
    {
        const std::lock_guard<std::mutex> lock (sAllMutex);
        sAll.push_back (this);
    }
    virtual ~OutletProcessor ()
    {
        {
            const std::lock_guard<std::mutex> lock (sAllMutex);
            sAll.erase (std::remove (sAll.begin (), sAll.end (), this), sAll.end ());
        }
        if (mHandler) mHandler->release ();
        clockwork_midi_outlet_leave (mOutlet);
    }

    tresult PLUGIN_API queryInterface (const TUID iid, void** obj) override
    {
        if (!obj) return kInvalidArgument;
        if (sameIID (iid, FUnknown_iid) || sameIID (iid, IPluginBase_iid) || sameIID (iid, IComponent_iid))
            *obj = static_cast<IComponent*> (this);
        else if (sameIID (iid, IAudioProcessor_iid))
            *obj = static_cast<IAudioProcessor*> (this);
        else if (sameIID (iid, IEditController_iid))
            *obj = static_cast<IEditController*> (this);
        else { *obj = nullptr; return kNoInterface; }
        addRef ();
        return kResultOk;
    }
    uint32 PLUGIN_API addRef () override { return static_cast<uint32> (++mRefCount); }
    uint32 PLUGIN_API release () override
    {
        const uint32 rc = static_cast<uint32> (--mRefCount);
        if (rc == 0) delete this;
        return rc;
    }

    // A new outlet starts on the lowest channel no other outlet in this process sends, so the first is on 1, the
    // channel Sonic Pi sends on unless its code names another. With all 16 sent it starts with none. A project's
    // state, which the host gives after this, is taken as it is.
    tresult PLUGIN_API initialize (FUnknown*) override
    {
        sp_log_enable ("VST3");   // as the Sonic Pi does: a project can load this first
        const std::lock_guard<std::mutex> lock (sAllMutex);
        uint16_t sent = 0;
        for (const OutletProcessor* other : sAll)
            if (other != this) sent = static_cast<uint16_t> (sent | other->mChannels.load (std::memory_order_relaxed));
        int channel = 1;
        while (channel <= kChannels && (sent & bitOf (channel))) ++channel;
        setChannels (channel <= kChannels ? bitOf (channel) : 0);
        return kResultOk;
    }
    tresult PLUGIN_API terminate () override { return kResultOk; }
    tresult PLUGIN_API getControllerClassId (TUID) override { return kNotImplemented; }
    tresult PLUGIN_API setIoMode (IoMode) override { return kResultOk; }

    int32 PLUGIN_API getBusCount (MediaType type, BusDirection dir) override
    {
        // A silent stereo output, a MIDI input it does not read, and the MIDI output.
        if (type == kAudio) return dir == kOutput ? 1 : 0;
        return type == kEvent ? 1 : 0;
    }

    tresult PLUGIN_API getBusInfo (MediaType type, BusDirection dir, int32 index, BusInfo& bus) override
    {
        if (index != 0 || getBusCount (type, dir) != 1) return kInvalidArgument;
        std::memset (&bus, 0, sizeof (bus));
        bus.mediaType = type;
        bus.direction = dir;
        bus.busType   = kMain;
        bus.flags     = BusInfo::kDefaultActive;
        bus.channelCount = type == kAudio ? 2 : 16;
        toStr128 (type == kAudio ? "Out" : dir == kInput ? "MIDI In" : "MIDI Out", bus.name);
        return kResultOk;
    }

    tresult PLUGIN_API getRoutingInfo (RoutingInfo&, RoutingInfo&) override { return kNotImplemented; }
    tresult PLUGIN_API activateBus (MediaType type, BusDirection dir, int32 index, TBool) override
    {
        return index == 0 && getBusCount (type, dir) == 1 ? kResultOk : kInvalidArgument;
    }
    // While the host is not processing it, it is sent none of the Sonic Pis' MIDI, until its next process
    // (clockwork_embed.h, MIDI outlets).
    tresult PLUGIN_API setActive (TBool state) override { if (!state) clockwork_midi_outlet_idle (mOutlet); return kResultOk; }

    // The state a host keeps in its project: "SPMO", a version, the channels as bits, low byte first, and whether
    // the window's list is shown.
    tresult PLUGIN_API setState (IBStream* stream) override
    {
        uint8_t state[8] = {};
        int32 got = 0;
        if (!stream || stream->read (state, sizeof state, &got) != kResultOk || got != sizeof state) return kResultFalse;
        if (std::memcmp (state, "SPMO", 4) != 0 || state[4] != 3 || state[7] > 1) return kResultFalse;
        setChannels (static_cast<uint16_t> (state[5] | (state[6] << 8)));
        mListShown.store (state[7] != 0, std::memory_order_relaxed);
        return kResultOk;
    }
    tresult PLUGIN_API getState (IBStream* stream) override
    {
        const uint16_t channels = mChannels.load (std::memory_order_relaxed);
        const uint8_t state[8] = { 0x53, 0x50, 0x4D, 0x4F, 3, static_cast<uint8_t> (channels & 0xFF), static_cast<uint8_t> (channels >> 8),
                                   static_cast<uint8_t> (mListShown.load (std::memory_order_relaxed) ? 1 : 0) };
        int32 put = 0;
        return stream && stream->write (const_cast<uint8_t*> (state), sizeof state, &put) == kResultOk && put == sizeof state
               ? kResultOk : kResultFalse;
    }

    tresult PLUGIN_API setBusArrangements (SpeakerArrangement*, int32 numIns, SpeakerArrangement* outputs, int32 numOuts) override
    {
        return numIns == 0 && numOuts == 1 && outputs[0] == SpeakerArr::kStereo ? kResultTrue : kResultFalse;
    }
    tresult PLUGIN_API getBusArrangement (BusDirection dir, int32 index, SpeakerArrangement& arr) override
    {
        if (dir != kOutput || index != 0) return kInvalidArgument;
        arr = SpeakerArr::kStereo;
        return kResultOk;
    }
    tresult PLUGIN_API canProcessSampleSize (int32 size) override { return size == kSample32 ? kResultTrue : kResultFalse; }
    uint32 PLUGIN_API getLatencySamples () override { return 0; }
    // It is sent its MIDI by the Sonic Pis and not by the host, to which it is an instrument with no input and a
    // silent output. A host may stop processing one of those once its tail has passed, so its tail has no end.
    uint32 PLUGIN_API getTailSamples () override { return kInfiniteTail; }
    // The outlet is made the first time the host says its rate, and joins its clock again when the rate changes.
    tresult PLUGIN_API setupProcessing (ProcessSetup& setup) override
    {
        if (setup.symbolicSampleSize != kSample32 || setup.sampleRate <= 0) return kResultFalse;
        if (mOutlet) return clockwork_midi_outlet_rate (mOutlet, setup.sampleRate) == CLOCKWORK_OK ? kResultOk : kResultFalse;
        // among the Sonic Pis of this process, its clock starting from the wall clock if it is the first to render
        mOutlet = clockwork_midi_outlet_join (SP_HOST_GROUP, setup.sampleRate, 0.0, nullptr);
        if (!mOutlet) return kResultFalse;
        clockwork_midi_outlet_set_channels (mOutlet, mChannels.load (std::memory_order_relaxed));
        clockwork_midi_outlet_watch (mOutlet, mWatched.load (std::memory_order_relaxed) ? 1 : 0);
        return kResultOk;
    }
    // the host's UI thread or its audio thread
    tresult PLUGIN_API setProcessing (TBool state) override { if (!state) clockwork_midi_outlet_idle (mOutlet); return kResultOk; }

    tresult PLUGIN_API process (ProcessData& data) override
    {
        // the channels the host has turned on or off: for each, the last value it gives for this buffer
        if (IParameterChanges* changes = data.inputParameterChanges) {
            const int32 count = changes->getParameterCount ();
            for (int32 i = 0; i < count; ++i) {
                IParamValueQueue* queue = changes->getParameterData (i);
                if (!queue || !isChannel (queue->getParameterId ()) || queue->getPointCount () < 1) continue;
                int32 offset = 0;
                ParamValue value = 0;
                if (queue->getPoint (queue->getPointCount () - 1, offset, value) == kResultOk)
                    setChannel (static_cast<int> (queue->getParameterId ()), value >= 0.5);
            }
        }
        if (data.numSamples <= 0) return kResultOk;
        // What the Sonic Pis in this host sent on its channels that is due in this buffer, each at its frame. They
        // are taken whether or not the host gives a list to put them in: what is left would come out late.
        if (mOutlet) {
            ClockworkEmbedMidi sent[256];
            const uint32_t n = clockwork_midi_outlet_render (mOutlet, 0.0, static_cast<uint32_t> (data.numSamples), sent, 256);
            for (uint32_t i = 0; data.outputEvents && i < n; ++i) {
                Event e {};
                const SpMidi midi { sent[i].frame, { sent[i].bytes[0], sent[i].bytes[1], sent[i].bytes[2] }, sent[i].length };
                if (midiToEvent (midi, e)) data.outputEvents->addEvent (e);
            }
        }
        if (data.numOutputs > 0 && data.outputs && data.outputs[0].channelBuffers32) {
            AudioBusBuffers& out = data.outputs[0];
            for (int32 channel = 0; channel < out.numChannels; ++channel)
                if (float* o = out.channelBuffers32[channel])
                    std::memset (o, 0, sizeof (float) * static_cast<size_t> (data.numSamples));
            out.silenceFlags = (uint64 (1) << out.numChannels) - 1;
        }
        return kResultOk;
    }

    tresult PLUGIN_API setComponentState (IBStream*) override { return kResultOk; }
    // A parameter a channel, on or off, with the channel's number for its id.
    int32 PLUGIN_API getParameterCount () override { return kChannels; }
    tresult PLUGIN_API getParameterInfo (int32 index, ParameterInfo& info) override
    {
        if (index < 0 || index >= kChannels) return kInvalidArgument;
        std::memset (&info, 0, sizeof (info));
        info.id = static_cast<ParamID> (index + 1);
        toStr128 (("Channel " + std::to_string (index + 1)).c_str (), info.title);
        toStr128 (("Ch " + std::to_string (index + 1)).c_str (), info.shortTitle);
        info.stepCount = 1;
        info.defaultNormalizedValue = 0.0;
        info.flags = ParameterInfo::kCanAutomate;
        return kResultOk;
    }
    tresult PLUGIN_API getParamStringByValue (ParamID id, ParamValue value, String128 string) override
    {
        if (!isChannel (id)) return kInvalidArgument;
        toStr128 (value >= 0.5 ? "On" : "Off", string);
        return kResultOk;
    }
    tresult PLUGIN_API getParamValueByString (ParamID id, TChar* string, ParamValue& value) override
    {
        if (!isChannel (id) || !string) return kInvalidArgument;
        // "On" or "1": anything else is off
        value = ((string[0] == u'O' || string[0] == u'o') && (string[1] == u'N' || string[1] == u'n')) || string[0] == u'1' ? 1.0 : 0.0;
        return kResultOk;
    }
    ParamValue PLUGIN_API normalizedParamToPlain (ParamID, ParamValue norm) override { return norm >= 0.5 ? 1.0 : 0.0; }
    ParamValue PLUGIN_API plainParamToNormalized (ParamID, ParamValue value) override { return value >= 0.5 ? 1.0 : 0.0; }
    ParamValue PLUGIN_API getParamNormalized (ParamID id) override
    {
        return isChannel (id) && (mChannels.load (std::memory_order_relaxed) & bitOf (static_cast<int> (id))) ? 1.0 : 0.0;
    }
    tresult PLUGIN_API setParamNormalized (ParamID id, ParamValue value) override
    {
        if (!isChannel (id)) return kInvalidArgument;
        setChannel (static_cast<int> (id), value >= 0.5);
        return kResultOk;
    }
    tresult PLUGIN_API setComponentHandler (IComponentHandler* handler) override
    {
        if (handler) handler->addRef ();
        if (mHandler) mHandler->release ();
        mHandler = handler;
        return kResultOk;
    }
    IPlugView* PLUGIN_API createView (FIDString name) override;

    // For its window (SpOutletHost). The channels it sends, bit 0 for channel 1, and in bit 16 whether its list is
    // shown: any thread.
    uint32_t viewState ()
    {
        return mChannels.load (std::memory_order_relaxed) | (mListShown.load (std::memory_order_relaxed) ? 1u << 16 : 0u);
    }
    OutletShows shows () const
    {
        return mHelpShown ? OutletShows::Help : mListShown.load (std::memory_order_relaxed) ? OutletShows::List : OutletShows::Channels;
    }
    void setWindowResizer (std::function<void (OutletShows)> resizer) { mWindowResizer = std::move (resizer); }
    // The person showed or hid the list in the window, which is kept for the project, or the help, which is not:
    // the window takes the size for what it now shows. Main thread.
    void listPickedInView (bool shown)
    {
        mListShown.store (shown, std::memory_order_relaxed);
        if (mWindowResizer) mWindowResizer (shows ());
    }
    void helpPickedInView (bool shown)
    {
        mHelpShown = shown;
        if (mWindowResizer) mWindowResizer (shows ());
    }
    void helpClosed () { mHelpShown = false; }
    // Its window is shown, or no longer, and what the window asks for while it is.
    void watch (bool watched)
    {
        mWatched.store (watched, std::memory_order_relaxed);
        if (mOutlet) clockwork_midi_outlet_watch (mOutlet, watched ? 1 : 0);
    }
    uint32_t seen (ClockworkEmbedMidi* seen, uint32_t capacity) { return mOutlet ? clockwork_midi_outlet_seen (mOutlet, seen, capacity) : 0; }
    // The person turned a channel on or off in the window: the host is told, as an edit of the parameter, so its
    // own control for it and its automation follow. Main thread.
    void pickedInView (int channel, bool on)
    {
        if (!isChannel (static_cast<ParamID> (channel))) return;
        setChannel (channel, on);
        if (!mHandler) return;
        const ParamID id = static_cast<ParamID> (channel);
        mHandler->beginEdit (id);
        mHandler->performEdit (id, on ? 1.0 : 0.0);
        mHandler->endEdit (id);
    }

private:
    static constexpr int kChannels = 16;
    static bool isChannel (ParamID id) { return id >= 1 && id <= static_cast<ParamID> (kChannels); }
    static uint16_t bitOf (int channel) { return static_cast<uint16_t> (1u << (channel - 1)); }
    // Any thread: the host sets a channel from its own thread and, with a buffer, from the audio thread.
    void setChannel (int channel, bool on)
    {
        if (on) mChannels.fetch_or (bitOf (channel), std::memory_order_relaxed);
        else mChannels.fetch_and (static_cast<uint16_t> (~bitOf (channel)), std::memory_order_relaxed);
        if (mOutlet) clockwork_midi_outlet_set_channels (mOutlet, mChannels.load (std::memory_order_relaxed));
    }
    void setChannels (uint16_t channels)
    {
        mChannels.store (channels, std::memory_order_relaxed);
        if (mOutlet) clockwork_midi_outlet_set_channels (mOutlet, channels);
    }

    // Every outlet of this process, for a new one to find a channel none sends.
    static inline std::mutex sAllMutex;
    static inline std::vector<OutletProcessor*> sAll;

    std::atomic<int32> mRefCount;
    std::atomic<uint16_t> mChannels { 0 };   // bit 0 is channel 1
    std::atomic<bool> mWatched { false };    // its window is shown
    std::atomic<bool> mListShown { false };  // the window's list of what is sent: hidden until the person shows it
    bool mHelpShown = false;                 // main thread: the window's help
    std::function<void (OutletShows)> mWindowResizer;   // main thread: its window's, while it has one
    IComponentHandler* mHandler = nullptr;   // the host's, held: told when the window changes a channel
    ClockworkMidiOutlet* mOutlet = nullptr;   // made by setupProcessing, which the host calls before it first renders
};

IPlugView* PLUGIN_API OutletProcessor::createView (FIDString name)
{
    return name && std::strcmp (name, ViewType::kEditor) == 0 ? new OutletView (this) : nullptr;
}
SpOutletHost hostOf (OutletProcessor* processor)
{
    return { processor,
             [] (void* ctx) { return static_cast<OutletProcessor*> (ctx)->viewState (); },
             [] (void* ctx, int channel, int on) { static_cast<OutletProcessor*> (ctx)->pickedInView (channel, on != 0); },
             [] (void* ctx, int shown) { static_cast<OutletProcessor*> (ctx)->listPickedInView (shown != 0); },
             [] (void* ctx, int shown) { static_cast<OutletProcessor*> (ctx)->helpPickedInView (shown != 0); },
             [] (void* ctx, int watched) { static_cast<OutletProcessor*> (ctx)->watch (watched != 0); },
             [] (void* ctx, ClockworkEmbedMidi* seen, uint32_t capacity) { return static_cast<OutletProcessor*> (ctx)->seen (seen, capacity); } };
}
void retainOutlet (OutletProcessor* processor) { processor->addRef (); }
void releaseOutlet (OutletProcessor* processor) { processor->release (); }
OutletShows shownBy (OutletProcessor* processor) { return processor->shows (); }
void setWindowResizer (OutletProcessor* processor, std::function<void (OutletShows)> resizer) { processor->setWindowResizer (std::move (resizer)); }
void helpClosed (OutletProcessor* processor) { processor->helpClosed (); }
#endif

class SonicPiFactory : public IPluginFactory2
{
public:
    tresult PLUGIN_API queryInterface (const TUID iid, void** obj) override
    {
        if (!obj) return kInvalidArgument;
        if (sameIID (iid, FUnknown_iid) || sameIID (iid, IPluginFactory_iid))
            *obj = static_cast<IPluginFactory*> (this);
        else if (sameIID (iid, IPluginFactory2_iid))
            *obj = static_cast<IPluginFactory2*> (this);
        else { *obj = nullptr; return kNoInterface; }
        return kResultOk;
    }
    uint32 PLUGIN_API addRef () override { return 1; }
    uint32 PLUGIN_API release () override { return 1; }

    tresult PLUGIN_API getFactoryInfo (PFactoryInfo* info) override
    {
        if (!info) return kInvalidArgument;
        std::memset (info, 0, sizeof (*info));
        std::strncpy (info->vendor, "Sonic Pi", PFactoryInfo::kNameSize - 1);
        std::strncpy (info->url, "https://sonic-pi.net", PFactoryInfo::kURLSize - 1);
        info->flags = PFactoryInfo::kUnicode;
        return kResultOk;
    }

#ifdef SP_MIDI_OUTLETS
    int32 PLUGIN_API countClasses () override { return 2; }   // Sonic Pi, and Sonic Pi Tap
#else
    int32 PLUGIN_API countClasses () override { return 1; }
#endif

    tresult PLUGIN_API getClassInfo (int32 index, PClassInfo* info) override
    {
        if (!info || index < 0 || index >= countClasses ()) return kInvalidArgument;
        std::memset (info, 0, sizeof (*info));
        std::memcpy (info->cid, kSonicPiUID, sizeof (TUID));
        std::strncpy (info->category, kVstAudioEffectClass, PClassInfo::kCategorySize - 1);
        std::strncpy (info->name, "Sonic Pi", PClassInfo::kNameSize - 1);
#ifdef SP_MIDI_OUTLETS
        if (index == 1) {
            std::memcpy (info->cid, kOutletUID, sizeof (TUID));
            std::strncpy (info->name, "Sonic Pi Tap", PClassInfo::kNameSize - 1);
        }
#endif
        info->cardinality = PClassInfo::kManyInstances;
        return kResultOk;
    }

    tresult PLUGIN_API getClassInfo2 (int32 index, PClassInfo2* info) override
    {
        if (!info) return kInvalidArgument;
        PClassInfo base;
        if (getClassInfo (index, &base) != kResultOk) return kInvalidArgument;
        std::memset (info, 0, sizeof (*info));
        std::memcpy (info->cid, base.cid, sizeof (TUID));
        info->cardinality = base.cardinality;
        std::strncpy (info->category, base.category, PClassInfo::kCategorySize - 1);
        std::strncpy (info->name, base.name, PClassInfo::kNameSize - 1);
        std::strncpy (info->subCategories, PlugType::kInstrument, PClassInfo2::kSubCategoriesSize - 1);
        std::strncpy (info->vendor, "Sonic Pi", PClassInfo2::kVendorSize - 1);
        std::strncpy (info->version, SONIC_PI_PLUGIN_VERSION, PClassInfo2::kVersionSize - 1);   // Cargo.toml's, from build.rs
        std::strncpy (info->sdkVersion, kVstVersionString, PClassInfo2::kVersionSize - 1);
        return kResultOk;
    }

    tresult PLUGIN_API createInstance (FIDString cid, FIDString iid, void** obj) override
    {
        if (!obj) return kInvalidArgument;
        *obj = nullptr;
        if (!cid) return kNoInterface;
#ifdef SP_MIDI_OUTLETS
        if (sameIID (cid, kOutletUID)) {
            auto* outlet = new OutletProcessor ();
            const tresult result = outlet->queryInterface (iid, obj);
            outlet->release ();
            return result == kResultOk ? kResultOk : kNoInterface;
        }
#endif
        if (!sameIID (cid, kSonicPiUID)) return kNoInterface;
        auto* processor = new SonicPiProcessor ();
        const tresult result = processor->queryInterface (iid, obj);
        processor->release ();
        return result == kResultOk ? kResultOk : kNoInterface;
    }
};

} // namespace

extern "C" void* sp_get_plugin_factory ()
{
    static SonicPiFactory factory;
    return static_cast<void*> (static_cast<IPluginFactory*> (&factory));
}
