// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//
// Loads the plugin's VST3 binary as a host would and checks its second plugin, Sonic Pi Tap (vst3/shell.cpp):
// that the factory lists it, its buses, its Channel parameter, the state a project keeps, and that it renders
// silence. It opens no window and makes no Sonic Pi: what an outlet does with a Sonic Pi's MIDI is the offline
// tests' (test/offline.rs, outlets).
//
//   outlet_host <the binary inside the VST3 bundle, or the built library>
#include "pluginterfaces/base/funknown.h"
#include "pluginterfaces/base/ibstream.h"
#include "pluginterfaces/base/ipluginbase.h"
#include "pluginterfaces/vst/ivstaudioprocessor.h"
#include "pluginterfaces/vst/ivstcomponent.h"
#include "pluginterfaces/vst/ivsteditcontroller.h"
#include "pluginterfaces/vst/ivstevents.h"
#include "pluginterfaces/vst/ivstparameterchanges.h"
#include "pluginterfaces/gui/iplugview.h"

#include <cstdio>
#include <cstring>
#include <dlfcn.h>
#include <string>
#include <vector>

using namespace Steinberg;
using namespace Steinberg::Vst;

struct Events : IEventList
{
    std::vector<Event> list;
    tresult PLUGIN_API queryInterface (const TUID, void** obj) override { *obj = nullptr; return kNoInterface; }
    uint32 PLUGIN_API addRef () override { return 1; }
    uint32 PLUGIN_API release () override { return 1; }
    int32 PLUGIN_API getEventCount () override { return static_cast<int32> (list.size ()); }
    tresult PLUGIN_API getEvent (int32 index, Event& e) override
    {
        if (index < 0 || index >= getEventCount ()) return kInvalidArgument;
        e = list[static_cast<size_t> (index)];
        return kResultOk;
    }
    tresult PLUGIN_API addEvent (Event& e) override { list.push_back (e); return kResultOk; }
};

// A project's copy of a plugin's state.
struct Stream : IBStream
{
    std::vector<uint8_t> bytes;
    size_t at = 0;
    tresult PLUGIN_API queryInterface (const TUID, void** obj) override { *obj = nullptr; return kNoInterface; }
    uint32 PLUGIN_API addRef () override { return 1; }
    uint32 PLUGIN_API release () override { return 1; }
    tresult PLUGIN_API read (void* buffer, int32 count, int32* got) override
    {
        const size_t n = std::min (static_cast<size_t> (count), bytes.size () - at);
        std::memcpy (buffer, bytes.data () + at, n);
        at += n;
        if (got) *got = static_cast<int32> (n);
        return kResultOk;
    }
    tresult PLUGIN_API write (void* buffer, int32 count, int32* put) override
    {
        const auto* b = static_cast<const uint8_t*> (buffer);
        bytes.insert (bytes.end (), b, b + count);
        if (put) *put = count;
        return kResultOk;
    }
    tresult PLUGIN_API seek (int64, int32, int64*) override { return kNotImplemented; }
    tresult PLUGIN_API tell (int64*) override { return kNotImplemented; }
};

// One parameter's new value, as a host hands it with a buffer.
struct Change : IParamValueQueue, IParameterChanges
{
    ParamID id;
    ParamValue value;
    Change (ParamID i, ParamValue v) : id (i), value (v) {}
    tresult PLUGIN_API queryInterface (const TUID, void** obj) override { *obj = nullptr; return kNoInterface; }
    uint32 PLUGIN_API addRef () override { return 1; }
    uint32 PLUGIN_API release () override { return 1; }
    ParamID PLUGIN_API getParameterId () override { return id; }
    int32 PLUGIN_API getPointCount () override { return 1; }
    tresult PLUGIN_API getPoint (int32 index, int32& offset, ParamValue& v) override
    {
        if (index != 0) return kInvalidArgument;
        offset = 0;
        v = value;
        return kResultOk;
    }
    tresult PLUGIN_API addPoint (int32, ParamValue, int32&) override { return kNotImplemented; }
    int32 PLUGIN_API getParameterCount () override { return 1; }
    IParamValueQueue* PLUGIN_API getParameterData (int32 index) override { return index == 0 ? this : nullptr; }
    IParamValueQueue* PLUGIN_API addParameterData (const ParamID&, int32&) override { return nullptr; }
};

static int failures = 0;
static void check (bool ok, const std::string& what)
{
    std::printf ("%s  %s\n", ok ? "ok    " : "FAILED", what.c_str ());
    if (!ok) ++failures;
}

static std::string text (const String128 s)
{
    std::string out;
    for (int i = 0; s[i]; ++i) out += static_cast<char> (s[i]);
    return out;
}

struct Outlet
{
    IComponent* component = nullptr;
    IAudioProcessor* processor = nullptr;
    IEditController* controller = nullptr;
};

static Outlet make (IPluginFactory* factory, const TUID cid)
{
    Outlet o;
    if (factory->createInstance (cid, IComponent_iid, reinterpret_cast<void**> (&o.component)) != kResultOk || !o.component) return o;
    o.component->queryInterface (IAudioProcessor_iid, reinterpret_cast<void**> (&o.processor));
    o.component->queryInterface (IEditController_iid, reinterpret_cast<void**> (&o.controller));
    o.component->initialize (nullptr);
    return o;
}

// Renders one buffer of 500 frames and returns the events the plugin sent; `silent` says whether the audio was 0.
static std::vector<Event> render (Outlet& o, IParameterChanges* changes, bool& silent)
{
    float left[512], right[512];
    for (int i = 0; i < 512; ++i) left[i] = right[i] = 1.f;
    float* channels[2] = { left, right };
    AudioBusBuffers out {};
    out.numChannels = 2;
    out.channelBuffers32 = channels;
    Events in, sent;
    ProcessData data {};
    data.processMode = kRealtime;
    data.symbolicSampleSize = kSample32;
    data.numSamples = 500;
    data.numOutputs = 1;
    data.outputs = &out;
    data.inputEvents = &in;
    data.outputEvents = &sent;
    data.inputParameterChanges = changes;
    o.processor->process (data);
    silent = true;
    for (int i = 0; i < 500; ++i) silent = silent && left[i] == 0.f && right[i] == 0.f;
    return sent.list;
}

int main (int argc, char** argv)
{
    if (argc != 2) { std::fprintf (stderr, "outlet_host <binary>\n"); return 2; }
    void* lib = dlopen (argv[1], RTLD_NOW);
    if (!lib) { std::fprintf (stderr, "%s\n", dlerror ()); return 1; }
    auto get = reinterpret_cast<IPluginFactory* (*) ()> (dlsym (lib, "GetPluginFactory"));
    if (!get) { std::fprintf (stderr, "no GetPluginFactory\n"); return 1; }
    IPluginFactory* factory = get ();

    PClassInfo first {}, info {};
    check (factory->countClasses () == 2, "the factory lists two plugins");
    check (factory->getClassInfo (0, &first) == kResultOk && std::string (first.name) == "Sonic Pi", "the first is Sonic Pi");
    check (factory->getClassInfo (1, &info) == kResultOk && std::string (info.name) == "Sonic Pi Tap", "the second is Sonic Pi Tap");
    check (std::memcmp (first.cid, info.cid, sizeof (TUID)) != 0, "with an id of its own");
    check (factory->getClassInfo (2, &info) != kResultOk, "and there is no third");
    factory->getClassInfo (1, &info);
    PClassInfo2 more {};
    IPluginFactory2* factory2 = nullptr;
    factory->queryInterface (IPluginFactory2_iid, reinterpret_cast<void**> (&factory2));
    check (factory2 && factory2->getClassInfo2 (1, &more) == kResultOk && std::strstr (more.subCategories, "Instrument"),
           std::string ("a host files it with its instruments: ") + more.subCategories);

    Outlet o = make (factory, info.cid);
    check (o.component && o.processor && o.controller, "an instance, which is its own processor and controller");
    if (!o.component || !o.processor || !o.controller) return 1;

    check (o.component->getBusCount (kEvent, kOutput) == 1 && o.component->getBusCount (kEvent, kInput) == 1, "one MIDI output and one MIDI input");
    check (o.component->getBusCount (kAudio, kOutput) == 1 && o.component->getBusCount (kAudio, kInput) == 0, "one audio output, no audio input");
    BusInfo bus {};
    check (o.component->getBusInfo (kEvent, kOutput, 0, bus) == kResultOk && bus.channelCount == 16 && text (bus.name) == "MIDI Out", "the MIDI output has 16 channels");
    // its window, never attached here: no window opens
    IPlugView* view = o.controller->createView ("editor");
    ViewRect size {};
    check (view && view->getSize (&size) == kResultOk && size.right - size.left == 430 && size.bottom - size.top == 196, "a window with its list hidden to begin with, 430 by 196");
    check (view && view->canResize () == kResultFalse, "which a host cannot resize");
    if (view) view->release ();
    check (o.controller->createView ("other") == nullptr, "and no other view");

    // sixteen parameters, one a channel, each on or off
    ParameterInfo param {};
    bool named = o.controller->getParameterCount () == 16;
    for (int i = 0; named && i < 16; ++i)
        named = o.controller->getParameterInfo (i, param) == kResultOk && param.id == static_cast<ParamID> (i + 1)
                && text (param.title) == "Channel " + std::to_string (i + 1) && param.stepCount == 1
                && param.defaultNormalizedValue == 0.0 && (param.flags & ParameterInfo::kCanAutomate);
    check (named, "sixteen parameters, Channel 1 to Channel 16, each on or off and off to begin with");
    check (o.controller->getParameterInfo (16, param) != kResultOk, "and no seventeenth");
    String128 shown {};
    o.controller->getParamStringByValue (3, 0.0, shown);
    const std::string offText = text (shown);
    o.controller->getParamStringByValue (3, 1.0, shown);
    check (offText == "Off" && text (shown) == "On", "a channel reads Off or On");
    TChar onText[] = { u'O', u'n', 0 };
    ParamValue value = -1;
    check (o.controller->getParamValueByString (3, onText, value) == kResultOk && value == 1.0, "and the text On is on");
    // the channels an outlet sends, as bits: bit 0 is channel 1
    auto channels = [] (Outlet& of) {
        unsigned mask = 0;
        for (int c = 1; c <= 16; ++c)
            if (of.controller->getParamNormalized (static_cast<ParamID> (c)) == 1.0) mask |= 1u << (c - 1);
        return mask;
    };
    check (channels (o) == 0x0001, "the first outlet starts on channel 1 alone");

    // several channels at once, which a project keeps
    check (o.controller->setParamNormalized (10, 1.0) == kResultOk && o.controller->setParamNormalized (3, 1.0) == kResultOk
           && o.controller->setParamNormalized (1, 0.0) == kResultOk && channels (o) == 0x0204, "set to channels 3 and 10");
    check (o.controller->setParamNormalized (17, 1.0) != kResultOk && o.controller->setParamNormalized (0, 1.0) != kResultOk && channels (o) == 0x0204,
           "a parameter that is not a channel is refused");
    Stream kept;
    check (o.component->getState (&kept) == kResultOk && kept.bytes == std::vector<uint8_t> ({ 'S', 'P', 'M', 'O', 3, 0x04, 0x02, 0 }), "it gives its state: its channels, and that its list is hidden");
    Outlet again = make (factory, info.cid);
    check (channels (again) == 0x0001, "a second, made while the first sends 3 and 10, starts on the lowest channel no outlet sends: 1");
    Outlet third = make (factory, info.cid);
    check (channels (third) == 0x0002, "and a third on 2");
    Stream off;
    off.bytes = { 'S', 'P', 'M', 'O', 3, 0, 0, 1 };
    check (third.component->setState (&off) == kResultOk && channels (third) == 0, "a project that kept an outlet with no channels has it with none");
    // that project kept its list shown: its window opens with it
    IPlugView* shorter = third.controller->createView ("editor");
    ViewRect small {};
    check (shorter && shorter->getSize (&small) == kResultOk && small.right - small.left == 430 && small.bottom - small.top == 380, "and its window with the list, 430 by 380");
    if (shorter) shorter->release ();
    Stream back;
    check (third.component->getState (&back) == kResultOk && back.bytes == off.bytes, "which it keeps");
    check (again.component->setState (&kept) == kResultOk && channels (again) == 0x0204, "another instance given that state sends 3 and 10");
    Stream junk;
    junk.bytes = { 'n', 'o', 'p', 'e', 3, 3, 0, 1 };
    check (again.component->setState (&junk) != kResultOk && channels (again) == 0x0204, "a state that is not its own is refused and changes nothing");
    Stream other;
    other.bytes = { 'S', 'P', 'M', 'O', 2, 3, 0, 1 };
    check (again.component->setState (&other) != kResultOk, "so is one of another version");
    Stream cut;
    cut.bytes = { 'S', 'P', 'M' };
    check (again.component->setState (&cut) != kResultOk, "and a state cut short");

    // rendering: silence, nothing sent with no Sonic Pi in the process, and a channel changed with a buffer is taken
    ProcessSetup setup { kRealtime, kSample32, 512, 48000.0 };
    check (o.processor->setupProcessing (setup) == kResultOk, "takes 48000 Hz, 512 frames");
    o.component->setActive (true);
    o.processor->setProcessing (true);
    bool silent = true, all = true;
    size_t sent = 0;
    for (int buffer = 0; buffer < 100; ++buffer) {
        sent += render (o, nullptr, silent).size ();
        all = all && silent;
    }
    check (all, "100 buffers of silence");
    check (sent == 0, "and no MIDI, with no Sonic Pi to send any");
    Change on5 (5, 1.0);
    render (o, &on5, silent);
    Change off3 (3, 0.0);
    render (o, &off3, silent);
    check (channels (o) == 0x0210, "channels the host turns on and off with a buffer are taken");
    check (o.processor->getTailSamples () == kInfiniteTail, "an endless tail, so a host that stops plugins it takes to be idle goes on rendering it");
    ProcessSetup faster { kRealtime, kSample32, 512, 96000.0 };
    o.processor->setProcessing (false);
    check (o.processor->setupProcessing (faster) == kResultOk, "takes a new rate");
    render (o, nullptr, silent);
    check (silent, "and renders at it");

    for (Outlet* each : { &o, &again, &third }) {
        each->component->setActive (false);
        each->component->terminate ();
        each->controller->release ();
        each->processor->release ();
        each->component->release ();
    }
    // every channel sent by some outlet: the next has none
    std::vector<Outlet> many;
    for (int i = 0; i < 16; ++i) many.push_back (make (factory, info.cid));
    bool each = true;
    for (int i = 0; i < 16; ++i) each = each && channels (many[static_cast<size_t> (i)]) == 1u << i;
    check (each, "sixteen outlets made together start on channels 1 to 16");
    Outlet last = make (factory, info.cid);
    check (channels (last) == 0, "and a seventeenth with none");
    many.push_back (last);
    for (Outlet& m : many) {
        m.component->terminate ();
        m.controller->release ();
        m.processor->release ();
        m.component->release ();
    }
    std::printf (failures ? "\n%d FAILED\n" : "\nall passed\n", failures);
    return failures ? 1 : 0;
}
