// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//
// libFuzzer target for osc_codec.cpp (runtime/host), which the plugin uses to read engine replies (including DAW
// MIDI: heard() in app/plugin/core/instance.cpp) and the runtime's records. oscpack itself is fuzzed in Clockwork
// (fuzz_osc_received); this covers our code on top of it: nested arrays, nested bundles and the conversion to
// osc::Value. Runs on any bytes under ASan and UBSan, calls Value::inspect() on every decoded value, and aborts if:
//
//   - decode(), then encode(), then decodeMessage() doesn't give back the same message;
//   - decodeMessage() and decode() disagree about whether the bytes are one message, or about its contents.
//
//   scripts/build-fuzz.sh && build/fuzz/fuzz_osc <a scratch corpus> build/fuzz/seeds-osc
//
// Built with SP_FUZZ_SEEDS defined, the file is instead a program that writes seed inputs into the directory given
// as its argument.
#include "osc_codec.h"

#include <cmath>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <fstream>
#include <string>
#include <vector>

using namespace SonicPi;

namespace
{

[[noreturn]] void broken(const char* why)
{
    std::fprintf(stderr, "fuzz_osc: %s\n", why);
    std::abort();
}

bool same(const osc::Value& x, const osc::Value& y)
{
    if (x.type != y.type) return false;
    switch (x.type)
    {
    case osc::Value::Float:
    case osc::Value::Double:
    case osc::Value::TimeTag: return std::memcmp(&x.d, &y.d, sizeof x.d) == 0;   // bitwise, so NaN equals NaN
    case osc::Value::String: return x.s == y.s;
    case osc::Value::Blob: return x.b == y.b;
    case osc::Value::Array:
        if (x.a.size() != y.a.size()) return false;
        for (size_t k = 0; k < x.a.size(); ++k)
            if (!same(x.a[k], y.a[k])) return false;
        return true;
    case osc::Value::Nil: return true;
    default: return x.i == y.i;
    }
}

bool same(const osc::Message& x, const osc::Message& y)
{
    if (x.address != y.address || x.args.size() != y.args.size()) return false;
    for (size_t k = 0; k < x.args.size(); ++k)
        if (!same(x.args[k], y.args[k])) return false;
    return true;
}

} // namespace

#ifndef SP_FUZZ_SEEDS

extern "C" int LLVMFuzzerTestOneInput(const uint8_t* data, size_t size)
{
    osc::Packet packet;
    const bool read = osc::decode(data, size, packet);
    osc::Message alone;
    const bool readAlone = osc::decodeMessage(data, size, alone);
    if (readAlone != (read && !packet.bundle)) broken("decodeMessage and decode disagree on whether this is a message");
    if (readAlone && !same(alone, packet.messages.at(0))) broken("decodeMessage and decode read a message differently");
    if (!read) return 0;
    for (const auto& m : packet.messages)
    {
        for (const auto& v : m.args) (void)v.inspect();
        const std::vector<uint8_t> bytes = osc::encode(m);
        osc::Message back;
        if (!osc::decodeMessage(bytes.data(), bytes.size(), back)) broken("a message read and written cannot be read again");
        if (!same(back, m)) broken("a message read, written and read again is not the same");
    }
    return 0;
}

#else

// Writes the seed inputs: a MIDI note_on and a tempo notification from the engine, a /done reply, a log record, a
// message with every argument type and nested arrays, and a bundle that contains a bundle.
int main(int argc, char** argv)
{
    if (argc != 2)
    {
        std::fprintf(stderr, "usage: %s <directory>\n", argv[0]);
        return 2;
    }
    const auto write = [&](const char* name, const std::vector<uint8_t>& bytes) {
        std::ofstream(std::string(argv[1]) + "/" + name, std::ios::binary).write(reinterpret_cast<const char*>(bytes.data()), std::streamsize(bytes.size()));
    };
    osc::Value tag;
    tag.type = osc::Value::TimeTag;
    tag.d = 3970000000.25;
    write("midi-note", osc::encode(osc::Message("/clockwork/midi/in/note_on").addStr("daw").addInt(1).addInt(60).addInt(100).add(tag)));
    write("tempo", osc::encode(osc::Message("/clockwork/clock/notify/tempo").add(osc::Value::dbl(120.0))));
    write("done", osc::encode(osc::Message("/done").addStr("/b_allocRead").addInt(7)));
    write("record", osc::encode(osc::Message("/sonic-pi/log").addInt(1).addStr("a line of the log").add(osc::Value::nil())));
    osc::Value inner, outer;
    inner.type = outer.type = osc::Value::Array;
    inner.a = { osc::Value::int32(1), osc::Value::str("two") };
    outer.a = { inner, osc::Value::dbl(3.5), inner };
    write("every-type", osc::encode(osc::Message("/every/type")
                                        .add(osc::Value::int32(-1)).add(osc::Value::int64(1LL << 40)).add(osc::Value::flt(0.5f))
                                        .add(osc::Value::dbl(NAN)).add(osc::Value::str("s")).add(osc::Value::blob({ 1, 2, 3 }))
                                        .add(osc::Value::boolean(true)).add(osc::Value::boolean(false)).add(osc::Value::nil())
                                        .add(tag).add(outer)));
    // the nested bundle is built by hand, because encode() only writes messages
    const auto be32 = [](std::vector<uint8_t>& b, uint32_t v) { for (int k = 3; k >= 0; --k) b.push_back(uint8_t(v >> (8 * k))); };
    const std::vector<uint8_t> m = osc::encode(osc::Message("/s_new").addStr("beep").addInt(-1).addInt(0).addInt(0));
    std::vector<uint8_t> in{ '#', 'b', 'u', 'n', 'd', 'l', 'e', 0, 0, 0, 0, 0, 0, 0, 0, 1 };
    be32(in, uint32_t(m.size()));
    in.insert(in.end(), m.begin(), m.end());
    std::vector<uint8_t> out{ '#', 'b', 'u', 'n', 'd', 'l', 'e', 0, 0xec, 0xa0, 0, 0, 0x80, 0, 0, 0 };
    be32(out, uint32_t(m.size()));
    out.insert(out.end(), m.begin(), m.end());
    be32(out, uint32_t(in.size()));
    out.insert(out.end(), in.begin(), in.end());
    write("bundles", out);
    return 0;
}

#endif
