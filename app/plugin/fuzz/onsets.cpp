// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//
// A libFuzzer target: a sound's onsets as aubio finds them (core/sound_files.cpp onsets_of), for a sample file from
// anyone. Clockwork's decoder reads the file, and is fuzzed in Clockwork (audio_decode); this is what comes after
// it. A decoder gives any floats, NaN and infinity among them (a float WAV holds any bits), in any number of
// channels, at any rate but 0. An input is that: a byte of channels less one, four bytes of rate (little-endian),
// then the frames, as floats. Under ASan and UBSan, and held to this: every onset is a time within the sound, from
// 0 to its end padded to aubio's hop.
//
// The plugin's own sound_files.cpp and the aubio it is built with (build.rs runtime()), with the decoder stubbed.
//
//   scripts/build-fuzz.sh
//   target/fuzz/onsets <a scratch corpus> target/fuzz/seeds/onsets fuzz/corpus/onsets/regressions -max_len=65536
//
// Built with SP_FUZZ_SEEDS defined, it is instead a program that writes the seeds into the directory it is given:
// silence, clicks, a sine and noise, at the rates and in the channels a sample has.
#include <cmath>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <string>
#include <vector>

#include <clockwork_audio_file.h>

#include "sound_files.h"

// The decoder (clockwork_audio_file.h), which onsets() calls and onsets_of() does not.
extern "C" {
ClockworkStatus clockwork_audio_probe_file (const char*, ClockworkAudioInfo*) { std::abort (); }
ClockworkStatus clockwork_audio_decode_file (const char*, ClockworkAudioInfo*, float**) { std::abort (); }
void clockwork_audio_free (void*) { std::abort (); }
}

namespace {

constexpr size_t kHeader = 5;
constexpr uint32_t kHop = 512;   // sound_files.cpp's

[[noreturn]] void broken (const char* why, double value)
{
    std::fprintf (stderr, "onsets: %s (%g)\n", why, value);
    std::abort ();
}

} // namespace

#ifndef SP_FUZZ_SEEDS

extern "C" int LLVMFuzzerTestOneInput (const uint8_t* data, size_t size)
{
    if (size < kHeader) return 0;
    const uint32_t channels = uint32_t (data[0]) + 1;
    uint32_t rate;
    std::memcpy (&rate, data + 1, sizeof rate);
    // a decoder gives no rate of 0; aubio refuses one past INT32_MAX (onset.c), saying so on stderr each time
    if (rate == 0 || rate > uint32_t (INT32_MAX)) return 0;
    const uint64_t frames = (size - kHeader) / sizeof (float) / channels;
    std::vector<float> interleaved (frames * channels);
    if (!interleaved.empty ()) std::memcpy (interleaved.data (), data + kHeader, interleaved.size () * sizeof (float));

    const auto found = SonicPi::sound_files::onsets_of (interleaved.data (), frames, channels, rate);
    if (!found) return 0;
    const double end = double ((frames + kHop - 1) / kHop * kHop) / rate;
    for (double at : *found) {
        if (!std::isfinite (at)) broken ("an onset that is no time", at);
        if (at < 0 || at > end) broken ("an onset outside the sound", at);
    }
    return 0;
}

#else

namespace {

void write (const std::string& dir, const std::string& name, uint32_t channels, uint32_t rate, const std::vector<float>& mono)
{
    std::vector<uint8_t> bytes { uint8_t (channels - 1) };
    for (int i = 0; i < 4; ++i) bytes.push_back (uint8_t (rate >> (8 * i)));
    for (float v : mono)
        for (uint32_t c = 0; c < channels; ++c) {
            uint8_t b[4];
            std::memcpy (b, &v, 4);
            bytes.insert (bytes.end (), b, b + 4);
        }
    const std::string path = dir + "/" + name;
    FILE* f = std::fopen (path.c_str (), "wb");
    if (!f || std::fwrite (bytes.data (), 1, bytes.size (), f) != bytes.size () || std::fclose (f) != 0) broken ("cannot write a seed", 0);
}

} // namespace

int main (int argc, char** argv)
{
    if (argc != 2) {
        std::fprintf (stderr, "usage: %s <directory>\n", argv[0]);
        return 2;
    }
    const std::string dir = argv[1];
    // 4096 frames: the fuzzer's inputs are no longer than -max_len
    for (uint32_t rate : { 8000u, 44100u, 48000u, 96000u }) {
        const size_t n = 4096;
        std::vector<float> silence (n, 0.0f), clicks (n, 0.0f), sine (n), noise (n);
        uint32_t seed = 1;
        for (size_t i = 0; i < n; ++i) {
            if (i % 1024 < 8) clicks[i] = 0.9f;
            sine[i] = 0.5f * std::sin (6.2831853f * 440.0f * float (i) / float (rate));
            seed = seed * 1664525u + 1013904223u;
            noise[i] = float (seed >> 8) / float (1u << 24) * 2.0f - 1.0f;
        }
        const std::string r = std::to_string (rate);
        write (dir, "silence-" + r, 1, rate, silence);
        write (dir, "clicks-" + r, 1, rate, clicks);
        write (dir, "clicks-stereo-" + r, 2, rate, clicks);
        write (dir, "sine-" + r, 1, rate, sine);
        write (dir, "noise-" + r, 2, rate, noise);
    }
    return 0;
}

#endif
