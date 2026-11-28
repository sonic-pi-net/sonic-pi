The `generate_noise.py` file here is for documentation only.

This script was only run once to generate the random streams but these should
not need to be changed in future. The script is only here to show how they were
produced. *There is no Python dependency for Sonic Pi.*

## piano-wavetable.wav

The sample table of the `:piano` synth: the samples of Paul Kellett's mda Piano,
as the `MdaPiano` UGen (ported to SC3 by Dan Stowell) plays them. The engine
carries no table of its own. The desktop app (`Studio#load_piano_wavetable`),
the plugin (`app/plugin/core/instance.cpp`) and the web
(`app/web/web/sonic_pi.js`) each load this file into a buffer, as a sample is
loaded, and hand it to the piano with `/supersonic/piano/wavetable <bufnum>`,
which copies it. Until then `:piano` is silent.

It is the `pianoData[]` array of SuperSonic's old `mdaPianoData.h`, its 586,349
values in order, as mono 16-bit PCM under a plain 44-byte WAV header. The
header's rate (44100) means nothing: the UGen indexes the table itself, by the
keygroup offsets in the engine's `mdaPiano_sc3.h`, so the file must hold exactly
these samples and nothing else (`app/server/ruby/test/test_piano_wavetable.rb`).

The mda plug-ins are released under the MIT license or under the GPL, version 2
or (at your option) any later version: see the header of the engine's
`MdaUGens.cpp`.
