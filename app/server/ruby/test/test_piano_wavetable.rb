#--
# This file is part of Sonic Pi: http://sonic-pi.net
# Full project source: https://github.com/sonic-pi-net/sonic-pi
# License: https://github.com/sonic-pi-net/sonic-pi/blob/main/LICENSE.md
#
# Copyright 2026 by Sam Aaron (http://sam.aaron.name).
# All rights reserved.
#
# Permission is granted for use, copying, modification, and
# distribution of modified versions of this work as long as this
# notice is included.
#++

# The :piano synth's sample table ships as a WAV in etc/buffers, which the
# engine reads as it reads any sample, and which the desktop app, the plugin
# and the web all load. The plugin indexes the table itself (by the keygroup
# offsets in the engine's mdaPiano_sc3.h), so the file has to be exactly its
# samples: mono 16-bit PCM, every one of them, and nothing else.
require_relative "./setup_test"
require_relative "../paths"

module SonicPi
  class PianoWavetableTester < Minitest::Test
    SAMPLES = 586_349

    def test_the_table_is_where_the_studio_looks_for_it
      assert File.exist?(Paths.piano_wavetable_path), "no piano table at #{Paths.piano_wavetable_path}"
    end

    def test_the_table_is_every_sample_as_mono_16_bit_pcm
      bytes = File.binread(Paths.piano_wavetable_path)
      assert_equal "RIFF", bytes[0, 4]
      assert_equal bytes.bytesize - 8, bytes[4, 4].unpack1("V")
      assert_equal "WAVE", bytes[8, 4]
      assert_equal "fmt ", bytes[12, 4]
      assert_equal [1, 1], bytes[20, 4].unpack("vv"), "PCM, mono"
      assert_equal 16, bytes[34, 2].unpack1("v"), "16-bit"
      assert_equal "data", bytes[36, 4]
      assert_equal SAMPLES * 2, bytes[40, 4].unpack1("V")
      assert_equal 44 + SAMPLES * 2, bytes.bytesize, "nothing after the samples"
    end
  end
end
