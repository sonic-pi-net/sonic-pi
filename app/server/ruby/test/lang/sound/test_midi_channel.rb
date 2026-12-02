#--
# This file is part of Sonic Pi: http://sonic-pi.net
# Full project source: https://github.com/samaaron/sonic-pi
# License: https://github.com/samaaron/sonic-pi/blob/main/LICENSE.md
#
# Copyright 2026 by Sam Aaron (http://sam.aaron.name).
# All rights reserved.
#
# Permission is granted for use, copying, modification, and
# distribution of modified versions of this work as long as this
# notice is included.
#++

require_relative "../../setup_test"
require_relative "../../../lib/sonicpi/lang/core"
require_relative "../../../lib/sonicpi/lang/midi"

module SonicPi
  # MIDI messages with no channel go on channel 1, as in the plugin and on the web
  # (app/web/runtime/lib/sonic_pi/lang_more.rb, app/plugin/test/offline.rs). They used to go on all 16, and a DAW
  # such as REAPER then plays 16 notes for each one. `channel: "*"` still sends on all 16.
  #
  # MockLang#run runs the block in a separate thread, so the tests record what is sent and check it after run returns.
  class MidiChannelTester < Minitest::Test
    class SentMidi < MockMidiAPI
      attr_reader :sent
      def initialize; @sent = []; end
      def midi_send_at(_time, path, *args); @sent << [path, *args]; end
    end

    def setup
      @lang = SonicPi::MockLang.new
      @lang.mod_sound_studio.stubs(:cent_tuning).returns(0)
      @midi = SentMidi.new
      @lang.instance_variable_set(:@midi_api, @midi)
    end

    def test_a_message_with_no_channel_goes_on_channel_1
      channels = nil
      @lang.run do
        channels = current_midi_channels
        midi_note_on :e3, 100
        midi_cc 7, 90
      end
      assert_equal([1], channels)
      assert_equal([["/note_on", "*", 1, 52, 100], ["/control_change", "*", 1, 7, 90]], @midi.sent)
    end

    def test_midi_plays_and_releases_its_note_on_channel_1
      @lang.run { midi :e3, sustain: 0.01, velocity: 80 }
      sleep 0.2
      assert_equal([["/note_on", "*", 1, 52, 80], ["/note_off", "*", 1, 52, 127]], @midi.sent.take(2))
    end

    def test_channel_star_sends_on_every_channel
      @lang.run { midi_note_on :e3, 100, channel: "*" }
      assert_equal([["/note_on", "*", -1, 52, 100]], @midi.sent)
    end

    def test_channel_opt_and_use_midi_defaults_channel_are_used
      @lang.run do
        midi_note_on :e3, 100, channel: 3
        use_midi_defaults channel: 5
        midi_note_on :e3, 100
      end
      assert_equal([["/note_on", "*", 3, 52, 100], ["/note_on", "*", 5, 52, 100]], @midi.sent)
    end

    # These send on all 16 channels unless the call passes channel:, ignoring use_midi_defaults' channel (which the
    # GUI sets from Preferences before every run).
    def test_all_notes_off_sound_off_and_reset_send_on_all_16_channels_unless_given_a_channel
      @lang.run do
        use_midi_defaults channel: 5
        midi_all_notes_off
        midi_sound_off
        midi_reset
        midi_all_notes_off channel: 2
      end
      assert_equal([["/control_change", "*", -1, 123, 0], ["/control_change", "*", -1, 120, 0],
                    ["/control_change", "*", -1, 121, 0], ["/control_change", "*", 2, 123, 0]], @midi.sent)
    end
  end
end
