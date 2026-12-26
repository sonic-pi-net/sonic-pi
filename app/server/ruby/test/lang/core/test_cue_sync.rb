#--
# This file is part of Sonic Pi: http://sonic-pi.net
# Full project source: https://github.com/samaaron/sonic-pi
# License: https://github.com/samaaron/sonic-pi/blob/main/LICENSE.md
#
# Copyright 2013, 2014, 2015, 2016 by Sam Aaron (http://sam.aaron.name).
# All rights reserved.
#
# Permission is granted for use, copying, modification, and
# distribution of modified versions of this work as long as this
# notice is included.
#++

require_relative "../../setup_test"
require_relative "../../../lib/sonicpi/lang/core"


module SonicPi
  class CueSyncTester < Minitest::Test

    def setup
      @lang = SonicPi::MockLang.new
    end

    def test_time_increment
      @lang.run do
        use_bpm 60
        assert_similar 0, vt
        sleep 0.05
        assert_similar 0.05, vt

        in_thread do
          sleep 0.1
          cue :foo
        end

        sync :foo

        assert_similar 0.15,  vt
        sleep 0.1
        assert_similar 0.25,  vt

        in_thread do
          sleep 0.1
          cue :foo
        end

        sync :foo

        assert_similar 0.35,  vt

        in_thread do
          sleep 0.02
          cue :foo
        end

        sync :foo

        assert_similar 0.37,  vt
      end
    end

    # syncing should return the 'next' event from the current
    # time.

    def test_time_increment_w_faster_bpm
      @lang.run do
        use_bpm 120
        assert_similar 0, vt
        sleep 0.1
        assert_similar 0.1 / 2, vt

        in_thread do
          sleep 0.05
          cue :foo
        end

        sync :foo

        assert_similar 0.15 / 2,  vt
        sleep 0.02
        assert_similar 0.17 / 2,  vt
        in_thread do
          sleep 0.04
          cue :foo
        end

        sync :foo

        assert_similar 0.21 / 2,  vt

        in_thread do
          sleep 0.05
          cue :foo, 2
        end

        in_thread do
          sleep 0.05
          cue :foo, 3
        end

        v = sync :foo

        assert_similar 0.26 / 2, vt
        assert_similar 2, v[0]
      end
    end

    # Notes handled together keep the times they were played at.
    def test_cues_from_outside_are_as_far_apart_as_they_happened
      now = Time.at(1_800_000_000)
      Time.stub(:now, now) do
        @lang.__register_outside_cue("/midi:keys:1/note_on", [60, 100], now - 0.040)
        @lang.__register_outside_cue("/midi:keys:1/note_on", [62, 100], now - 0.015)
        @lang.__register_outside_cue("/midi:keys:1/note_on", [64, 100])
      end
      heard = []
      time = now - 1
      while (cue = @lang.event_history.get_next(time, 0, ThreadId.new(10), 0, 0, 60, "/midi:keys:1/note_on"))
        heard << [cue.val[0], ((cue.time - now.to_r) * 1000).to_f.round(3)]
        time = cue.time
      end
      assert_equal([[60, -40.0], [62, -15.0], [64, 0.0]], heard)
    end

    # A cue from outside the code (an OSC message, a MIDI note) has no
    # thread, so no tempo of its own: it carries the session's clock, as a
    # cue from a thread at the default does. sync_bpm on one puts the thread
    # on that clock, here from a tempo of its own.
    def test_sync_bpm_on_a_cue_from_outside_puts_the_thread_on_the_session_clock
      state = {}
      @lang.run do
        use_bpm 90
        __register_outside_cue("/midi:keys:1/note_on", [60, 100])
        sync_bpm "/midi:keys:1/note_on"
        state[:mode] = current_bpm_mode
      end
      assert_equal(:link, state[:mode])
    end

  end
end
