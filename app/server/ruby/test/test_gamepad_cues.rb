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

require_relative './setup_test'
require_relative '../lib/sonicpi/gamepad_cues'

module SonicPi
  # The cues a program syncs on, from what Clockwork says a game controller did. One file names them for the app, the
  # web and the plugin (lib/sonicpi/gamepad_cues.rb), so these hold for all three.
  class GamepadCuesTester < Minitest::Test
    WHEN = 0xE8000000_00000001   # the moment the pad was read: trails each event, and names no cue

    def cues(address, *args)
      GamepadCues.from(address, args)
    end

    def test_a_press_is_the_change_and_then_the_down
      assert_equal [["/gamepad:pad_1/button/south", [1, 1.0]],
                    ["/gamepad:pad_1/button/south/down", [1.0]]],
                   cues("/clockwork/gamepad/in/button", "pad_1", "south", 1, 1.0, 1, WHEN)
    end

    def test_a_release_is_the_change_and_then_the_up
      assert_equal [["/gamepad:pad_1/button/south", [0, 0.0]],
                    ["/gamepad:pad_1/button/south/up", [0.0]]],
                   cues("/clockwork/gamepad/in/button", "pad_1", "south", 0, 0.0, -1, WHEN)
    end

    def test_a_trigger_squeezed_further_is_the_change_alone
      # held all the while: Clockwork says it neither went down nor came up
      assert_equal [["/gamepad:pad_1/button/left_trigger", [1, 0.75]]],
                   cues("/clockwork/gamepad/in/button", "pad_1", "left_trigger", 1, 0.75, 0, WHEN)
    end

    def test_the_press_and_the_release_are_clockworks_to_say_and_nothing_is_remembered
      # Two presses running, as a pad that left with the button down and came back gives: each is a down. The edge
      # is in the message, so no table of what is held is kept here to go stale.
      press = ["/clockwork/gamepad/in/button", "pad_1", "south", 1, 1.0, 1, WHEN]
      assert_equal cues(*press), cues(*press)
      assert_equal "/gamepad:pad_1/button/south/down", cues(*press).last.first
    end

    def test_a_stick_moving_is_one_cue
      assert_equal [["/gamepad:pad_1/axis/left_x", [-0.5]]],
                   cues("/clockwork/gamepad/in/axis", "pad_1", "left_x", -0.5, WHEN)
    end

    def test_the_pads_there_are_is_a_cue_of_their_names
      # the cue is Sonic Pi's, named as its others are: the engine's own name is not in it
      assert_equal [["/gamepad/devices", ["pad_1", "pad_2"]]],
                   cues("/clockwork/gamepad/devices", 2, "pad_1", 1, "pad_2", 0)
      assert_equal [["/gamepad/devices", []]], cues("/clockwork/gamepad/devices", 0)
    end

    def test_an_answer_to_a_question_and_anything_else_is_no_cue
      assert_equal [], cues("/clockwork/gamepad/devices.reply", 1, "pad_1", 1)
      assert_equal [], cues("/clockwork/midi/in/note_on", "port", 1, 60, 100)
      assert_equal [], cues("/clockwork/gamepad/in/button")   # a message cut short names nothing
      assert_equal [], cues("/clockwork/gamepad/in/axis", "pad_1")
    end

    def test_the_pads_and_whether_each_is_heard
      assert_equal [["pad_1", 1], ["pad_2", 0]], GamepadCues.devices([2, "pad_1", 1, "pad_2", 0])
      assert_equal [], GamepadCues.devices([0])
      assert_equal [], GamepadCues.devices([])
      assert_equal [["pad_1", 1]], GamepadCues.devices([2, "pad_1", 1, "pad_2"])   # a row cut short is left out
    end
  end
end
