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

require_relative "./setup_test"
require_relative "../lib/sonicpi/midi_api"

module SonicPi
  # midi_flush! flushes Clockwork's schedule, which drops the note offs of notes still playing. Given a time (the
  # "Send All Notes Off on Stop" setting is on), it also schedules All Notes Off on every port and all 16 channels
  # for that time, as `midi_all_notes_off port: "*", channel: "*"` would.
  class MidiStopTester < Minitest::Test
    class SentToClockwork
      attr_reader :sent, :encoded
      def initialize
        @sent = []
        @encoded = []
      end
      def encoder = self
      def encode_single_message(address, args)
        @encoded << [address, args]
        "msg"
      end
      def send(*args) = @sent << args
    end

    def setup
      @comms = SentToClockwork.new
      @api = MidiAPI.allocate
      @api.instance_variable_set(:@midi_comms, @comms)
      @api.instance_variable_set(:@global_timewarp, 0)
    end

    def test_flush_then_all_notes_off_on_every_channel_at_the_given_time
      @api.midi_flush!(1000.5)
      assert_equal(["/clockwork/sched/flush", "default"], @comms.sent.first)
      offs = @comms.sent.drop(1)
      assert_equal(16, offs.size)
      offs.each do |address, timetag, _blob|
        assert_equal("/clockwork/schedule", address)
        assert_equal(OSC.osc_timetag(1000.5), timetag.to_i)
      end
      assert_equal((1..16).map { |ch| ["/clockwork/midi/out/control_change", ["*", ch, 123, 0]] }, @comms.encoded)
    end

    def test_without_a_time_only_the_flush_is_sent
      @api.midi_flush!(nil)
      assert_equal([["/clockwork/sched/flush", "default"]], @comms.sent)
    end
  end
end
