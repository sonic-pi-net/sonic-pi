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
require_relative "../lib/sonicpi/audio_source"

module SonicPi
  # AudioSource#get counts time against its timeout only while blocks render
  # continuously (source "device" or "timer"). Before AudioSource, every wait
  # counted wall-clock time, so with no audio device the synthdefs "did not
  # load within 5 seconds" and Sonic Pi did not start.
  #
  # No test here waits on the real clock. Timeouts are 0 s, so a get() that
  # counts time raises at once and one that doesn't keeps waiting. The one
  # test that measures time passes in its own clock lambda.
  class AudioSourceTest < Minitest::Test
    HANG = 5   # guard against a hung test only: every wait here ends on an event

    def test_get_times_out_while_the_source_is_device
      audio = AudioSource.new
      audio.update("device")
      assert_raises(PromiseTimeoutError) { audio.get(Promise.new, 0) }
    end

    def test_get_times_out_while_the_source_is_timer
      audio = AudioSource.new
      audio.update("timer")
      assert_raises(PromiseTimeoutError) { audio.get(Promise.new, 0) }
    end

    def test_get_times_out_before_the_engine_sends_a_source
      assert_raises(PromiseTimeoutError) { AudioSource.new.get(Promise.new, 0) }
    end

    def test_get_waits_without_a_limit_while_the_source_is_none
      audio = AudioSource.new
      audio.update("none")
      prom = Promise.new
      waiter = Thread.new { audio.get(prom, 0) }
      waiting(waiter)
      prom.deliver!(:loaded)
      assert_equal :loaded, Timeout.timeout(HANG) { waiter.value }
    end

    def test_get_waits_without_a_limit_while_the_source_is_requests
      audio = AudioSource.new
      audio.update("requests")
      prom = Promise.new
      waiter = Thread.new { audio.get(prom, 0) }
      waiting(waiter)
      prom.deliver!(:loaded)
      assert_equal :loaded, Timeout.timeout(HANG) { waiter.value }
    end

    # With "requests" the engine renders only when a client asks, and get()
    # counts the audio it renders (/clockwork/render.reply) in seconds at the
    # engine's rate: 1 s at 48 kHz is 375 blocks of 128 frames, however long
    # they take to render. Audio rendered before the wait doesn't count.
    def test_get_times_out_after_a_second_of_audio_rendered_on_request
      settled = 0
      audio = requests_at(48_000, settle: -> { settled += 1 })
      audio.rendered(5 * 48_000)
      prom = RenderingPromise.new(audio, 128)
      assert_raises(PromiseTimeoutError) { audio.get(prom, 1) }
      assert_equal 375, prom.renders
      assert_equal 1, settled, "settle runs once, when the time is up"
    end

    # Before it gives up, get() calls settle, which Server uses to have the
    # replies that came before the last render handed over. A reply handed
    # over then is returned.
    def test_get_returns_a_reply_that_settle_hands_over_when_the_time_is_up
      prom = nil
      audio = requests_at(48_000, settle: -> { prom.deliver!(:late) })
      prom = RenderingPromise.new(audio, 48_000)
      assert_equal :late, audio.get(prom, 1)
      assert_equal 1, prom.renders
    end

    # Rendered frames are counted in seconds only once the engine's rate is
    # known (/status.reply). Until then get() waits with no limit, as it did
    # before it counted rendered audio.
    def test_get_waits_without_a_limit_while_the_rate_is_unknown
      audio = AudioSource.new
      audio.update("requests")
      prom = RenderingPromise.new(audio, 48_000, delivers_at: 10)
      assert_equal :loaded, audio.get(prom, 1)
      assert_equal 10, prom.renders
    end

    def test_get_times_out_once_the_source_changes_from_none_to_device
      audio = AudioSource.new
      audio.update("none")
      waiter = Thread.new { audio.get(Promise.new, 0) }
      waiting(waiter)
      audio.update("device")
      assert_raises(PromiseTimeoutError) { Timeout.timeout(HANG) { waiter.value } }
    end

    # The clock moves 4 s of a 10 s timeout while the source is "device", then
    # 100 s while it is "none". If get() counted the 100 s, it would raise
    # when the source went back to "device".
    def test_get_does_not_count_time_while_the_source_is_none
      now = 0.0
      audio = AudioSource.new(clock: -> { now })
      audio.update("device")
      prom = Promise.new
      waiter = Thread.new { audio.get(prom, 10) }
      waiting(waiter)
      now += 4
      audio.update("none")
      waiting(waiter)
      now += 100
      audio.update("device")
      waiting(waiter)
      assert waiter.alive?, "get() timed out, so it counted the time while the source was none"
      prom.deliver!(:loaded)
      assert_equal :loaded, Timeout.timeout(HANG) { waiter.value }
    end

    def test_wait_until_rendering_waits_only_while_the_source_is_none
      audio = AudioSource.new
      audio.wait_until_rendering   # no source yet: returns at once
      audio.update("none")
      waiter = Thread.new { audio.wait_until_rendering; :rendering }
      waiting(waiter)
      audio.update("requests")
      assert_equal :rendering, Timeout.timeout(HANG) { waiter.value }
    end

    def test_on_change_blocks_get_each_new_source_once_in_order
      audio = AudioSource.new
      seen = []
      audio.on_change { |s| seen << s }
      %w[none none device timer].each { |s| audio.update(s) }
      assert_equal %w[none device timer], seen
    end

    private

    # A promise whose every wait renders the next `frames` of audio and comes
    # back undelivered, or delivered with :loaded at the delivers_at'th
    # render. get() then runs in the test's own thread, one render at a time,
    # and the test sees which render ran the time out.
    class RenderingPromise < Promise
      attr_reader :renders

      def initialize(audio, frames, delivers_at: nil)
        super()
        @audio = audio
        @frames = frames
        @delivers_at = delivers_at
        @renders = 0
      end

      def wait(_timeout = nil, &_stop)
        @renders += 1
        @audio.rendered(@frames)
        deliver!(:loaded) if @renders == @delivers_at
        delivered?
      end
    end

    def requests_at(rate, settle: -> {})
      audio = AudioSource.new(settle: settle)
      audio.update("requests")
      audio.rate = rate
      audio
    end

    # Waits until the thread is asleep, then asserts it is still alive.
    def waiting(thread)
      Timeout.timeout(HANG) { Thread.pass until thread.status == "sleep" || !thread.alive? }
      assert thread.alive?, -> { "the thread finished instead of waiting: #{(thread.value rescue $!).inspect}" }
    end
  end
end
