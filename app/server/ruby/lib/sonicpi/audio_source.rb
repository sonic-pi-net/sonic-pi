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
require_relative "promise"

module SonicPi
  # Tracks the engine's audio source, from /clockwork/audio/source (Clockwork's
  # docs/SURFACE.md):
  #
  #   "device"    an audio device renders the blocks
  #   "timer"     the engine is headless and a timer renders the blocks
  #   "requests"  blocks render only when a client sends /clockwork/render
  #   "none"      no audio device could be opened, so nothing renders until
  #               one is connected
  #
  # scsynth handles a command, and replies to it, only while blocks render.
  # So get() counts time against its timeout only while the source is
  # "device" or "timer". With "none" it waits until a device is connected and
  # the reply arrives. With "requests" it counts the audio the client has
  # rendered (rendered), in seconds at the engine's rate (rate=), so a wait
  # comes out the same however fast the machine renders. Until the rate is
  # known it waits with no limit.
  #
  # Until the first /clockwork/audio/source arrives, source is nil and get()
  # counts wall-clock time, as it did before the engine sent this message.
  class AudioSource
    RENDERS_CONTINUOUSLY = ["device", "timer"].freeze

    # settle is called when a wait's rendered audio has run out, before it
    # gives up: Server passes one that has the replies that came before the
    # last render handed over, so a reply from the blocks counted is never
    # timed out.
    def initialize(clock: -> { Process.clock_gettime(Process::CLOCK_MONOTONIC) }, settle: -> {})
      @clock = clock
      @settle = settle
      @mutex = Mutex.new
      @rendering = ConditionVariable.new
      @parked = 0
      @source = nil
      @changes = 0      # bumped by each new source and each render: a waiting get() looks again
      @rate = nil       # the engine's sample rate, from scsynth's /status.reply
      # Seconds of audio rendered on request, while the rate was known. A
      # Rational, as get()'s count of them is: blocks add up to whole seconds
      # exactly (375 of 128 frames at 48 kHz is 1 s, not a little less).
      @rendered = 0r
      @waiting = []
      @on_change = []
    end

    # The engine's sample rate (scsynth's /status.reply), which rendered
    # frames are counted in. A rate of 0 or less is not one.
    def rate=(rate)
      rate = rate.to_f
      @mutex.synchronize { @rate = rate.to_r } if rate > 0
    end

    # Call with the frames of each /clockwork/render.reply, on the thread that
    # reads the engine's messages. The engine sends every reply from those
    # blocks before it (Clockwork's docs/SURFACE.md, "Rendering on request"),
    # so they have all arrived when the frames are counted. Uncounted until
    # the rate is known.
    def rendered(frames)
      waiting = @mutex.synchronize do
        return unless @rate
        @rendered += frames.to_i / @rate
        @changes += 1
        @waiting.dup
      end
      waiting.each(&:poke!)
    end

    # The last source the engine sent, or nil before the first one.
    def source
      @mutex.synchronize { @source }
    end

    # True for "device" and "timer", and before the engine has sent a source.
    def renders_continuously?
      s = source
      s.nil? || RENDERS_CONTINUOUSLY.include?(s)
    end

    # Call with each /clockwork/audio/source the engine sends. Wakes every
    # get() and wait_until_rendering so they check the new source, then calls
    # every on_change block. One thread reads the engine's messages, so the
    # blocks see the changes in the order the engine sent them. They are
    # called outside @mutex, so a block can take a lock that another thread
    # holds while it calls source or renders_continuously?.
    def update(source)
      source = source.to_s
      waiting, blocks = @mutex.synchronize do
        return if source == @source
        @source = source
        @changes += 1
        @rendering.broadcast
        [@waiting.dup, @on_change.dup]
      end
      waiting.each(&:poke!)
      blocks.each { |b| b.call(source) }
    end

    # Calls the block with each new source from now on.
    def on_change(&blk)
      @mutex.synchronize { @on_change << blk }
    end

    # Returns at once unless the source is "none". Otherwise waits until the
    # engine sends a different source.
    def wait_until_rendering
      @mutex.synchronize do
        while @source == "none"
          @parked += 1
          begin
            @rendering.wait(@mutex)
          ensure
            @parked -= 1
          end
        end
      end
    end

    # True while a thread is waiting in wait_until_rendering. Tests use it to
    # check that a thread has reached that wait.
    def waiting_until_rendering?
      @mutex.synchronize { @parked > 0 }
    end

    # Returns the promise's value. Waits at most `seconds`, counting only the
    # time while renders_continuously? is true and the audio rendered on
    # request, and raises PromiseTimeoutError when that runs out. With nil
    # seconds, waits with no limit.
    def get(prom, seconds)
      return prom.get if seconds.nil?
      @mutex.synchronize { @waiting << prom }
      left = seconds.to_r
      begin
        loop do
          return prom.get if prom.delivered?
          seen = @mutex.synchronize { @changes }
          changed = -> { @mutex.synchronize { @changes != seen } }
          if renders_continuously?
            raise PromiseTimeoutError, "No reply after #{seconds} seconds of audio." if left <= 0
            started = @clock.call
            return prom.get if prom.wait(left, &changed)
            left -= @clock.call - started
          elsif (counted = rendered_on_request)
            if left <= 0
              @settle.call
              return prom.get if prom.delivered?
              raise PromiseTimeoutError, "No reply after #{seconds} seconds of audio."
            end
            return prom.get if prom.wait(nil, &changed)
            left -= (rendered_on_request || counted) - counted
          else
            return prom.get if prom.wait(nil, &changed)
          end
        end
      ensure
        @mutex.synchronize { @waiting.delete_if { |p| p.equal?(prom) } }
      end
    end

    private

    # The seconds rendered on request so far, while the source is "requests"
    # and the rate is known; nil otherwise.
    def rendered_on_request
      @mutex.synchronize { @rendered if @source == "requests" && @rate }
    end
  end
end
