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

require 'fileutils'
require 'timeout'
require 'tmpdir'

require_relative "../../../lib/sonicpi/osc/osc"
require_relative "../../../lib/sonicpi/osc/tcp_osc_client"
require_relative "../../../lib/sonicpi/engine_secret"
require_relative "../../lib/engine_ports"
require_relative "../../../paths"

module SonicPi
  # Renders audio through a real mixer synthdef in SuperSonic and captures the
  # result exactly, so mix changes can be measured rather than argued about.
  # No audio device is involved, and no timer: the engine runs with
  # --render-on-request, so it renders a block only when the harness sends
  # /clockwork/render, and its clock counts rendered frames. Commands take
  # effect only as blocks render, so every wait for a reply renders until the
  # reply comes. The same test therefore renders the same audio on any machine,
  # however loaded (a timer-driven engine stalled on a busy Windows runner and
  # its watchdog restarted it mid-render). The capture is a RecordBuf written
  # straight to disk.
  #
  # The harness is the engine's one TCP client, with the per-boot secret it
  # wrote to the engine's stdin (EngineSecret), as the daemon starts it.
  class MixEngine
    SAMPLE_RATE = 48_000

    # Frames rendered per step while waiting for a reply: one 128-frame block.
    STEP_FRAMES = 128
    # Audio a wait may render before it gives up: a reply that has not come
    # after 10 s of audio is not coming. Counted in rendered frames, so the
    # limit is the same on every machine.
    WAIT_FRAMES = 10 * SAMPLE_RATE
    # A render the engine has not answered in this long means the process is
    # stuck. Only a guard against a hang: a block renders in microseconds.
    HUNG_SECONDS = 60

    ROOT = File.expand_path("../../../../../..", __dir__)

    # The engine binary: Paths.supersonic_expected_path, the same one the
    # server runs. Set SONIC_PI_MIX_ENGINE to test another build (one with new
    # UGens, say) without replacing the installed binary.
    ENGINE = ENV.fetch("SONIC_PI_MIX_ENGINE") { Paths.supersonic_expected_path }
    SYNTHDEFS = File.join(ROOT, "etc/synthdefs/compiled")
    HARNESS_DEFS = File.expand_path("../synthdefs/compiled", __dir__)

    # Private audio bus the test source plays into; the mixer reads it and
    # replaces bus 0, which is where the capture listens.
    SOURCE_BUS = 16.0
    SOURCE_NODE = 1000
    MIXER_NODE = 1001
    CAPTURE_NODE = 1002
    SOURCE_BUF = 1
    CAPTURE_BUF = 2

    # The mixer's pre_amp and amp are lagged by 20 ms and its safety filters
    # need a moment to settle. Everything before this is startup transient,
    # not signal, and measuring it reports distortion that isn't there.
    #
    # This has to clear the SLOWEST time constant in the chain, which is the
    # limiter's release: SPLimiter's is program-dependent and runs to ~0.4 s
    # at shallow gain reduction. A window that starts before the gain has
    # settled catches it still creeping, which smears energy either side of
    # the test tone and reads as THD+N: a just-over-ceiling 1 kHz sine
    # measures -46 dB from 250 ms and -143 dB from 2 s, on identical audio.
    SETTLE_MS = 1500

    class EngineError < StandardError; end

    Capture = Struct.new(:l, :r, :sample_rate) do
      # The measurable part of a render: settle window removed from the head,
      # and the tail trimmed to whole blocks.
      def steady(settle_ms = SETTLE_MS)
        skip = (sample_rate * settle_ms / 1000.0).to_i
        Capture.new(l[skip..] || [], r[skip..] || [], sample_rate)
      end

      def channels
        [l, r]
      end

      def frames
        l.size
      end
    end

    attr_reader :port

    def initialize(log: nil)
      # The engine's port: its segment and its TCP command port, one number,
      # as Sonic Pi starts it.
      @port = EnginePorts.claim
      @log_path = log || File.join(Dir.tmpdir, "sonic-pi-mix-harness-#{@port}.log")
      @secret = EngineSecret.generate
      @encoder = OSC::OscEncode.new(false)
      @replies = Queue.new
      @held = []            # replies received while waiting for a render's reply, not yet looked at
      @render_token = 0
      @loaded_mixer = nil
    end

    def start
      raise EngineError, "engine not built: #{ENGINE}" unless File.executable?(ENGINE)
      stdin_r, stdin_w = IO.pipe
      # --headless as well: a SuperSonic too old to know --render-on-request
      # skips it, and --headless keeps it off the real audio device. The first
      # /clockwork/render then fails with /clockwork/error.
      @pid = Process.spawn(ENGINE, "--headless", "--render-on-request", "-u", @port.to_s, "--tcp", @port.to_s,
                           "-o", "2", "-i", "0",
                           in: stdin_r, out: @log_path, err: [:child, :out])
      stdin_r.close
      stdin_w.write(EngineSecret.stdin_line(@secret))
      stdin_w.close
      begin
        # The engine opens its command port once it has booted: the connect
        # itself is the wait for boot.
        @client = OSC::TcpOscClient.new("127.0.0.1", @port, name: "mix harness",
                                        connect_timeout: 15, secret: @secret)
        @client.add_global_method { |address, args, _| @replies << [address, args] }
        wait_for_boot
        enable_notifications
        load_synthdefs
      rescue StandardError
        # A part-booted engine left running holds the port and turns one
        # failure into an error for every test that follows.
        stop
        raise
      end
      self
    end

    def stop
      return unless @pid
      begin
        send_osc("/quit") if @client&.connected?
      rescue StandardError
        nil
      end
      # The client goes first: it would otherwise reconnect to the port the
      # engine is closing.
      @client&.stop
      @client = nil
      begin
        Timeout.timeout(3) { Process.wait(@pid) }
      rescue StandardError
        Process.kill("KILL", @pid) rescue nil
        Process.wait(@pid) rescue nil
      end
      @pid = nil
    end

    # Loads a mixer synthdef by path. Defaults to the shipping one; pass a
    # candidate build to A/B a proposed chain against it.
    def load_mixer(path = File.join(SYNTHDEFS, "sonic-pi-mixer.scsyndef"))
      raise EngineError, "no such synthdef: #{path}" unless File.exist?(path)
      send_osc("/d_load", path)
      await("/done")
      @loaded_mixer = path
    end

    # Plays `wav_path` through the mixer with `args` (control name => value)
    # and returns the captured output. Control values are coerced to Float:
    # scsynth takes an integer where a float is expected as a different
    # value entirely, which silently renders silence.
    def render(wav_path, duration, args = {})
      load_mixer unless @loaded_mixer
      frames = (duration * SAMPLE_RATE).to_i

      # Replies are matched positionally against a shared queue, so anything
      # still sitting in it from the previous render shifts every await that
      # follows and the next one to expect a /done waits for a reply that
      # already came and went. Start each render from an empty queue.
      drain_replies

      send_osc("/b_free", SOURCE_BUF)
      send_osc("/b_free", CAPTURE_BUF)
      await("/done"); await("/done")
      # The server decodes the file into the assets area and answers /done
      # once the engine has the buffer; /b_alloc is answered by the engine.
      send_osc("/b_allocRead", SOURCE_BUF, wav_path, 0, 0)
      send_osc("/b_alloc", CAPTURE_BUF, frames, 2)
      await("/done"); await("/done")
      confirm_buffer(SOURCE_BUF)

      mixer_args = { "in_bus" => SOURCE_BUS, "out_bus" => 0.0 }.merge(
        args.transform_keys(&:to_s).transform_values { |v| Float(v) })

      # One bundle, so all three nodes start in the same control block. Sent
      # as separate messages they can straddle a block boundary differently
      # from render to render, and two captures that should be identical end
      # up offset by up to a block, which makes any A/B comparison between
      # renders meaningless.
      #
      # Tail first, then each earlier stage at the head, so the render order
      # ends up source -> mixer -> capture.
      send_bundle(
        ["/s_new", "mixtest-capture", CAPTURE_NODE, 1, 0,
         "buf", CAPTURE_BUF.to_f, "in_bus", 0.0],
        ["/s_new", "sonic-pi-mixer", MIXER_NODE, 0, 0, *mixer_args.to_a.flatten],
        ["/s_new", "mixtest-source", SOURCE_NODE, 0, 0,
         "buf", SOURCE_BUF.to_f, "out_bus", SOURCE_BUS, "amp", 1.0])

      # Render the capture's length in one request. The source frees itself at
      # the end of its buffer, in the same block the capture fills, so its
      # /n_end confirms the capture is complete; a second of audio more is
      # allowed for it.
      render_frames(frames)
      await_node_end(SOURCE_NODE)
      send_osc("/n_free", MIXER_NODE)
      send_osc("/n_free", CAPTURE_NODE)
      render_frames(STEP_FRAMES)   # one block, so the two /n_free are done before the write

      out = File.join(Dir.tmpdir, "sonic-pi-mix-capture-#{@port}.wav")
      send_osc("/b_write", CAPTURE_BUF, out, "wav", "float", -1, 0, 0)
      await("/done")
      read_wav(out)
    end

    def read_wav(path)
      require_wavefile
      reader = WaveFile::Reader.new(path)
      buffer = reader.read(reader.total_sample_frames)
      reader.close
      samples = buffer.samples
      Capture.new(samples.map { |s| s[0] }, samples.map { |s| s[1] }, SAMPLE_RATE)
    end

    private

    def require_wavefile
      return if defined?(WaveFile)
      $LOAD_PATH.unshift File.join(ROOT, "app/server/ruby/vendor/wavefile-0.8.1/lib")
      require 'wavefile'
    end

    def send_osc(*msg)
      @client.send(nil, nil, *msg)
    end

    # Multi-message bundle with an immediate timetag. The OSC encoder only
    # offers single-message bundles, so the envelope is assembled here.
    IMMEDIATE = [0, 1].pack("N2").freeze

    def send_bundle(*messages)
      body = messages.map do |address, *args|
        encoded = @encoder.encode_single_message(address, args)
        [encoded.bytesize].pack("N") + encoded
      end.join
      @client.send_packet("#bundle\0".b + IMMEDIATE + body.b)
    end

    def drain_replies
      @held.clear
      loop { @replies.pop(true) }
    rescue ThreadError
      nil
    end

    # Renders at least `frames` (whole blocks) and returns the frames the engine
    # rendered, once it replies. Other replies that arrive meanwhile are kept in
    # order for the next wait_for. Fewer frames than asked means the engine is
    # stuck (Clockwork's renderFrames), and is an error.
    def render_frames(frames)
      token = (@render_token += 1)
      send_osc("/clockwork/render", frames.to_i, token)
      deadline = Time.now + HUNG_SECONDS
      loop do
        remaining = deadline - Time.now
        raise EngineError, "no reply to /clockwork/render in #{HUNG_SECONDS} s; see #{@log_path}" if remaining <= 0
        reply = begin
          Timeout.timeout(remaining) { @replies.pop }
        rescue Timeout::Error
          next
        end
        raise EngineError, "engine reported #{reply.inspect}" if reply.first == "/fail" || reply.first == "/clockwork/error"
        unless reply.first == "/clockwork/render.reply" && reply.last[1] == token
          @held << reply
          next
        end
        rendered = reply.last[0]
        raise EngineError, "the engine rendered #{rendered} of #{frames} frames; see #{@log_path}" if rendered < frames
        return rendered
      end
    end

    # The next reply received, held or queued; nil when there is none yet.
    def take_reply
      return @held.shift unless @held.empty?
      @replies.pop(true)
    rescue ThreadError
      nil
    end

    # Returns the first reply for which the block is true, rendering a block at
    # a time until it arrives: with --render-on-request a command takes effect,
    # and is answered, only as blocks render. Replies before it are dropped,
    # except /fail, which raises. Gives up after `limit` frames of audio.
    def wait_for(what, limit: WAIT_FRAMES)
      rendered = 0
      loop do
        while (reply = take_reply)
          raise EngineError, "engine reported #{reply.inspect}" if reply.first == "/fail"
          return reply if yield(reply)
        end
        if rendered >= limit
          raise EngineError, "no #{what} after #{rendered / SAMPLE_RATE.to_f} s of rendered audio; see #{@log_path}"
        end
        rendered += render_frames(STEP_FRAMES)
      end
    end

    # Node notifications are off by default, and /n_end is how a render knows
    # it is done.
    def enable_notifications
      send_osc("/notify", 1)
      await("/done")
    end

    # /n_end carries the node id as the first argument.
    def await_node_end(node_id)
      wait_for("/n_end for node #{node_id}", limit: SAMPLE_RATE) { |r| r.first == "/n_end" && r.last.first == node_id }
    end

    def await(address)
      wait_for(address) { |r| r.first == address }
    end

    # Connected, so booted: one /status round trip confirms the engine answers.
    def wait_for_boot
      send_osc("/status")
      await("/status.reply")
    rescue EngineError => e
      raise EngineError, "engine did not boot (#{e.message})"
    end

    # The /done for a /b_allocRead says the buffer is in; /b_query says how
    # many frames it holds, which is what a render needs to be true. The load
    # runs before the next rendered block, so one query after its /done is the
    # answer.
    def confirm_buffer(bufnum)
      send_osc("/b_query", bufnum)
      reply = wait_for("/b_info for buffer #{bufnum}") { |r| r.first == "/b_info" && r.last[0] == bufnum }
      raise EngineError, "buffer #{bufnum} never loaded" unless reply.last[1].to_i > 0
    end

    def load_synthdefs
      unless Dir.exist?(HARNESS_DEFS) && !Dir.empty?(HARNESS_DEFS)
        raise EngineError, "harness synthdefs missing: run #{File.expand_path('../synthdefs/build.sh', __dir__)}"
      end
      send_osc("/d_loadDir", HARNESS_DEFS)
      await("/done")
    end
  end
end
