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

require 'tmpdir'
require 'timeout'
require_relative "./engine_ports"
require_relative "../../lib/sonicpi/engine_secret"
require_relative "../../lib/sonicpi/engine_connection"
require_relative "../../lib/sonicpi/studio"
require_relative "../../lib/sonicpi/cold_swap_reinit"
require_relative "../mix/lib/mix_engine"

module SonicPi
  # Starts SuperSonic for a test that needs the real engine. The engine gets
  # its own port (one number for the shm segment and TCP, as Sonic Pi starts
  # it), no audio device, and a log file that a failing test can print. The
  # binary is MixEngine::ENGINE, the one the mix tests use. Every engine a
  # test process starts reads the same SECRET from its stdin, as the daemon
  # writes it, and EngineConnection.secret is set to it for the test's
  # clients.
  #
  # renders: :by_itself (the default) starts the engine with --headless: a
  # timer renders blocks at the device rate. renders: :on_request adds
  # --render-on-request: the engine renders only when a client sends
  # /clockwork/render, so the test decides when audio runs.
  #
  # --headless is passed in both cases. With --render-on-request the engine
  # starts no timer anyway. A SuperSonic too old to know --render-on-request
  # logs it as unknown and skips it, and --headless then keeps it on the timer
  # instead of opening the real audio device.
  class HeadlessEngine
    SECRET = EngineSecret.generate
    RENDER_FLAGS = { by_itself: ["--headless"], on_request: ["--headless", "--render-on-request"] }.freeze

    attr_reader :port, :log

    def self.available?
      File.executable?(MixEngine::ENGINE)
    end

    def initialize(name, renders: :by_itself)
      flags = RENDER_FLAGS.fetch(renders)
      @renders = renders
      @port = EnginePorts.claim
      @log = File.join(Dir.tmpdir, "sonic-pi-#{name}-#{@port}.log")
      EngineConnection.secret = SECRET
      stdin_r, stdin_w = IO.pipe
      @pid = Process.spawn(MixEngine::ENGINE, *flags, "-u", @port.to_s, "--tcp", @port.to_s,
                           "-o", "2", "-i", "0", "-a", "1024", "-b", "4096", "-B", "127.0.0.1",
                           in: stdin_r, out: @log, err: [:child, :out])
      stdin_r.close
      stdin_w.write(EngineSecret.stdin_line(SECRET))
      stdin_w.close
    end

    def log_tail(lines = 80)
      File.exist?(@log) ? File.read(@log).lines.last(lines).join : ""
    end

    def stop
      @renderer&.stop
      @renderer = nil
      return unless @pid
      Process.kill("TERM", @pid) rescue nil
      begin
        Timeout.timeout(5) { Process.wait(@pid) }
      rescue Timeout::Error
        Process.kill("KILL", @pid) rescue nil
        Process.wait(@pid) rescue nil
      end
      @pid = nil
    end

    # Returns a Studio connected to this engine and not yet built, as Sonic Pi
    # has it before its first build.
    def new_studio(msg_queue = Queue.new)
      Studio.new({scsynth_port: @port, scsynth_send_port: @port}, msg_queue,
                 State.new, ->(*) {}, -> { nil })
    end

    # Starts the studio's first build with ColdSwapReinit#boot!, as Spider
    # does. Returns the ColdSwapReinit, so a test can call wait_idle on it.
    def self.build(studio)
      first = ColdSwapReinit.new(halt: -> {},
                                 rebuild: -> { studio.cold_swap_reinit!; !studio.mixer_group.nil? },
                                 audio: studio.server.audio, log: ->(_) {})
      first.boot!
      first
    end

    # Returns a Studio connected to this engine, after its first build has
    # finished. The build waits for rendered blocks, so an engine that renders
    # on request is rendered for from here on (render_audio).
    def studio(msg_queue = Queue.new)
      s = new_studio(msg_queue)
      render_audio if @renders == :on_request
      self.class.build(s).wait_idle
      s
    end

    # From now until stop, renders this engine's audio on request, one block
    # after another (Renderer). For an engine started with renders:
    # :on_request, after the studio has connected: the renders go on its
    # connection.
    def render_audio
      @renderer ||= Renderer.new(@port)
    end

    # Renders the audio of an engine that renders on request, 128 frames at a
    # time, until stopped. Each /clockwork/render goes on the studio's own
    # connection (the engine accepts one client), and the next only once the
    # engine has answered. So a command Spider sends is applied by the next
    # block at the latest, and every reply from a block reaches Spider before
    # that block's render reply (Clockwork's docs/SURFACE.md, "Rendering on
    # request"). Spider counts its reply timeouts in this audio
    # (AudioSource#rendered), so a wait comes out the same on every machine,
    # however fast or slow it renders.
    #
    # An engine that stops answering would leave a test waiting for audio
    # that never comes: after HUNG_SECONDS without a reply, the renderer
    # raises the error in the thread that made it, the test's own.
    class Renderer
      FRAMES = 128
      HUNG_SECONDS = 60   # a guard against a hung engine only: a render takes well under a millisecond
      POLL_SECONDS = 0.1  # how soon stop is heard while a reply is awaited

      def initialize(port)
        @client = EngineConnection.client("127.0.0.1", port)
        @replies = Queue.new
        @client.add_listener("/clockwork/render.reply") { |args| @replies << args[0] }
        @owner = Thread.current
        @stopping = false
        @thread = Thread.new do
          render until @stopping
        rescue StandardError => e
          @owner.raise(e) unless @stopping
        end
      end

      def stop
        @stopping = true
        @thread.join
      end

      private

      def render
        @client.send(nil, nil, "/clockwork/render", FRAMES)
        waited = 0
        until (frames = @replies.pop(timeout: POLL_SECONDS))
          return if @stopping
          raise "no /clockwork/render.reply in #{HUNG_SECONDS} s" if (waited += POLL_SECONDS) >= HUNG_SECONDS
        end
        raise "the engine rendered #{frames} of #{FRAMES} frames" unless frames == FRAMES
      end
    end

    # Stands in for the system state Studio.new takes. Studio only calls
    # sched_ahead_time_at on it.
    class State
      def sched_ahead_time_at(_t)
        0.5
      end
    end
  end
end
