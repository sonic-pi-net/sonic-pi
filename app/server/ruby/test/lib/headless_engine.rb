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

    # Stops the engine's process where it is, as a machine that stalls would: it reads nothing and answers nothing
    # until resume.
    def pause
      Process.kill("STOP", @pid)
    end

    def resume
      Process.kill("CONT", @pid)
    end

    def stop
      return unless @pid
      resume rescue nil   # a paused process would not see the TERM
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
    # finished. Needs renders: :by_itself, since the build waits for rendered
    # blocks.
    def studio(msg_queue = Queue.new)
      s = new_studio(msg_queue)
      self.class.build(s).wait_idle
      s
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
