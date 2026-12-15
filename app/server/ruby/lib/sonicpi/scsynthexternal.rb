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
require_relative "util"
require_relative "promise"
require_relative "audio_source"
require_relative "osc/osc"
require_relative "engine_connection"
require_relative "thread_id"
require_relative "../../paths"

require 'fileutils'
require 'shellwords'


module SonicPi
  class SCSynthExternal
    include Util

    # Raised when SuperSonic never answers the boot handshake. Distinct from a
    # missing process: the audio server may be running perfectly well and
    # simply unable to drain OSC because its audio device stopped ticking.
    class BootError < StandardError ; end

    attr_reader :version
    # Called with (address, reason, generation) when the engine refuses
    # something we sent because it was between instances; the cold-swap
    # reinit sets it (Studio#on_engine_refusal).
    attr_accessor :on_refusal

    # `audio` is the AudioSource that the /clockwork/audio/source handler
    # updates: first from the snapshot the engine sends when Spider registers
    # with /clockwork/notify, then on every change.
    def initialize(events, scsynth_port, register_cue_event_lambda, audio: AudioSource.new)
      @events = events
      @audio = audio
      @hostname = "127.0.0.1".freeze
      @send_port = scsynth_port
      @register_cue_event_lambda = register_cue_event_lambda
      raise "No cue event lambda!" unless @register_cue_event_lambda
      @out_queue = SizedQueue.new(20)
      @scsynth_thread_id = ThreadId.new(-5)
      @version = ""
      boot
    end

    def sys(cmd)
      log "System: #{cmd}"
      system cmd
    end

    def send(*all_args)
      address, *args = *all_args
      log "OSC             ~ #{address} #{args.inspect}" if osc_debug_mode
      @osc_server.send(@hostname, @send_port, address, *args)
    end

    def send_at(ts, *all_args)
      address, *args = *all_args
      if osc_debug_mode
        if (a = __get_spider_time) && (b = __get_spider_start_time)
          vt = a - b
        elsif st = __get_spider_start_time
          vt = ts - st
        else
          vt = -1
        end
        log "BDL #{'%11.5f' % vt} ~ [#{vt}:#{ts.to_f}] #{address} #{args.inspect}"
      end

      @osc_server.send_ts(ts, @hostname, @send_port, address, *args)
    end

    # A /clockwork/ message for a moment in time — see TcpOscClient#send_scheduled.
    def send_scheduled(ts, *all_args)
      address, *args = *all_args
      log "SCH #{ts.to_f} ~ #{address} #{args.inspect}" if osc_debug_mode
      @osc_server.send_scheduled(ts, address, *args)
    end

    def reboot
      shutdown
      boot
    end

    def booted?
      !!@scsynth_pid
    end

    def shutdown
      # Just unregister — the daemon owns SuperSonic's lifecycle, and the
      # connection is shared with the subsystem comms, so it stays open.
      begin
        @osc_server.send(@hostname, @send_port, "/clockwork/notify/unregister")
      rescue => e
        puts "Error unregistering from SuperSonic: #{e.message}"
      end
    end

    # True on the thread that reads the engine's messages (TcpOscClient).
    def on_reader_thread?
      !!@osc_server&.on_reader_thread?
    end

    private

    def boot
      if booted?
        server_log "Server already booted..."
        return false
      end

      # TCP to the engine's command port (same number as the shm segment /
      # legacy UDP port — the daemon boots SuperSonic with `--tcp <port>`).
      # Connection establishment doubles as the boot handshake: the engine
      # only starts its stream transport once init (including a possibly
      # >10s Windows ASIO device open) has completed, so a successful
      # connect means the server is up — no ack polling needed.
      @osc_server = connect_to_server(60)
      # Engine-side notify registrations are per-connection: after any
      # reconnect they are gone and must be re-established before replies
      # (/done, /synced, /n_go…) flow again.
      @osc_server.on_reconnect { register_for_notifications!(timeout: 5.0) }

      @osc_server.add_global_method do |address, args, info|
        case address
        when '/n_end'
          id = args[0].to_i
          @events.async_event ['/n_end/', id], args
        when '/n_off'
          id = args[0].to_i
          @events.async_event ['/n_off/', id], args
        when '/n_on'
          id = args[0].to_i
          @events.async_event ['/n_on/', id], args
        when '/n_go'
          id = args[0].to_i
          @events.async_event ['/n_go/', id], args
        when '/n_move'
          id = args[0].to_i
          @events.async_event ['/n_move/', id], args
        when '/clockwork/render.reply'
          # Counted here, on this thread, where every reply from the blocks
          # it rendered has already arrived (AudioSource#rendered). Not put
          # on the event queue, which no one hears it on: with the event
          # thread held up, the queue would fill with them, this thread would
          # stop, and the audio rendered meanwhile would go uncounted.
          @audio.rendered(args[0])
        when '/status.reply'
          @audio.rate = args[7]   # the nominal sample rate: rendered audio is counted at it
          @events.async_event address, args
        when '/clockwork/error'
          # The engine refused something we sent: [address, reason,
          # generation]. Three reasons say it was between instances —
          # "rebuilding", "no instance", "stalled" (clockwork's
          # docs/RESTARTS.md) — and read as "wait for /clockwork/setup",
          # never as an error to show; the cold-swap reinit hears them
          # (on_refusal) so a pass that could not reach the engine spends
          # no retry. Anything else is a verb we got wrong.
          refused_address, reason, generation = args[0].to_s, args[1].to_s, args[2]
          if ["rebuilding", "no instance", "stalled"].include?(reason)
            puts "Spider - engine refused #{refused_address} (#{reason}, gen #{generation}) - waiting for /clockwork/setup"
            @on_refusal&.call(refused_address, reason, generation)
          else
            puts "Spider - engine refused #{refused_address}: #{reason} (gen #{generation})"
          end
          @events.async_event address, args
        else
          @events.async_event address, args
        end
        p = 0
        d = 0
        b = 0
        m = :link   # from outside the code: the session's clock (Runtime#__register_outside_cue)
        @register_cue_event_lambda.call(Time.now, p, @scsynth_thread_id, d, b, m, address, args) if address == "/clockwork/statechange" || address == "/clockwork/setup"
      end

      # Initial notify registration so /done, /synced, /n_go etc. flow
      # back to Spider. MUST happen before Server.new sends /d_loadDir.
      # Over TCP this also stands in for the old boot-ack handshake: the
      # reply carries the engine version and proves full req/reply flow.
      raise BootError, boot_timeout_message(30) unless register_for_notifications!(timeout: 30.0)
      # The engine answered - but an engine whose synth did not start answers
      # too, and says so in the state it replays to us.
      raise_if_engine_failed!(@engine_state)

      true
    end

    # Register Spider as a /clockwork/notify target. Safe to call any
    # number of times — needed at boot AND after every driver-switch /
    # cold-swap because supersonic builds a fresh World whose subscribers
    # list is empty. Without this, /sync, /done and /n_go replies are
    # silently dropped and cold_swap_reinit's Phase 2 (/sync in
    # clear_scsynth!) and Phase 3 (/d_loadDir) hit their promise
    # timeouts. Returns true on confirmed re-registration, false on
    # timeout. Idempotent (re-binds the handler closure each call).
    #
    # Public: called by SonicPi::Server#register_for_notifications!
    # delegator from Studio#cold_swap_reinit!. (Targeted `public`
    # directive at end of body keeps subsequent methods private.)
    def register_for_notifications!(timeout: 5.0)
      return false unless @osc_server

      registered = Promise.new
      @osc_server.add_method("/clockwork/notify.reply") do |args|
        puts "Spider OSC: /clockwork/notify.reply confirmed"
        if args[1].is_a?(String) && !args[1].empty?
          @version = "v#{args[1]}".freeze
        end
        registered.deliver! true unless registered.delivered?
      end

      # The engine follows its reply with the state it is in, and when that
      # is "error" the reason comes with it (a synth that could not start).
      replayed = Promise.new
      @osc_server.add_method("/clockwork/statechange") do |args|
        replayed.deliver!([args[0].to_s, args[1].to_s]) unless replayed.delivered?
      end

      # The last message of the snapshot is /clockwork/audio/source. The
      # engine sends it again on every change, and this handler updates
      # @audio each time.
      sourced = Promise.new
      @osc_server.add_method("/clockwork/audio/source") do |args|
        @audio.update(args[0])
        # Audio rendered on request is counted in seconds, at the rate
        # scsynth's /status.reply gives. The engine answers from the first
        # block rendered, so the rate is here before that render's reply.
        @osc_server.send(@hostname, @send_port, "/status") if args[0].to_s == "requests"
        sourced.deliver!(true) unless sourced.delivered?
      end

      begin
        puts "Sending /clockwork/notify to register Spider comms server"
        @osc_server.send(@hostname, @send_port, "/clockwork/notify")
      rescue => e
        puts "Error sending /clockwork/notify: #{e.message}"
        registered.deliver! false
      end

      begin
        registered.get(timeout)
      rescue
        puts "Warning: /clockwork/notify registration timed out (#{timeout}s)"
        return false
      end

      # Sent straight after the reply, so it is here or nearly; the wait is
      # only a bound for an engine that does not replay its state.
      @engine_state = begin
                        replayed.get(2.0)
                      rescue
                        nil
                      end
      # The same 2 s bound for /clockwork/audio/source, which comes straight
      # after the statechange. Without it @audio.source stays nil.
      begin
        sourced.get(2.0)
      rescue PromiseTimeoutError
        nil
      end
      true
    end
    public :register_for_notifications!

    # An engine in error at boot has no synth to make sound with, so the boot
    # stops here with what the engine said rather than going on to load
    # synthdefs into nothing and timing out further along.
    def raise_if_engine_failed!(state)
      return unless state && state[0] == "error"
      raise BootError, engine_failed_message(state[1])
    end

    def engine_failed_message(reason)
      "The SuperSonic audio server started, but its synth engine did not:\n" \
        "  #{reason}\n" \
        "Sonic Pi cannot make any sound until it does.\n" \
        "See #{Paths.log_path}/supersonic.log for what the audio server was doing."
    end

    # Spider's one connection to the engine, shared with the subsystem comms
    # (EngineConnection): made here if this is the first ask.
    def connect_to_server(timeout)
      EngineConnection.client(@hostname, @send_port,
                              name: "Scsynth Comms Server",
                              connect_timeout: timeout)
    rescue StandardError
      raise BootError, boot_timeout_message(timeout)
    end

    def raspberry?
      os == :raspberry
    end

    def boot_timeout_message(timeout)
      "The SuperSonic audio server did not respond within #{timeout} seconds.\n" \
        "It was started on port #{@send_port} but never answered the boot handshake.\n" \
        "This usually means the audio device is not responding - another\n" \
        "application may be holding it, or a virtual audio driver may be in a\n" \
        "bad state. Try selecting a different audio device, or restarting your\n" \
        "machine.\n" \
        "See #{Paths.log_path}/supersonic.log for what the audio server was doing."
    end

  end
end
