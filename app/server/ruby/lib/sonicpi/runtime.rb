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
require_relative "studio"
require_relative "incomingevents"
require_relative "counter"
require_relative "promise"
require_relative "jobs"
require_relative "synths/synthinfo"
require_relative "lang/western_theory"
require_relative "lang/sound"
require_relative "gitsave"
require_relative "lifecyclehooks"
require_relative "version"
require_relative "plugins"
require_relative "sthread"
require_relative "version"
require_relative "config/settings"
require_relative "preparser"
require_relative "event_history"
require_relative "cuestamper"
require_relative "thread_id"
require_relative "osc_api"
require_relative "link_api"
require_relative "midi_api"
require_relative "gamepad_api"

#require_relative "oscevent"
#require_relative "stream"

require 'net/http'
require 'uri'
require 'thread'
require 'fileutils'
require 'set'
require_relative '../../vendor/ruby-beautify/lib/ruby-beautify-legacy'
require 'securerandom'
require 'monitor'

module SonicPi
  class Stop < StandardError ; end

  module RuntimeMethods

    ## Not officially part of the API
    ## Probably should be moved somewhere else
    @@stop_job_mutex = Mutex.new

    def load_snippets(path=Paths.snippets_path, quiet=false)
      path = File.expand_path(path)
      Dir["#{path}/**/*.sps"].each do |p|

        lines = File.readlines(p)
        key = nil
        completion = ""
        point_line  = 0
        point_index = 0

        while (l = lines.shift) && !(l.start_with? "# --")
          res = l.match(/\# ?([_a-z]+):(.*)/)
          if res
            k = res[1].strip
            v = res[2].strip
            if !v.empty?
              case k
              when "key"
                key = v
              when "point_line"
                point_line = v.to_i
              when "point_index"
                point_index = v.to_i
              end
            end
          end
        end

        if key
          __info "Loading snippet #{key} in #{p}" unless quiet
          completion = lines.join

          __add_completion(key, completion, point_line, point_index)
        end
      end
    end



    # Runs the block with a thread local set to val, then puts back the value
    # it had. A block can be left before its end - by break, return or throw,
    # or by an error the program rescues - and the thread then carries on, so
    # whatever a with_ fn changes for its block has to be put back in an ensure.
    def __with_thread_local(name, val, &blk)
      prev = __thread_locals.get(name)
      __thread_locals.set(name, val)
      begin
        blk.call
      ensure
        __thread_locals.set(name, prev)
      end
    end

    # True in a thread that has been killed (its run was stopped) and is only
    # running its ensure blocks.
    def __thread_killed?
      Thread.current.status == "aborting"
    end

    ### Start - Spider Time Management functions
    ###
    def __layer_spider_time_density!(density)
      new_density = __get_spider_time_density * density
      __change_spider_time_density!(new_density)
    end

    def __change_spider_time_density!(new_density)
      __thread_locals.set(:sonic_pi_spider_time_density, new_density.to_f)
    end

    def __with_spider_time_density(density, &blk)
      prev_density = __get_spider_time_density
      __layer_spider_time_density!(density)
      begin
        blk.call
      ensure
        __change_spider_time_density!(prev_density)
      end
    end

    def __in_link_bpm_mode
      __system_thread_locals.get(:sonic_pi_spider_bpm) == :link
    end

    def __in_midi_bpm_mode
      m = __system_thread_locals.get(:sonic_pi_spider_bpm)
      m.is_a?(Array) && m[0] == :midi
    end

    # True when tempo + beat come from a SuperClock timeline (Link or midi)
    # via RPC, rather than from a local numeric bpm.
    def __in_clock_bpm_mode
      __in_link_bpm_mode || __in_midi_bpm_mode
    end

    # Resolve a bpm mode to its /clock/<tl> timeline name. Pure string — the
    # engine resolves bare "midi" to the primary midi timeline, so Ruby never
    # picks (containment). No timeline math here.
    def __spider_timeline_name(mode = __system_thread_locals.get(:sonic_pi_spider_bpm))
      return "link" unless mode.is_a?(Array) && mode[0] == :midi
      mode[1] ? "midi:#{mode[1]}" : "midi"
    end

    def __change_spider_time_and_beat!(new_time = nil, new_beat = nil)
      __system_thread_locals.set :sonic_pi_spider_time, new_time.to_r
      __system_thread_locals.set :sonic_pi_spider_beat, new_beat.to_f
    end

    def __init_spider_time_and_beat!
      t = Time.now.to_f
      __system_thread_locals.set :sonic_pi_spider_start_time, t
      __change_spider_bpm_time_and_beat!(:link, t, 0)
    end

    # A cue from outside the code: an OSC message, a MIDI or gamepad event,
    # news from Link. It comes from no thread, so it has no beat and
    # no tempo of its own. It carries the session's clock (:link), as a cue
    # from a thread at the default does, so `sync_bpm` on one puts the thread
    # on that clock. A fixed 60 made a loop syncing its tempo on a MIDI note
    # fall to 60, whatever the session's tempo.
    #
    # `happened` is when the event happened, where its message says: a MIDI
    # or gamepad event's does, so notes are as far apart as they were played
    # however late each is handled here.
    def __register_outside_cue(address, args, happened = nil)
      now = Time.now
      time = happened ? CueStamper.cue_time(happened, now, @system_state.sched_ahead_time) : now
      @register_cue_event_lambda.call(@system_cue_stamper.stamp(time), 0, @system_init_thread_id, 0, 0, :link, address, args, 0)
    end

    def __change_spider_bpm_time_and_beat_to_next_link_phase(phase, quantum, mode = :link)
      safety_t = 0.5
      tl = __spider_timeline_name(mode)
      beat, time = @link_api.link_get_next_beat_and_clock_time_at_phase(phase, quantum, safety_t, tl: tl)
      __system_thread_locals.set(:sonic_pi_spider_bpm, mode)
      __change_spider_time_and_beat!(time - __current_sched_ahead_time, beat)
    end

    # Shared body of the phase-sync verbs (link / midi_sync): switch the thread
    # to the clock timeline `mode`, anchor its beat at the next quantum
    # boundary (+ phase) and wait for it. The wait goes via link_sleep — a
    # tempo-change broadcast wakes it and the block re-derives the (fixed)
    # target beat's wall time from the live timeline, so the boundary tracks
    # tempo changes that land mid-wait. The 0.2s tail is absorbed by
    # sched-ahead, as with sleep.
    def __phase_sync_to_clock_timeline(mode, quantum, phase)
      __schedule_delayed_blocks_and_messages!

      __system_thread_locals.set_local(:sonic_pi_spider_time_state_cache, [])
      __system_thread_locals.set_local(:sonic_pi_local_last_sync, nil)

      __change_spider_bpm_time_and_beat_to_next_link_phase(phase, quantum, mode)

      while ((__get_spider_time.to_f - Time.now.to_f) - 0.2) > 0.2
        @link_api.link_sleep((__get_spider_time.to_f - Time.now.to_f) - 0.2) do
          __change_spider_beat_and_time_by_beat_delta!(0)
        end
      end
      __system_thread_locals.set(:sonic_pi_spider_slept, true)

      ## reset control deltas now that time has advanced
      __system_thread_locals.set_local :sonic_pi_local_control_deltas, {}
    end

    # Validate + normalise a bpm argument (shared by use_bpm / with_bpm / sync
    # restore). Returns :link, a positive Float, or [:midi, port|nil, quantum].
    def __resolve_bpm_arg(bpm, port = nil, quantum = nil)
      if quantum && bpm != :midi && !(bpm.is_a?(Array) && bpm[0] == :midi)
        raise ArgumentError, "quantum only applies to :midi bpm mode"
      end
      case bpm
      when :link
        raise ArgumentError, "use_bpm :link does not take a port" if port
        :link
      when :midi
        quantum ||= 4
        raise ArgumentError, "quantum must be a positive number, got: #{quantum.inspect}" unless quantum.is_a?(Numeric) && quantum > 0
        # Frozen so it can live in an (immutable-only) thread-local.
        if port.nil?
          [:midi, nil, quantum.to_f].freeze
        else
          raise ArgumentError, "MIDI clock port must be a non-empty String, got: #{port.inspect}" unless port.is_a?(String) && !port.empty?
          [:midi, port.dup.freeze, quantum.to_f].freeze
        end
      when Array
        # Already-normalised [:midi, port|nil, quantum] (e.g. restored by with_bpm/sync).
        unless (2..3).include?(bpm.length) && bpm[0] == :midi && (bpm[1].nil? || bpm[1].is_a?(String)) && (bpm[2].nil? || (bpm[2].is_a?(Numeric) && bpm[2] > 0))
          raise ArgumentError, "Invalid bpm mode: #{bpm.inspect}"
        end
        [:midi, (bpm[1] && bpm[1].dup.freeze), (quantum || bpm[2] || 4).to_f].freeze
      when Numeric
        raise ArgumentError, "bpm should be a positive value. You tried to use: #{bpm}" unless bpm > 0
        bpm.to_f
      else
        raise ArgumentError, "bpm should be a positive value, :link, :midi, or :midi with a port string. You tried to use: #{bpm.inspect}"
      end
    end

    def __change_spider_bpm_time_and_beat!(bpm, time, beat)

      # Switching bpm modes. A "clock" mode is :link or [:midi, port|nil] —
      # tempo+beat come from a SuperClock timeline. The other mode is a numeric
      # bpm. Cases:
      # 1. same clock timeline    -> keep the passed beat
      # 2. * -> a (different) clock timeline -> re-anchor beat from the timeline
      # 3. * -> numeric           -> use the passed beat

      if bpm == :link || (bpm.is_a?(Array) && bpm[0] == :midi)
        tl = __spider_timeline_name(bpm)
        if __in_clock_bpm_mode && __spider_timeline_name == tl
          # 1. same timeline
          __change_spider_time_and_beat!(time, beat)
        else
          # 2. entering / switching clock timeline — anchor beat to it
          __system_thread_locals.set(:sonic_pi_spider_bpm, bpm)
          sat = __current_sched_ahead_time
          clock_beat = @link_api.link_get_beat_at_clock_time(time + sat, tl: tl)
          if bpm.is_a?(Array)
            # midi timeline beats are the device's quarter notes, counted from
            # its last START (= bar 1 downbeat) — anchor on the next quantum
            # boundary so sleeps stay on the device's bar grid
            quantum = bpm[2] || 4.0
            target_beat = (clock_beat / quantum).ceil * quantum
            target_time = @link_api.link_get_clock_time_at_beat(target_beat, tl: tl)
            __change_spider_time_and_beat!(target_time - sat, target_beat)
          else
            __change_spider_time_and_beat!(time, clock_beat)
          end
        end
      else
        # 3. numeric bpm
        __system_thread_locals.set(:sonic_pi_spider_bpm, bpm.to_f)
        __change_spider_time_and_beat!(time, beat)
      end
    end


    def __get_link_beat_at_clock_time(clock_time)
      @link_api.link_get_beat_at_clock_time(clock_time)
    end

    def __change_spider_beat_and_time_by_beat_delta!(beat_delta)
      new_beat = __get_spider_beat + (beat_delta / __get_spider_time_density)

      if __in_clock_bpm_mode
        tl = __spider_timeline_name
        new_time = @link_api.link_get_clock_time_at_beat(new_beat, tl: tl)
        new_time -=  __current_sched_ahead_time
        mode = __system_thread_locals.get(:sonic_pi_spider_bpm)
        if mode.is_a?(Array)
          # an external START/SPP rebases the midi timeline's beat numbers
          # under running threads — when our beat's time veers way off the
          # expected schedule, rejoin on the new grid's next quantum boundary
          expected_time = __get_spider_time + (beat_delta * __get_spider_sleep_mul)
          if (new_time - expected_time).abs > (4 * __get_spider_sleep_mul)
            quantum = mode[2] || 4.0
            sat = __current_sched_ahead_time
            clock_beat = @link_api.link_get_beat_at_clock_time(Time.now.to_f + sat, tl: tl)
            new_beat = (clock_beat / quantum).ceil * quantum
            new_time = @link_api.link_get_clock_time_at_beat(new_beat, tl: tl) - sat
          end
        end
        __change_spider_time_and_beat!(new_time, new_beat)
      else
        sleep_mul = __get_spider_sleep_mul
        sleep_time = beat_delta * sleep_mul
        new_time   = __get_spider_time + sleep_time
        __change_spider_time_and_beat!(new_time, new_beat)
      end
    end

    def __get_beat_dur_in_ms(beats = 1)
      __get_spider_sleep_mul * 1000.0 * beats
    end

    def __get_spider_time
      __system_thread_locals.get(:sonic_pi_spider_time)
    end

    def __get_spider_time_density
      __thread_locals.get(:sonic_pi_spider_time_density, 1)
    end

    def __get_spider_schedule_time
      __get_spider_time + current_sched_ahead_time
    end

    def __get_spider_sleep_mul
      (60.0 / __get_spider_bpm)
    end

    def __get_spider_bpm
      # take into account density
      if __in_clock_bpm_mode
        @link_api.link_tempo(tl: __spider_timeline_name) * __get_spider_time_density
      else
        __system_thread_locals.get(:sonic_pi_spider_bpm) * __get_spider_time_density
      end
    end

    def __get_spider_bpm_mode
      if __in_clock_bpm_mode
        # :link or [:midi, port|nil]
        __system_thread_locals.get(:sonic_pi_spider_bpm)
      else
        __get_spider_bpm
      end
    end

    def __get_spider_beat
      __system_thread_locals.get :sonic_pi_spider_beat
    end

    def __get_spider_start_time
      __system_thread_locals.get :sonic_pi_spider_start_time
    end

    def __current_local_run_time
      (__get_spider_time - __get_spider_start_time).to_f.round(6)
    end

    def __with_preserved_spider_time_and_beat(&blk)
      time = __get_spider_time
      beat = __get_spider_beat
      begin
        blk.call
      ensure
        __change_spider_time_and_beat!(time, beat)
      end
    end
    ### End - Spider Time Management functions
    ###

    def __gui_heartbeat(id)
      t = Time.now.freeze
      @gui_heartbeats[id] = t
      @gui_last_heartbeat = t
    end

    def __extract_git_hash
      head_path = Paths.root_path + "/.git/HEAD"
      if File.exist? head_path
        ref = File.readlines(head_path).first
        ref_path = Paths.root_path + "/.git/" + ref[5..-1]
        ref_path = ref_path.strip
        if File.exist? ref_path
          return File.readlines(ref_path).first
        end
      end
    end

    def __update_gui_version_info_now
      __info "Checking for new version of Sonic Pi"
      v = __check_for_server_version_now
      if @version < v
        __print_version_outdated_info(v)
      else
        __info "Your version of Sonic Pi is the latest: #{@version}"
      end

      __msg_queue.push({:type => :version, :version => @version.to_s, :version_num =>  @version.to_i, :latest_version => v.to_s, :latest_version_num => v.to_i, :last_checked => __last_update_check})
    end

    def __current_version
      @version
    end

    def __last_update_check
      Time.at(@settings.get(:last_update_check_time).to_i)
    end

    def __check_for_server_version_now
      t, t2 = nil
      begin
        params = {:uuid => global_uuid,
                  :ruby_platform => RUBY_PLATFORM,
                  :ruby_version => RUBY_VERSION,
                  :ruby_patchlevel => RUBY_PATCHLEVEL,
                  :sonic_pi_version => @version.to_s}
        # Must be https — the site 301s http and Net::HTTP doesn't follow redirects
        ver_uri = URI.parse(url="https://sonic-pi.net/static/info/latest_version.txt")
        msg_uri = URI.parse(url="https://sonic-pi.net/static/info/message.txt")
        ver_uri.query = URI.encode_www_form( params )
        msg_uri.query = URI.encode_www_form( params )
        ver_prom = Promise.new
        msg_prom = Promise.new

        t = Thread.new do
          begin
            msg_prom.deliver!(Net::HTTP.get_response(msg_uri).body)
          rescue
            msg_prom.deliver! ""
          end
        end
        t2 = Thread.new do
          begin
            ver_prom.deliver!(Net::HTTP.get_response(ver_uri).body)
          rescue
            ver_prom.deliver! ""
          end
        end

        ver = ver_prom.get(5)
        v = Version.init_from_string(ver)
        msg = msg_prom.get(5)
        @settings.set(:last_update_check_time, Time.now.to_i)
        @settings.set(:last_seen_server_version, v.to_s)
        @settings.set(:message, msg)
        v
      rescue
        t.kill if t
        t2.kill if t2
        __local_cached_server_version
      end
    end

    def __server_version
      # Opt-in: no network activity unless the user has explicitly
      # enabled update checking (an absent key means disabled).
      return Version.new(0) if @settings.get(:no_update_checking, true)

      # Only check for updates at most once every 2 weeks
      last_update = @settings.get(:last_update_check_time).to_i
      if  (last_update > 0) &&
          (Time.at(last_update) < Time.now)
        two_weeks_in_seconds = 60 * 60 * 24 * 14
        ts_2_weeks_later = Time.at(last_update + two_weeks_in_seconds)
        return __local_cached_server_version if Time.now < ts_2_weeks_later
      end

      __check_for_server_version_now
    end

    def __local_cached_server_version
      begin
        return Version.init_from_string(@settings.get(:last_seen_server_version))
      rescue
        return Version.new(0)
      end
    end

    def __print_version_outdated_info(v=@server_version)
      __info "--- IMPORTANT NOTICE ---\n\n   Your version of Sonic Pi is outdated\n   The latest is #{v}\n   Please consider updating:\n\n   http://sonic-pi.net\n\n", 1
    end

    def __info(s, style=0)
      __msg_queue.push({:type => :info, :style => style, :val => s.to_s}) unless __system_thread_locals.get :sonic_pi_spider_silent
    end

    def __multi_message(m, thread_name="")
      __msg_queue.push({:type => :multi_message, :val => m, :jobid => __current_job_id, :jobinfo => __current_job_info, :runtime => __current_local_run_time.round(4), :thread_name => thread_name}) unless __system_thread_locals.get :sonic_pi_spider_silent
    end

    def __delayed(&block)
      raise "Can only use __delayed in a job thread" unless __current_job_id
      delayed_blocks = __system_thread_locals.get :sonic_pi_local_spider_delayed_blocks
      delayed_blocks << block
    end

    def __delayed_message(s)
      __enqueue_multi_message(0, s)
    end

    def __delayed_highlight_message(s)
      __enqueue_multi_message(4, s)
    end

    def __delayed_highlight2_message(s)
      __enqueue_multi_message(5, s)
    end

    def __delayed_highlight3_message(s)
      __enqueue_multi_message(6, s)
    end

    def __delayed_user_message(s)
      s = s.inspect unless s.is_a? String
      __enqueue_multi_message(1, s)
    end

    def __delayed_serious_warning(s)
      __enqueue_multi_message(3, s)
    end

    def __delayed_warning(s)
      __enqueue_multi_message(2, s)
    end

    # the thread's own (use_sched_ahead_time, with_sched_ahead_time), else the session's (EventHistory#sched_ahead_time)
    def __current_sched_ahead_time
      __system_thread_locals.get(:sonic_pi_spider_sched_ahead_time) || @system_state.sched_ahead_time_at(__get_spider_time)
    end

    # Editor line flash (pulse the source line of a sound as it plays). Queued
    # like a delayed message so it flushes in sync with the audio it accompanies.
    def __delayed_flash(workspace, line)
      return if __system_thread_locals.get(:sonic_pi_spider_silent)
      return unless workspace && line && line > 0
      flashes = __system_thread_locals.get(:sonic_pi_local_spider_delayed_flashes, [])
      flashes << {:type => :flash, :jobid => __current_job_id, :workspace => workspace, :line => line}
      __system_thread_locals.set_local(:sonic_pi_local_spider_delayed_flashes, flashes)
    end

    # The user's source location responsible for the current call: the nearest
    # frame in the code running (the eval filename is the workspace), so it
    # lands on the actual user line whatever the call depth. The code is the
    # run's, or in a live loop that of the run that last defined it, which
    # may be another buffer's or card's (live_loop). [workspace, line] or nil.
    def __caller_workspace_line
      ws = __system_thread_locals.get(:sonic_pi_spider_code_workspace) || (__current_job_info && __current_job_info[:workspace])
      return nil unless ws
      frame = caller_locations(2, 50)&.find { |l| l.path == ws }
      frame ? [ws, frame.lineno] : nil
    end

    # Flash the user's source line responsible for the current trigger.
    def __delayed_flash_from_caller
      ws, line = __caller_workspace_line
      __delayed_flash(ws, line) if ws
    end

    # The line of a block's closing `end`, read from the compiled iseq's code
    # location - works for eval'd workspace code where no source file exists
    # on disk. Memoised as with_fx inside a loop asks for the same block every
    # cycle. nil for single-line blocks or when unavailable.
    def __block_end_line(block)
      loc = block.source_location
      return nil unless loc
      key = [__current_job_id, loc[0], loc[1]]
      @block_end_lines_mutex.synchronize do
        @block_end_lines.clear if @block_end_lines.size > 512
        return @block_end_lines[key] if @block_end_lines.key?(key)
        @block_end_lines[key] = begin
                                  iseq = RubyVM::InstructionSequence.of(block)
                                  misc = iseq && iseq.to_a.find { |e| e.is_a?(Hash) && e[:code_location] }
                                  end_line = misc && misc[:code_location][2]
                                  end_line && end_line > loc[1] ? end_line : nil
                                rescue StandardError
                                  nil
                                end
      end
    end

    # Flash a block-form call (with_fx etc.): the header line and its
    # matching end line.
    def __delayed_flash_block_from_caller(block)
      ws, line = __caller_workspace_line
      return unless ws
      __delayed_flash(ws, line)
      end_line = __block_end_line(block)
      __delayed_flash(ws, end_line) if end_line
    end

    # Scope-tap slots for live_loop mini scopes. Slots 0 the master mix, 1
    # the Examples jukebox and 2-9 the Quickstart cards (one per visible
    # card), so loops share 10-31 (the engine's desktop profile has 32). A
    # loop keeps its slot for its lifetime, across re-runs; release it when
    # its thread dies. Returns nil when all slots are taken.
    def __live_loop_scope_slot(ll_name)
      @live_loop_scope_slots_mutex.synchronize do
        slot = @live_loop_scope_slots[ll_name]
        return slot if slot
        used = @live_loop_scope_slots.values
        slot = (10..31).find { |s| !used.include?(s) }
        @live_loop_scope_slots[ll_name] = slot if slot
        slot
      end
    end

    def __live_loop_scope_slot_release(ll_name)
      @live_loop_scope_slots_mutex.synchronize { @live_loop_scope_slots.delete(ll_name) }
    end

    def __schedule_delayed_blocks_and_messages!
      delayed_messages = __system_thread_locals.get(:sonic_pi_local_spider_delayed_messages, [])
      delayed_flashes = __system_thread_locals.get(:sonic_pi_local_spider_delayed_flashes, [])
      __system_thread_locals.set_local(:sonic_pi_local_spider_delayed_messages, [])
      __system_thread_locals.set_local(:sonic_pi_local_spider_delayed_flashes, [])
      __system_thread_locals.set_local(:sonic_pi_local_spider_delayed_blocks, [])

      send_messages = delayed_messages && (!delayed_messages.empty?) && (!__system_thread_locals.get(:sonic_pi_spider_silent))
      # Repeated triggers of the same line within one flush collapse to a
      # single flash (the GUI pulse coalesces them anyway).
      delayed_flashes = delayed_flashes ? delayed_flashes.uniq : []
      send_flashes = !delayed_flashes.empty?

      if send_messages || send_flashes
        last_vt = __get_spider_time
        sched_ahead_sync_t = last_vt + __current_sched_ahead_time
        sleep_time = sched_ahead_sync_t.to_f - Time.now.to_f

        msg = nil
        if send_messages
          msg = {:type => :multi_message,
            :val => delayed_messages,
            :jobid => __current_job_id,
            :jobinfo => __current_job_info,
            :runtime => __current_local_run_time.round(4),
            :thread_name => __current_thread_name}
        end

        Thread.new do
          Kernel.sleep(sleep_time) if sleep_time > 0
          # We're now in sync with the sched_ahead time
          __msg_queue.push(msg) if msg
          delayed_flashes.each { |f| __msg_queue.push(f) } if send_flashes
        end
      end
    end

    def __enqueue_multi_message(m_type, m)
      raise "Can only use __enqueue_multi_message in a job thread" unless __current_job_id
      delayed_messages = __system_thread_locals.get :sonic_pi_local_spider_delayed_messages
      delayed_messages << [m_type, m]
    end

    def __extract_linenum_of_error(e)
      trace = e.backtrace
      return -1 unless trace

      l = trace.find {|line| line.include?("__spider_eval")}
      unless l
        return -1
      else
        m = l.match(/.*:([0-9]+):/)
        if m
          return m[1].to_i
        else
          return -1
        end
      end
    end

    def __error(e, m=nil)
      linenum = __extract_linenum_of_error(e)
      if e.respond_to?(:detailed_message)
        err_msg = e.detailed_message(highlight: false)
      else
        err_msg = e.message
      end

      info = __current_job_info
      err_msg.gsub!(/for Runtime:[A-Za-z0-9:]+ /, '')
      w = info[:workspace]
      if linenum != -1
        # TODO: Remove this hack when we have projects
        w = normalise_buffer_name(w)
        location = "buffer #{w}, line #{linenum}"
        # TODO: end of hack
      else
        location = "buffer #{w}"
      end
      friendly = __friendly_error(e)
      # A named thread's identity survives into the location line; the bare
      # "Thread death!" tag is runtime noise and doesn't reach the user.
      thread_name = (m && m[/\+--> (.+)/, 1])
      location += " - thread #{thread_name}" if thread_name
      if friendly
        # Lead with a prominent "Runtime Error" label + the friendly message; a
        # demoted caption (exact Ruby error) follows. When the headline IS the
        # exception's own message (domain errors from lang fns), the caption
        # carries nothing new - drop it entirely (a bare class name under the
        # code is noise; the card's title already says Runtime Error).
        head = friendly.sub(/\n(Example|Docs): .*/m, '').strip
        caption = (head == e.message.to_s.strip) ? "" : __clean_error_message(e)
        res = "Runtime Error " + friendly + "\n\n" + location + "\n" + caption
      else
        res = "Runtime Error \n\n" + location + "\n" + err_msg.to_s.strip
      end
      span = __error_token_span(e, info)
      error_line = linenum != -1 ? (info[:code].lines.to_a[linenum - info[:first_line_num]] || "") : ""
      # "given 0" arity errors: point the card's marker at the gap AFTER the
      # call, where the missing argument belongs, not at the fn name — but
      # only when there IS a gap. With trailing code (`use_synth + 3` parses
      # as zero-arg use_synth plus 3) the marker stays on the call itself.
      # (The editor clamps spans to the line and falls back to underlining
      # the name, so this only moves the card's chevron.)
      if span && e.is_a?(ArgumentError) &&
         e.message =~ /wrong number of arguments \(given 0/
        rest = error_line[span[1]..].to_s.strip
        span = [span[1], span[1] + 4] if rest.empty? || rest.start_with?("#")
      end
      __msg_queue.push({type: :error, val: res, backtrace: e.backtrace, jobid: __current_job_id, jobinfo: __current_job_info, linenum: linenum, first_col: (span ? span[0] : -1), last_col: (span ? span[1] : -1), error_line: error_line})
    end

    # The byte-column span of the offending expression's name on the error line,
    # via Ruby's error_highlight. It normally can't spot eval'd code (no source
    # file), so re-parse our own source with Prism and match the backtrace node
    # id ourselves. Returns [first_col, last_col] for a single-line span, else nil.
    def __error_token_span(e, info)
      require 'prism'
      require 'error_highlight'
      code = info && info[:code]
      return nil unless code
      locs = e.backtrace_locations
      return nil unless locs && locs.first
      # The frame to spot is the user's call in the workspace — for errors
      # raised INSIDE a lang fn (e.g. arity errors) the first frame is the
      # raise site in lib/, whose node id can't match the workspace parse.
      loc = locs.find { |l| l.path == info[:workspace] } || locs.first
      nid = RubyVM::AbstractSyntaxTree.node_id_for_backtrace_location(loc)
      return nil unless nid
      node = Prism.parse(code).value.breadth_first_search { |n| n.node_id == nid }
      return nil unless node
      name = e.respond_to?(:name) ? e.name : nil
      spot = ErrorHighlight.spot(node, point_type: :name, name: name)
      return nil unless spot && spot[:first_lineno] == spot[:last_lineno]
      [spot[:first_column], spot[:last_column]]
    rescue Exception
      nil
    end

    # A plain-language headline for common error types (nil to fall back to the
    # raw message). Keeps the offending identifier and any "did you mean"
    # suggestion; the exact Ruby error is shown separately for accuracy.
    def __friendly_error(e)
      name = (e.name.to_s if e.respond_to?(:name) && e.name)
      suggestion = nil
      if e.respond_to?(:corrections) && e.corrections && !e.corrections.empty?
        suggestion = e.corrections.first.to_s
      end
      fn = __errored_lang_fn(e)
      headline =
        case e
        when NoMethodError     then name && "Sonic Pi doesn't know a function called `#{name}`"
        when NameError         then name && "Sonic Pi doesn't know `#{name}`"
        when ZeroDivisionError then "You divided by zero"
        when ArgumentError     then __arity_headline(e) || __domain_headline(e, fn) || "A function was given the wrong arguments"
        when TypeError         then "A value wasn't the kind this expected"
        when StandardError     then __domain_headline(e, fn)
        else nil
        end
      return nil unless headline
      headline += ". Did you mean `#{suggestion}`?" if suggestion
      # Structured trailer lines the GUI renders as their own affordances
      # (single \n each: \n\n would split the header from its location/reason
      # — see the GUI's splitErrorText). "Example: `...`" becomes the usage
      # callout; "Docs: fn" becomes a link to the fn's help page. A typo'd fn
      # name (NoMethodError) links the docs of the suggested correction.
      docs_fn = (fn if __fn_docs(fn))
      docs_fn ||= (suggestion.to_sym if suggestion && __fn_docs(suggestion.to_sym))
      if fn && __fn_docs(fn)
        hint = __usage_hint(fn)
        headline += "\n#{hint}" if hint
      end
      headline += "\nDocs: #{docs_fn}" if docs_fn
      headline
    rescue Exception
      nil
    end

    # A domain error raised by a documented lang fn already speaks user prose
    # ("use_synth does not accept opts such as ..."): its message IS the
    # headline. nil for undocumented origins or messages too long/structured
    # to be a headline.
    def __domain_headline(e, fn)
      return nil unless fn && __fn_docs(fn)
      msg = e.message.to_s.strip
      return nil if msg.empty? || msg.length > 220 || msg.lines.size > 3
      msg
    end

    # The doc entry for a lang fn, or nil.
    def __fn_docs(fn)
      return nil unless fn
      return nil unless defined?(SonicPi::Lang::Sound) && SonicPi::Lang::Sound.respond_to?(:docs)
      SonicPi::Lang::Sound.docs[fn]
    end

    # For a genuine arity error on a documented fn, be precise: name the fn,
    # its documented parameters with their kinds, and what it actually got:
    #   "`rrand` was given 0 arguments but takes: `min` (number), `max` (number)"
    # "takes:" rather than a hard count, as trailing documented args can be
    # optional. Domain ArgumentErrors (e.g. "bpm should be positive") keep the
    # generic headline — their own message is the precise one.
    def __arity_headline(e)
      return nil unless e.message =~ /wrong number of arguments/
      fn = __errored_lang_fn(e)
      info = __fn_docs(fn)
      return nil unless info
      args = info[:args]
      return nil unless args && !args.empty?
      fmt = lambda do |a|
        kind = a[1] ? " (#{a[1].to_s.tr('_', ' ')})" : ""
        "`#{a[0]}`#{kind}"
      end
      given = e.message[/given (\d+)/, 1]
      if given && given.to_i < args.size
        # Under-supplied: name what's absent, not the whole signature.
        "`#{fn}` is missing #{args[given.to_i..].map(&fmt).join(", ")}"
      elsif given
        "`#{fn}` was given #{given} argument#{given == '1' ? '' : 's'} but takes: #{args.map(&fmt).join(", ")}"
      else
        "`#{fn}` takes: #{args.map(&fmt).join(", ")}"
      end
    rescue Exception
      nil
    end

    # The documented lang fn the user actually called: the lang frame closest
    # to the workspace frame in the backtrace (the raise site itself may be an
    # internal helper several frames deeper).
    def __errored_lang_fn(e)
      bt = e.backtrace
      return nil unless bt
      fn = nil
      bt.each do |frame|
        break if frame.start_with?("workspace_") || frame.include?("in 'Kernel#eval'")
        m = frame[/lib\/sonicpi\/lang\/[^:]+:\d+:in [`'](?:[\w:]+#)?([a-z_][a-zA-Z0-9_?!]*)'/, 1]
        fn = m if m
      end
      fn && fn.to_sym
    end

    # An "Example: `...`" usage illustration from the fn's doc entry — its
    # canonical usage_example, falling back to the documented signature.
    # Deliberately NOT "Try:": the example shows how the fn is used in
    # general, not a specific correction of the user's values. Backticked so
    # the GUI's error card renders the code span in accent.
    def __usage_hint(fn)
      return nil unless fn
      return nil unless defined?(SonicPi::Lang::Sound) && SonicPi::Lang::Sound.respond_to?(:docs)
      info = SonicPi::Lang::Sound.docs[fn]
      return nil unless info
      example = info[:usage_example]
      unless example
        args = info[:args]
        example = "#{fn} #{args.map { |a| a[0] }.join(", ")}" if args && !args.empty?
      end
      example ? "Example: `#{example}`" : nil
    rescue Exception
      nil
    end

    # The exact Ruby error, with the internal receiver noise stripped.
    def __clean_error_message(e)
      msg = e.message.to_s.dup
      msg.sub!(/ for (an instance of \S+|main|Runtime:\S+)\z/, '')
      "#{e.class}: #{msg}"
    rescue Exception
      "#{e.class}: #{e.message}"
    end


    def __syntax_error(e, m=nil)
      info = __current_job_info
      # Prism (Ruby 3.4+) gives a precise message + byte-column span. On older
      # Rubies require/parse fails and we fall back to the exception text.
      linenum = -1
      col_start = -1
      col_end = -1
      err_msg = nil
      begin
        require 'prism'
        perrs = Prism.parse(info[:code]).errors
        unless perrs.nil? || perrs.empty?
          # Prefer a specific error over Prism's generic "assuming ... closing".
          perr = perrs.reject { |er| er.message =~ /assuming it is closing/ }.first || perrs.first
          loc = perr.location
          linenum = loc.start_line + info[:first_line_num] - 1
          col_start = loc.start_column
          col_end = loc.end_column
          # Prism recovers and parses on, so its diagnostics can claim the
          # problem was skipped ("unexpected ',', ignoring it"). We only
          # borrow the message - the run itself failed - so drop the
          # recovery clause.
          err_msg = perr.message.sub(/, ignoring it\z/, "")
        end
      rescue Exception
      end
      if err_msg.nil?
        _, ln, err_msg = *e.message.match(/\A.*:([0-9]+): (.*)/)
        linenum = ln.to_i if ln
      end
      # A dangling opt label (e.g. `cutoff:` ending a line) makes the parser
      # swallow the next statement as its value, so the reported error lands on
      # a later, innocent line. If the nearest code line above the report ends
      # with a bare label, that's the real culprit - point there instead.
      if linenum != -1 && err_msg =~ /unexpected/
        lines_arr = info[:code].lines.to_a
        # The fallback path takes linenum from the exception message, which can
        # exceed the buffer's line count - clamp or lines_arr[idx] is nil.
        idx = [linenum - info[:first_line_num] - 1, lines_arr.length - 1].min
        idx -= 1 while idx >= 0 && lines_arr[idx] =~ /\A\s*(#|\z)/
        if idx >= 0 && (m = lines_arr[idx].match(/(?<![:\w])([a-z_][A-Za-z0-9_]*):\s*\z/))
          linenum = idx + info[:first_line_num]
          col_start = lines_arr[idx][0, m.begin(1)].bytesize
          col_end = col_start + m[1].bytesize + 1
          # Keep the parser's own message so a misfire still shows the real error.
          err_msg = "`#{m[1]}:` is missing its value (#{err_msg})"
        end
      end
      error_line = info[:code].lines.to_a[linenum - info[:first_line_num]] ||  ""
      w = info[:workspace]
      if linenum != -1
        # TODO: Remove this hack when we have projects
        w = normalise_buffer_name(w)
        location = "buffer #{w}, line #{linenum}"
        # TODO: end of hack
      else
        location = "buffer #{w}"
      end
      res = "Syntax Error Sonic Pi couldn't read your code\n\n" + location + "\nSyntaxError: #{err_msg}"
      __msg_queue.push({type: :syntax_error, val: res, backtrace: e.backtrace, jobid: __current_job_id, jobinfo: __current_job_info, error_line: error_line, linenum: linenum, first_col: col_start, last_col: col_end})
    end

    def __current_thread_name
      __system_thread_locals.get(:sonic_pi_local_spider_users_thread_name) || ""
    end

    def __current_job_id
      __system_thread_locals.get :sonic_pi_spider_job_id
    end

    def __current_job_info
      __system_thread_locals.get(:sonic_pi_spider_job_info) || {}
    end

    def __stop_start_cue_server!(stop)
      @osc_api.start_stop_cue_server!(stop)
    end

    def __cue_server_internal!(internal)
      @osc_api.cue_server_internal!(internal)
    end

    def __stop_job(j)
      __info "Stopping run #{j}"
      # Only allow a job to be stopped once
      @@stop_job_mutex.synchronize do
        if @user_jobs.running?(j)
          job_subthreads_kill(j)
          @life_hooks.killed(j)
          @user_jobs.kill_job j
          __msg_queue.push({type: :job, jobid: j, action: :killed})
        end
      end
    end

    # midi_all_notes_off is true only for /stop-all-jobs with the GUI's "Send All
    # Notes Off on Stop" setting on (spider-server.rb). Internal stops (an engine
    # error, a cold swap, exit) leave it false.
    def __stop_jobs(midi_all_notes_off = false)
      __info "Stopping all runs..."
      @user_jobs.each_id do |id|
        __stop_job id
      end
      # Link Audio streams self-teardown: each link_audio synth's /n_end
      # fires on_destroyed which drops its SuperSonic subscription. Cold
      # swap is the exception (nuke_scsynth_state! fires no callbacks).

      # Flush pending scheduled OSC (handled by SuperSonic's scheduler)
      __osc_flush!

      # Flush pending MIDI (handled by SuperSonic's MIDI subsystem)
      __midi_flush!(midi_all_notes_off)

      # The flush above took the tracks' note-offs with it: silence every
      # hosted instrument, or a note struck just before Stop rings on.
      __track_flush!

      # Force a GC collection now everything has stopped
      GC.start
      GC.compact if RUBY_VERSION >= "2.7.0"
    end

    # Time All Notes Off at now + sched_ahead_time, as every MIDI message is
    # timed. Notes sent just before Stop have timestamps up to sched_ahead_time
    # ahead, and an All Notes Off timed for now would reach the device first.
    def __midi_flush!(all_notes_off = false)
      @midi_api.midi_flush!(all_notes_off ? Time.now.to_f + @system_state.sched_ahead_time : nil)
    end

    def __track_flush!
      return unless Plugins.available?
      @mod_sound_studio.server.track_all_notes_off(nil) if @mod_sound_studio
    end

    def __midi_system_start(silent=false)
      __info "Enabling incoming MIDI cues..." unless silent
      __schedule_delayed_blocks_and_messages!
      @midi_api.midi_system_start!
    end

    def __midi_system_stop(silent=false)
      __info "Stopping incoming MIDI cues..." unless silent
      __schedule_delayed_blocks_and_messages!
      @midi_api.midi_system_stop!
    end

    # MIDI hotplug detection is native, so this is just a manual
    # re-enumeration request for the /midi-reset API endpoint.
    def __midi_system_reset(silent=false)
      __info "Refreshing MIDI devices..." unless silent
      @midi_api.midi_refresh_devices!
    end

    def __midi_port_enable(direction, port, enabled)
      __info "#{enabled ? "Enabling" : "Ignoring"} MIDI #{direction}put: #{port}"
      @midi_api.midi_port_enable!(direction, port, enabled)
    end

    def __gamepad_device_enable(pad, enabled)
      __info "#{enabled ? "Enabling" : "Ignoring"} game controller: #{pad}"
      @gamepad_api.gamepad_device_enable!(pad, enabled)
    end

    def __gamepad_system_start(silent=false)
      __info "Enabling incoming gamepad cues..." unless silent
      __schedule_delayed_blocks_and_messages!
      @gamepad_api.gamepad_system_start!
    end

    def __gamepad_system_stop(silent=false)
      __info "Stopping incoming gamepad cues..." unless silent
      __schedule_delayed_blocks_and_messages!
      @gamepad_api.gamepad_system_stop!
    end

    def __set_global_timewarp!(time)
      __info "Setting global timewarp to #{time}"
      __schedule_delayed_blocks_and_messages!
      set_mixer_global_timewarp!(time)
      @osc_api.set_global_timewarp!(time)
      @midi_api.set_global_timewarp!(time)
    end

    def __update_midi_ins(ins)

    end

    def __update_midi_outs(outs)
    end

    def __osc_flush!
      @osc_api.osc_flush!
    end

    def __stop_other_jobs
      __info "Stopping all runs other than #{__current_job_id}..."
      @user_jobs.each_id do |id|
        __stop_job id unless id == __current_job_id
      end
    end

    def __load_buffer(id)
      id = id.to_s
      raise "Aborting load: file name is blank" if  id.empty?
      path = File.expand_path("#{Paths.project_path}/#{id}.spi")
      s = ""
      if File.exist? path
        s = IO.read(path)
      end
      __replace_buffer(id, s)
    end

    def __replace_buffer(id, content)
      id = id.to_s
      content = content.to_s
      __msg_queue.push({type: "replace-buffer", buffer_id: id, val: content, line: 0, index: 0, first_line: 0})
    end

    def __replace_buffer_idx(idx, content)
      idx = idx.to_i
      content = content.to_s
      __msg_queue.push({type: "replace-buffer-idx", buffer_idx: idx, val: content, line: 0, index: 0, first_line: 0})
    end

    # def __run_buffer_idx(idx)
    #   idx = idx.to_i
    #   __msg_queue.push({type: "run-buffer-idx", buffer_idx: idx})
    # end

    def __add_completion(k, text, point_line_offset=0, point=0)
      @snippets[k] = [text, point_line_offset, point]
    end

    def __snippet_completion?(text)
      text = text.rstrip
      @snippets.each do |k, v|
        if text.end_with?(k) && ((text.length == k.length)  || (text[((k.length * -1) - 1)] == " "))
          return [k, v]
        end
      end
      return nil
    end


    def __buffer_indent_lines(workspace_id, buf, start_line, finish_line, point_line, point_index)
      __buffer_complete_snippet_or_indent_lines(workspace_id, buf, start_line, finish_line, point_line, point_index, false)
    end

    def __complete_snippet_or_indent_lines(buf, start_line, finish_line, point_line, point_index, complete_snippet=true)
      orig_finish_line = finish_line
      snippet_completion = false
      buf = buf + "\n"
      buf_lines = buf.lines.to_a
      if (start_line == finish_line)
        completion_line = buf_lines[start_line].to_s.rstrip

        c = complete_snippet && __snippet_completion?(completion_line[0...point_index])
        if c
          snippet_completion = true
          completion_key, val = *c
          completion_text, point_line_offset, orig_new_point_index = *val
          new_point_index = orig_new_point_index
          orig_completion_lines = completion_text.lines.to_a
          completion_line_pre = completion_line[0...(point_index - completion_key.length)]
          completion_line_post = completion_line[point_index..-1]
          completion_text = completion_line_pre + completion_text + completion_line_post + (completion_line_post.empty? ? "" : "\n")
          completion_lines = completion_text.lines.to_a
          point_line = point_line + point_line_offset

          buf_lines = buf_lines[0...start_line] + completion_lines + buf_lines[(start_line + 1)..-1]
          new_point_line_content = buf_lines[point_line].to_s
          new_point_line_content_len = new_point_line_content.length

          if point_line_offset == 0
            if new_point_index < 0
              new_point_index = [0, completion_line_pre.length + orig_completion_lines[0].length + new_point_index + 1].max
            else
              new_point_index += completion_line_pre.length
            end
          else
            if new_point_index < 0
              new_point_index = [0, (new_point_line_content_len + new_point_index)].max
            else

              new_point_index = [new_point_index, buf_lines[point_line].to_s.length].min

            end
          end

          point_index = new_point_index
          finish_line = start_line + completion_lines.size - 1
        end
      end

      if (start_line <= point_line) && (point_line <= finish_line)
        manipulate_point = true
        # Calculate amount of whitespace at start of original line
        orig_point_line = buf_lines[point_line]
        orig_point_line_ws_len = orig_point_line[/\A */].size
        dummy_lines = false
        dummy_point_line = false

        (start_line..finish_line).each do |line_idx|
          b = buf_lines[line_idx]
          if b.match(/\A\s*\Z/)
            #line is just whitespace, put in a dummy line so it gets autoindented
            buf_lines[line_idx] = "#___sonic_pi_dummy_line___\n"
            dummy_lines = true
            dummy_point_line = true if point_line == line_idx
          end
        end
      else
        manipulate_point = false
      end

      # Beautify buffer

      beautiful = beautify_ruby_source(buf_lines.join)

      # calculate amount of whitespace at start of beautified line
      beautiful_lines = beautiful.lines.to_a
      if manipulate_point
        if dummy_point_line
          # remove dummy line and extract leading whitespace
          indented_dummy = beautiful_lines[point_line]
          indented_dummy_whitespace = indented_dummy.match(/\A(\s*)/)[1]
          beautiful_lines[point_line] = indented_dummy_whitespace + "\n"
          point_index = indented_dummy_whitespace.size
        else
          new_point_line = beautiful_lines[point_line]
          new_point_line_ws_len = new_point_line[/\A */].size

          # shift index based on how much the line was indented so the
          # cursor stays in the same place relative to the original line
          # whilst ensuring it stays within line bounds
          point_index = point_index + (new_point_line_ws_len - orig_point_line_ws_len)
          point_index = new_point_line.size - 1 if point_index > new_point_line.size
          point_index = orig_point_line_ws_len if point_index < orig_point_line_ws_len
        end

        if dummy_lines
          # remove other dummy lines
          (start_line..finish_line).each do |line_idx|
            line = beautiful_lines[line_idx]
            m = line.match(/\A(\s*)#___sonic_pi_dummy_line___/)
            beautiful_lines[line_idx] = m[1] + "\n" if m
          end
        end
      end
      indented_lines = beautiful_lines[start_line..finish_line].join
      finish_line = orig_finish_line if snippet_completion

      return {val: indented_lines, start_line: start_line, finish_line: finish_line, point_line: point_line, point_index: point_index}
    end

    def __buffer_complete_snippet_or_indent_lines(workspace_id, buf, start_line, finish_line, point_line, point_index, complete_snippet=true)
      id = workspace_id.to_s
      res = __complete_snippet_or_indent_lines(buf, start_line, finish_line, point_line, point_index, true)
      __msg_queue.push(res.merge({type: "replace-lines", buffer_id: id}))
    end

    def __buffer_newline_and_indent(workspace_id, buf, point_line, point_index, first_line)
        id = workspace_id.to_s
      lines =  buf.lines.to_a
      if lines == []
        lines = ["\n"]
      else
        if lines[point_line]
          lines[point_line].insert(point_index , "\n")
        else
          lines[point_line] = "\n"
        end
      end

      buf = lines.join

      __buffer_beautify(id, buf, point_line + 1, 0, first_line)
    end


    def __toggle_comment(workspace_id, buf, start_line, finish_line, point_line, point_index)
      id = workspace_id.to_s
      buf_lines = buf.lines.to_a
      # Check to see if we need to comment or uncomment:
      # If all lines in selection start with a # (after whitespace)
      # or are whitespace we need to uncomment.
      # Otherwise comment
      lines = buf_lines[start_line..finish_line]

      if(lines.all?{|el| el.match(/^\s*#.*?/) || el.match(/^\s*$/)})
        # need to uncomment ##| style comments
        lines = lines.map do |l|
          m = l.match(/^(\s*)(#(#\|)?\s?)(.*)/)
          if m
            m[1] + m[4] + "\n"
          else
            l
          end
        end
      else
        # need to comment
        # find shortest amount of whitespace at beginning of line
        ws = Float::INFINITY
        lines.each do |l|
          m = l.match(/^(\s*).*/)
          ws = m[1].size if m && m[1].size < ws unless l.match(/^(\s*)$/)
        end

        lines.each do |l|
          l[ws] = "##| #{l[ws]}" unless l.match(/^(\s*)$/)
        end
      end

      __msg_queue.push({type: "replace-lines", buffer_id: id, val: lines.join, start_line: start_line, finish_line: finish_line, point_line: point_line, point_index: point_index})
    end

    def __buffer_beautify(id, buf, line, index, first_line)
      id = id.to_s
      buf = buf + "\n"
      buf_lines = buf.lines.to_a
      buf = buf_lines.inspect
      buf_lines = buf_lines.map! do |l|
        if l.match(/^\s*$/)
          "_____sonic_pi_tmp_insert_____\n"
        else
          l
        end
      end
      buf = buf_lines.join
      ## ensure point isn't beyond buffer
      max_buf_idx = buf_lines.size - 1
      line  = max_buf_idx if line > max_buf_idx


      # Calculate amount of whitespace at start of original line
      prev_line = buf_lines[line]
      prev_ws_len = prev_line[/\A */].size

      # Beautify buffer

      beautiful = beautify_ruby_source(buf)

      # calculate amount of whitespace at start of beautified line
      beautiful_lines = beautiful.lines.to_a
      beautiful_len = beautiful_lines.size
      beautiful_lines.map! {|l| l.slice! "_____sonic_pi_tmp_insert_____" ; l}

      post_line = beautiful_lines[line]
      post_ws_len = post_line[/\A */].size
      beautiful = beautiful_lines.join

      # shift index based on how much the line was indented so the
      # cursor stays in the same place relative to the original line
      # whilst ensuring it stays within line bounds
      index = index + (post_ws_len - prev_ws_len)
      index = post_line.size - 1 if index > post_line.size

      # adjust line number based on how many lines were removed as a
      # result of the whitespace stripping
      post_lstrip_len = beautiful.lines.to_a.size
      line = line - (beautiful_len - post_lstrip_len)
      line = 0 if line < 0
      beautiful.chomp!
      __msg_queue.push({type: "replace-buffer", buffer_id: id, val: beautiful, line: line, index: index, first_line: first_line})
    end

    def __save_buffer(id, content)
      @save_queue << [id, content]
    end

    def __disable_update_checker
      @settings.set(:no_update_checking, true)
    end

    def __enable_update_checker
      @settings.set(:no_update_checking, false)
    end

    def __set_default_system_thread_locals!
      # Give new thread a new subthread mutex
      __system_thread_locals.set_local :sonic_pi_local_spider_subthread_mutex, Mutex.new
      __system_thread_locals.set_local :sonic_pi_local_spider_subthread_empty, Promise.new

      # Give new thread a new no_kill mutex This reduces contention
      # over the alternative of a global no_kill mutex.  Killing a Run
      # then essentially turns into waiting for each no_kill mutext for
      # every sub-in_thread before killing them.
      __system_thread_locals.set_local :sonic_pi_local_spider_no_kill_mutex, Monitor.new

      # Reset subthreads thread local to the empty set. This shouldn't
      # be inherited from the parent thread.
      __system_thread_locals.set_local :sonic_pi_local_spider_subthreads, Set.new
      __system_thread_locals.set_local :sonic_pi_local_spider_delayed_blocks, []
      __system_thread_locals.set_local :sonic_pi_local_spider_delayed_messages, []
      __system_thread_locals.set_local :sonic_pi_local_control_deltas, {}
      __system_thread_locals.set_local(:sonic_pi_spider_num_threads_spawned, 0)
      __system_thread_locals.set_local(:sonic_pi_spider_thread_delta, 0)

    end
    def __set_default_user_thread_locals!

      __thread_locals.set :sonic_pi_spider_arg_bpm_scaling, true
      __thread_locals.set :sonic_pi_spider_new_thread_random_gen_idx, 0
      __system_thread_locals.set(:sonic_pi_spider_thread_priority, 0)
    end

    def __spider_eval(code, info={})
      now = Time.now.freeze
      # skip __nosave lines for error reporting
      firstline = 1
      firstline -= code.lines.to_a.take_while{|l| l.include? "#__nosave__"}.count
      start_t_prom = Promise.new
      info[:workspace] = 'eval' unless info[:workspace]
      info[:workspace].freeze
      info[:code] = code.clone
      info[:code].freeze
      info[:first_line_num] = firstline
      info.freeze

      silent = info.fetch(:silent, false)

      job_in_thread = nil
      id = @job_counter.next

      job = Thread.new do
        Thread.current.priority = 20
        begin
          num_running_jobs = register_job!(id, Thread.current)
          __system_thread_locals.set_local :sonic_pi_local_thread_group, "job-#{id}"
          __system_thread_locals.set_local :sonic_pi_spider_thread_id_path, ThreadId.new(id)
          __system_thread_locals.set_local :sonic_pi_spider_num_threads_spawned, 0
          __system_thread_locals.set :sonic_pi_spider_job_id, id
          __system_thread_locals.set :sonic_pi_spider_silent, silent
          __system_thread_locals.set :sonic_pi_spider_job_info, info

          __set_default_system_thread_locals!
          __set_default_user_thread_locals!
          __msg_queue.push({type: :job, jobid: id, action: :start, jobinfo: info})
          @life_hooks.init(id, {:thread => Thread.current})

          ## fix this for link
          __init_spider_time_and_beat!
          if num_running_jobs == 1 && !silent
            # Force a GC collection before we start making music!
            GC.start
          end
          __info "Starting run #{id}" unless silent
          code = PreParser.preparse(code, SonicPi::Lang::Core.vec_fns)

          job_in_thread = __in_thread seed: 0 do
            eval(code, nil, info[:workspace], firstline)
          end

          start_t_prom.deliver! now
          __schedule_delayed_blocks_and_messages!
        rescue Stop => e
          __no_kill_block do
            __info("Stopping Run #{id}") unless silent
          end
        rescue SyntaxError => e
          __no_kill_block do
            __syntax_error(e)
          end
        rescue Exception => e
          __schedule_delayed_blocks_and_messages!
          __no_kill_block do
            __info("Aborted Run #{id}")
            __error(e)
            __msg_queue.push({type: :job, jobid: id, action: :completed, jobinfo: info})
          end
        end
      end

      @user_jobs.add_job(id, job, info)

      Thread.new do
        Thread.current.priority = -10
        __system_thread_locals.set_local(:sonic_pi_local_thread_group, "job-#{id}-GC")
        job.join
        __system_thread_locals(job_in_thread).get(:sonic_pi_local_spider_subthread_empty).get if job_in_thread

        # wait until all synths are dead
        @life_hooks.completed(id)
        start_t = start_t_prom.get
        @life_hooks.exit(id, {:start_t => start_t})
        deregister_job_and_return_subthreads(id)
        @user_jobs.job_completed(id)
        Kernel.sleep default_sched_ahead_time
        __info "Completed run #{id}" unless silent
        unless @user_jobs.any_jobs_running?
          __info "All runs completed" unless silent
          __msg_queue.push({type: :all_jobs_completed})
          @life_hooks.all_completed(silent)
        end

        __msg_queue.push({type: :job, jobid: id, action: :completed, jobinfo: info})

      end
    end

    def __exit
      log "Runtime - shutting down..."
      log "Runtime - stopping all jobs..."
      __stop_jobs
      __msg_queue.push({:type => :exit, :jobid => __current_job_id, :jobinfo => __current_job_info})
      log "Runtime - shutdown completed."
    end

    def __describe_threads
      names = Thread.list.map{|t| __system_thread_locals(t).get(:sonic_pi_local_thread_group)}
      __info "n-threads: #{Thread.list.size}, names: #{names}, s: #{names.size}"
    end

    def __current_tracker
      tracker = __system_thread_locals.get(:sonic_pi_local_tracker)
      if tracker
        return tracker
      else
        tracker = SynthTracker.new
        __system_thread_locals.set_local(:sonic_pi_local_tracker, tracker)
        return tracker
      end
    end

    def __current_thread_id
      __system_thread_locals.get :sonic_pi_spider_thread_id_path
    end

    def __msg_queue
      @msg_queue
    end

    def __gui_cue_log_idxs
      @gui_cue_log_idxs
    end

    def __in_thread(*opts, &block)
      args_h = resolve_synth_opts_hash_or_array(opts)
      name = args_h[:name]
      delay = args_h[:delay]
      sync_sym = args_h[:sync]
      sync_bpm_sym = args_h[:sync_bpm]

      #handle case where user passes both :sync and :sync_bpm opts.
      # --> sync_bpm overrides sync
      sync_sym = nil if sync_bpm_sym

      raise ArgumentError, "in_thread's delay: opt must be a number, got #{delay.inspect}" if delay && !delay.is_a?(Numeric)

      parent_t = Thread.current
      job_id = __current_job_id
      reg_with_parent_completed = Promise.new
      subthread_added_prom = Promise.new

      if args_h[:seed]
        new_rand_seed = args_h[:seed]
      else
        new_thread_gen_idx = __thread_locals.get :sonic_pi_spider_new_thread_random_gen_idx
        new_rand_seed = SonicPi::Core::SPRand.rand!(441000, new_thread_gen_idx)
        __thread_locals.set :sonic_pi_spider_new_thread_random_gen_idx, new_thread_gen_idx + 1
      end

      new_tls = SonicPi::Core::ThreadLocal.new(__thread_locals, SonicPi::Core::SPRand.tl_seed_map(new_rand_seed + SonicPi::Core::SPRand.get_seed, 0))

      new_system_tls = SonicPi::Core::ThreadLocal.new(__system_thread_locals)

      n_threads_spawned = __system_thread_locals.get :sonic_pi_spider_num_threads_spawned
      __system_thread_locals.set_local :sonic_pi_spider_num_threads_spawned, n_threads_spawned + 1
      thread_id_path = __system_thread_locals.get :sonic_pi_spider_thread_id_path
      new_thread_id_path = thread_id_path << n_threads_spawned

      # Create the new thread
      new_thread = nil
      __no_kill_block do

        new_thread = Thread.new do
          main_in_thread = Thread.current
          main_in_thread.priority = 10

          #####################
          # Thread GC - will wait for main thread to finish and then execute
          Thread.new do
            Thread.current.priority = -10

            # set thread group name
            if name
              thread_group_name ="in_thread_join_#{name}"
            else
              thread_group_name = :in_thread_join
            end
            __system_thread_locals.set_local(:sonic_pi_local_thread_group, thread_group_name)

            # wait for main in thread to complete
            # this could be because the thread exited normally
            # or raised an error
            # or an error was raised by wait_for_parent_thread! (which means parent was killed)
            main_in_thread.join


            # There are two points at which we can be sure that the
            # subthreads is and will remain empty (i.e. no more
            # subthreads will be spawned and all existing subthreads
            # have completed). First is here, when our main thread has
            # finished. If the subthreads is empty, then it's safe to
            # assume that the dead thread cannot spawn any further
            # subthreads.
            #
            # The second point is when a subthread completes and removes
            # itself from the subthread list. If at that point this main
            # thread is dead and the subthreads lists is empty (after it
            # has removed itself) then it's also safe to assume that the
            # main thread cannot spawn any further subthreads.
            if __system_thread_locals(main_in_thread).get(:sonic_pi_local_spider_subthreads).empty?
              # Don't raise error as other existing GC threads may also get to this point.
              __system_thread_locals(main_in_thread).get(:sonic_pi_local_spider_subthread_empty).deliver!(true, false)

            end

            # remove any un-matched event matchers created
            # by the thread we're currently cleaning up
            # after:
            @event_history.prune(new_thread_id_path)

            # wait for all subthreads to finish before removing self from
            # the parent subthread tree
            __system_thread_locals(main_in_thread).get(:sonic_pi_local_spider_subthread_empty).get

            __system_thread_locals(parent_t).get(:sonic_pi_local_spider_subthread_mutex).synchronize do
              parent_subthreads = __system_thread_locals(parent_t).get(:sonic_pi_local_spider_subthreads)
              parent_subthreads.delete(main_in_thread)

              if (!parent_t.alive?) && parent_subthreads.empty?
                # signal that the parent's subthreads are now empty and completed
                subthread_empty_prom = __system_thread_locals(parent_t).get(:sonic_pi_local_spider_subthread_empty)
                if subthread_empty_prom
                  subthread_empty_prom.deliver!(true)
                else
                  log "Subthread empty promise not found for parent thread:"
                  log "  - #{__system_thread_locals(parent_t).get(:sonic_pi_local_thread_group)}"
                end
              end


            end
          end
          # End Thread GC
          ##################

          # Copy thread locals across from parent thread to this new thread
          __thread_locals_reset!(new_tls)
          __system_thread_locals_reset!(new_system_tls)
          __set_default_system_thread_locals!
          unless SonicPi::Core::SPRand.get_random_number_distribution
            SonicPi::Core::SPRand.set_random_number_distribution!(:white)
          end
          __system_thread_locals.set_local(:sonic_pi_local_thread_group, :job_subthread)
          __system_thread_locals.set_local(:sonic_pi_spider_thread_id_path, new_thread_id_path)
          __system_thread_locals.set_local :sonic_pi_local_spider_users_thread_name, name if name

          # Wait for parent to deliver promise. Throws an exception if
          # parent dies before the promise is delivered, thus stopping
          # this thread from continually waiting for forgotten promises...
          wait_for_parent_thread!(parent_t, reg_with_parent_completed)

          # Attempt to associate the current thread with job with
          # job_id. This will kill the current thread if job is no
          # longer running or if there already exists a name thread
          # with this same name
          subthread_added_deliver_thread = Thread.new do
            # The following line after this block will attempt to add
            # the thread to the list of job subthreads but that action
            # will potentially terminate the current thread if the
            # main job isn't running or if there already exists a
            # similarly named thread. Therefore we attempt to join on
            # its death here to ensure we deliver the subthread_added
            # promise both in the case where the main thread dies as
            # explained above or in the case where it doesn't die :-)
            main_in_thread.join
            subthread_added_prom.deliver! true
          end

          job_subthread_add(job_id, main_in_thread, name)

          # Thread didn't die! Deliver promise and tidy up delivery
          # thread
          subthread_added_prom.deliver! true
          subthread_added_deliver_thread.kill


          # Actually run the thread code specified by the user!
          begin
            sleep delay if delay
            sync sync_sym if sync_sym
            sync_bpm sync_bpm_sym if sync_bpm_sym

            block.call
            # ensure delayed jobs and messages are honoured for this
            # thread:
            __schedule_delayed_blocks_and_messages!
          rescue Stop => e
            if name
              __info("Stopping thread #{name.inspect}")
            else
              __delayed_message("Stopped internal thread")
            end
            __schedule_delayed_blocks_and_messages!
            __current_tracker.get
            job_subthread_rm(job_id, Thread.current)
          rescue SyntaxError => e
            __syntax_error e
            #raise e
          rescue Exception => e
            if name
              __error e, "Thread death +--> #{name.inspect}"
            else
              __error e, "Thread death!"
            end

            # Wait for any trackers by blocking on all promises until
            # All have been delivered
            __current_tracker.get
            __schedule_delayed_blocks_and_messages!
            job_subthread_rm(job_id, Thread.current)
            #raise e
          else

            # Wait for any trackers by blocking on all promises until
            # All have been delivered
            __current_tracker.get

            # Disassociate thread with job as it has now finished
            job_subthread_rm(job_id, Thread.current)
          end
        end

        # Whilst we know that the new thread is waiting on the promise to
        # be delivered, we can now add it to our list of subthreads. Using
        # the promise means that we can be assured that killing this
        # current thread won't create a zombie child thread as the child
        # thread will only continue exiting after it has been sucessfully
        # registered.

        __system_thread_locals(parent_t).get(:sonic_pi_local_spider_subthread_mutex).synchronize do
          subthreads = __system_thread_locals(parent_t).get :sonic_pi_local_spider_subthreads
          subthreads.add(new_thread)
        end

        # Allow the subthread to continue running
        reg_with_parent_completed.deliver! true

        # Wait for thread to be registered before continuing...
        subthread_added_prom.get
      end

      # Return subthread
      new_thread
    end



    private

    def register_job!(job_id, t)
      num_current_jobs = 0
      @job_subthread_mutex.synchronize do
        @job_subthreads[job_id] = Set.new
        @job_main_threads[job_id] = t
        num_current_jobs = @job_main_threads.keys.size
      end
      num_current_jobs
    end

    def job_subthread_add_unmutexed(job_id, t, name=nil)
      #todo only add subthread if name isn't registered yet

      unless @job_subthreads[job_id]
        t.kill
        job_subthread_rm_unmutexed(job_id, t)
        return false
      end

      if name
        if @named_subthreads[name]
          #Don't delay following message, as this method is used for worker thread impl.
          __info "Thread #{name.inspect} exists: skipping creation"

          t.kill
          job_subthread_rm_unmutexed(job_id, t)
          return false
        else
          # register this name with the corresponding job id and also
          # store it in a thread local
          @named_subthreads[name] = SThread.new(name, job_id, t)
          __system_thread_locals(t).set_local :sonic_pi_local_spider_subthread_name, name
        end
      end

      threads = @job_subthreads[job_id]
      @job_subthreads[job_id] = threads.add(t)
    end


    def job_subthread_add(job_id, t, name=nil)
      #todo only add subthread if name isn't registered yet
      @job_subthread_mutex.synchronize do
        job_subthread_add_unmutexed(job_id, t, name)
      end
    end

    def job_subthread_rm_unmutexed(job_id, t)
      threads = @job_subthreads[job_id]
      threads.delete(t) if threads
      subthread_name = __system_thread_locals(t).get(:sonic_pi_local_spider_subthread_name)
      @named_subthreads.delete(subthread_name) if subthread_name
    end

    def job_subthread_rm(job_id, t)
      @job_subthread_mutex.synchronize do
        job_subthread_rm_unmutexed(job_id, t)
      end
    end

    def deregister_job_and_return_subthreads(job_id)
      threads = @job_subthread_mutex.synchronize do
        threads = @job_subthreads[job_id]
        @job_subthreads.delete(job_id)
        @named_subthreads.delete_if{|k,v| v.job_id == job_id}
        @job_main_threads.delete(job_id)
        threads
      end
    end

    def job_subthreads_kill(job_id)
      threads = deregister_job_and_return_subthreads(job_id)
      return :no_threads_to_kill unless threads

      ## It's safe to kill these threads outside of a mutex as now that
      ## the job id is no longer registered with @job_subthreads, new
      ## threads created by this job will be instantly killed by
      ## job_subthreadd_add

      threads.each do |t|
        __no_kill_block t do
          t.kill
        end
      end
    end

    # Synchronise on the promise. This means that we block this new
    # thread until we're absolutly sure it's been registered with the
    # parent thread as a thread local var. If the promise isn't
    # delivered within 10s, we assume the parent thread has been killed
    # so we abort running this thread.
    def wait_for_parent_thread!(parent_t, prom)
      begin
        prom.get(10)
      rescue
        raise "Parent thread died!" unless parent_t.alive?
        wait_for_parent_thread!(parent_t, prom)
      end
    end

    def filter_for_save(s)
      s.lines.to_a.reject{|l| l.include? "#__nosave__"}.join
    end

    def sthread(name)
      st = @named_subthreads[name]
      st.thread if st
    end
    def beautify_ruby_source(source)
      source = source << "\n" unless source.end_with? "\n"

      # Fix issue with the beautifier not being able to distinguish
      # / as the start of a regex or as the division operator when
      # positioned immediately after a ) or ]
      # See https://github.com/samaaron/sonic-pi/issues/2435
      source = source.gsub(/\)\//, ') ___SONIC_PI_RND_TMP_PLACEHOLDER___ /')
      source = source.gsub(/]\//, '] ___SONIC_PI_SQR_TMP_PLACEHOLDER___ /')
      res = RBeautifyLegacy.beautify_string :ruby, source
      res = res.gsub(') ___SONIC_PI_RND_TMP_PLACEHOLDER___ /', ')/')
      res = res.gsub('] ___SONIC_PI_SQR_TMP_PLACEHOLDER___ /', ']/')
    end

    def normalise_buffer_name(name)
      norm = case name
             when "workspace_zero"
               "0"
             when "workspace_one"
               "1"
             when "workspace_two"
               "2"
             when "workspace_three"
               "3"
             when "workspace_four"
               "4"
             when "workspace_five"
               "5"
             when "workspace_six"
               "6"
             when "workspace_seven"
               "7"
             when "workspace_eight"
               "8"
             when "workspace_nine"
               "9"
             else
               name
             end
      return norm
    end
  end


  class Runtime

    include Util
    include RuntimeMethods

    def initialize(ports, msg_queue, user_methods)

      @ports = ports
      @msg_queue = msg_queue
      @user_methods = user_methods

      @git_hash = __extract_git_hash
      @settings = Config::Settings.new(Paths.system_cache_store_path)

      @version = Version.init_from_string(File.read(File.expand_path('../../../../../VERSION', __dir__)).strip)

      @server_version = __server_version
      @life_hooks = LifeCycleHooks.new
      @cue_events = IncomingEvents.new
      @job_counter = Counter.new(-1) # Start counting jobs from 0
      @job_subthreads = {}
      @job_main_threads = {}
      @named_subthreads = {}
      @job_subthread_mutex = Mutex.new
      @osc_cue_server_mutex = Mutex.new
      @live_loop_scope_slots = {}
      @live_loop_scope_slots_mutex = Mutex.new
      @block_end_lines = {}
      @block_end_lines_mutex = Mutex.new
      @user_jobs = Jobs.new
      @session_id = SecureRandom.uuid
      @snippets = {}
      @system_state = EventHistory.new
      @user_state = EventHistory.new
      @event_history = EventHistory.new
      @system_init_thread_id = ThreadId.new(-1)
      @system_cue_stamper = CueStamper.new
      @gui_cue_log_idxs = Counter.new
      @gui_heartbeats = {}
      @gui_last_heartbeat = nil

      @register_cue_event_lambda = lambda do |t, p, i, d, b, m, address, args, sched_ahead_time=0|
        t = t.to_r
        sym = nil
        address, sym = *address if address.is_a?(Array)

        gui_log_id = @gui_cue_log_idxs.next
        args = args.__sp_make_thread_safe
        address = address.to_s.freeze
        @event_history.set(t, p, i, d, b, m, address, args)
        @cue_events.async_event("/spider_thread_sync/#{address}", {
                                  :time => t,
                                  :cue_splat_map_or_arr => args,
                                  :cue => address })

        sched_ahead_sync_t = t + sched_ahead_time

        sleep_time = sched_ahead_sync_t - Time.now.to_r
        if sleep_time > 0
          Thread.new do
            Kernel.sleep(sleep_time)
            __msg_queue.push({:type => :incoming, :time => t.to_s, :id => gui_log_id, :address => address, :args => args.inspect})
            __msg_queue.push({:type => :incoming, :time => t.to_s, :id => gui_log_id, :address => sym, :args => args.inspect}) if sym
          end
        else
          __msg_queue.push({:type => :incoming, :time => t.to_s, :id => gui_log_id, :address => address, :args => args.inspect})
          __msg_queue.push({:type => :incoming, :time => t.to_s, :id => gui_log_id, :address => sym, :args => args.inspect}) if sym
        end
      end

      external_osc_cue_handler = lambda do |time, ip, port, address, args|
        address = "/#{address}" unless address.start_with?("/")
        ip_str = ip.to_s.include?(":") ? "[#{ip}]" : ip.to_s   # bracket IPv6 senders
        address = "/osc:#{ip_str}:#{port}#{address}"
        __register_outside_cue(address, args)
      end

      internal_cue_handler = lambda { |address, args, happened = nil| __register_outside_cue(address, args, happened) }

      # Device lists arrive as [name, enabled] pairs and are forwarded to the
      # GUI one device per line as "enabled<TAB>name" so the prefs can show a
      # per-device enable checkbox.
      encode_device_pairs = lambda do |pairs|
        pairs.map { |name, enabled| "#{enabled}\t#{name}" }.join("\n")
      end

      updated_midi_ins_handler = lambda do |ins|
        __msg_queue.push({:type => :midi_in_ports, :val => encode_device_pairs.call(ins)})
      end

      updated_midi_outs_handler = lambda do |outs|
        __msg_queue.push({:type => :midi_out_ports, :val => encode_device_pairs.call(outs)})
      end

      last_gamepads = []
      updated_gamepads_handler = lambda do |pads|
        next if pads == last_gamepads
        last_gamepads = pads
        names = pads.map(&:first)
        desc = names.empty? ? "No game controllers connected" : "Connected game controllers: #{names.join(", ")}"
        __msg_queue.push({:type => :info, :val => desc})
        __msg_queue.push({:type => :gamepad_devices, :val => encode_device_pairs.call(pads)})
      end

      updated_link_num_peers_handler = lambda do |num|
        __msg_queue.push({:type => :link_num_peers, :val => num})
      end

      updated_link_bpm_handler = lambda do |num|
        __msg_queue.push({:type => :link_bpm, :val => num})
      end

      scsynth_send_port = ports[:scsynth_send_port] || ports[:scsynth_port]

      # OSC in/out lives in SuperSonic, reached over the same OSC port as
      # Link/MIDI. The cue server binds the external OSC port.
      @osc_api = OscAPI.new("127.0.0.1", scsynth_send_port, ports[:osc_cues_port],
                            {
                              external_osc_cue: external_osc_cue_handler
                            })

      @link_api = LinkAPI.new("127.0.0.1", scsynth_send_port,
                              {
                                internal_cue: internal_cue_handler,
                                updated_link_num_peers: updated_link_num_peers_handler,
                                updated_link_bpm: updated_link_bpm_handler
                              })

      # MIDI now lives in SuperSonic too (replacing sp_midi + the Tau MIDI layer),
      # reached over the same OSC port as Link. The user's per-device mutes are
      # persisted here in @settings — the engine is stateless, so the APIs seed
      # from these values and re-assert them on device broadcasts.
      @midi_api = MidiAPI.new("127.0.0.1", scsynth_send_port,
                              {
                                internal_cue: internal_cue_handler,
                                updated_midi_ins: updated_midi_ins_handler,
                                updated_midi_outs: updated_midi_outs_handler,
                                disabled_midi_ports_changed: lambda do |disabled|
                                  @settings.set(:midi_disabled_in_ports, disabled[:in])
                                  @settings.set(:midi_disabled_out_ports, disabled[:out])
                                end
                              },
                              {
                                in:  @settings.get(:midi_disabled_in_ports, []),
                                out: @settings.get(:midi_disabled_out_ports, [])
                              })

      @gamepad_api = GamepadAPI.new("127.0.0.1", scsynth_send_port,
                                    {
                                      internal_cue: internal_cue_handler,
                                      updated_gamepads: updated_gamepads_handler,
                                      disabled_gamepads_changed: lambda do |disabled|
                                        @settings.set(:gamepad_disabled_devices, disabled)
                                      end
                                    },
                                    @settings.get(:gamepad_disabled_devices, []))

      begin
        @gitsave = GitSave.new(Paths.project_path)
      rescue
        @gitsave = nil
      end

      @save_queue = SizedQueue.new(20)

      @save_t = Thread.new do
        __system_thread_locals.set_local(:sonic_pi_local_thread_group, :save_loop)
        Kernel.loop do
          event = @save_queue.pop
          id, content = *event
          filename = id + '.spi'
          path = File.expand_path("#{Paths.project_path}/#{filename}")
          content = filter_for_save(content)
          begin
            File.open(path, 'w') {|f| f.write(content) }
            @gitsave.save!(filename, content, "#{@version} -- #{@session_id} -- ")
          rescue Exception => e
            log "Exception saving buffer #{filename}:\n#{e.inspect}"
            ##TODO: remove this and ensure that git saving actually works
            ##instead of cowardly hiding the issue!
          end
        end
      end

      @system_state.sched_ahead_time = default_sched_ahead_time

      __info "Welcome to Sonic Pi #{version}", 1

      __info "Running on Ruby v#{RUBY_VERSION}"

      if safe_mode?
        __info "!!WARNING!! - file permissions issue:\n   Unable to write to folder #{Paths.home_dir_path} \n   Booting in SAFE MODE.\n   Buffer auto-saving is disabled, please save your work manually.", 1
      end

      log "Unable to initialise git repo at #{Paths.project_path}" unless @gitsave
      load_snippets(Paths.snippets_path, true)
    end

    def __print_boot_messages
      __info [
"Somewhere in the world
   the sun is shining
   for you right now.",
"Hello, it's lovely to see
   you again. I do hope that
   you're well.",
"Turn your head towards the sun
   and the shadows
   will fall
   behind you.",
"Remember, when live coding music
   there are no mistakes
   only opportunities to learn
   and improve.",
"The only secret to mastering
   live coding is practice.
   Lots and lots of practice.",
"When you share
   your work and ideas
   freely with others
   the whole world benefits." ].sample, 1

      __info "Let the Live Coding begin..."


      __print_version_outdated_info if @version < @server_version
      msg = @settings.get(:message) || ""
      msg = msg.strip
      __info msg unless msg.empty?
    end


  end


end
