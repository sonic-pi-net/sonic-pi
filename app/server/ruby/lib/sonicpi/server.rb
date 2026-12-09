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
require_relative "group"
require_relative "synthnode"
require_relative "audiobusallocator"
require_relative "controlbusallocator"
require_relative "promise"
require_relative "audio_source"
require_relative "incomingevents"
require_relative "counter"
require_relative "lazybuffer"
require_relative "bufferstream"
require_relative "scsynthexternal"
require_relative "thread_id"

#require_relative "scsynthnative"


module SonicPi
  class Server
    include Util

    # How long a command waits for its /done (or /fail) before it gives up.
    DONE_TIMEOUT = 5

    # How long the check for a missing reply waits for its own answers, in
    # seconds of audio (check_missing_reply).
    MISSING_REPLY_CHECK = 1

    attr_accessor :current_node_id,  :debug, :mouse_y, :mouse_x, :control_delta, :scsynth_info

    attr_reader :version

    # The engine's AudioSource. #wait_for_reply uses it, so waits for
    # scsynth's replies count only time while blocks render continuously.
    attr_reader :audio

    # The engine refused something we sent because it was between instances
    # (SCSynthExternal#on_refusal): the cold-swap reinit listens, so a pass
    # that could not reach the engine spends no retry.
    def on_engine_refusal(&blk)
      @scsynth.on_refusal = blk
    end

    def initialize(port, msg_queue, state, register_cue_event_lambda, current_spider_time_lambda)

      @current_spider_time_lambda = current_spider_time_lambda

      # Cache common OSC path strings as frozen instance
      # vars to reduce object creation cost and GC load
      @osc_path_quit        = "/quit".freeze
      @osc_path_status      = "/status".freeze
      @osc_path_sync        = "/sync".freeze
      @osc_path_synced      = "/synced".freeze
      @osc_path_done        = "/done".freeze
      @osc_path_notify      = "/notify".freeze
      @osc_path_clearsched  = "/clearSched"
      @osc_path_d_loaddir   = "/d_loadDir".freeze
      @osc_path_d_load      = "/d_load".freeze
      @osc_path_g_freeall   = "/g_freeAll".freeze
      @osc_path_g_deepfree  = "/g_deepFree".freeze
      @osc_path_g_new       = "/g_new".freeze
      @osc_path_n_free      = "/n_free".freeze
      @osc_path_n_set       = "/n_set".freeze
      @osc_path_n_run       = "/n_run".freeze
      @osc_path_n_order     = "/n_order".freeze
      @osc_path_n_map       = "/n_map".freeze
      @osc_path_s_new       = "/s_new".freeze
      @osc_path_b_allocread = "/b_allocRead".freeze
      @osc_path_b_alloc     = "/b_alloc".freeze
      @osc_path_b_free      = "/b_free".freeze
      @osc_path_b_write     = "/b_write".freeze
      @osc_path_piano_wavetable = "/supersonic/piano/wavetable".freeze
      @osc_path_b_close     = "/b_close".freeze
      @osc_path_b_info      = "/b_info".freeze
      @osc_path_b_query     = "/b_query".freeze
      @osc_path_c_set       = "/c_set".freeze
      @state = state
      @OSC_SEM = Mutex.new
      @MSG_QUEUE = msg_queue
      @control_delta = default_control_delta
      @server_thread_id = ThreadId.new(-3)
      @live_synths = {}
      @live_synths_mut = Mutex.new
      @latency = 0.0
      @global_timewarp = 0

      #TODO: Might want to make this available more globally so it can
      #be dynamically turned on and off
      @debug_mode = debug_mode
      @osc_events = IncomingEvents.new(:internal_events, -10)
      # When a wait's rendered audio runs out, the replies that came before
      # the last render are handed over first: an event put through the event
      # thread comes out after them. Not on that thread itself, where nothing
      # can be handed over while it waits, nor when it is held up for longer
      # than IncomingEvents#event waits (5 s): the wait then times out as it
      # would have.
      @audio = AudioSource.new(settle: lambda do
        @osc_events.event("/sonic-pi/settle", nil) unless @osc_events.on_handler_thread?
      rescue PromiseTimeoutError
        nil
      end)
      @scsynth = SCSynthExternal.new(@osc_events, port, register_cue_event_lambda, audio: @audio)
      @version = @scsynth.version.freeze
      @position_codes = {
        head: 0,
        tail: 1,
        before: 2,
        after: 3,
        replace: 4
      }

      @position_codes.default = :tail

      at_exit do
        puts "Exiting - shutting down scsynth server..."
        @scsynth.shutdown
      end

      # Node IDs only ever count up, through every reset. /synced says the
      # commands before it are done, not that the notifications they caused
      # have arrived, so an old node's /n_end can come late: a new node with
      # its number would take that end as its own. (1 is the server-info
      # probe's; the counter starts past it.)
      @CURRENT_NODE_ID = Counter.new(1)
      @CURRENT_SYNC_ID = Counter.new(0)
      @BUFFER_ALLOCATOR = Allocator.new(num_buffers_for_current_os)

      # Nothing above needs the engine to render: the connection and
      # Clockwork's own verbs answer without it. scsynth replies only while
      # blocks render, so the boot commands (/notify, the synthdefs, the
      # server info, the clear) are sent by the studio's first build
      # (Studio#cold_swap_reinit!), which waits until the engine renders:
      # with no audio device, until one is connected.
      message "info        - Initialising comms... #{msg_queue}" if @debug_mode
    end

    # Returns the promise's value. Waits at most `seconds`, counting only
    # time while blocks render continuously (AudioSource#get), then raises
    # PromiseTimeoutError. With nil seconds, waits with no limit.
    #
    # The error alone can't say why the reply is missing (#3605, #3617), so
    # before it raises, check_missing_reply finds out and logs it in one line.
    # If the reply comes during that check, it is returned after all.
    # `awaiting` names the reply in that line, and `node` is the node it is
    # about, if any.
    def wait_for_reply(prom, seconds, awaiting = "a reply", node: nil)
      @audio.get(prom, seconds)
    rescue PromiseTimeoutError
      check_missing_reply(prom, seconds, awaiting, node)
      return prom.get if prom.delivered?
      raise
    end

    # Calls the block each time a reply is found missing, before the check
    # sends anything. Tests use it.
    def on_missing_reply(&blk)
      @on_missing_reply = blk
    end

    # (Re)query the current World's config via the sonic-pi-server-info
    # synthdef and rebuild the bus allocators from it. The audio bus
    # allocator reserves the hardware channels (num_output +
    # num_input busses) at the bottom of the bus range. These counts
    # change when a cold swap rebuilds the World for a device with a
    # different channel count, so this must re-run after every swap —
    # a stale offset lets fx busses land on hardware output busses
    # (synths blare out of the mix) and input busses (mic feedback).
    # Requires synthdefs to be loaded in the current World.
    def fetch_scsynth_info!(timeout=nil)
      info_prom = Promise.new

      add_event_oneshot_handler("/sonic-pi/server-info") do |payload|
        info_prom.deliver! payload
      end
      osc @osc_path_s_new, "sonic-pi-server-info", 1, 0, 0
      begin
        server_info = wait_for_reply(info_prom, timeout, "/sonic-pi/server-info")
      ensure
        # The probe answers twice a second until it is freed, and only from
        # a running graph. Free it whether it answered or not: one left
        # behind takes node 1, and every probe after it collides.
        osc @osc_path_n_free, 1
      end
      raise "Timed out waiting for server info" unless server_info
      @scsynth_info = SonicPi::Core::SPMap.new({
        :sample_rate => server_info[2],
        :sample_dur => server_info[3],
        :radians_per_sample => server_info[4],
        :control_rate => server_info[5],
        :control_dur => server_info[6],
        :subsample_offset => server_info[7],
        :num_output_busses => server_info[8],
        :num_input_busses => server_info[9],
        :num_audio_busses => server_info[10],
        :num_control_busses => server_info[11],
        :num_buffers => server_info[12]
      })

      info "num input busses: #{@scsynth_info[:num_input_busses]}"
      info "num output busses: #{@scsynth_info[:num_output_busses]}"
      info "num control busses: #{@scsynth_info[:num_control_busses]}"
      info "num audio busses: #{@scsynth_info[:num_audio_busses]}"
      @AUDIO_BUS_ALLOCATOR = AudioBusAllocator.new @scsynth_info[:num_audio_busses], @scsynth_info[:num_output_busses] + @scsynth_info[:num_input_busses]
      @CONTROL_BUS_ALLOCATOR = ControlBusAllocator.new @scsynth_info[:num_control_busses]
      @scsynth_info
    end

    def info(s)
      message "info        - #{s}"
    end

    def message(s)
      log "SRV #{s}"
    end

    # Re-register Spider against supersonic's process-level
    # /clockwork/notify list (handled by OscUdpServer, survives World
    # rebuilds — separate from scsynth's per-World /notify list managed
    # by request_notifications below). Used by Studio#cold_swap_reinit!
    # as Phase 1.5 to keep device-event push notifications flowing after
    # a driver switch.
    def register_for_notifications!(timeout: 5.0)
      @scsynth.register_for_notifications!(timeout: timeout)
    end

    def request_notifications
      # Synchronous: wait for scsynth to confirm Spider is in its
      # notify list before returning. Accepts either `/done /notify`
      # (success) or `/fail /notify "already registered"` (Spider
      # was still in mUsers from a prior call) — both satisfy the
      # postcondition. Callers like nuke_scsynth_state! invoked
      # from Studio#cold_swap_reinit! depend on this guarantee
      # before firing /sync or /d_loadDir against the new World.
      info "Requesting notifications" if @debug_mode

      prom = Promise.new
      done_handle = @osc_events.gensym("/sonicpi/notify-done")
      fail_handle = @osc_events.gensym("/sonicpi/notify-fail")

      @osc_events.add_handler("/done", done_handle) do |pl|
        if pl.to_a[0] == @osc_path_notify
          prom.deliver! :ok rescue nil
          [:remove_handlers, [done_handle, fail_handle]]
        end
      end

      @osc_events.add_handler("/fail", fail_handle) do |pl|
        pla = pl.to_a
        if pla[0] == @osc_path_notify
          # "already registered" is the only /fail we treat as success.
          # Anything else (e.g. "too many users") propagates as a timeout
          # so the caller notices.
          msg = pla[1].to_s
          if msg.include?("already registered")
            prom.deliver! :already rescue nil
            [:remove_handlers, [done_handle, fail_handle]]
          end
        end
      end

      osc @osc_path_notify, 1

      begin
        wait_for_reply(prom, 5, "/done for /notify")
      rescue
        STDOUT.puts "[notify] request_notifications timed out (no /done or 'already registered' /fail in 5s)"
        STDOUT.flush
        nil
      end
    end

    def load_synthdefs(path)
      info "Loading synthdefs from path: #{path}" if @debug_mode
      with_done_sync [@osc_path_d_loaddir] do
        osc @osc_path_d_loaddir, path.to_s
      end
    end

    def load_synthdef(path)
      info "Loading synthdef from path: #{path}" if @debug_mode
      with_done_sync [@osc_path_d_load] do
        osc @osc_path_d_load, path.to_s
      end
    end

    def clear_scsynth!
      STDOUT.puts "scsynth - clear!"
      STDOUT.flush
      info "Clearing scsynth" if @debug_mode
      @osc_events.reset!
      clear_world!
    end

    # Clears the engine's schedule and frees every node. Keeps the reply
    # handlers, so a wait in another thread still gets its reply.
    # (Studio#cold_swap_reinit! has already reset the handlers once, in
    # nuke_scsynth_state!.)
    def clear_world!
      STDOUT.puts "scsynth - clear schedule "
      STDOUT.flush
      clear_schedule
      STDOUT.puts "scsynth - schedule cleared!"
      STDOUT.flush
      Kernel.sleep 0.1
      STDOUT.puts "scsynth - group clear 0"
      STDOUT.flush
      with_server_sync do
        group_clear 0, true
      end
      STDOUT.puts "scsynth - group clear 0 completed"
      STDOUT.flush
    end

    def clear_schedule
      osc @osc_path_clearsched
    end

    def reset!
      STDOUT.puts "scsynth - clear schedule"
      STDOUT.flush
      clear_schedule
      STDOUT.puts "scsynth - clear scsynth"
      STDOUT.flush
      clear_scsynth!
      STDOUT.puts "scsynth - cleared scsynth"
      STDOUT.flush
      @AUDIO_BUS_ALLOCATOR.reset!
      @CONTROL_BUS_ALLOCATOR.reset!
      STDOUT.puts "scsynth - bus allocators reset"
      STDOUT.flush
    end

    # Nuclear reset after a cold-swap world rebuild — no callbacks fired
    def nuke_scsynth_state!
      STDOUT.puts "scsynth - nuking scsynth state"
      STDOUT.flush
      @osc_events.reset!
      @CURRENT_SYNC_ID.reset!
      # fetch_scsynth_info! creates these two allocators, so they are nil
      # before the first build has fetched the server info.
      @AUDIO_BUS_ALLOCATOR&.reset!
      @CONTROL_BUS_ALLOCATOR&.reset!
      @BUFFER_ALLOCATOR.reset!
      @live_synths_mut.synchronize { @live_synths.clear }
      # World rebuild wipes the notification list
      request_notifications
      STDOUT.puts "scsynth - scsynth state nuked"
      STDOUT.flush
    end

    def group_clear(id, now=false)
      message "grp f #{'%05d' % id} - Clear #{id.inspect}" if @debug_mode
      id = id.to_i
      if now
        osc @osc_path_g_freeall, id
      else
        ts = sched_ahead_time_for_node_mod(id)
        osc_bundle ts, @osc_path_g_freeall, id
      end
    end

    def group_deep_free(id, now=false)
      message "grp d #{'%05d' % id} - Deep free #{id}" if @debug_mode
      id = id.to_i
      if now
        osc @osc_path_g_deepfree, id
      else
        ts = sched_ahead_time_for_node_mod(id)
        osc_bundle ts, @osc_path_g_deepfree, id
      end
    end

    def kill_node(id, now=false)
       if @debug_mode
         if id.is_a? Group
           message "grp k #{'%05d' % id} - Kill #{id.inspect}"
         else
           message "nde k #{'%05d' % id} - Kill #{id.inspect}"
         end
       end

      id = id.to_i
      if now
        osc @osc_path_n_free, id
      else
        ts = sched_ahead_time_for_node_mod(id)
        osc_bundle ts, @osc_path_n_free, id
      end
    end

    def create_group(position, target, name="")
      target_id = target.to_i
      pos_code = @position_codes[position]
      id = @CURRENT_NODE_ID.next
      if (pos_code && target_id)
        g = Group.new id, self, name
        osc @osc_path_g_new, id, pos_code, target_id
        message "grp n #{'%05d' % id} - Create [#{name}:#{id}] #{position} #{target.inspect}" if @debug_mode
        # 3s is plenty for /g_new -> /n_go on a healthy server (typically
        # sub-100ms). A longer timeout only stretches recovery when /n_go
        # genuinely won't arrive — e.g. if the World was rebuilt after our
        # /notify subscription registered, wiping the subscriber list, and
        # spider's debounce thread is already queueing another reinit pass.
        g.wait_until_started(3)
        g
      else
        m = "unable to create a node with position: #{position} and target #{target.inspect}"
        message "nde e      - #{m}" if @debug_mode
        raise m
        nil
      end
    end

    def allocate_audio_bus
      @AUDIO_BUS_ALLOCATOR.allocate
    end

    def allocate_control_bus
      @CONTROL_BUS_ALLOCATOR.allocate
    end

    def kill_live_synth(name_id)
      synth_node = nil
      @live_synths_mut.synchronize do
        synth_node = @live_synths[name_id]
        synth_node.kill if synth_node
      end
    end

    def trigger_live_synth(name_id, position, group, synth_name, args_h, info,  now=false, t_minus_delta=false, pre_trig_blk, on_move_blk)
      @live_synths_mut.synchronize do
        pos_code = @position_codes[position]
        group_id = group.to_i
        s_name = synth_name.to_s

        normalised_args = []
        args_h.each do |k,v|
          normalised_args << k.to_s << v.to_f
        end

        initial_trigger = false
        synth_node = @live_synths[name_id]
        unless synth_node
          initial_trigger = true
          node_id = @CURRENT_NODE_ID.next
          synth_node = SynthNode.new(node_id, group_id, self, s_name, args_h, info)
          @live_synths[name_id] = synth_node
        end

        log synth_node.stats

        orig_synth_node_group = synth_node.group
        was_destroyed         = synth_node.destroyed?
        synth_node.reset!

        # Retrigger on first call, group change, or after cold swap
        if initial_trigger || was_destroyed || (group_id != orig_synth_node_group)
          pre_trig_blk.call(synth_node) if pre_trig_blk
          on_move_blk.call(synth_node) if on_move_blk

          synth_node.set_group!(group_id)

          node_id = synth_node.id
          if @debug_mode
            if osc_debug_mode
              message "lde t #{'%05d' % node_id} - Live Trigger <#{synth_name}:#{node_id}> #{position} #{group.inspect}"
            else
              message "lde t #{'%05d' % node_id} - Live Trigger <#{synth_name}:#{node_id}> #{position} #{group.inspect},  args: #{args_h}" if @debug_mode
            end
          end

          if now
            osc @osc_path_s_new, s_name, node_id, pos_code, group_id, *normalised_args

            Thread.new do
              Kernel.sleep @control_delta
              osc @osc_path_n_set, node_id, *normalised_args
              osc @osc_path_n_order, pos_code, group_id, node_id
            end

          else
            ts =  sched_time
            ts = ts - @control_delta if t_minus_delta
            osc_bundle ts, @osc_path_s_new, s_name, node_id, pos_code, group_id, *normalised_args
            osc_bundle ts + @control_delta, @osc_path_n_set, node_id, *normalised_args
            osc_bundle ts + @control_delta, @osc_path_n_order, pos_code, group_id, node_id
          end
        end
        synth_node
      end
    end

    @@normalised_args_cache = Hash.new

    def trigger_synth(position, group, synth_name, args_h, info=nil, now=false, t_minus_delta=false)
      pos_code = @position_codes[position]
      group_id = group.to_i
      node_id = @CURRENT_NODE_ID.next
      if @debug_mode
        if osc_debug_mode
          message "nde t #{'%05d' % node_id} - Trigger <#{synth_name}:#{node_id}> #{position} #{group.inspect}"
        else
          message "nde t #{'%05d' % node_id} - Trigger <#{synth_name}:#{node_id}> #{position} #{group.inspect},  args: #{args_h}" if @debug_mode
        end
      end

      s_name = synth_name.to_s
      sn = SynthNode.new(node_id, group, self, s_name, args_h, info)

      group.subnode_add(sn)

      sn.on_destroyed do
        group.subnode_rm(sn)
      end

      normalised_args = []
      args_h.each do |k,v|
        k = @@normalised_args_cache[k] || @@normalised_args_cache[k] = k.to_s
        normalised_args << k << v.to_f
      end

      if now
        osc @osc_path_s_new, s_name, node_id, pos_code, group_id, *normalised_args
      else
        ts = sched_time
        ts = ts - @control_delta if t_minus_delta
        osc_bundle ts, @osc_path_s_new, s_name, node_id, pos_code, group_id, *normalised_args
      end
      sn
    end

    def sched_ahead_time_for_node_mod(node_id)
      thread_local_deltas = __system_thread_locals.get(:sonic_pi_local_control_deltas)

      if thread_local_deltas
        d = thread_local_deltas[node_id] ||= @control_delta
        thread_local_deltas[node_id] += @control_delta
        sched_time + d
      else
        sched_time
      end
    end

    def node_move(node, target_node, pos=nil, now=false)
      position = @position_codes[pos]
      message "nde m #{'%05d' % node.to_i} - Move node #{node.to_i} to: #{target_node.to_i} pos: #{position}" if @debug_mode


      if now
        osc @osc_path_n_order, position.to_i, target_node.to_i, node.to_i
      else

        ts = sched_ahead_time_for_node_mod(node.id)
        osc_bundle ts, @osc_path_n_order, position.to_i, target_node.to_i, node.to_i
      end
    end

    def node_ctl(node, args, now=false)
      args_h = resolve_synth_opts_hash_or_array(args)
      node_id = node.to_i
      message "nde c #{'%05d' % node_id} - Control #{node.inspect} with args: #{args}" if @debug_mode

      normalised_args = []
      args_h.each do |k,v|
        normalised_args << k.to_s << v.to_f
      end

      if now
        osc @osc_path_n_set, node_id, *normalised_args
      else
        ts = sched_ahead_time_for_node_mod(node_id)
        osc_bundle ts, @osc_path_n_set, node_id, *normalised_args
      end
    end

    def node_pause(node, now=false)
      node_id = node.to_i
      message "nde p #{'%05d' % node_id} - Pause #{node.inspect}" if @debug_mode

      if now
        osc @osc_path_n_run, node_id, 0
      else
        ts = sched_ahead_time_for_node_mod(node_id)
        osc_bundle ts, @osc_path_n_run, node_id, 0
      end
    end

    def node_run(node, now=false)
      node_id = node.to_i
      message "nde r #{'%05d' % node_id} - Run #{node.inspect}" if @debug_mode

      if now
        osc @osc_path_n_run, node_id, 1
      else
        ts = sched_ahead_time_for_node_mod(node_id)
        osc_bundle ts, @osc_path_n_run, node_id, 1
      end
    end

    def node_map(node, args_h, now=false)
      node_id = node.to_i
      message "nde b #{'%05d' % node_id} - Map #{node.inspect}, #{args_h.inspect}" if @debug_mode

      normalised_args = []
      args_h.each do |k,v|
        normalised_args << k.to_s << v.to_f
      end

      if now
        osc @osc_path_n_map, node_id, *normalised_args
      else
        ts = sched_ahead_time_for_node_mod(node_id)
        osc_bundle ts, @osc_path_n_map, node_id, *normalised_args
      end
    end

    def control_bus_set(bus, val, now=false)
      bus = bus.to_i
      val = val.to_f

      if now
        osc @osc_path_c_set, bus, val
      else
        ts = sched_ahead_time_for_node_mod(bus * -1)
        osc_bundle ts, @osc_path_c_set, bus, val
      end
    end

    def buffer_alloc_read(path, start=0, n_frames=0)
      buffer_id = @BUFFER_ALLOCATOR.allocate
      detect_fail = lambda do |args|
        (args[0] == @osc_path_b_allocread ) && (args[2] == buffer_id)
      end
      buffer_info(buffer_id) do
        begin
          res = with_done_sync [@osc_path_b_allocread, buffer_id], detect_fail do
            osc @osc_path_b_allocread, buffer_id, path, start, n_frames
          end
          why = res.message if res.is_a?(Exception)
        rescue PromiseTimeoutError
          why = "It did not finish loading within #{DONE_TIMEOUT} seconds."
        end
        why ? RuntimeError.new("Could not load sample:\n  #{unify_tilde_dir(path).inspect}\n#{why}") : res
      end
    end

    def buffer_alloc(size, n_chans=2)
      buffer_id = @BUFFER_ALLOCATOR.allocate
      buffer_info(buffer_id) do
        with_done_sync [@osc_path_b_alloc, buffer_id] do
          osc @osc_path_b_alloc, buffer_id, size, n_chans
        end
      end
    end

    def buffer_free(buf)
      osc @osc_path_b_free, buf.to_i
      @BUFFER_ALLOCATOR.release! buf.to_i
    end

    # MdaPiano's sample table, handed to the plugin as a buffer the way a
    # sample is handed to the engine. The plugin keeps its own copy, so the
    # buffer may be freed once this returns.
    def piano_wavetable(buf)
      with_done_sync [@osc_path_piano_wavetable] do
        osc @osc_path_piano_wavetable, buf.to_i
      end
    end

    def buffer_write(buf, path, extension="wav", sample_format="int16", synchronous=true)
      path = File.expand_path(path)

      with_done_sync [@osc_path_b_write, buf.to_i] do
        osc @osc_path_b_write, buf.to_i, path, extension, sample_format, -1, 0, 0
      end
      return nil
    end

    def buffer_stream_open(path, size=65536, n_chans=2, extension="wav", sample_format="int16", n_frames=-1, start_frame=0, leave_open=1)
      buf = buffer_alloc(size, n_chans)
      buf.wait_for_allocation
      path = File.expand_path(path)
      with_done_sync [@osc_path_b_write, buf.to_i] do
        osc @osc_path_b_write, buf.to_i, path, extension, sample_format, n_frames, start_frame, leave_open
      end

      BufferStream.new(self, buf, path, size, n_chans, extension, sample_format, n_frames, start_frame, leave_open)
    end

    def buffer_stream_close(buf_stream)
      id = buf_stream.to_i
      with_done_sync [@osc_path_b_close, id] do
        osc @osc_path_b_close, id
      end
      buffer_free buf_stream
    end

    def buffer_info(id, &blk)
      prom = Promise.new
      handle_key = @osc_events.gensym("/sonicpi/server")
      @osc_events.add_handler(@osc_path_b_info, handle_key) do |payload|
        p = payload.to_a
        if (id == p[0])
          p.shift
          prom.deliver! p
          :remove_handler
        end
      end

      if blk
        # Whatever ends the block is the buffer's answer: a thread that died
        # here would leave every reader of the buffer waiting for good.
        Thread.new do
          res = begin
            blk.call
          rescue StandardError => e
            e
          end
          if res.is_a? Exception
            prom.deliver! res
            @osc_events.rm_handler @osc_path_b_info, handle_key
          else
            osc @osc_path_b_query, id
          end
        end
      else
        osc @osc_path_b_query, id
      end
      LazyBuffer.new(self, id, prom)
    end

    def with_done_sync(matchers, detect_fail = nil, &block)
      prom = Promise.new
      handle = @osc_events.gensym("/sonicpi/server")
      fail_handle = detect_fail ? @osc_events.gensym("/sonicpi/server/fail") : nil
      if detect_fail
        @osc_events.add_handler("/fail", fail_handle) do |pl|
          pla = pl.to_a
          if detect_fail.call(pla)
            prom.deliver! Exception.new(pla[1])
            [:remove_handlers, [handle, fail_handle]]
          end
        end
      end

      @osc_events.add_handler(@osc_path_done, handle) do |pl|
        matched = true

        begin
          pla = pl.to_a
          matchers.each_with_index do |m, idx|
            if m != pla[idx]
              matched = false
              break
            end
          end
        rescue Exception => e
          matched = false
          info "with_done_sync exception:\n#{e.message}\n#{e.backtrace.inspect}\n\n"
        end
        if matched
          prom.deliver! true
          if fail_handle
            [:remove_handlers, [handle, fail_handle]]
          else
            :remove_handler
          end
        end
      end
      res = block.yield
      begin
        pres = wait_for_reply(prom, DONE_TIMEOUT, "/done for #{matchers[0]}")
      rescue PromiseTimeoutError
        @osc_events.rm_handler(@osc_path_done, handle)
        @osc_events.rm_handler("/fail", fail_handle) if fail_handle
        raise
      end
      return pres if pres.is_a? Exception
      res
    end

    def with_server_sync(&block)
      id = @CURRENT_SYNC_ID.next
      prom = Promise.new
      @osc_events.add_handler(@osc_path_synced, @osc_events.gensym("/sonicpi/server")) do |payload|
        if (id == payload.to_a[0])
          prom.deliver!  :sonic_pi_server_sync_notification
          :remove_handler
        end
      end
      res = block.yield
      osc @osc_path_sync, id
      wait_for_reply(prom, 10, "/synced #{id}")
      res
    end

    # Logs, in one line, why a reply did not come:
    #   - it came late, during this check;
    #   - Spider itself kept it out: the wait ran on the thread that reads or
    #     delivers SuperSonic's replies, or that thread is stuck;
    #   - SuperSonic answers nothing, not even a /sync;
    #   - it answers, and, for a node, has the node (the command ran, and only
    #     its notification was lost) or doesn't (the command never ran).
    # Waits at most MISSING_REPLY_CHECK seconds of audio for its own answers,
    # and not through wait_for_reply, so a check never starts another.
    def check_missing_reply(prom, seconds, awaiting, node)
      head = "[reply] no #{awaiting} after #{'%g' % seconds}s of audio"
      source = " (audio source: #{@audio.source || 'not yet known'})"
      if @osc_events.on_handler_thread? || @scsynth.on_reader_thread?
        puts "#{head}: it waited on the thread that delivers SuperSonic's replies, so none could reach it#{source}"
        return
      end
      @on_missing_reply&.call
      # SuperSonic sends a block's /synced as the block runs the /sync, and the
      # notifications its commands caused (/n_go, /n_end) at the block's end,
      # after it. A second /sync, sent once the first is answered, runs in a
      # later block, so when its /synced has been handed over the first
      # block's notifications have been too, and a reply on its way is not
      # taken for a lost one.
      sync_id = @CURRENT_SYNC_ID.next
      after_id = @CURRENT_SYNC_ID.next
      synced = Promise.new
      after = Promise.new
      found = Promise.new   # true: the node exists; false: SuperSonic has no such node
      added = []
      begin
        add_check_handler(added, @osc_path_synced) do |payload|
          case payload.to_a[0]
          when sync_id then synced.deliver!(true, false); nil
          when after_id then after.deliver!(true, false); :remove_handler
          end
        end
        # /n_query would say, but its /n_info goes only to registered clients,
        # and a lost registration is one of the things to find. The tree comes
        # back to whoever asked.
        if node
          add_check_handler(added, "/g_queryTree.reply") do |payload|
            tree = payload.to_a
            next unless tree[1] == 0
            found.deliver!(tree_has_node?(tree, node), false)
            :remove_handler
          end
        end
      rescue PromiseTimeoutError
        # what was added stays: removing it would wait on the same thread
        puts "#{head}: Spider's event thread took no new handler within 5s, so no reply could reach it either#{source}"
        return
      end
      osc "/g_queryTree", 0, 0 if node
      osc @osc_path_sync, sync_id
      answered = begin
        @audio.get(synced, MISSING_REPLY_CHECK)
        osc @osc_path_sync, after_id
        @audio.get(after, MISSING_REPLY_CHECK)
        true
      rescue PromiseTimeoutError
        false
      ensure
        added.each { |address, key| @osc_events.rm_handler(address, key) }
      end

      line =
        if prom.delivered?
          "[reply] #{awaiting} came late, after #{'%g' % seconds}s of audio"
        elsif !answered
          "#{head}: SuperSonic didn't answer a /sync within #{MISSING_REPLY_CHECK}s of audio either"
        elsif node.nil?
          "#{head}: SuperSonic answers a /sync"
        elsif !found.delivered?
          "#{head}: SuperSonic answers a /sync but not a /g_queryTree"
        elsif found.get
          "#{head}: SuperSonic answers a /sync and has node #{node}, so the command ran and only its /n_go was lost"
        else
          "#{head}: SuperSonic answers a /sync but has no node #{node}, so the command never ran"
        end
      puts "#{line}#{source}"
    rescue StandardError => e
      puts "#{head}, and the check failed: #{e.class}: #{e.message}"
    end

    # Adds an event handler for check_missing_reply, and notes it in `added`
    # for removal.
    def add_check_handler(added, address, &blk)
      key = @osc_events.gensym("/sonicpi/server/missing-reply")
      @osc_events.add_handler(address, key, &blk)
      added << [address, key]
    end

    # Whether a /g_queryTree.reply without controls (flag 0) has the node.
    # After the flag, each node in turn is its id and its number of children,
    # -1 for a synth, which is followed by its synthdef's name.
    def tree_has_node?(tree, node)
      i = 1
      while i + 1 < tree.size
        return true if tree[i] == node
        i += tree[i + 1] == -1 ? 3 : 2
      end
      false
    end

    def status(timeout=nil)
      prom = Promise.new
      res = nil

      key = @osc_events.gensym("/status.reply")
      @osc_events.async_add_handler("/status.reply", key) do |pl|
        prom.deliver! pl
        :remove_handler
      end

      with_server_sync do
        osc @osc_path_status
        begin
          res = wait_for_reply(prom, timeout, "/status.reply")
        rescue PromiseTimeoutError
          @osc_events.rm_handler("/status.reply", key)
          return nil
        end
      end

      args = res.to_a
      {
        :ugens => args[1],
        :synths => args[2],
        :groups => args[3],
        :sdefs => args[4],
        :avg_cpu => args[5],
        :peak_cpu => args[6],
        :nom_samp_rate => args[7],
        :act_samp_rate => args[8],
        :audio_busses => @AUDIO_BUS_ALLOCATOR.num_busses_allocated,
        :control_busses => @CONTROL_BUS_ALLOCATOR.num_busses_allocated
      }
    end

    def osc(*args)
#      log "--> osc: #{args}"
      @scsynth.send(*args)
    end

    # Send a message and wait (up to timeout seconds) for the reply at
    # reply_addr, returning its args, or nil if none came. For the verbs
    # SuperSonic answers with a <addr>.reply rather than /done — the
    # recording verbs among them — so a caller that then moves the file
    # knows the file is finished.
    def osc_with_reply(reply_addr, timeout, *args)
      prom = Promise.new
      @osc_events.add_handler(reply_addr, @osc_events.gensym("/sonicpi/server/reply")) do |pl|
        prom.deliver!(pl.to_a) unless prom.delivered?
        :remove_handler
      end
      osc(*args)
      begin
        prom.get(timeout)
      rescue Exception
        nil
      end
    end

    def osc_bundle(ts, *args)
#      log "--> oscb at #{ts}, #{args}"
      # In real-time mode a stamp at or behind the wall clock means "as soon
      # as possible" — send it as a plain message (no bundle) so the engine
      # plays it immediately rather than flagging a late bundle. Future
      # stamps (e.g. time_warp ahead) still schedule.
      if __system_thread_locals.get(:sonic_pi_spider_real_time_mode) && ts.to_f <= Time.now.to_f
        @scsynth.send(*args)
      else
        @scsynth.send_at(ts, *args)
      end
    end

    def async_add_event_handlers(args_list)
      @osc_events.async_add_handlers(args_list)
    end

    def add_event_handler(handle, key, &block)
      @osc_events.add_handler(handle, key, &block)
    end

    def async_add_event_handler(handle, key, &block)
      @osc_events.async_add_handler(handle, key, &block)
    end

    def add_event_oneshot_handler(handle, &block)
      @osc_events.oneshot_handler(handle, &block)
    end

    def rm_event_handler(handle, key)
      @osc_events.rm_handler(handle, key)
    end

    def event_gensym(s)
      @osc_events.gensym(s)
    end

    def event(handle, payload)
      @osc_events.event handle, payload
    end

    def async_event(handle, payload)
      @osc_events.async_event handle, payload
    end

    def shutdown
      @scsynth.shutdown
      @osc_events.shutdown
    end

    # this is used just for setting audio latency and is independent of outgoing OSC and MIDI
    def set_latency!(latency)
      @latency = latency.to_f / 1000.0
    end

    # this is for global timewarp and is matched with outgoing OSC and MIDI
    def set_global_timewarp!(time)
      @global_timewarp = time.to_f / 1000.0
    end

    # ── Tracks ───────────────────────────────────────────────────────────────
    # Events for the plugins on a track. Sent through osc_bundle at
    # sched_time, exactly like /s_new, so a note lands where the beat says
    # rather than whenever the message happens to arrive; immediate sends
    # would jitter against every other sound in the run. `track` is the name;
    # the engine resolves it. Velocities and controller values are MIDI ints
    # (0..127), channels 0-based on the wire — the language layer takes the
    # 1-based number a MIDI user expects and subtracts one here.
    #
    # `at` overrides the stamp, for a release whose time is known when the
    # note starts.

    def track_note_on(track, note, vel, channel, at=nil)
      track_send at || sched_time, "/clockwork/track/note", track.to_s, 1, note.to_i, vel.to_i, channel.to_i - 1
    end

    def track_note_off(track, note, vel, channel, at=nil)
      track_send at || sched_time, "/clockwork/track/note", track.to_s, 0, note.to_i, vel.to_i, channel.to_i - 1
    end

    def track_cc(track, number, value, channel, at=nil)
      track_send at || sched_time, "/clockwork/track/cc", track.to_s, number.to_i, value.to_i, channel.to_i - 1
    end

    # bend is -1..1, 0 at rest.
    def track_pitch_bend(track, bend, channel, at=nil)
      track_send at || sched_time, "/clockwork/track/bend", track.to_s, bend.to_f, channel.to_i - 1
    end

    # No track: every track, now — the stop button's case.
    def track_all_notes_off(track, at=nil)
      return @scsynth.send("/clockwork/track/notes_off", "*") if track.nil?
      track_send at || sched_time, "/clockwork/track/notes_off", track.to_s
    end

    # A plugin parameter by its own name, in the plugin's own range.
    # A handle names the plugin the parameter is on; without one the first
    # in the chain with a parameter so called takes it.
    def track_param(track, name, value, at=nil, handle=nil)
      args = [track.to_s, name.to_s, value.to_f]
      args << handle.to_i if handle
      track_send at || sched_time, "/clockwork/track/param", *args
    end

    # The track verbs are the HARNESS's, not the DSP's, so they cannot ride
    # a timestamped bundle the way a synth trigger does: the engine hands a
    # bundle to scsynth's queue, which knows no /clockwork/ address. They go
    # through the harness's own scheduler instead, which fires them in the
    # block their time falls in. Same real-time-mode shortcut as osc_bundle.
    def track_send(ts, *args)
      if __system_thread_locals.get(:sonic_pi_spider_real_time_mode) && ts.to_f <= Time.now.to_f
        @scsynth.send(*args)
      else
        @scsynth.send_scheduled(ts, *args)
      end
    end

    def sched_time
      t = @current_spider_time_lambda.call || Time.now

      # the thread's own schedule-ahead, else the session's (EventHistory#sched_ahead_time), as the language reads it
      sat = __system_thread_locals.get(:sonic_pi_spider_sched_ahead_time) || @state.sched_ahead_time_at(t)
      return t + sat + @latency + @global_timewarp
    end

  end
end
