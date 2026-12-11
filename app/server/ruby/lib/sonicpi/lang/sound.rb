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
require 'tmpdir'
require 'fileutils'
require 'thread'

# Ensure Concurrent::AtomicFixnum is available for @cold_swap_generation.
# studio_ready_gate.rb already sets up the load path; require it here
# rather than depending on file-load order.
require_relative '../studio_ready_gate'
require 'net/http'
require 'multi_json'
require 'uri'
require_relative "../blanknode"
require_relative "../chainnode"
require_relative "../fxnode"
require_relative "../fxreplacenode"
require_relative "../lazynode"
require_relative "../synthtracker"
require_relative "../version"
require_relative "../plugins"
require_relative "../tuning"
require_relative "../sample_loader"
require_relative "support/docsystem"


module SonicPi
  module Lang
    module Sound

      class BufferLookup
        def initialize(blk)
          @blk = blk
        end

        def [](*args)
          @blk.call(*args)
        end
      end

      include SonicPi::Util
      include SonicPi::Lang::Support::DocSystem

      DEFAULT_PLAY_OPTS = {
        amp:           "The amplitude of the note",
        amp_slide:     "The duration in beats for amplitude changes to take place",
        pan:           "The stereo position of the sound. -1 is left, 0 is in the middle and 1 is on the right. You may use a value in between -1 and 1 such as 0.25",
        pan_slide:     "The duration in beats for the pan value to change",
        attack:        "Amount of time (in beats) for sound to reach full amplitude (attack_level). A short attack (i.e. 0.01) makes the initial part of the sound very percussive like a sharp tap. A longer attack (i.e 1) fades the sound in gently.",
        decay:         "Amount of time (in beats) for the sound to move from full amplitude (attack_level) to the sustain amplitude (sustain_level).",
        sustain:       "Amount of time (in beats) for sound to remain at sustain level amplitude. Longer sustain values result in longer sounds. Full length of sound is attack + decay + sustain + release.",
        release:       "Amount of time (in beats) for sound to move from sustain level amplitude to silent. A short release (i.e. 0.01) makes the final part of the sound very percussive (potentially resulting in a click). A longer release (i.e 1) fades the sound out gently.",
        attack_level:  "Amplitude level reached after attack phase and immediately before decay phase",
        decay_level:   "Amplitude level reached after decay phase and immediately before sustain phase. Defaults to sustain_level unless explicitly set",
        sustain_level: "Amplitude level reached after decay phase and immediately before release phase.",
        env_curve:     "Select the shape of the curve between levels in the envelope. 1=linear, 2=exponential, 3=sine, 4=welch, 6=squared, 7=cubed",
        slide:         "Default slide time in beats for all slide opts. Individually specified slide opts will override this value",
        pitch:         "Pitch adjustment in semitones. 1 is up a semitone, 12 is up an octave, -12 is down an octave etc.  Decimal numbers can be used for fine tuning.",
        on:            "If specified and false/nil/0 will stop the synth from being played. Ensures all opts are evaluated."}



      def self.included(base)
        base.instance_exec {alias_method :sonic_pi_mods_sound_initialize_old, :initialize}

        base.instance_exec do
          define_method(:initialize) do |*splat, &block|
            sonic_pi_mods_sound_initialize_old(*splat, &block)
            ports, msg_queue = *splat

            @server_init_args = splat.take(4)
            @mod_sound_home_dir = Dir.home
            @simple_sampler_args = [:amp, :amp_slide, :amp_slide_shape, :amp_slide_curve, :pan, :pan_slide, :pan_slide_shape, :pan_slide_curve, :cutoff, :cutoff_slide, :cutoff_slide_shape, :cutoff_slide_curve, :lpf, :lpf_slide, :lpf_slide_shape, :lpf_slide_curve, :hpf, :hpf_slide, :hpf_slide_shape, :hpf_slide_curve, :rate, :slide, :beat_stretch, :rpitch, :attack, :decay, :sustain, :release, :attack_level, :decay_level, :sustain_level, :env_curve]

            init_tuning

            @sample_paths_cache = {}

            @sample_loader = SampleLoader.new("#{Paths.samples_path}/**")

            @job_groups = {}
            @job_group_mutex = Mutex.new
            @job_mixers = {}
            @job_mixers_mutex = Mutex.new
            @job_busses = {}
            @job_busses_mutex = Mutex.new
            # Generation counter — bumped on every cold-swap reinit.
            # current_group / current_out_bus compare it against the
            # per-thread cached gen and refetch if stale. Clearing
            # @job_groups / @job_busses only invalidates the shared
            # hash; each live_loop thread also caches the group in
            # its thread-locals, and those need the gen check to
            # detect the dead-World refs. Atomic Integer
            # (concurrent-ruby) — lock-free read on every trigger.
            @cold_swap_generation = Concurrent::AtomicFixnum.new(0)
            current_spider_time_lambda = lambda { __get_spider_time }
            @mod_sound_studio = Studio.new(ports, msg_queue, @system_state, @register_cue_event_lambda, current_spider_time_lambda)

            # Studio.new blocked on wait_for_boot, so SuperSonic is now up and
            # listening. Subscribe the always-on notify channels here rather than
            # in the API constructors, which run before the engine's UDP port
            # exists — those subscribes are silently dropped. MIDI and gamepad are
            # gated on their enable prefs (which only the GUI knows), so the GUI
            # drives their subscribe via /midi-start / /gamepad-start.
            @link_api.link_system_start!
            @osc_api.osc_system_start!

            buf_lookup = lambda do |name, duration=nil|
              # scale duration to the current BPM
              duration ||= 8
              raise ArgumentError, "Buffer duration should be a numerical value greater than zero. You used #{duration}" unless duration.is_a?(Numeric) && duration.positive?
              duration = duration * (__get_spider_sleep_mul || 1)
              name = name.to_sym

              buf, cached = @mod_sound_studio.allocate_buffer(name, duration)
              __info "Initialised buffer #{name.inspect}, #{duration}s" unless cached
              buf
            end

            @buffer_lookup_w_hash_syntax = BufferLookup.new(buf_lookup)

            @mod_sound_studio_checker = Thread.new do
              # kill all jobs if an error occured in the studio
              __system_thread_locals.set_local(:sonic_pi_local_thread_group, :studio_checker)
              Thread.current.priority = 200
              Kernel.loop do
                Kernel.sleep 5
                begin
                  error = @mod_sound_studio.error_occurred?
                  if error
                    __stop_jobs
                  end
                rescue Exception => e
                  __info "exception: #{e.message}, #{e.backtrace}"
                  __stop_jobs
                end
              end
            end

            @life_hooks.on_init do |job_id, payload|
              # Do nothing for now
              @mod_sound_studio.start
            end

            # @life_hooks.on_killed do |job_id, payload|
            #   # Do nothing for now
            # end

            # @life_hooks.on_completed do |job_id, payload|
            #   # Do nothing for now
            # end

            @life_hooks.on_all_completed do |silent=false|
              @mod_sound_studio.pause(silent)
            end

            @life_hooks.on_exit do |job_id, payload|
              __system_thread_locals.set_local(:sonic_pi_local_thread_group, "job_remover-#{job_id}".freeze)
              Thread.current.priority = -10
              shutdown_job_mixer(job_id)
              kill_job_group(job_id)
              free_job_bus(job_id)
            end

            @cue_events.add_handler("/exit", @cue_events.gensym("/mods-sound-exit")) do |payload|
              @mod_sound_studio.shutdown
              nil
            end
          end
        end
      end

      # Wipe job-side scsynth refs on cold swap — the nodes are already dead
      def __nuke_job_scsynth_state!
        STDOUT.puts "Spider - nuking job scsynth state"
        STDOUT.flush
        @job_group_mutex.synchronize { @job_groups.clear }
        @job_mixers_mutex.synchronize { @job_mixers.clear }
        @job_busses_mutex.synchronize { @job_busses.clear }
        # Bump generation so per-thread group/bus caches refetch on
        # their next access. The clears above only invalidate the
        # shared hashes, not the thread-locals.
        @cold_swap_generation.increment
        STDOUT.puts "Spider - job scsynth state nuked (gen=#{@cold_swap_generation.value})"
        STDOUT.flush
      end

      # The engine refused something we sent because it was between
      # instances (clockwork's docs/RESTARTS.md): the cold-swap reinit
      # listens through this, so a pass that could not reach the engine
      # spends no retry and waits for the setup the engine will send.
      def __on_engine_refusal(&blk)
        @mod_sound_studio.on_engine_refusal(&blk)
      end

      # The studio server's AudioSource. ColdSwapReinit uses it to wait
      # until the engine renders before it starts a build.
      def __audio_source
        @mod_sound_studio.server.audio
      end

      # The engine rebuilt its world: send nothing more into it. Jobs stop and
      # the bundles already scheduled ahead are dropped, at once — the rebuild
      # (below) waits for the swap to settle.
      def __cold_swap_halt!
        __stop_jobs_for_cold_swap
        @mod_sound_studio.server.clear_schedule
      end

      # Stop jobs, then build Studio: the first time, or again after a
      # SuperSonic cold swap
      def __cold_swap_reinit!
        STDOUT.puts "Spider - cold swap reinit starting"
        STDOUT.flush
        __stop_jobs_for_cold_swap
        # __nuke_job_scsynth_state! fires no node callbacks, so the per-synth
        # on_destroyed teardown won't run; engine subs survive but point at
        # stale busses. Clear them explicitly.
        @mod_sound_studio.kill_all_link_audio(@link_api)
        __nuke_job_scsynth_state!
        @mod_sound_studio.cold_swap_reinit!
        # The engine's clock in shared memory survives a swap (same segment,
        # re-laid-out), but this is also the path an engine that came back
        # takes, and a new engine is a new segment: attach again, keeping the
        # mapping we have if the hand-off fails.
        @link_api.reattach_clock_reader!
        # Phase 2 can time out mid-swap, leaving the studio with no mixer
        # group (every trigger would nil-crash). Report it so the caller can
        # schedule a retry.
        ok = !@mod_sound_studio.mixer_group.nil?
        STDOUT.puts "Spider - cold swap reinit #{ok ? 'complete' : 'INCOMPLETE (no mixer group)'}"
        STDOUT.flush
        ok
      end

      # Until the studio's first build has finished, jobs carry on: init.rb
      # has already started, and with no audio device other runs may have too.
      # Their sounds wait for the build.
      def __stop_jobs_for_cold_swap
        __stop_jobs if @mod_sound_studio.built?
      end

      # Why the engine would not open (peer, channel), and what to do about it.
      # It refuses a channel no peer publishes and one it has no input left
      # for, and says only that it refused, so ask which channels are there.
      def __link_audio_refused(peer, channel)
        published = @link_api.link_audio_channels
        if published.include?([peer, channel])
          "link_audio can't open #{peer.inspect}, #{channel.inspect}: every Link Audio input is in use. " \
            "Stop a stream you no longer need with link_audio \"<peer>\", :stop"
        elsif published.empty?
          "link_audio can't hear #{peer.inspect}: no Link peer is publishing audio. " \
            "Check Link is on in both apps, and that #{peer.inspect} is publishing its audio."
        else
          there = published.map { |p, c| "#{p.inspect}, #{c.inspect}" }.join("; ")
          "link_audio can't hear #{peer.inspect}, #{channel.inspect}: no Link peer publishes that. " \
            "Publishing now: #{there}"
        end
      end

      def link_audio(*params)
        args, opts = split_params_and_merge_opts_array(params)
        raise "link_audio requires a peer name, e.g. link_audio \"Live\"" if args.empty?

        peer = args[0].to_s
        raise "link_audio peer name must be a non-empty String" if peer.empty?

        second = args[1]
        third  = args[2]

        # `link_audio "Live", :stop` stops all of the peer's streams (no
        # channel given); `link_audio "Live", "Main", :stop` stops just one.
        if args.length > 1 && (second.nil? || second == :stop)
          return @mod_sound_studio.kill_link_audio(peer, nil, @link_api)
        end

        channel = case second
                  when nil       then "Main"
                  when String    then (second.empty? ? "Main" : second)
                  when Symbol    then second.to_s
                  else raise "link_audio channel must be a String (e.g. \"Main\") or :stop, got #{second.inspect}"
                  end

        if third == :stop
          return @mod_sound_studio.kill_link_audio(peer, channel, @link_api)
        end

        synth_name = "sonic-pi-link_audio_stereo"
        sn_sym     = synth_name.to_sym
        info       = Synths::SynthInfo.get_info(sn_sym)
        synth_name = info ? info.scsynth_name : synth_name

        # `on: false` yields a BlankNode; only open the SuperSonic input
        # when actually triggering.
        will_trigger = !opts.key?(:on) || truthy?(opts[:on])
        if will_trigger
          in_bus = @mod_sound_studio.ensure_link_audio_input(peer, channel, @link_api)
          raise __link_audio_refused(peer, channel) unless in_bus
          opts   = opts.merge(in_bus: in_bus)
        end

        unless __thread_locals.get(:sonic_pi_mod_sound_synth_silent)
          __delayed_message "link_audio #{peer.inspect}, #{channel.inspect}#{opts.empty? ? "" : ", #{arg_h_pp(opts)}"}"
        end

        # Live-synth id is the (peer, channel) tuple, so each channel is an
        # independent stream with its own SynthNode.
        sn = trigger_live_synth(synth_name, opts, current_group, info, false, current_out_bus, false, :tail, [peer, channel])

        # Drop the Link input when the synth is freed (mirrors live_audio).
        # A hot-swap migrates the node, so on_destroyed doesn't fire then.
        # Keyed so a re-trigger replaces the callback rather than stacking.
        if will_trigger && sn.respond_to?(:on_destroyed)
          sn.on_destroyed(:sonic_pi_link_audio_finish) do
            @mod_sound_studio.link_audio_input_gone(peer, channel, @link_api)
          end
        end
        sn
      end
      doc name:           :link_audio,
          arg_kinds:     [:link_peer, :link_channel],
          introduced:     Version.new(5, 0, 0),
          summary:        "A named audio stream live from an Ableton Link peer",
          usage_example:  "link_audio \"Live\"",
          args:           [[:peer, :string], [:channel, :string]],
          returns:        :SynthNode,
          opts:           {amp:  "Amplitude.",
                           pan:  "Stereo panning. -1 hard left, 0 centre, 1 hard right.",
                           cutoff: "MIDI note for the low-pass filter cutoff. 130 ≈ open."},
          accepts_block:  false,
          args_size:      0,
          doc:            "Subscribe to a remote Ableton Link Audio channel and stream it into Sonic Pi as a named live audio source. Mirrors `live_audio` but the source is another Link peer's published channel (Main, Drums, etc.) rather than a local soundcard input.
The first argument is the **peer** name as it appears in the Link Audio Streams panel (e.g. \"Live\" for Ableton Live). The second argument is the **channel** name and defaults to \"Main\".
Each `(peer, channel)` pair is its own independent stream — re-triggering the same pair replaces it in place (and moves it into the current FX context), while different peers or channels run concurrently. So `with_fx :reverb do; link_audio \"Live\"; end` adds reverb to that stream just as it would to a soundcard input, and `link_audio \"Live\", \"Drums\"` can play alongside `link_audio \"Live\", \"Main\"`.
Stop a single stream with `link_audio \"Live\", :stop` (all channels for that peer) or `link_audio \"Live\", \"Drums\", :stop` (just that channel).
",
      examples:       [
"
# Stream the \"Main\" channel from a peer called \"Live\":
link_audio \"Live\"
",
"
# Pick a specific channel:
link_audio \"Live\", \"Drums\"
",
"
# Add FX live, then peel them away — same as live_audio:
link_audio \"Live\"           # straight pass-through
sleep 8
with_fx :reverb do
  link_audio \"Live\"         # now flowing through reverb
end
sleep 8
link_audio \"Live\"           # back to dry
",
"
# Stop the stream:
link_audio \"Live\", :stop
"]

      def live_audio(*params)
        args, opts = split_params_and_merge_opts_array(params)

        synth_name = if truthy?(opts[:stereo])
                       "sonic-pi-live_audio_stereo"
                     else
                       "sonic-pi-live_audio_mono"
                     end
        opts.delete(:stereo)
        raise "live_audio requires a name" if args.empty?
        id = args[0]
        sn_sym = synth_name.to_sym
        info = Synths::SynthInfo.get_info(sn_sym)
        synth_name = info ? info.scsynth_name : synth_name

        if args.size > 1 && ((args[1] == nil) || (args[1] == :stop))
          # kill synth
          return @mod_sound_studio.kill_live_synth(id)
        end

        unless __thread_locals.get(:sonic_pi_mod_sound_synth_silent)
          __delayed_message "live_audio #{id.inspect}, #{arg_h_pp(opts)}"
        end

        trigger_live_synth(synth_name, opts, current_group, info, false, current_out_bus, false, :tail, id)
      end
      doc name:           :live_audio,
          introduced:     Version.new(3,0,0),
          summary:        "A named audio stream live from your soundcard",
          usage_example:  "live_audio :mic",
          args:           [[:name, :symbol]],
          returns:        :SynthNode,
          opts:           {:input  => "The audio card input to read audio from.",
                           :stereo => "If set to truthy value (true, 1) will read from two consecutive audio card inputs."},
          #   opts:           {sound_in_stereo: {doc: "",
          #   default: true
          # }},
          accepts_block:  false,
          args_size:      0,
          opts_keys:      [:input, :stereo],
          doc:            "Create a named synthesiser which works similar to `play`, `sample` or `synth`. Rather than synthesising the sound mathematically or playing back recorded audio, it streams audio live from your sound card.

However, unlike `play`, `sample` and `synth`, which allow multiple similar synths to play at the same time (i.e. a chord) only one `live_audio` synth of a given name may exist in the system at any one time. This is similar to `live_loop` where only one live loop of each name may exist at any one time. See examples for further information.

An additional difference is that `live_audio` will create an infinitely long synth rather than be timed to an envelope like the standard `synth` and `sample` synths. This is particularly suitable for working with continuous incoming audio streams where the source of the audio is unknown (for example, it may be a guitar, an analog synth or an electronic violin). If the source is continuous, then it may not be suited to being stitched together by successive enveloped calls to something like: `synth :sound_in, attack: 0, sustain: 4, release: 0`. If we were to `live_loop` this with a `sleep 4` to match the sustain duration, we would get something that emulated a continuous stream, but for certain inputs you'll hear clicking at the seams between each successive call to `synth` where the final part of the audio signal from the previous synth doesn't precisely match up with the start of the signal in the next synth due to very minor timing differences.

Another important feature of `live_audio` is that it will automatically move an existing `live_audio` synth into the current FX context. This means you can live code the FX chain around the live stream and it will update automatically. See examples.

To stop a `live_audio` synth, use the `:stop` arg: `live_audio :foo, :stop`.
.
",
      examples:       ["
# Basic usage
live_audio :foo  # Play whatever audio is coming into the sound card on input 1
",
        "
# Specify an input
live_audio :foo, input: 3  # Play whatever audio is coming into the sound card on input 3
",
        "
# Work with stereo input
live_audio :foo, input: 3, stereo: true  # Play whatever audio is coming into the sound card on inputs 3 and 4
                                         # as a stereo stream
",


        "# Switching audio contexts (i.e. changing FX)
live_audio :guitar     # Play whatever audio is coming into the sound card on input 1

sleep 4                # Wait for 2 seconds then...

with_fx :reverb do
  live_audio :guitar   # Add reverb to the audio from input 1
end

sleep 4                # Wait for another 2 seconds then...

live_audio :guitar     # Remove the reverb from input 1
",
        "
# Working with live_loops

live_loop :foo do
  with_fx [:reverb, :distortion, :echo].choose do   # chooses a new FX each time round the live loop
    live_audio :voice                               # the audio stream from input 1 will be moved to the
  end                                               # new FX and the old FX will complete and finish as normal.
  sleep 16
end",
        "
# Stopping

live_audio :foo            #=> start playing audio from input 1
live_audio :bar, input: 2  #=> start playing audio from input 2

sleep 6                    #=> wait for 3s...

live_audio :foo, :stop     #=> stop playing audio from input 1
                           #=> (live_audio :bar is still playing)
"
]


      # def opts
      #   __thread_locals.get(:sonic_pi_mod_sound_defn_args_opts, [[], {}])[1]
      # end

      # def args
      #   __thread_locals.get(:sonic_pi_mod_sound_defn_args_opts, [[], {}])[0]
      # end


      # Deprecated fns

      def current_sample_pack_aliases(*args)
        raise "Sorry, current_sample_pack_aliases is no longer supported since v2.10. Please read Section 3.7 of the tutorial for a more powerful replacement."
      end

      def with_sample_pack_as(*args)
        raise "Sorry, with_sample_pack_as is no longer supported since v2.10. Please read Section 3.7 of the tutorial for a more powerful replacement."
      end

      def use_sample_pack_as(*args)
        raise "Sorry, use_sample_pack_as is no longer supported since v2.10. Please read Section 3.7 of the tutorial for a more powerful replacement."
      end

      def use_sample_pack(pack, &block)
        raise "Sorry, use_sample_pack is no longer supported since v2.11. \n  Please read Section 3.7 of the tutorial for a more powerful replacement."
      end

      def with_sample_pack(pack, &block)
        raise "Sorry, with_sample_pack is no longer supported since v2.11. \n  Please read Section 3.7 of the tutorial for a more powerful replacement."
      end
      # End deprecated methods

      def reboot

        if @mod_sound_studio.rebooting
          __info "Already rebooting sound server"
          return nil
        end
        @sample_loader.reset!
        __no_kill_block do
          __stop_other_jobs

          res = @mod_sound_studio.reboot

          if res
            __info "Reboot successful - sound server ready."
          else
            __info "Reboot unsuccessful - reboot already in progress."
          end
        end
        stop
      end


      def scsynth_info
        @mod_sound_studio.scsynth_info
      end
      doc name:           :scsynth_info,
          introduced:     Version.new(2,11,0),
          summary:        "Return information about the internal SuperSonic sound server",
          usage_example:  "scsynth_info",
          args:           [],
          returns:        :SPMap,
          opts:           nil,
          accepts_block:  false,
          doc:            "Create a map of information about the running audio synthesiser SuperSonic. ",
          examples:       [
        "puts scsynth_info  #=>  (map sample_rate: 44100.0,
                            #         sample_dur: 2.2675736545352265e-05,
                            #         radians_per_sample: 0.00014247585204429924,
                            #         control_rate: 689.0625,
                            #         control_dur: 0.001451247138902545,
                            #         subsample_offset: 0.0,
                            #         num_output_busses: 16.0,
                            #         num_input_busses: 16.0,
                            #         num_audio_busses: 1024.0,
                            #         num_control_busses: 4096.0,
                            #         num_buffers: 4096.0)",
]




      def sample_free(*paths)
        paths.each do |p|
          p = [p] unless is_list_like?(p)
          filts_and_sources, _ = sample_split_filts_and_opts(p)
          resolve_sample_paths(filts_and_sources).each do |path|
            if sample_loaded?(path)
              @mod_sound_studio.free_sample([path])
              __info "Freed sample: #{unify_tilde_dir(path).inspect}"
            end
          end
        end


      end
      doc name:           :sample_free,
          introduced:     Version.new(2,9,0),
          summary:        "Free a sample on the synth server",
          usage_example:  "sample_free :loop_amen",
          args:           [[:path, :string]],
          returns:        nil,
          opts:           nil,
          accepts_block:  false,
          doc:            "Frees the memory and resources consumed by loading the sample on the server. Subsequent calls to `sample` and friends will re-load the sample on the server.

You may also specify the same set of source and filter pre-args available to `sample` itself. `sample_free` will then free all matching samples. See `sample`'s docs for more information.",
          examples:       ["
sample :loop_amen # The Amen break is now loaded into memory and played
sleep 4
sample :loop_amen # The Amen break is not loaded but played from memory
sleep 4
sample_free :loop_amen # The Amen break is freed from memory
sample :loop_amen # the Amen break is re-loaded and played",

"
puts sample_info(:loop_amen).to_i # This returns the buffer id of the sample i.e. 1
puts sample_info(:loop_amen).to_i # The buffer id remains constant whilst the sample
                                  # is loaded in memory
sample_free :loop_amen
puts sample_info(:loop_amen).to_i # The Amen break is re-loaded and gets a *new* id.",
"
sample :loop_amen
sample :ambi_lunar_land
sleep 4
sample_free :loop_amen, :ambi_lunar_land
sample :loop_amen                        # re-loads and plays amen
sample :ambi_lunar_land                  # re-loads and plays lunar land",

"# Using source and filter pre-args
dir = \"/path/to/sample/dir\"
sample_free dir # frees any loaded samples in \"/path/to/sample/dir\"
sample_free dir, 1 # frees sample with index 1 in \"/path/to/sample/dir\"
sample_free dir, :foo # frees sample with name \"foo\" in \"/path/to/sample/dir\"
sample_free dir, /[Bb]ar/ # frees sample which matches regex /[Bb]ar/ in \"/path/to/sample/dir\"

",

 ]

      def buffer(*args)
        if args.empty?
          @buffer_lookup_w_hash_syntax
        else
          @buffer_lookup_w_hash_syntax[*args]
        end
      end
      doc name:           :buffer,
          introduced:     Version.new(3,0,0),
          summary:        "Initialise or return named buffer",
          usage_example:  "buffer(:foo)",
          args:           [[:symbol, :name], [:number, :duration]],
          alt_args:       [[:symbol, :name]],
          returns:        :buffer,
          opts:           nil,
          accepts_block:  false,
          doc:            "Initialise or return a named buffer with a specific duration (defaults to 8 beats). Useful for working with the `:record` FX. If the buffer is requested with a different duration, then a new buffer will be initialised and the old one recycled.",
          examples:       ["
buffer(:foo) # load an 8 beat buffer and name it :foo
b = buffer(:foo) # return cached buffer and bind it to b
puts b.duration  #=> 4.0 (8 beats at the default BPM of 120)",
        "
buffer(:foo, 16) # load a 16 beat buffer and name it :foo
",
        "
use_bpm 240
buffer(:foo, 16) # load a 4s buffer and name it :foo
                 # (this isn't 8s as the BPM has been
                 # doubled from the default of 120)
",
        "
buffer(:foo)     # init an 8 beat buffer and name it :foo
buffer(:foo, 8)  # return cached 8 beat buffer (has the same duration)
buffer(:foo, 10) # init a new 10 beat buffer and name it :foo
buffer(:foo, 10) # return cached 10 beat buffer
buffer(:foo)     # init an 8 beat buffer and name it :foo
buffer(:foo)     # return cached 8 beat buffer (has the same duration)"]


      def sample_free_all
        @mod_sound_studio.free_all_samples
      end
      doc name:           :sample_free_all,
          introduced:     Version.new(2,9,0),
          summary:        "Free all loaded samples on the synth server",
          usage_example:  "sample_free_all",
          args:           [],
          returns:        nil,
          opts:           nil,
          accepts_block:  false,
          doc:            "Unloads all samples therefore freeing the memory and resources consumed. Subsequent calls to `sample` and friends will re-load the sample on the server.",
          examples:       ["
sample :loop_amen        # load and play :loop_amen
sample :ambi_lunar_land  # load and play :ambi_lunar_land
sleep 4
sample_free_all
sample :loop_amen        # re-loads and plays amen"]




      def start_amp_monitor
        @mod_sound_studio.start_amp_monitor
      end

      def current_amp
        @mod_sound_studio.amp
      end


      def should_trigger?(args_h)
        return true unless args_h.key?(:on)
        on = args_h.delete(:on)
        truthy?(on)
      end

      def use_timing_guarantees(v, &block)
        raise "use_timing_guarantees does not work with a do/end block. Perhaps you meant with_timing_guarantees" if block
        __thread_locals.set(:sonic_pi_mod_sound_timing_guarantees, v)
      end
      doc name:           :use_timing_guarantees,
          introduced:     Version.new(2,10,0),
          summary:        "Inhibit synth triggers if too late",
          usage_example:  "use_timing_guarantees true",
          doc:            "If set to true, synths will not trigger if it is too late. If false, some synth triggers may be late.",
          args:           [[:bool, :true_or_false]],
          opts:           nil,
          accepts_block:  false,
          examples:       ["
use_timing_guarantees true

sample :loop_amen  #=> if time is behind by any margin, this will not trigger",
        "
use_timing_guarantees false

sample :loop_amen  #=> unless time is too far behind, this will trigger even when late."]



      def with_timing_guarantees(v, &block)
        raise "with_timing_guarantees requires a do/end block. Perhaps you meant use_timing_guarantees" unless block
        current = __thread_locals.get(:sonic_pi_mod_sound_timing_guarantees)
        __thread_locals.set(:sonic_pi_mod_sound_timing_guarantees, v)
        res = block.call
        __thread_locals.set(:sonic_pi_mod_sound_timing_guarantees, current)
        res
      end
      doc name:           :with_timing_guarantees,
          introduced:     Version.new(2,10,0),
          summary:        "Block-scoped inhibition of synth triggers if too late",
          usage_example:  "with_timing_guarantees true do ... end",
          doc:            "For the given block, if set to true, synths will not trigger if it is too late. If false, some synth triggers may be late. After the block has completed, the previous value is restored. ",
          args:           [[:bool, :true_or_false]],
          opts:           nil,
          accepts_block:  true,
          requires_block: true,
          examples:       ["
with_timing_guarantees true do
  sample :loop_amen  #=> if time is behind by any margin, this will not trigger
end",
"
with_timing_guarantees false do
  sample :loop_amen  #=> unless time is too far behind, this will trigger even when late.
end"]


      def use_external_synths(v, &block)
        raise "use_external_synths does not work with a do/end block. Perhaps you meant with_external_synths" if block
        __thread_locals.set(:sonic_pi_mod_sound_use_external_synths, v)
      end


      def use_timing_warnings(v, &block)
        raise "use_timing_warnings does not work with a do/end block. Perhaps you meant with_timing_warnings" if block
        __thread_locals.set(:sonic_pi_mod_sound_disable_timing_warnings, !v)
      end




      def with_timing_warnings(v, &block)
        raise "with_timing_warnings requires a do/end block. Perhaps you meant use_timing_warnings" unless block
        current = __thread_locals.get(:sonic_pi_mod_sound_disable_timing_warnings)
        __thread_locals.set(:sonic_pi_mod_sound_disable_timing_warnings, !v)
        res = block.call
        __thread_locals.set(:sonic_pi_mod_sound_disable_timing_warnings, current)
        res
      end


      def use_sample_bpm(sample_name, *args)
        args_h = resolve_synth_opts_hash_or_array(args)
        num_beats = args_h[:num_beats] || 1

        # Don't use sample_duration as that is stretched to the current
        # bpm!
        scaling = __thread_locals.get(:sonic_pi_spider_arg_bpm_scaling)
        __thread_locals.set(:sonic_pi_spider_arg_bpm_scaling, false)
        sd = sample_duration(sample_name, *args)
        __thread_locals.set(:sonic_pi_spider_arg_bpm_scaling, scaling)
        use_bpm(num_beats * (60.0 / sd))
      end
      doc name:           :use_sample_bpm,
          arg_kinds:     [:sample],
          introduced:     Version.new(2,1,0),
          summary:        "Sample-duration-based bpm modification",
          usage_example:  "use_sample_bpm :loop_amen",
          doc:            "Modify bpm so that sleeping for 1 will sleep for the duration of the sample.",
          args:           [[:string_or_number, :sample_name_or_duration]],
          opts:           {:num_beats => "The number of beats within the sample. By default this is 1."},
          accepts_block:  false,
          examples:       ["use_sample_bpm :loop_amen  #Set bpm based on :loop_amen duration

live_loop :dnb do
  sample :bass_dnb_f
  sample :loop_amen
  sleep 1                  #`sleep`ing for 1 actually sleeps for duration of :loop_amen
end",
        "
use_sample_bpm :loop_amen, num_beats: 4  # Set bpm based on :loop_amen duration
                                         # but also specify that the sample duration
                                         # is actually 4 beats long.

live_loop :dnb do
  sample :bass_dnb_f
  sample :loop_amen
  sleep 4                  #`sleep`ing for 4 actually sleeps for duration of :loop_amen
                           # as we specified that the sample consisted of
                           # 4 beats
end"]




      def with_sample_bpm(sample_name, *args, &block)
        raise "with_sample_bpm must be called with a do/end block" unless block
        args_h = resolve_synth_opts_hash_or_array(args)
        num_beats = args_h[:num_beats] || 1
        # Don't use sample_duration as that is stretched to the current
        # bpm!
        sd = sample_buffer(sample_name).duration
        with_bpm(num_beats * (60.0 / sd), &block)
      end
      doc name:           :with_sample_bpm,
          arg_kinds:     [:sample],
          introduced:     Version.new(2,1,0),
          summary:        "Block-scoped sample-duration-based bpm modification",
          usage_example:  "with_sample_bpm :loop_amen do ... end",
          doc:            "Block-scoped modification of bpm so that sleeping for 1 will sleep for the duration of the sample.",
          args:           [[:string_or_number, :sample_name_or_duration]],
          opts:           {:num_beats => "The number of beats within the sample. By default this is 1."},
          accepts_block:  true,
          requires_block: true,
          examples:       ["
live_loop :dnb do
  with_sample_bpm :loop_amen do #Set bpm based on :loop_amen duration
    sample :bass_dnb_f
    sample :loop_amen
    sleep 1                     #`sleep`ing for 1 sleeps for duration of :loop_amen
  end
end",
        "live_loop :dnb do
  with_sample_bpm :loop_amen, num_beats: 4 do # Set bpm based on :loop_amen duration
                                              # but also specify that the sample duration
                                              # is actually 4 beats long.
    sample :bass_dnb_f
    sample :loop_amen
    sleep 4                     #`sleep`ing for 4 sleeps for duration of :loop_amen
                                # as we specified that the sample consisted of
                                # 4 beats
  end
end"]




      def use_arg_bpm_scaling(bool, &block)
        raise "use_arg_bpm_scaling does not work with a block. Perhaps you meant with_arg_bpm_scaling" if block
        __thread_locals.set(:sonic_pi_spider_arg_bpm_scaling, bool)
      end
      doc name:           :use_arg_bpm_scaling,
          introduced:     Version.new(2,0,0),
          summary:        "Enable and disable BPM scaling",
          usage_example:  "use_arg_bpm_scaling false",
          doc:            "Turn synth argument bpm scaling on or off for the current thread. This is on by default. Note, using `rt` for args will result in incorrect times when used after turning arg bpm scaling off.",
          args:           [[:bool, :boolean]],
          opts:           nil,
          accepts_block:  false,
          examples:       ["
use_bpm 120
play 50, release: 2 # release is actually 1 due to bpm scaling
sleep 2             # actually sleeps for 1 second
use_arg_bpm_scaling false
play 50, release: 2 # release is now 2
sleep 2             # still sleeps for 1 second",

        "                       # Interaction with rt
use_bpm 120
play 50, release: rt(2) # release is 2 seconds
sleep rt(2)             # sleeps for 2 seconds
use_arg_bpm_scaling false
play 50, release: rt(2) # ** Warning: release is NOT 2 seconds! **
sleep rt(2)             # still sleeps for 2 seconds"]





      def with_arg_bpm_scaling(bool, &block)
        raise "with_arg_bpm_scaling must be called with a do/end block. Perhaps you meant use_arg_bpm_scaling" unless block
        current_scaling = __thread_locals.get(:sonic_pi_spider_arg_bpm_scaling)

        __thread_locals.set(:sonic_pi_spider_arg_bpm_scaling, bool)
        res = block.call
        __thread_locals.set(:sonic_pi_spider_arg_bpm_scaling, current_scaling)
        res
      end
      doc name:           :with_arg_bpm_scaling,
          introduced:     Version.new(2,0,0),
          summary:        "Block-level enable and disable BPM scaling",
          usage_example:  "with_arg_bpm_scaling false do ... end",
          doc:            "Turn synth argument bpm scaling on or off for the supplied block. Note, using `rt` for args will result in incorrect times when used within this block.",
          args:           [[:bool, :boolean]],
          opts:           nil,
          accepts_block:  true,
          requires_block: true,
          examples:       ["use_bpm 120
play 50, release: 2   # release is actually 1 due to bpm scaling
sleep 2               # actually sleeps for 1 second
with_arg_bpm_scaling false do
  play 50, release: 2 # release is now 2
  sleep 2             # still sleeps for 1 second
end",

        "                         # Interaction with rt
use_bpm 120
play 50, release: rt(2)   # release is 2 seconds
sleep rt(2)               # sleeps for 2 seconds
with_arg_bpm_scaling false do
  play 50, release: rt(2) # ** Warning: release is NOT 2 seconds! **
  sleep rt(2)             # still sleeps for 2 seconds
end"]


      # ── Tracks ─────────────────────────────────────────────────────────────
      #
      # A track is a named lane through the plugin host: a chain of VST3 or
      # CLAP plugins, made and arranged in the Tracks panel, that code only
      # ever names. Audio reaches a track with `with_send`, an instrument on
      # it takes the events a MIDI synth would - `track_midi` is `midi` for
      # the track set by `use_track` (or named with `track:`) - and the track
      # is heard on the main mix unless `live_track` has taken it somewhere
      # else (a with_fx, say).
      #
      # Names are resolved by the engine on every event, so a track renamed in
      # the panel keeps working for code that names it by the new name and
      # errors clearly for the old one; the channels behind `live_track` and
      # `with_send` come from the studio's registry (studio.rb), which the
      # engine keeps current.

      def live_track(*params)
        Plugins.require!(:live_track)
        args, opts = split_params_and_merge_opts_array(params)
        # The name comes first, as live_audio's does, unless it is given as
        # track: or left to use_track; `live_track :stop` stops the current one.
        named = !opts.key?(:track) && (args[0].is_a?(Symbol) || args[0].is_a?(String)) && args[0] != :stop
        rest  = named ? args[1..-1] : args
        stopping = !rest.empty? && (rest[0].nil? || rest[0] == :stop)
        name = __track_name!(opts, :live_track, named ? args[0] : nil, check: !stopping)
        # Keyed apart from live_audio so `live_track :foo` and `live_audio :foo`
        # are two streams, as link_audio keys its own.
        id = [:track, name]

        if stopping
          res = @mod_sound_studio.kill_live_synth(id)
          # Code asked for the stream to go while code still runs: the
          # track is handed straight back to the main mix.
          # track_info, not track_id: the name was not checked above, and
          # stopping a stream of a track that has gone is not an error.
          t = @mod_sound_studio.track_info(name)
          @mod_sound_studio.track_monitor_release(t[:id]) if t
          return res
        end

        synth_name = "sonic-pi-live_audio_stereo"
        info = Synths::SynthInfo.get_info(synth_name.to_sym)
        synth_name = info ? info.scsynth_name : synth_name

        opts = opts.dup
        opts.delete(:stereo)
        opts.delete(:input)
        opts.delete(:track)
        # The stream's own opts are the synth's; the rest are the track's
        # plugin parameters, set as the stream starts.
        own = [:on, :stereo, :input] + (info ? info.arg_info.keys : [:amp, :pan])
        plugin_opts = opts.reject { |k, _| own.include?(k) }
        opts = opts.select { |k, _| own.include?(k) }
        will_trigger = !opts.key?(:on) || truthy?(opts[:on])
        track_id = nil
        if will_trigger
          opts[:input] = @mod_sound_studio.track_return_channel(name)
          track_id = @mod_sound_studio.track_id(name)
          __track_set_params(name, plugin_opts)
        end

        unless __thread_locals.get(:sonic_pi_mod_sound_synth_silent)
          shown = opts.reject { |k, _| k == :input }.merge(plugin_opts)
          __delayed_message "live_track :#{name}#{shown.empty? ? "" : ", #{arg_h_pp(shown)}"}"
        end

        # The track is heard on the main mix until a live_track takes it
        # (studio.rb, track monitors). This one takes it now, and the
        # stream is its: when Stop kills it the track falls silent rather
        # than switching to the main mix, until something next plays or
        # sends into the track. The :stop branch above is the one way the
        # track is handed straight back.
        @mod_sound_studio.track_monitor_claim(track_id) if track_id
        node = trigger_live_synth(synth_name, opts, current_group, info, false, current_out_bus, false, :tail, id)
        if track_id && node.respond_to?(:on_destroyed)
          stud = @mod_sound_studio
          node.on_destroyed(:sonic_pi_track_monitor) { stud.track_monitor_park(track_id) }
        end
        node
      end
      doc name:           :live_track,
          introduced:     Version.new(6,0,0),
          needs:          :plugins,
          summary:        "A named audio stream live from a track",
          usage_example:  "live_track :surge",
          args:           [[:name, :symbol]],
          arg_kinds:     [:track],
          returns:        :SynthNode,
          opts:           {:amp => "Amplitude of the stream (default 1)",
                           :pan => "Stereo position of the stream (default 0)",
                           :track => "The track, instead of naming it first"},
          accepts_block:  false,
          args_size:      0,
          opts_keys:      [:amp, :pan],
          doc:            "Brings the output of a track into the current FX context, as `live_audio` brings a soundcard input. A track is made and arranged in the Tracks panel; here it is only named - first, as `live_audio` names its stream, or by `track:`, or not at all after `use_track`.

Any other opt is a parameter of a plugin on the track, by its key: the plugin's own name for it in lower case with underscores between the words, so Surge's \"Filter 1 Cutoff\" is `filter_1_cutoff:`. The value is in the range the plugin reports - 0 to 1 for many, Surge XT among them - and one outside it is refused. The editor's autocompletion lists them with their ranges once the track's plugins are running.

Like `live_audio`, only one `live_track` of a given name exists at a time: calling it again moves the existing stream into the current FX context rather than starting a second one, so you can live code the FX around a track. Stop it with `live_track :name, :stop`.

A track is heard on the main mix as soon as it exists, so you do not need `live_track` to hear one: `track_midi` on an instrument, or `with_send` into an effect, sounds on its own. `live_track` is for taking the track somewhere else - into a `with_fx`, or under an `amp:` and `pan:` of your own. Once it has the track, the track's audio is its: it is heard only through the `live_track`, and when Stop ends the run the audio stops with it - a plugin still ringing or sequencing is not heard until something next plays or sends into the track, which puts it back on the main mix. `live_track :name, :stop` hands the track straight back to the main mix while your code goes on.",
          examples:       ["
with_fx :reverb do
  live_track :surge              # move the track's audio into a reverb
end

use_track :surge
live_loop :keys do
  track_midi :e3, sustain: 1
  sleep 1
end",
        "
live_track :surge, amp: 0.5, pan: -1   # quieter, and on the left",
        "
live_track :surge, filter_1_cutoff: 0.3    # and set a parameter of the plugin as it starts",
        "
live_track :surge, :stop         # hand the track back to the main mix"]


      def with_send(*params, &block)
        Plugins.require!(:with_send)
        raise ArgumentError, "with_send must be called with a do/end block" unless block
        args, opts = split_params_and_merge_opts_array(params)
        named = !opts.key?(:track) && (args[0].is_a?(Symbol) || args[0].is_a?(String))
        name = __track_name!(opts, :with_send, named ? args[0] : nil)
        @mod_sound_studio.track_touched(name)
        # Routing only. A track's plugins are shared state - set from the
        # panel, from track_control, by every block that sends to it - so
        # setting them as a side effect of routing would have two blocks on
        # one track quietly fighting over a knob.
        extra = opts.keys - [:amp, :mix, :track]
        unless extra.empty?
          raise "with_send takes amp:, mix: and track:, not #{extra.map(&:inspect).join(", ")}. A plugin's parameter is set with track_control - track_control #{extra.first}: 0.5 - before the block."
        end
        amp = opts.fetch(:amp, 1).to_f
        # mix: is with_fx's word for the same question - how much of this is
        # the effect and how much the original - and takes with_fx's default:
        # 1, wholly through the track. What goes to the track is amp * mix;
        # what stays is 1 - mix, so mix: 0.5 is both at half and mix: 0 sends
        # nothing at all.
        mix  = opts.fetch(:mix, 1).to_f.min(0).max(1)
        sent = amp * mix
        kept = 1 - mix
        # The block's audio leaves through sound_out_stereo, which puts
        # pre_amp * input on its output channels and passes amp * pre_amp *
        # input on downstream (etc/synthdefs .../fx.clj). So the send level
        # is pre_amp and the kept level is amp * pre_amp; dividing gives the
        # amp that makes them what was asked for. At a send of zero there is
        # nothing to divide by and nothing to send: the block runs through a
        # plain level instead.
        if sent <= 0
          return with_fx(:level, amp: kept, &block)
        end
        output = @mod_sound_studio.track_send_channel(name)
        unless __thread_locals.get(:sonic_pi_mod_sound_synth_silent)
          __delayed_message "with_send :#{name}, amp: #{amp}, mix: #{mix}"
        end
        with_fx(:sound_out_stereo, output: output, pre_amp: sent, amp: kept / sent, &block)
      end
      doc name:           :with_send,
          introduced:     Version.new(6,0,0),
          needs:          :plugins,
          summary:        "Send the block's audio to a track",
          usage_example:  "with_send :verb do ... end",
          args:           [[:name, :symbol]],
          arg_kinds:     [:track],
          opts:           {:amp  => "Level sent to the track, 0 for none (default 1)",
                           :mix  => "How much of the block is heard through the track and how much as itself, as with_fx's mix: 1 (the default) wholly through the track, 0 wholly as itself and nothing sent, 0.5 both at half",
                           :track => "The track, instead of naming it first"},
          accepts_block:  true,
          requires_block: true,
          doc:            "Everything played inside the block is sent to the named track, at `amp:`, where its chain of plugins runs on it, and the track's output is what you hear - on the main mix, or wherever `live_track` has put it. `mix:` is `with_fx`'s question asked of a track: at 1, the default, the block is heard only through the track and a plugin's own balance of dry and wet is the plugin's to set; at 0.5 the block is heard as itself at half and sent at half; at 0 nothing is sent.

A track is made and arranged in the Tracks panel; here it is only named - first, or by `track:`, or not at all after `use_track`. The block's audio is copied to the track rather than handed over to it, which is what lets several blocks share one reverb.

This routes and nothing more: the track's plugins are set with `track_control`, which can go before the block or anywhere else, because a track's knobs belong to the track and not to any one block sending to it.",
          examples:       ["
with_send :verb do               # the drums, heard through a track carrying a reverb plugin
  sample :loop_amen
end",
        "
with_send :verb, mix: 0.5 do     # half of it through the reverb, half as it is
  play :e3
end",
        "
live_loop :drums do
  with_send :crush, amp: (line 0, 1, steps: 8).tick do  # ride the send level
    sample :bd_haus
  end
  sleep 1
end",
        "
track_control decay_time: 4, track: :verb   # the track's plugins are set separately
with_send :verb do
  play :e3
end"]


      def use_track(name, *args, &block)
        Plugins.require!(:use_track)
        raise ArgumentError, "use_track does not accept opts such as #{arg_h_pp(resolve_synth_opts_hash_or_array(args))}." unless args.empty?
        raise ArgumentError, "use_track does not work with a do/end block. Perhaps you meant with_track" if block
        __set_current_track!(name, :use_track)
        nil
      end
      doc name:           :use_track,
          introduced:     Version.new(6,0,0),
          needs:          :plugins,
          summary:        "Use the named track from now on",
          usage_example:  "use_track :surge",
          args:           [[:name, :symbol]],
          arg_kinds:     [:track],
          opts:           nil,
          accepts_block:  false,
          doc:            "Sets the track that `track_midi`, `track_control` and the rest of the `track_*` functions act on from here on, in this thread and the live loops started from it - as `use_synth` sets the synth for `play`. A track is made in the Tracks panel; here it is only named, and a name the panel does not have is an error. Any of them can still reach another track with `track:`.",
          examples:       ["
use_track :surge
track_midi :e3, sustain: 1          # on surge
track_control filter_1_cutoff: 0.4  # also on surge",
        "
use_track :surge
live_loop :keys do
  track_midi :e3, sustain: 1               # the live loop keeps the track it was started with
  track_midi :e2, sustain: 1, track: :bass  # and can reach another
  sleep 2
end"]


      def with_track(name, *args, &block)
        Plugins.require!(:with_track)
        raise ArgumentError, "with_track does not accept opts such as #{arg_h_pp(resolve_synth_opts_hash_or_array(args))}." unless args.empty?
        raise ArgumentError, "with_track must be called with a do/end block. Perhaps you meant use_track" unless block
        orig = __thread_locals.get(:sonic_pi_mod_sound_current_track)
        __set_current_track!(name, :with_track)
        begin
          block.call
        ensure
          __thread_locals.set(:sonic_pi_mod_sound_current_track, orig)
        end
      end
      doc name:           :with_track,
          introduced:     Version.new(6,0,0),
          needs:          :plugins,
          summary:        "Use the named track for the block",
          usage_example:  "with_track :surge do ... end",
          args:           [[:name, :symbol]],
          arg_kinds:     [:track],
          opts:           nil,
          accepts_block:  true,
          requires_block: true,
          doc:            "Sets the track that `track_midi`, `track_control` and the rest of the `track_*` functions act on inside the block, as `with_synth` sets the synth for `play`; afterwards the track is what it was before.",
          examples:       ["
use_track :surge
with_track :bass do
  track_midi :e2, sustain: 2     # on bass
end
track_midi :e4, sustain: 1       # on surge again"]


      def current_track
        Plugins.require!(:current_track)
        t = __thread_locals.get(:sonic_pi_mod_sound_current_track)
        t ? t.to_sym : nil
      end
      doc name:           :current_track,
          introduced:     Version.new(6,0,0),
          needs:          :plugins,
          summary:        "Get the current track",
          usage_example:  "current_track",
          args:           [],
          returns:        :symbol,
          opts:           nil,
          accepts_block:  false,
          doc:            "The name of the track the `track_*` functions act on, set by `use_track` or `with_track`; nil when none has been set.",
          examples:       ["
use_track :surge
puts current_track   # :surge"]


      def track_midi(*params)
        Plugins.require!(:track_midi)
        name, args, opts = __track_split(params, :track_midi)
        n, vel = *args
        return __track_rest(:track_midi, name) if rest?(n)
        n   = __track_note(n, opts)
        vel = __resolve_midi_velocity(vel, opts)
        sus = opts.fetch(:sustain, 1).to_f
        rel = opts.fetch(:release_velocity, 127)
        ch  = __track_channel(opts)
        plugin_opts = __track_plugin_opts(opts, [:sustain, :release_velocity])
        if truthy?(opts.fetch(:on, 1))
          __track_set_params(name, plugin_opts)
          @mod_sound_studio.server.track_note_on(name, n, vel, ch)
          time_warp sus - 0.01 do
            @mod_sound_studio.server.track_note_off(name, n, rel, ch)
          end
          __track_message "track_midi #{n}, #{vel}, sustain: #{sus}, channel: #{ch}#{__track_opts_pp(plugin_opts)}, track: :#{name}"
        else
          __track_message "track_midi #{n}, #{vel}, sustain: #{sus}, channel: #{ch}#{__track_opts_pp(plugin_opts)}, track: :#{name}, on: 0"
        end
        nil
      end
      doc name:           :track_midi,
          introduced:     Version.new(6,0,0),
          needs:          :plugins,
          summary:        "Play a note on a track's instrument",
          usage_example:  "track_midi :e3, sustain: 0.3",
          args:           [[:note, :number], [:velocity, :number]],
          arg_kinds:     [:note],
          returns:        :nil,
          opts:           {sustain: "Duration of the note in beats (default 1)",
                           vel:     "Velocity as a MIDI number, 0->127 (default 127)",
                           vel_f:   "Velocity as a float, 0->1",
                           channel: "Which of the track's instruments hear it, 1->16 (default 1). Every instrument does unless it has been set to listen on one channel in the Tracks panel; then only those on that channel do.",
                           track:   "The track to play, instead of the current one from use_track",
                           on:      "If specified and false/nil/0 will stop the note being sent. (Ensures all opts are evaluated in this call regardless of value)."},
          accepts_block:  false,
          doc:            "Sends a note on to the instrument on the current track, then a note off after `sustain:` beats - `midi` for a track instead of a MIDI port. The track is set by `use_track` or `with_track`, or named here with `track:`; it is made in the Tracks panel. Lands on the beat with everything else Sonic Pi plays, and co-operates with `time_warp`.

The note reaches every instrument on the track, in chain order. A track with more than one instrument can share them out: set an instrument's channel on its device in the Tracks panel and it takes only the notes sent with that `channel:` - the way a rack in a DAW addresses one instrument of several. The track is heard on the main mix as it is, or wherever `live_track` puts it.

Any other opt is a parameter of a plugin on the track, set just before the note, by its key: the plugin's own name for it in lower case with underscores between the words, so Surge's \"Filter 1 Cutoff\" is `filter_1_cutoff:`; a name two plugins share goes to the first, and the key under the plugin's own name - `surge_xt_effects_mix:` - to the other. The value is in the range the plugin reports - 0 to 1 for many, Surge XT among them - and one outside it is refused; it stays set - a parameter is the plugin's state, not the note's. The editor's autocompletion lists them with their ranges once the track's plugins are running; a parameter whose key is one of this function's own opts is reached by `track_control` with its full name instead.",
          examples:       ["
use_track :surge
live_loop :arp do
  track_midi (octs :e1, 3).tick, sustain: 0.2
  sleep 0.25
end",
        "
track_midi :e3, vel_f: 0.5, channel: 2, sustain: 4, track: :surge",
        "
use_track :surge
live_loop :sweep do
  track_midi :e2, sustain: 0.4, filter_1_cutoff: (range 0.2, 0.8, 0.05).tick   # a plugin parameter with each note
  sleep 0.5
end"]


      def track_midi_note_on(*params)
        Plugins.require!(:track_midi_note_on)
        name, args, opts = __track_split(params, :track_midi_note_on)
        n, vel = *args
        return __track_rest(:track_midi_note_on, name) if rest?(n)
        n   = __track_note(n, opts)
        vel = __resolve_midi_velocity(vel, opts)
        ch  = __track_channel(opts)
        plugin_opts = __track_plugin_opts(opts, [])
        if truthy?(opts.fetch(:on, 1))
          __track_set_params(name, plugin_opts)
          @mod_sound_studio.server.track_note_on(name, n, vel, ch)
          __track_message "track_midi_note_on #{n}, #{vel}, channel: #{ch}#{__track_opts_pp(plugin_opts)}, track: :#{name}"
        else
          __track_message "track_midi_note_on #{n}, #{vel}, channel: #{ch}#{__track_opts_pp(plugin_opts)}, track: :#{name}, on: 0"
        end
        nil
      end
      doc name:           :track_midi_note_on,
          introduced:     Version.new(6,0,0),
          needs:          :plugins,
          summary:        "Start a note on a track's instrument",
          usage_example:  "track_midi_note_on :e3, 100",
          args:           [[:note, :number], [:velocity, :number]],
          arg_kinds:     [:note],
          returns:        :nil,
          opts:           {vel:     "Velocity as a MIDI number, 0->127 (default 127)",
                           vel_f:   "Velocity as a float, 0->1",
                           channel: "Which of the track's instruments hear it, 1->16 (default 1). Every instrument does unless it has been set to listen on one channel in the Tracks panel; then only those on that channel do.",
                           track:   "The track, instead of the current one from use_track",
                           on:      "If specified and false/nil/0 will stop the note being sent."},
          accepts_block:  false,
          doc:            "Starts a note on the instrument on the current track and leaves it sounding, as `midi_note_on` does on a MIDI port. Release it with `track_midi_note_off`. Use `track_midi` when the duration is known up front.",
          examples:       ["
use_track :surge
track_midi_note_on :c4
sleep 4
track_midi_note_off :c4"]


      def track_midi_note_off(*params)
        Plugins.require!(:track_midi_note_off)
        name, args, opts = __track_split(params, :track_midi_note_off)
        n, vel = *args
        return __track_rest(:track_midi_note_off, name) if rest?(n)
        n   = __track_note(n, opts)
        vel = __resolve_midi_velocity(vel, opts)
        ch  = __track_channel(opts)
        if truthy?(opts.fetch(:on, 1))
          @mod_sound_studio.server.track_note_off(name, n, vel, ch)
          __track_message "track_midi_note_off #{n}, #{vel}, channel: #{ch}, track: :#{name}"
        else
          __track_message "track_midi_note_off #{n}, #{vel}, channel: #{ch}, track: :#{name}, on: 0"
        end
        nil
      end
      doc name:           :track_midi_note_off,
          introduced:     Version.new(6,0,0),
          needs:          :plugins,
          summary:        "Stop a note on a track's instrument",
          usage_example:  "track_midi_note_off :e3",
          args:           [[:note, :number], [:release_velocity, :number]],
          arg_kinds:     [:note],
          returns:        :nil,
          opts:           {vel:     "Release velocity as a MIDI number, 0->127 (default 127)",
                           vel_f:   "Release velocity as a float, 0->1",
                           channel: "Which of the track's instruments hear it, 1->16 (default 1). Every instrument does unless it has been set to listen on one channel in the Tracks panel; then only those on that channel do.",
                           track:   "The track, instead of the current one from use_track",
                           on:      "If specified and false/nil/0 will stop the note off being sent."},
          accepts_block:  false,
          doc:            "Releases a note started with `track_midi_note_on`.",
          examples:       ["
use_track :surge
track_midi_note_on :c4
sleep 4
track_midi_note_off :c4"]


      def track_midi_cc(*params)
        Plugins.require!(:track_midi_cc)
        name, args, opts = __track_split(params, :track_midi_cc)
        num, val = *args
        return __track_rest(:track_midi_cc, name) if rest?(num)
        num = note(num).round.min(0).max(127)
        val = __resolve_midi_val(val, opts)
        ch  = __track_channel(opts)
        if truthy?(opts.fetch(:on, 1))
          @mod_sound_studio.server.track_cc(name, num, val, ch)
          __track_message "track_midi_cc #{num}, #{val}, channel: #{ch}, track: :#{name}"
        else
          __track_message "track_midi_cc #{num}, #{val}, channel: #{ch}, track: :#{name}, on: 0"
        end
        nil
      end
      doc name:           :track_midi_cc,
          introduced:     Version.new(6,0,0),
          needs:          :plugins,
          summary:        "Send a MIDI control change to a track",
          usage_example:  "track_midi_cc 1, 64",
          args:           [[:control, :number], [:value, :number]],
          returns:        :nil,
          opts:           {val:     "Value as a MIDI number, 0->127 (default 127)",
                           val_f:   "Value as a float, 0->1",
                           channel: "Which of the track's instruments hear it, 1->16 (default 1). Every instrument does unless it has been set to listen on one channel in the Tracks panel; then only those on that channel do.",
                           track:   "The track, instead of the current one from use_track",
                           on:      "If specified and false/nil/0 will stop the message being sent."},
          accepts_block:  false,
          doc:            "Sends a control change to every plugin on the current track, as `midi_cc` sends one to a MIDI port. What a controller number does is the plugin's business - for a parameter by name use `track_control`.",
          examples:       ["
use_track :surge
track_midi_cc 1, val_f: 0.5    # mod wheel to halfway"]


      def track_midi_pitch_bend(*params)
        Plugins.require!(:track_midi_pitch_bend)
        name, args, opts = __track_split(params, :track_midi_pitch_bend)
        delta = args[0]
        return __track_rest(:track_midi_pitch_bend, name) if rest?(delta)
        delta, delta_midi = __resolve_midi_deltas(delta, opts)
        ch = __track_channel(opts)
        if truthy?(opts.fetch(:on, 1))
          @mod_sound_studio.server.track_pitch_bend(name, delta * 2.0 - 1.0, ch)
          __track_message "track_midi_pitch_bend #{delta}, channel: #{ch}, track: :#{name}"
        else
          __track_message "track_midi_pitch_bend #{delta}, channel: #{ch}, track: :#{name}, on: 0"
        end
        nil
      end
      doc name:           :track_midi_pitch_bend,
          introduced:     Version.new(6,0,0),
          needs:          :plugins,
          summary:        "Send a pitch bend to a track",
          usage_example:  "track_midi_pitch_bend 0.75",
          args:           [[:delta, :float01]],
          returns:        :nil,
          opts:           {delta:      "Bend as a float 0->1, 0.5 at rest (default 0.5)",
                           delta_midi: "Bend as a MIDI number 0->16383, 8192 at rest",
                           channel:    "Which of the track's instruments hear it, 1->16 (default 1): those set to listen on that channel in the Tracks panel, or all of them when none is.",
                           track:      "The track, instead of the current one from use_track",
                           on:         "If specified and false/nil/0 will stop the message being sent."},
          accepts_block:  false,
          doc:            "Sends a pitch bend to every plugin on the current track, as `midi_pitch_bend` sends one to a MIDI port: 0.5 is no bend, 0 is all the way down and 1 all the way up.",
          examples:       ["
use_track :surge
track_midi_note_on :e3
(line 0.5, 1, steps: 20).each do |d|
  track_midi_pitch_bend d
  sleep 0.1
end
track_midi_note_off :e3"]


      def track_midi_all_notes_off(*params)
        Plugins.require!(:track_midi_all_notes_off)
        name, _args, opts = __track_split(params, :track_midi_all_notes_off)
        if truthy?(opts.fetch(:on, 1))
          @mod_sound_studio.server.track_all_notes_off(name)
          __track_message "track_midi_all_notes_off track: :#{name}"
        else
          __track_message "track_midi_all_notes_off track: :#{name}, on: 0"
        end
        nil
      end
      doc name:           :track_midi_all_notes_off,
          introduced:     Version.new(6,0,0),
          needs:          :plugins,
          summary:        "Release every note on a track",
          usage_example:  "track_midi_all_notes_off",
          args:           [],
          returns:        :nil,
          opts:           {track: "The track, instead of the current one from use_track",
                           on:    "If specified and false/nil/0 will stop the message being sent."},
          accepts_block:  false,
          doc:            "Releases every note sounding on every instrument on the current track, on every channel, as `midi_all_notes_off` does on a MIDI port. The way out of a note whose `track_midi_note_off` got lost.",
          examples:       ["
use_track :surge
track_midi_all_notes_off",
        "
track_midi_all_notes_off track: :surge"]


      def track_control(*params)
        Plugins.require!(:track_control)
        name, args, opts = __track_split(params, :track_control)
        param, value = *args
        plugin_opts = opts.reject { |k, _| k == :on }
        if param.nil? && plugin_opts.empty?
          raise "track_control needs a parameter and a value: track_control filter_1_cutoff: 0.5 - or by the plugin's own spelling, track_control \"Filter 1 Cutoff\", 0.5"
        end
        raise "track_control needs a value after the parameter name: track_control #{param.inspect}, 0.5" if param && value.nil?
        head = param ? "#{param.to_s.inspect}, #{value}" : ""
        shown = "#{head}#{__track_opts_pp(plugin_opts)}".sub(/\A, /, "")
        if truthy?(opts.fetch(:on, 1))
          __track_set_param(name, param, value) if param
          __track_set_params(name, plugin_opts)
          __track_message "track_control #{shown}, track: :#{name}"
        else
          __track_message "track_control #{shown}, track: :#{name}, on: 0"
        end
        nil
      end
      doc name:           :track_control,
          introduced:     Version.new(6,0,0),
          needs:          :plugins,
          summary:        "Set plugin parameters on a track",
          usage_example:  "track_control filter_1_cutoff: 0.5",
          args:           [[:parameter, :string], [:value, :number]],
          returns:        :nil,
          opts:           {track: "The track, instead of the current one from use_track",
                           on:    "If specified and false/nil/0 will stop the message being sent."},
          accepts_block:  false,
          doc:            "Sets parameters of the plugins on the current track, without a note - the track from `use_track` or `with_track`, or the one named with `track:`. Each opt is a parameter by its key: the plugin's own name for it in lower case with underscores between the words, so Surge's \"Filter 1 Cutoff\" is `filter_1_cutoff:`. A parameter can also be given by the plugin's own spelling as a string, then its value - the way to reach one whose key is taken by `on:` or `track:`. Either way it goes to the first plugin in the chain that has it; when two plugins share a name, the key under the plugin's own name reaches the other - `surge_xt_effects_mix:` for the Mix on Surge XT Effects when a Valhalla before it has one too. The value is in the range the plugin reports, which for many plugins - Surge XT among them - is 0 to 1 for every parameter whatever its window shows; a value outside the range is refused rather than clamped, so a sweep cannot quietly pin a knob at one end. The names, keys and ranges are shown in the Tracks panel and by the editor's autocompletion. Lands on the beat, so it can be sequenced like a note.

Names match exactly first, then without regard to case, then by key.",
          examples:       ["
use_track :verb
live_loop :sweep do
  track_control mix: (range 0, 1, 0.1).tick
  sleep 0.5
end",
        "
track_control filter_1_cutoff: 0.4, filter_1_resonance: 0.7, track: :surge   # several at once, on a named track",
        "
use_track :surge
track_control \"Filter 1 Cutoff\", 0.4    # by the plugin's own spelling"]


      def tracks
        Plugins.require!(:tracks)
        @mod_sound_studio.track_names.map(&:to_sym).ring
      end
      doc name:           :tracks,
          introduced:     Version.new(6,0,0),
          needs:          :plugins,
          summary:        "The names of the tracks",
          usage_example:  "puts tracks",
          args:           [],
          returns:        :ring,
          opts:           nil,
          accepts_block:  false,
          doc:            "A ring of the names of the tracks made in the Tracks panel, in the order shown there - the names `use_track`, `live_track`, `with_send` and `track:` take.",
          examples:       ["
with_fx :reverb do
  tracks.each do |t|
    live_track t            # every track into one reverb
  end
end"]


      # The track a verb acts on: `track:` if given, else the name in front
      # for the two verbs that take one, else the current track. A name the
      # engine does not know is dropped on its audio thread without a word;
      # refuse it here, with the names that exist.
      def __track_name!(opts, fn, positional = nil, check: true)
        name = opts[:track] || positional || __thread_locals.get(:sonic_pi_mod_sound_current_track)
        if name.nil?
          raise "#{fn} needs a track: use_track :surge first, or pass track: :surge"
        end
        unless name.is_a?(Symbol) || name.is_a?(String)
          raise "#{fn} needs a track name as a Symbol or String, got #{name.inspect}"
        end
        @mod_sound_studio.track_lookup!(name) if check
        name.to_s
      end

      def __set_current_track!(name, fn)
        unless name.is_a?(Symbol) || name.is_a?(String)
          raise ArgumentError, "#{fn} needs a track name as a Symbol or String, got #{name.inspect}"
        end
        @mod_sound_studio.track_lookup!(name)
        __thread_locals.set(:sonic_pi_mod_sound_current_track, name.to_sym)
      end

      # For the functions that play or send into a track (track_midi and
      # kin, track_control, with_send): a track parked by Stop is heard
      # again. Choosing a track - use_track, live_track - is not touching
      # it, so a run that names a track and then takes it with live_track
      # never has it on the main mix in between.
      def __track_split(params, fn)
        args, opts = split_params_and_merge_opts_array(params)
        name = __track_name!(opts, fn)
        @mod_sound_studio.track_touched(name)
        [name, args, opts.reject { |k, _| k == :track }]
      end

      def __track_note(n, opts)
        n = normalise_transpose_and_tune_note_from_args(n, opts)
        n.round.min(0).max(127)
      end

      # Tracks take a single channel, 1-based as a MIDI user counts.
      def __track_channel(opts)
        (opts[:channel] || opts[:chan] || 1).to_i.min(1).max(16)
      end

      # The opts a note verb does not take itself are plugin parameters.
      # What every note verb takes; `extra` is what this one adds.
      TRACK_NOTE_OPTS = [:vel, :vel_f, :velocity, :velocity_f, :channel, :chan, :on, :note].freeze
      def __track_plugin_opts(opts, extra)
        own = TRACK_NOTE_OPTS + extra
        opts.reject { |k, _| own.include?(k) }
      end

      # Set each plugin parameter, by key or name, at the current time -
      # ahead of whatever the verb sends next, so a note lands on a plugin
      # already set. An unknown one is refused with the names that exist.
      def __track_set_params(name, plugin_opts)
        plugin_opts.each { |k, v| __track_set_param(name, k, v) }
      end

      # One parameter, by key or by the plugin's own name, checked against
      # the range the plugin reports before it goes. Refused rather than
      # clamped, as `play cutoff: 200` is: a value past the end of the range
      # would sit at the end, and so would every later value past it - a knob
      # that has stopped moving under a sweep that sounds like it is working
      # (Surge XT reports 0..1 for every parameter, so `line 3, 120` pinned
      # its cutoff open and the editor's knob never moved again).
      def __track_set_param(name, key, value)
        param, handle, min, max = @mod_sound_studio.track_param_lookup!(name, key)
        v = value.to_f
        if min && max && (v < min || v > max)
          raise "#{param.inspect} on track :#{name} takes a value between #{min} and #{max}, not #{value}. Every parameter's range is on its device in the Tracks panel."
        end
        @mod_sound_studio.server.track_param(name, param.to_s, v, nil, handle)
      end

      def __track_opts_pp(plugin_opts)
        plugin_opts.empty? ? "" : ", #{arg_h_pp(plugin_opts)}"
      end

      def __track_rest(fn, name)
        __track_message "#{fn} :rest, track: :#{name}"
        nil
      end

      def __track_message(m)
        __delayed_message m unless __thread_locals.get(:sonic_pi_mod_sound_synth_silent)
      end

      def set_audio_latency!(delta_ms)
        @mod_sound_studio.set_audio_latency!(delta_ms.to_f)
      end
      doc name:          :set_audio_latency!,
          introduced:    Version.new(3,1,0),
          summary:       "Globally modify audio latency",
          usage_example: "set_audio_latency! 100",
          doc:           "On some systems with certain configurations (such as wireless speakers, and even a typical Windows environment with the default audio drivers) the audio latency can be large. If all the user is doing is generating audio via calls such as `play`, `synth` and `sample`, then this latency essentially adds to the schedule ahead time and for the most part can be ignored. However, if the user is combining audio with external MIDI/OSC triggered events, this latency can result in a noticeable offset. This function allows you to address this offset by moving the audio events forwards and backwards in time.

So, for example, if your audio system has an audio latency of 150ms, you can compensate for this by setting Sonic Pi's latency to be a negative value: `set_audio_latency! -150`.",
          args:          [[:milliseconds, :number]],
          opts:          nil,
          modifies_env:  true,
          accepts_block: false,
          examples:      ["set_audio_latency! 100 # Audio events will now be scheduled 100ms
                                                  # after the schedule ahead time",
                          "set_audio_latency! -200 # Audio events will now be scheduled 200ms
                                                  # before the schedule ahead time"

      ]




      def set_recording_bit_depth!(d)
        @mod_sound_studio.bit_depth = d
        __info "Recording bit depth set to #{d}"
      end
      doc name:          :set_recording_bit_depth!,
          introduced:    Version.new(2,11,0),
          summary:       "Set the bit depth for recording wav files",
          usage_example: "set_recording_bit_depth! 24",
          doc:           "When you hit the record button, Sonic Pi saves all the audio you can hear into a wav file. By default, this file uses a resolution of 16 bits which is the same as CD audio and good enough for most use cases. However, when working with professional equipment, it is common to want to work with even higher quality files such as 24 bits and even 32 bits. This function allows you to switch the default from 16 to one of 8, 16, 24 or 32.",
          args:          [[:bit_depth, :number]],
          opts:          nil,
          modifies_env: true,
          accepts_block: false,
          examples:      [
        "
set_recording_bit_depth! 24                 # Set recording bit depth to 24"]


      def set_control_delta!(t = default_control_delta)
        @mod_sound_studio.control_delta = t
        __info "Control delta set to #{t}"
      end
      doc name:          :set_control_delta!,
          introduced:    Version.new(2,1,0),
          summary:       "Set control delta globally",
          usage_example: "set_control_delta! 0.1",
          doc:           "Specify how many seconds between successive modifications (i.e. trigger then controls) of a specific node on a specific thread. Set larger if you are missing control messages sent extremely close together in time. Calling with no argument resets it to your platform's default value.",
          args:          [[:time, :number]],
          opts:          nil,
          modifies_env: true,
          accepts_block: false,
          examples:      [
        "
set_control_delta! 0.1                 # Set control delta to 0.1

s = play 70, release: 16, note_slide: 16 # Play a note and set the slide time
control s, note: 82                      # immediately start sliding note.
                                         # This control message might not be
                                         # correctly handled as it is sent at the
                                         # same virtual time as the trigger.
                                         # If you don't hear a slide, try increasing the
                                         # control delta until you do."]







      def use_debug(v, &block)
        raise "use_debug does not work with a do/end block. Perhaps you meant with_debug" if block
        __thread_locals.set(:sonic_pi_mod_sound_synth_silent, !v)
      end
      doc name:          :use_debug,
          introduced:    Version.new(2,0,0),
          summary:       "Enable and disable debug",
          usage_example: "use_debug false",
          doc:           "Enable or disable messages created on synth triggers. If this is set to false, the synths will be silent until debug is turned back on. Silencing debug messages can reduce output noise and also increase performance on slower platforms. See `with_debug` for setting the debug value only for a specific `do`/`end` block.",
          args:          [[:true_or_false, :boolean]],
          opts:          nil,
          accepts_block: false,
          examples:      ["use_debug true # Turn on debug messages", "use_debug false # Disable debug messages"]




      def with_debug(v, &block)
        raise "with_debug requires a do/end block. Perhaps you meant use_debug" unless block
        current = __thread_locals.get(:sonic_pi_mod_sound_synth_silent)
        __thread_locals.set(:sonic_pi_mod_sound_synth_silent, !v)
        res = block.call
        __thread_locals.set(:sonic_pi_mod_sound_synth_silent, current)
       res
      end
      doc name:          :with_debug,
          introduced:    Version.new(2,0,0),
          summary:       "Block-level enable and disable debug",
          usage_example: "with_debug false do ... end",
          doc:           "Similar to use_debug except only applies to code within supplied `do`/`end` block. Previous debug value is restored after block.",
          args:          [[:true_or_false, :boolean]],
          opts:          nil,
          accepts_block: true,
          requires_block: true,
          examples:      ["
# Turn on debugging:
use_debug true

play 80 # Debug message is sent

with_debug false do
  #Debug is now disabled
  play 50 # Debug message is not sent
  sleep 2
  play 72 # Debug message is not sent
end

# Debug is re-enabled
play 90 # Debug message is sent

"]




      def use_arg_checks(v, &block)
        raise "use_arg_checks does not work with a do/end block. Perhaps you meant with_arg_checks" if block

        __thread_locals.set(:sonic_pi_mod_sound_check_synth_args, !!v)
      end
      doc name:          :use_arg_checks,
          introduced:    Version.new(2,0,0),
          summary:       "Enable and disable arg checks",
          usage_example: "use_arg_checks false",
          doc:           "When triggering synths, each argument is checked to see if it is sensible. When argument checking is enabled and an argument isn't sensible, you'll see an error in the debug pane. This setting allows you to explicitly enable and disable the checking mechanism. See with_arg_checks for enabling/disabling argument checking only for a specific `do`/`end` block.",
          args:          [[:true_or_false, :boolean]],
          opts:          nil,
          accepts_block: false,
          examples:      ["
play 50, release: 10 # Args are checked
use_arg_checks false
play 50, release: 10 # Args are not checked"]




      def with_arg_checks(v, &block)
        raise "with_arg_checks requires a do/end block. Perhaps you meant use_arg_checks" unless block

        current = __thread_locals.get(:sonic_pi_mod_sound_check_synth_args)
        __thread_locals.set(:sonic_pi_mod_sound_check_synth_args, v)
        res = block.call
        __thread_locals.set(:sonic_pi_mod_sound_check_synth_args, current)
        res
      end
      doc name:           :with_arg_checks,
          introduced:     Version.new(2,0,0),
          summary:        "Block-level enable and disable arg checks",
          usage_example:  "with_arg_checks false do ... end",
          doc:            "Similar to `use_arg_checks` except only applies to code within supplied `do`/`end` block. Previous arg check value is restored after block.",
          args:           [[:true_or_false, :boolean]],
          opts:           nil,
          accepts_block:  true,
          requires_block: true,
          examples:       ["
# Turn on arg checking:
use_arg_checks true

play 80, cutoff: 100 # Args are checked

with_arg_checks false do
  #Arg checking is now disabled
  play 50, release: 6 # Args are not checked
  sleep 2
  play 72             # Arg is not checked
end

# Arg checking is re-enabled
play 90 # Args are checked

"]



      def use_synth(synth_name, *args, &block)
        raise "use_synth does not accept opts such as #{arg_h_pp(resolve_synth_opts_hash_or_array(args))}. \n Consider using use_synth_defaults." unless args.empty?
        raise "use_synth does not work with a do/end block. Perhaps you meant with_synth" if block
        set_current_synth synth_name
      end
      doc name:          :use_synth,
          arg_kinds:     [:synth],
          introduced:    Version.new(2,0,0),
          summary:       "Switch current synth",
          usage_example: "use_synth :prophet",
          doc:           "Switch the current synth to `synth_name`. Affects all further calls to `play`. See `with_synth` for changing the current synth only for a specific `do`/`end` block.",
          args:          [[:synth_name, :symbol]],
          opts:          nil,
          accepts_block: false,
          intro_fn:       true,
          examples:      ["
play 50 # Plays with default synth
use_synth :mod_sine
play 50 # Plays with mod_sine synth"]




      def with_synth(synth_name, *args, &block)
        raise "with_synth does not accept opts such as #{arg_h_pp(resolve_synth_opts_hash_or_array(args))}. \n Consider using with_synth_defaults." unless args.empty?
        raise "with_synth must be called with a do/end block. Perhaps you meant use_synth" unless block
        orig_synth = current_synth_name
        set_current_synth synth_name
        res = block.call
        set_current_synth orig_synth
        res
      end
      doc name:           :with_synth,
          arg_kinds:     [:synth],
          introduced:     Version.new(2,0,0),
          summary:        "Block-level synth switching",
          usage_example:  "with_synth :prophet do ... end",
          doc:            "Switch the current synth to `synth_name` but only for the duration of the `do`/`end` block. After the `do`/`end` block has completed, the previous synth is restored.",
          args:           [[:synth_name, :symbol]],
          opts:           nil,
          accepts_block:  true,
          requires_block: true,
          examples:      ["
play 50 # Plays with default synth
sleep 4
use_synth :supersaw
play 50 # Plays with supersaw synth
sleep 4
with_synth :saw_beep do
  play 50 # Plays with saw_beep synth
end
sleep 4
# Previous synth is restored
play 50 # Plays with supersaw synth
"]




      def recording_start
        if @mod_sound_studio.recording?
          __info "Already recording..."
        else
          __info "Start recording"
          tmp_dir = Dir.mktmpdir("sonic-pi")
          @tmp_path = File.expand_path("#{tmp_dir}/#{Random.rand(100000000)}.wav")
          @mod_sound_studio.recording_start @tmp_path
        end
      end
      doc name:          :recording_start,
          introduced:    Version.new(2,0,0),
          summary:       "Start recording",
          doc:           "Start recording all sound to a `.wav` file stored in a temporary directory.",
          args:          [],
          opts:          nil,
          accepts_block: false,
          examples:      [],
          hide:          true




      def recording_stop
        if @mod_sound_studio.recording?
          __info "Stop recording"
          @mod_sound_studio.recording_stop
        else
          __info "Recording already stopped"
        end
      end
      doc name:          :recording_stop,
          introduced:    Version.new(2,0,0),
          summary:       "Stop recording",
          doc:           "Stop current recording.",
          args:          [],
          opts:          nil,
          accepts_block: false,
          examples:      [],
          hide:          true




      def recording_save(filename)
        __info "Stop recording" if @mod_sound_studio.recording_stop
        if @tmp_path && File.exist?(@tmp_path)
          FileUtils.mv(@tmp_path, filename)
          @tmp_path = nil
          __info "Saving recording to #{filename}"
        else
          __info "No recording to save"
        end
      end
      doc name:          :recording_save,
          introduced:    Version.new(2,0,0),
          summary:       "Save recording",
          doc:           "Save previous recording to the specified location",
          args:          [[:path, :string]],
          opts:          nil,
          accepts_block: false,
          examples:      [],
          hide:          true




      def recording_delete
        __info "Deleting recording..."
        FileUtils.rm @tmp_path if @tmp_path
      end
      doc name:          :recording_delete,
          introduced:    Version.new(2,0,0),
          summary:       "Delete a recording",
          doc:           "After using `recording_start` and `recording_stop`, a temporary file is created until you decide to use `recording_save`. If you've decided you don't want to save it you can use this method to delete the temporary file straight away, otherwise the operating system will take care of deleting it later.",
          args:          [],
          opts:          nil,
          accepts_block: false,
          examples:      [],
          hide:          true




      def reset_mixer!()
        @mod_sound_studio.mixer_reset
      end
      doc name:          :reset_mixer!,
          introduced:    Version.new(2,9,0),
          summary:       "Reset main mixer",
          usage_example: "reset_mixer!",
          doc:           "The main mixer is the final mixer that all sound passes through. This fn resets it to its default set - undoing any changes made via set_mixer_control!",
          args:          [],
          opts:          {},
          accepts_block: false,
          examples:      ["
set_mixer_control! lpf: 70 # LPF cutoff value of main mixer is now 70
sample :loop_amen          # :loop_amen sample is played with low cutoff
sleep 6
reset_mixer!               # mixer is now reset to default values
sample :loop_amen          # :loop_amen sample is played with normal cutoff"]




      def set_mixer_control!(opts)
        @mod_sound_studio.mixer_control(opts)
      end
      doc name:          :set_mixer_control!,
          introduced:    Version.new(2,7,0),
          summary:       "Control main mixer",
          usage_example: "set_mixer_control! lpf: 70",
          doc:           "The main mixer is the final mixer that all sound passes through. This fn gives you control over the main mixer allowing you to manipulate all the sound playing through Sonic Pi at once. For example, you can sweep a lpf or hpf over the entire sound. You can reset the controls back to their defaults with `reset_mixer!`.",
          args:          [],
          opts:          {pre_amp:        "Controls the amplitude of the signal prior to the FX stage of the mixer (prior to lpf/hpf stages). Has slide opts. Default 1.",
                          amp:            "Controls the amplitude of the signal after the FX stage. Has slide opts. Default 6.",
                          hpf:            "Global hpf FX. Has slide opts. Default 0.",
                          lpf:            "Global lpf FX. Has slide opts. Default 135.5.",
                          hpf_bypass:     "Bypass the global hpf. 0=no bypass, 1=bypass. Default 0.",
                          lpf_bypass:     "Bypass the global lpf. 0=no bypass, 1=bypass. Default 0.",
                          limiter_bypass: "Bypass the final limiter. 0=no bypass, 1=bypass. Default 0.",
                          leak_dc_bypass: "Bypass the final DC leak correction FX. 0=no bypass, 1=bypass. Default 0."},
          accepts_block: false,
          examples:      ["
set_mixer_control! lpf: 30, lpf_slide: 32 # slide the global lpf to 30 over 32 beats."]




      def set_mixer_invert_stereo!
        @mod_sound_studio.mixer_invert_stereo(true)
      end

      def set_mixer_standard_stereo!
        @mod_sound_studio.mixer_invert_stereo(false)
      end

      def set_mixer_stereo_mode!
        @mod_sound_studio.mixer_stereo_mode
      end

      def set_mixer_mono_mode!
        @mod_sound_studio.mixer_mono_mode
      end

      def set_mixer_global_timewarp!(time)
        @mod_sound_studio.set_global_timewarp!(time)
      end


      def synth(synth_name, *args, &blk)
        synth_name = current_synth unless synth_name
        sn_sym = synth_name.to_sym
        info = Synths::SynthInfo.get_info(sn_sym)
        raise "Unknown synth #{sn_sym.inspect}" unless info || __thread_locals.get(:sonic_pi_mod_sound_use_external_synths)


        args_h = resolve_synth_opts_hash_or_array(args)
        tls = __thread_locals.get(:sonic_pi_mod_sound_synth_defaults, {})

        args_h = tls.merge(args_h).to_h

        if rest? args_h
          unless __thread_locals.get(:sonic_pi_mod_sound_synth_silent)
            __delayed_message "synth #{synth_name.to_sym.inspect}, {note: :rest}"
          end
          return BlankNode.new(args_h)
        end

        if info
          # only munge around with :note and notes if
          # this is a built-in synth.
          notes = args_h[:notes] || args_h[:note]
          if is_list_like?(notes)
            args_h.delete(:notes)
            args_h.delete(:note)
            shifted_notes = notes.map {|n| normalise_transpose_and_tune_note_from_args(n, args_h)}
            return trigger_chord(synth_name, shifted_notes, args_h)
          end

          n = args_h[:note] || info.arg_defaults[:note] || 52
          n = normalise_transpose_and_tune_note_from_args(n, args_h)


          args_h[:note] = n
        end
        res_node = trigger_inst synth_name, args_h, info
        t = nil
        if block_given?
          t = in_thread do
            blk.call(res_node)
          end
        end

        if t
          res_node.on_destroyed do
            t.kill
          end
        end
        res_node
      end
      doc name:          :synth,
          arg_kinds:     [:synth],
          introduced:    Version.new(2,0,0),
          summary:       "Trigger specific synth",
          usage_example: "synth :dsaw, note: :e3, release: 2",
          doc:           "Trigger specified synth with given opts. Bypasses `current_synth` value, yet still honours `current_synth_defaults`. When using `synth`, the note is no longer an explicit argument but an opt with the key `note:`.

If note: opt is `nil`, `:r` or `:rest`, play is ignored and treated as a rest. Also, if the `on:` opt is specified and returns `false`, or `nil` then play is similarly ignored and treated as a rest.

If the synth name is `nil` behaviour is identical to that of `play` in that the `current_synth` will determine the actual synth triggered.

If a block is given, it is assumed to take one arg which will be the controllable synth node and the body of the block is run in an implicit `in_thread`. This allows for asynchronous control of the synth without interfering with time. For synchronous control capture the result of `synth` as a variable and use that.

Note that the default opts listed are only a guide to the most common opts across all the synths. Not all synths support all the default opts and each synth typically supports many more opts specific to that synth. For example, the `:tb303` synth supports 45 unique opts. For a full list of a synth's opts see its documentation in the Help system. This can be accessed directly by clicking on the name of the synth and using the shortcut `C-i`",
          args:          [[:synth_name, :symbol]],
          opts:          DEFAULT_PLAY_OPTS,
          accepts_block: true,
          examples:      [
"
use_synth :beep            # Set current synth to :beep
play 60                    # Play note 60 with opt defaults

synth :dsaw, note: 60    # Bypass current synth and play :dsaw
                         # with note 60 and opt defaults ",
"
synth :fm, note: 60, amp: 0.5 # Play note 60 of the :fm synth with an amplitude of 0.5",

        "
use_synth_defaults release: 10
synth :dsaw, note: 50 # Play note 50 of the :dsaw synth with a release of 10",
"# You can play chords with the notes: opt:
synth :dsaw, notes: (chord :e3, :minor)",
"
# on: vs if
notes = (scale :e3, :minor_pentatonic, num_octaves: 2)

live_loop :rhyth do
  8.times do
    trig = (spread 3, 7).tick(:rhyth)
    synth :tri, on: trig, note: notes.tick, release: 0.2  # Here, we're calling notes.tick
                                                          # every time we attempt to play the synth
                                                          # so the notes rise faster than rhyth2
    sleep 0.25
  end
end


live_loop :rhyth2 do
  8.times do
    trig = (spread 3, 7).tick(:rhyth)
    synth :saw, note: notes.tick, release: 0.2 if trig  # Here, we're calling notes.tick
                                                        # only when the spread says to play
                                                        # so the notes rise slower than rhyth
    sleep 0.25
  end
end
",
" # controlling a synth synchronously
s = synth :beep, note: :e3, release: 8
sleep 2
control s, note: :e5
sleep 1
synth :dsaw, note: :e3   # This is triggered after 1.5s from start",

" # Controlling a synth asynchronously
synth :beep, note: :e3, release: 8 do |s|
  sleep 2                                               # This block is run in an implicit in_thread
  control s, note: :e5                                  # and therefore is asynchronous
end

sleep 1
synth :dsaw, note: :e3 # This is triggered after 0.5s from start"

      ]



      def play(n, *args, &blk)
        raise "Play expects a note to play. If you want to make a sound with a sample or buffer, you can just use 'sample ...' or 'sample buffer(...)'" if n.is_a?(SonicPi::Node) || n.is_a?(Buffer)
        if n.is_a?(Hash) && args.empty?
          synth nil, n, &blk
        else
          synth nil, {note: n}, *args, &blk
        end
      end
      doc name:          :play,
          introduced:    Version.new(2,0,0),
          summary:       "Play current synth",
          usage_example: "play :e3, release: 0.5",
          doc:           "Play note with current synth. Accepts a set of standard options which include control of an amplitude envelope with `attack:`, `decay:`, `sustain:` and `release:` phases. These phases are triggered in order, so the duration of the sound is attack + decay + sustain + release times. The duration of the sound does not affect any other notes. Code continues executing whilst the sound is playing through its envelope phases.

If `duration:` is supplied and `sustain:` isn't, it causes `sustain:` to be set so that all four phases add up to the duration.

Accepts optional args for modification of the synth being played. See each synth's documentation for synth-specific opts. See `use_synth` and `with_synth` for changing the current synth.

If note is `nil`, `:r` or `:rest`, play is ignored and treated as a rest. Also, if the `on:` opt is specified and returns `false`, or `nil` then play is similarly ignored and treated as a rest.

Note that the default opts listed are only a guide to the most common opts across all the synths. Not all synths support all the default opts and each synth typically supports many more opts specific to that synth. For example, the `:tb303` synth supports 45 unique opts. For a full list of a synth's opts see its documentation in the Help system.
    ",
          args:          [[:note, :symbol_or_number]],
          opts:          DEFAULT_PLAY_OPTS,
          accepts_block: true,
          intro_fn:      true,
          examples:      ["
play 50 # Plays note 50 on the current synth",

        "play 50, attack: 2 # Plays note 50 with a fade-in time of 1s",

        "play 62, pan: -1, release: 6 # Play note 62 in the left ear with a fade-out time of 3s.",

      " # controlling a synth synchronously
s = play :e3, release: 8
sleep 2
control s, note: :e5
sleep 1
use_synth :dsaw
play :e3   # This is triggered after 1.5s from start",

" # Controlling a synth asynchronously
play :e3, release: 8 do |s|
  sleep 2                                               # This block is run in an implicit in_thread
  control s, note: :e5                                  # and therefore is asynchronous
end

sleep 1
use_synth :dsaw
play :e3 # This is triggered after 0.5s from start"]




      def play_pattern(notes, *args)
        play_pattern_timed(notes, 1, *args)
      end
      doc name:          :play_pattern,
          introduced:    Version.new(2,0,0),
          summary:       "Play pattern of notes",
          usage_example: "play_pattern (scale :c3, :major)",
          doc:           "Play list of notes with the current synth one after another with a sleep of 1

Accepts optional args for modification of the synth being played. See each synth's documentation for synth-specific opts. See use_synth and with_synth for changing the current synth.",
          args:          [[:notes, :list]],
          opts:          {},
          accepts_block: false,
          examples:      ["
play_pattern [40, 41, 42] # Same as:
                          #   play 40, sustain: 1
                          #   sleep 1
                          #   play 41, sustain: 1
                          #   sleep 1
                          #   play 42, sustain: 1
                          #   sleep 1
",
        "play_pattern [:d3, :c1, :Eb5] # You can use keyword notes",

        "play_pattern [:d3, :c1, :Eb5], amp: 0.5, cutoff: 90 # Supports the same arguments as play:"]




      def play_pattern_timed(notes, times, *args)
        if is_list_like?(times)
          t = times.ring
          opts = args.last.is_a?(Hash) ? args.last : {}
          # By default we stretch each note's sustain to fill its slot so the
          # notes flow smoothly into each other (legato). If the user sets
          # sustain: or duration: they control the note length directly; any
          # other explicit envelope opt (e.g. release:) instead matches the
          # note's *total* duration to the slot.
          explicit_length = opts.has_key?(:sustain) || opts.has_key?(:duration)
          match_total = !explicit_length &&
            [:attack, :decay, :release, :attack_level, :decay_level,
             :sustain_level, :env_curve].any? { |o| opts.has_key?(o) }
          notes.each_with_index do |note, idx|
            duration = t[idx]
            kwargs = opts.dup
            # A list-like opt value is treated as one value per note, indexed by
            # position with ring semantics (so a shorter list cycles). This lets
            # e.g. amp: or release: vary from note to note across the pattern.
            kwargs.each { |k, v| kwargs[k] = v.ring[idx] if is_list_like?(v) }
            if match_total
              kwargs[:duration] = duration
            elsif !explicit_length
              kwargs[:sustain] = duration
            end
            play(note, *[kwargs])
            sleep(duration)
          end
        else
          play_pattern_timed(notes, [times], *args)
        end
      end
      doc name:          :play_pattern_timed,
          introduced:    Version.new(2,0,0),
          summary:       "Play pattern of notes with specific times",
          usage_example: "play_pattern_timed (scale :c3, :major), [0.25]",
          doc:           "Play each note in a list of notes one after another with specified durations. The notes should be a list of MIDI numbers, symbols such as :E4 or chords such as chord(:A3, :major) - identical to the first parameter of the play function. The times should be a list of durations for each note in beats.

If the list of times is smaller than the number of notes, the list is repeated again. If the list of times is longer than the number of notes, then some of the times are ignored. See examples for more detail.

By default each note's `sustain:` is stretched to fill the time until the next note, so the notes flow smoothly into each other (unlike a plain `play`, which uses its normal envelope and fades away). Set `sustain:` to `0` to keep the notes' normal envelopes. If you pass an explicit envelope opt such as `release:`, the total note duration is matched to the time instead.

Any opt may also be given a list (or ring) of values instead of a single value, in which case the values are spread one-per-note across the pattern, cycling if the list is shorter than the number of notes. For example `amp: [0.5, 1, 0.25]` gives each note a different amplitude.

Accepts optional args for modification of the synth being played. See each synth's documentation for synth-specific opts. See `use_synth` and `with_synth` for changing the current synth.",
          args:          [[:notes, :list], [:times, :list_or_number]],
          opts:          DEFAULT_PLAY_OPTS,
          accepts_block: false,
          examples:      ["
play_pattern_timed [40, 42, 44], [2, 4, 6]

# same as:

play 40, sustain: 2
sleep 2
play 42, sustain: 4
sleep 4
play 44, sustain: 6
sleep 6",

        "play_pattern_timed [40, 42, 44, 46, 49], [2, 1]

# same as:

play 40, sustain: 2
sleep 2
play 42, sustain: 1
sleep 1
play 44, sustain: 2
sleep 2
play 46, sustain: 1
sleep 1
play 49, sustain: 2
sleep 2",

        "play_pattern_timed [40, 42, 44, 46], [1]

# same as:

play 40, sustain: 1
sleep 1
play 42, sustain: 1
sleep 1
play 44, sustain: 1
sleep 1
play 46, sustain: 1
sleep 1",

        "play_pattern_timed [40, 42, 44], [2, 4, 6, 8, 10]

# same as:

play 40, sustain: 2
sleep 2
play 42, sustain: 4
sleep 4
play 44, sustain: 6
sleep 6",

        "play_pattern_timed [40, 42, 44], [2, 4, 6], sustain: 0

# effectively same as:

play 40
sleep 2
play 42
sleep 4
play 44
sleep 6",

        "play_pattern_timed [40, 42, 44], [2, 4, 6], release: 1

# passing an envelope opt matches each note's *total* duration (including
# its release) to the time, so the notes no longer overlap:

play 40, duration: 2, release: 1
sleep 2
play 42, duration: 4, release: 1
sleep 4
play 44, duration: 6, release: 1
sleep 6",

        "play_pattern_timed [40, 42, 44], [1], amp: [0.25, 0.5, 1]

# a list opt is spread one-per-note, so each note gets its own amp:

play 40, sustain: 1, amp: 0.25
sleep 1
play 42, sustain: 1, amp: 0.5
sleep 1
play 44, sustain: 1, amp: 1
sleep 1"]




      def play_chord(notes, *args)
        raise "play_chord expects a list of notes such as [70, 75, 82], got #{notes.inspect}" unless is_list_like?(notes)
        args_h = resolve_synth_opts_hash_or_array(args)
        shifted_notes = notes.map {|n| normalise_transpose_and_tune_note_from_args(n, args_h)}

        synth_name = current_synth_name
        trigger_chord(synth_name, shifted_notes, args_h)
      end
      doc name:          :play_chord,
          introduced:    Version.new(2,0,0),
          summary:       "Play notes simultaneously",
          usage_example: "play_chord [52, 55, 59]",
          doc:           "Play a list of notes at the same time.

Accepts optional args for modification of the synth being played. See each synth's documentation for synth-specific opts. See `use_synth` and `with_synth` for changing the current synth.",
          args:          [[:notes, :list]],
          opts:          DEFAULT_PLAY_OPTS,
          accepts_block: false,
          examples:      ["
play_chord [40, 45, 47]

# same as:

play 40
play 45
play 47",

        "play_chord [40, 45, 47], amp: 0.5

# same as:

play 40, amp: 0.5
play 45, amp: 0.5
play 47, amp: 0.5",

        "play_chord chord(:e3, :minor)"]




      def use_merged_synth_defaults(*args, &block)
        raise "use_merged_synth_defaults does not work with a block. Perhaps you meant with_merged_synth_defaults" if block
        current_defs = __thread_locals.get(:sonic_pi_mod_sound_synth_defaults)
        args_h = resolve_synth_opts_hash_or_array(args)
        merged_defs = (current_defs || {}).merge(args_h)
        __thread_locals.set :sonic_pi_mod_sound_synth_defaults, SonicPi::Core::SPMap.new(merged_defs)
      end
      doc name:          :use_merged_synth_defaults,
          introduced:    Version.new(2,0,0),
          summary:       "Merge synth defaults",
          usage_example: "use_merged_synth_defaults amp: 0.5",
          doc:           "Specify synth arg values to be used by any following call to play. Merges the specified values with any previous defaults, rather than replacing them.",
          args:          [],
          opts:          {},
          accepts_block: false,
          examples:      ["
play 50 #=> Plays note 50

use_merged_synth_defaults amp: 0.5
play 50 #=> Plays note 50 with amp 0.5

use_merged_synth_defaults cutoff: 80
play 50 #=> Plays note 50 with amp 0.5 and cutoff 80

use_merged_synth_defaults amp: 0.7
play 50 #=> Plays note 50 with amp 0.7 and cutoff 80
",

        "use_synth_defaults amp: 0.5, cutoff: 80, pan: -1
use_merged_synth_defaults amp: 0.7
play 50 #=> Plays note 50 with amp 0.7, cutoff 80 and pan -1"]





      def with_merged_synth_defaults(*args, &block)
        raise "with_merged_synth_defaults must be called with a do/end block" unless block
        current_defs = __thread_locals.get(:sonic_pi_mod_sound_synth_defaults)

        args_h = resolve_synth_opts_hash_or_array(args)
        merged_defs = (current_defs || {}).merge(args_h)
        __thread_locals.set :sonic_pi_mod_sound_synth_defaults, SonicPi::Core::SPMap.new(merged_defs)
        res = block.call
        __thread_locals.set :sonic_pi_mod_sound_synth_defaults, current_defs
        res
      end
      doc name:           :with_merged_synth_defaults,
          introduced:     Version.new(2,0,0),
          summary:        "Block-level merge synth defaults",
          usage_example:  "with_merged_synth_defaults amp: 0.5 do ... end",
          doc:            "Specify synth arg values to be used by any following call to play within the specified `do`/`end` block. Merges the specified values with any previous synth defaults, rather than replacing them. After the `do`/`end` block has completed, previous defaults (if any) are restored.",
          args:           [],
          opts:           {},
          accepts_block:  true,
          requires_block: true,
          examples:       ["
with_merged_synth_defaults amp: 0.5, pan: 1 do
  play 50 # => plays note 50 with amp 0.5 and pan 1
end",

        "play 50 #=> plays note 50
with_merged_synth_defaults amp: 0.5 do
  play 50 #=> plays note 50 with amp 0.5

  with_merged_synth_defaults pan: -1 do
    with_merged_synth_defaults amp: 0.7 do
      play 50 #=> plays note 50 with amp 0.7 and pan -1
    end
  end
  play 50 #=> plays note 50 with amp 0.5
end"]




      def use_synth_defaults(*args, &block)
        raise "use_synth_defaults does not work with a block. Perhaps you meant with_synth_defaults" if block
        args_h = resolve_synth_opts_hash_or_array(args)
        __thread_locals.set :sonic_pi_mod_sound_synth_defaults, SonicPi::Core::SPMap.new(args_h)
      end
      doc name:          :use_synth_defaults,
          introduced:    Version.new(2,0,0),
          summary:       "Use new synth defaults",
          usage_example: "use_synth_defaults release: 2",
          doc:           "Specify new default values to be used by all subsequent calls to `play`. Will remove and override any previous defaults.",
          args:          [],
          opts:          {},
          accepts_block: false,
          examples:      ["
play 50 # plays note 50 with default arguments

use_synth_defaults amp: 0.5, cutoff: 70

play 50 # plays note 50 with an amp of 0.5, cutoff of 70 and defaults for rest of args

use_synth_defaults cutoff: 90

play 50 # plays note 50 with a cutoff of 90 and defaults for rest of args - note that amp is no longer 0.5
"]




      def use_sample_defaults(*args, &block)
        raise "use_sample_defaults does not work with a block. Perhaps you meant with_sample_defaults" if block
        args_h = resolve_synth_opts_hash_or_array(args)
        __thread_locals.set :sonic_pi_mod_sound_sample_defaults, SonicPi::Core::SPMap.new(args_h)
      end
      doc name:          :use_sample_defaults,
          introduced:    Version.new(2,5,0),
          summary:       "Use new sample defaults",
          usage_example: "use_sample_defaults amp: 0.5",
          doc:           "Specify new default values to be used by all subsequent calls to `sample`. Will remove and override any previous defaults.",
          args:          [],
          opts:          {},
          accepts_block: false,
          examples:      ["
sample :loop_amen # plays amen break with default arguments

use_sample_defaults amp: 0.5, cutoff: 70

sample :loop_amen # plays amen break with an amp of 0.5, cutoff of 70 and defaults for rest of args

use_sample_defaults cutoff: 90

sample :loop_amen  # plays amen break with a cutoff of 90 and defaults for rest of args - note that amp is no longer 0.5
"]


      def use_merged_sample_defaults(*args, &block)
        raise "use_merged_sample_defaults does not work with a block. Perhaps you meant with_merged_sample_defaults" if block
        current_defs = __thread_locals.get(:sonic_pi_mod_sound_sample_defaults)
        args_h = resolve_synth_opts_hash_or_array(args)
        merged_defs = (current_defs || {}).merge(args_h)
        __thread_locals.set :sonic_pi_mod_sound_sample_defaults, SonicPi::Core::SPMap.new(merged_defs)
      end
      doc name:          :use_merged_sample_defaults,
          introduced:    Version.new(2,9,0),
          summary:       "Merge new sample defaults",
          usage_example: "use_merged_sample_defaults amp: 0.5",
          doc:           "Specify new default values to be used by all subsequent calls to `sample`. Merges the specified values with any previous defaults, rather than replacing them.",
          args:          [],
          opts:          {},
          accepts_block: false,
          examples:      ["
sample :loop_amen # plays amen break with default arguments

use_merged_sample_defaults amp: 0.5, cutoff: 70

sample :loop_amen # plays amen break with an amp of 0.5, cutoff of 70 and defaults for rest of args

use_merged_sample_defaults cutoff: 90

sample :loop_amen  # plays amen break with a cutoff of 90 and and an amp of 0.5 with defaults for rest of args
"]





      def with_sample_defaults(*args, &block)
        raise "with_sample_defaults must be called with a do/end block. Perhaps you meant use_sample_defaults" unless block
        current_defs = __thread_locals.get(:sonic_pi_mod_sound_sample_defaults)
        args_h = resolve_synth_opts_hash_or_array(args)
        __thread_locals.set :sonic_pi_mod_sound_sample_defaults, SonicPi::Core::SPMap.new(args_h)
        res = block.call
        __thread_locals.set :sonic_pi_mod_sound_sample_defaults, current_defs
        res
      end
      doc name:           :with_sample_defaults,
          introduced:     Version.new(2,5,0),
          summary:        "Block-level use new sample defaults",
          usage_example:  "with_sample_defaults amp: 0.5 do ... end",
          doc:            "Specify new default values to be used by all subsequent calls to `sample` within the `do`/`end` block. After the `do`/`end` block has completed, the previous sampled defaults (if any) are restored. For the contents of the block, will remove and override any previous defaults.",
          args:           [],
          opts:           {},
          accepts_block:  true,
          requires_block: true,
          examples:       ["
sample :loop_amen # plays amen break with default arguments

use_sample_defaults amp: 0.5, cutoff: 70

sample :loop_amen # plays amen break with an amp of 0.5, cutoff of 70 and defaults for rest of args

with_sample_defaults cutoff: 90 do
  sample :loop_amen  # plays amen break with a cutoff of 90 and defaults for rest of args - note that amp is no longer 0.5
end

sample :loop_amen  # plays amen break with a cutoff of 70 and amp is 0.5 again as the previous defaults are restored."]




      def with_merged_sample_defaults(*args, &block)
        raise "with_merged_sample_defaults must be called with a do/end block. Perhaps you meant use_merged_sample_defaults" unless block
        current_defs = __thread_locals.get(:sonic_pi_mod_sound_sample_defaults)
        args_h = resolve_synth_opts_hash_or_array(args)
        merged_defs = (current_defs || {}).merge(args_h)
        __thread_locals.set :sonic_pi_mod_sound_sample_defaults, SonicPi::Core::SPMap.new(merged_defs)
        res = block.call
        __thread_locals.set :sonic_pi_mod_sound_sample_defaults, current_defs
        res
      end
      doc name:           :with_merged_sample_defaults,
          introduced:     Version.new(2,9,0),
          summary:        "Block-level use merged sample defaults",
          usage_example:  "with_merged_sample_defaults amp: 0.5 do ... end",
          doc:            "Specify new default values to be used by all subsequent calls to `sample` within the `do`/`end` block.  Merges the specified values with any previous sample defaults, rather than replacing them. After the `do`/`end` block has completed, the previous sampled defaults (if any) are restored.",
          args:           [],
          opts:           {},
          accepts_block:  true,
          requires_block: true,
          examples:       ["
sample :loop_amen # plays amen break with default arguments

use_merged_sample_defaults amp: 0.5, cutoff: 70

sample :loop_amen # plays amen break with an amp of 0.5, cutoff of 70 and defaults for rest of args

with_merged_sample_defaults cutoff: 90 do
  sample :loop_amen  # plays amen break with a cutoff of 90 and amp of 0.5
end

sample :loop_amen  # plays amen break with a cutoff of 70 and amp is 0.5 again as the previous defaults are restored."]




      def with_synth_defaults(*args, &block)
        raise "with_synth_defaults must be called with a do/end block" unless block
        current_defs = __thread_locals.get(:sonic_pi_mod_sound_synth_defaults)

        args_h = resolve_synth_opts_hash_or_array(args)
        __thread_locals.set :sonic_pi_mod_sound_synth_defaults, SonicPi::Core::SPMap.new(args_h)
        res = block.call
        __thread_locals.set :sonic_pi_mod_sound_synth_defaults, current_defs
        res
      end
      doc name:           :with_synth_defaults,
          introduced:     Version.new(2,0,0),
          summary:        "Block-level use new synth defaults",
          usage_example:  "with_synth_defaults release: 2 do ... end",
          doc:            "Specify new default values to be used by all calls to `play` within the `do`/`end` block. After the `do`/`end` block has completed the previous synth defaults (if any) are restored.",
          args:           [],
          opts:           {},
          accepts_block:  true,
          requires_block: true,
          examples:       ["
play 50 # plays note 50 with default arguments

use_synth_defaults amp: 0.5, pan: -1

play 50 # plays note 50 with an amp of 0.5, pan of -1 and defaults for rest of args

with_synth_defaults amp: 0.6, cutoff: 80 do
  play 50 # plays note 50 with an amp of 0.6, cutoff of 80 and defaults for rest of args (including pan)
end

play 60 # plays note 60 with an amp of 0.5, pan of -1 and defaults for rest of args
"]




      def use_fx(*args, &block)
        raise "use_fx isn't supported in this version of Sonic Pi. Perhaps you meant with_fx"
      end




      def with_afx(fx_name, *args, &block)
        in_thread do
          with_fx(fx_name, *args, &block)
        end
      end




      def with_fx(fx_name, *args, &block)
        raise "with_fx must be called with a do/end block" unless block
        raise "with_fx block must only accept 0 or 1 args" unless [0, 1].include?(block.arity)

        ## Munge args
        args_h = resolve_synth_opts_hash_or_array(args)
        args_h[:reps] = 1 unless args_h[:reps]

        ## Teach with_fx to do nothing if fx_name is :none
        if fx_name == :none || !should_trigger?(args_h)
          if block.arity == 0
            return args_h[:reps].times do
              block.call
            end
          else
            bn = BlankNode.new(args_h)
            return args_h[:reps].times do
              block.call(bn)
            end
          end
        end

        # Determine the scsynth name for the FX.
        # If the FX is built-in then there will be info available - and the
        # FX name should be prepended with fx_
        #
        # If the FX is external (and we have explicitly allowed the use of
        # external FX), then just use the name the user specified
        fx_synth_name = "fx_#{fx_name}"
        info = Synths::SynthInfo.get_info(fx_synth_name)
        unless info
          raise "Unknown FX #{fx_name.inspect}" unless __thread_locals.get(:sonic_pi_mod_sound_use_external_synths)
          fx_synth_name = fx_name
        end

        resolve_buffer_args!(args_h, info) if info

        tracker = SynthTracker.new
        orig_tracker = __system_thread_locals.get(:sonic_pi_local_mod_fx_tracker)

        external_fx_t = Thread.current
        gc_init_completed = Promise.new
        fx_t_completed = Promise.new


        # These will be assigned later...
        fx_synth = nil
        new_bus = nil
        fx_container_group = nil
        fx_synth_group = nil
        block_res = nil
        block_exception = nil

        __no_kill_block do

          ## We're in a no_kill block, so the user can't randomly kill
          ## the current thread. That means it's safe to set up the
          ## synth trackers, create the fx synth and busses and modify
          ## the thread local to make sure new synth triggers in this
          ## thread output to this fx synth. We can also create a gc
          ## thread to wait for the current thread to either exit
          ## correctly or to die and to handle things appropriately.


          ## Create a new bus for this fx chain
          begin
            new_bus = @mod_sound_studio.new_fx_bus
          rescue AllocationError
            # We couldn't create the bus so treat as if the FX was :none
            # and return early
            STDOUT.puts "FX-DEBUG bus-exhausted fx=#{fx_name} job=#{current_job_id} - FX BYPASSED"
            STDOUT.flush
            __delayed_serious_warning "All busses allocated - unable to honour FX"
            if block.arity == 0
              return args_h[:reps].times do
                block.call
              end
            else
              bn = BlankNode.new(args_h)
              return args_h[:reps].times do
                block.call(bn)
              end
            end
          end

          args_h["in_bus"] = new_bus

          # Create new group for this FX - this is to enable the FX to be triggered at logical time
          # whilst ensuring it is in the correct position in the scsynth node tree.
          fx_container_group = @mod_sound_studio.new_group(:tail, current_group, "Run-#{current_job_id}-#{fx_name}")
          fx_synth_group = @mod_sound_studio.new_group(:head, fx_container_group, "Run-#{current_job_id}-#{fx_name}-synths")

          ## Create a 'GC' thread to safely handle completion of the FX
          ## block (or the case that the thread dies) and to clean up
          ## everything appropriately (i.e. ensure the FX synth has
          ## been killed).
          Thread.new do
            __system_thread_locals.set(:sonic_pi_local_thread_group, :gc)
            Thread.current.priority = -10
            ## Need to block until either the thread died (which will be
            ## if the job was stopped whilst this fx block was being
            ## executed or if the fx block has completed.
            fx_completed = Promise.new
            subthreads = nil
            t1 = Thread.new do
              __system_thread_locals.set(:sonic_pi_local_thread_group, :gc_parent_join)
              Thread.current.priority = -10
              external_fx_t.join

              # just grab all the subthreads - they're likely to be nuked anyway
              subthreads = __system_thread_locals(external_fx_t).get(:sonic_pi_local_spider_subthreads)
              ## Parent thread died - user must have stopped
              fx_completed.deliver! :thread_joined, false
            end

            t2 = Thread.new do
              __system_thread_locals.set(:sonic_pi_local_thread_group, :gc_fx_block_join)
              Thread.current.priority = -10
              subthreads = fx_t_completed.get
              ## FX block completed
              fx_completed.deliver! :fx_block_completed, false
            end

            ## Block!
            fx_completed.get
            ## Clean up blocking alert threads (one of them already
            ## completed, but kill both for completeness)
            t1.kill
            t2.kill

            Thread.new do
              __system_thread_locals.set(:sonic_pi_local_thread_group, :gc_kill_fx_synth)
              Thread.current.priority = -10
              if info
                kill_delay = args_h[:kill_delay] || info.kill_delay(args_h) || 1
              else
                kill_delay = args_h[:kill_delay] || 1
              end
              subthreads.each do |st|
                st.join
                __system_thread_locals(st).get(:sonic_pi_local_spider_subthread_empty).get
              end
              tracker.block_until_finished
              Kernel.sleep(kill_delay)
              # If the job was stopped, the job group (and hence this
              # fx_container_group child) may already have been freed by
              # kill_job_group. Re-freeing it here would trigger a
              # spurious "/n_free Node XXX not found" server error, so
              # only kill if the group is still live.
              #
              # Scheduled, not immediate. Synths are triggered as
              # timestamped bundles, so the server orders them by its own
              # clock; an immediate kill skips that queue entirely and can
              # therefore overtake a trigger that has been sent but not yet
              # run. The group is then gone when the synth is created and
              # the server answers "/s_new failed - Group N not found" —
              # the note is silently dropped. Routing the kill through the
              # same timestamped path puts both on one clock, so the kill
              # cannot be reordered ahead of work that was queued first.
              fx_container_group.kill unless fx_container_group.destroyed?
            end

            gc_init_completed.deliver! true
          end ## end gc collection thread definition


        end

        ## Trigger new fx synth (placing it in the fx group) and
        ## piping the in and out busses correctly
        if info
          use_logical_clock = info.trigger_with_logical_clock?
          t_minus_delta = use_logical_clock == :t_minus_delta
        else
          t_minus_delta = true
          use_logical_clock = true
        end
        fx_synth = trigger_fx(fx_synth_name, args_h, info, new_bus, fx_container_group, !use_logical_clock, t_minus_delta)
        __delayed_flash_block_from_caller(block)

        ## Now actually execute the fx block. Pass the fx synth in as a
        ## parameter if the block was defined with a param.

        orig_subthreads = __system_thread_locals.get(:sonic_pi_local_spider_subthreads).to_a.clone
        orig_out_bus = current_out_bus
        orig_synth_group = current_group
        # Capture the gen these refs were valid for. If a cold-swap
        # fires during the block, orig_synth_group/orig_out_bus go
        # stale; restoring them with their original gen makes
        # current_group/out_bus's next read correctly detect stale
        # and refetch rather than blindly using the dead ref.
        orig_gen = @cold_swap_generation.value

        # Set the gen alongside the cached refs so current_group /
        # current_out_bus accept them as live (else the just-set
        # values would be tagged with whatever stale gen was there
        # before, and the next read would treat them as invalidated).
        cur_gen = @cold_swap_generation.value
        __system_thread_locals.set(:sonic_pi_mod_sound_job_group, fx_synth_group)
        __system_thread_locals.set(:sonic_pi_mod_sound_job_group_gen, cur_gen)
        __system_thread_locals.set(:sonic_pi_mod_sound_synth_out_bus, new_bus)
        __system_thread_locals.set(:sonic_pi_mod_sound_synth_out_bus_gen, cur_gen)
        __system_thread_locals.set_local(:sonic_pi_local_mod_fx_tracker, tracker)

        begin
          if block.arity == 0
            args_h[:reps].times do
              block_res = block.call
            end
          else
            args_h[:reps].times do
              block_res = block.call(fx_synth)
            end
          end
        rescue => e
          block_exception = e
        ensure
          subthreads = __system_thread_locals.get(:sonic_pi_local_spider_subthreads).to_a - orig_subthreads
          fx_t_completed.deliver! subthreads
          ## Reset out bus to value prior to this with_fx block.
          # Restore the ORIGINAL gen so current_group/out_bus correctly
          # detect stale-ness if a cold-swap fired during the block.
          __system_thread_locals.set(:sonic_pi_mod_sound_job_group, orig_synth_group)
          __system_thread_locals.set(:sonic_pi_mod_sound_job_group_gen, orig_gen)
          __system_thread_locals.set(:sonic_pi_mod_sound_synth_out_bus, orig_out_bus)
          __system_thread_locals.set(:sonic_pi_mod_sound_synth_out_bus_gen, orig_gen)
          __system_thread_locals.set_local(:sonic_pi_local_mod_fx_tracker, orig_tracker)
        end


        raise block_exception if block_exception

        # Wait for gc thread to complete. Once the gc thread has
        # completed, the tracker has been successfully removed, and all
        # the block threads have been determined. The gc thread has
        # spawned a new thread joining on those and waiting for all
        # remaining synths to complete and can be left to work in the
        # background...
        gc_init_completed.get

        # return result of block
        block_res
      end
      doc name:           :with_fx,
          arg_kinds:     [:fx],
          introduced:     Version.new(2,0,0),
          summary:        "Use Studio FX",
          usage_example:  "with_fx :reverb do ... end",
          doc:            "This applies the named effect (FX) to everything within a given `do`/`end` block. Effects may take extra parameters to modify their behaviour. See FX help for parameter details.

For advanced control, it is also possible to modify the parameters of an effect within the body of the block. If you define the block with a single argument, the argument becomes a reference to the current effect and can be used to control its parameters (see examples).",
          args:           [[:fx_name, :symbol]],
          opts:           {reps: "Number of times to repeat the block in an iteration.",
          kill_delay:     "Amount of time to wait after all synths triggered by the block have completed before stopping and freeing the effect synthesiser." },
          accepts_block:  true,
          requires_block: true,
          intro_fn:       true,
          examples:      ["
# Basic usage
with_fx :distortion do # Use the distortion effect with default parameters
  play 50 # => plays note 50 with distortion
  sleep 2
  sample :loop_amen # => plays the loop_amen sample with distortion too
end",


        "# Specify effect parameters
with_fx :level, amp: 0.3 do # Use the level effect with the amp parameter set to 0.3
  play 50
  sleep 2
  sample :loop_amen
end",

        "
# Controlling the effect parameters within the block
with_fx :reverb, mix: 0.1 do |fx|
  # here we set the reverb level quite low to start with (0.1)
  # and we can change it later by using the 'fx' reference we've set up

  play 60 # plays note 60 with a little bit of reverb
  sleep 4

  control fx, mix: 0.5 # change the parameters of the effect to add more reverb
  play 60 # again note 60 but with more reverb
  sleep 4

  control fx, mix: 1 # change the parameters of the effect to add more reverb
  play 60 # plays note 60 with loads of reverb
  sleep 4
end",

        "
# Repeat the block 16 times internally
with_fx :reverb, reps: 16 do
  play (scale :e3, :minor_pentatonic), release: 0.2
  sleep 0.25
end

# The above is a shorthand for this:
with_fx :reverb do
  16.times do
    play (scale :e3, :minor_pentatonic), release: 0.2
    sleep 0.25
  end
end
"
      ]



      def current_synth
        current_synth_name
      end
      doc name:          :current_synth,
          introduced:    Version.new(2,0,0),
          summary:       "Get current synth",
          usage_example: "current_synth",
          doc:           "Returns the current synth name.

This can be set via the fns `use_synth` and `with_synth`.",
          args:          [],
          opts:          nil,
          accepts_block: false,
          examples:      ["
puts current_synth # Print out the current synth name"]




      def current_synth_defaults
        __thread_locals.get(:sonic_pi_mod_sound_synth_defaults)
      end
      doc name:          :current_synth_defaults,
          introduced:    Version.new(2,0,0),
          summary:       "Get current synth defaults",
          usage_example: "current_synth_defaults",
          doc:           "Returns the current synth defaults. This is a map of synth arg names to values.

This can be set via the fns `use_synth_defaults`, `with_synth_defaults`, `use_merged_synth_defaults` and `with_merged_synth_defaults`.",
          args:          [],
          opts:          nil,
          accepts_block: false,
          examples:      ["
use_synth_defaults amp: 0.5, cutoff: 80
play 50 # Plays note 50 with amp 0.5 and cutoff 80
puts current_synth_defaults #=> Prints {amp: 0.5, cutoff: 80}"]




      def current_sample_defaults
        __thread_locals.get(:sonic_pi_mod_sound_sample_defaults)
      end
      doc name:          :current_sample_defaults,
          introduced:    Version.new(2,5,0),
          summary:       "Get current sample defaults",
          usage_example: "current_sample_defaults",
          doc:           "Returns the current sample defaults. This is a map of synth arg names to either values or functions.

This can be set via the fns `use_sample_defaults`, `with_sample_defaults`, `use_merged_sample_defaults` and `with_merged_sample_defaults`.",
          args:          [],
          opts:          nil,
          accepts_block: false,
          examples:      ["
use_sample_defaults amp: 0.5, cutoff: 80
sample :loop_amen # Plays amen break with amp 0.5 and cutoff 80
puts current_sample_defaults #=> Prints {amp: 0.5, cutoff: 80}"]









      def current_volume
        @mod_sound_studio.volume
      end
      doc name:          :current_volume,
          introduced:    Version.new(2,0,0),
          summary:       "Get current volume",
          usage_example: "current_volume",
          doc:           "Returns the current volume: the fader after the main limiter, a value between `0` and `1` where `1` is unity.

This can be set via the fn `set_volume!`. For the drive into the limiter, see `current_drive`.",
          args:          [],
          opts:          nil,
          accepts_block: false,
          examples:      ["
puts current_volume # Print out the current volume",
        "set_volume! 0.5
puts current_volume #=> 0.5"]




      def current_drive
        # Inverse of set_drive!'s dB-linear mapping (gain = 0.25 * 16**amount).
        Math.log(@mod_sound_studio.drive / 0.25) / Math.log(16)
      end
      doc name:          :current_drive,
          introduced:    Version.new(5,0,0),
          summary:       "Get current drive",
          usage_example: "current_drive",
          doc:           "Returns the current drive as a value between `0` and `1`, on the same scale as `set_drive!`: `0` is -12 dB into the main limiter, `0.5` is unity and `1` is +12 dB.

This can be set via the fn `set_drive!`. For the volume fader after the limiter, see `current_volume`.",
          args:          [],
          opts:          nil,
          accepts_block: false,
          examples:      ["
puts current_drive # Print out the current drive",
        "set_drive! 0.75
puts current_drive #=> 0.75"]







      def current_debug
        !__thread_locals.get(:sonic_pi_mod_sound_synth_silent)
      end
      doc name:          :current_debug,
          introduced:    Version.new(2,0,0),
          summary:       "Get current debug status",
          usage_example: "current_debug",
          doc:           "Returns the current debug setting (`true` or `false`).

This can be set via the fns `use_debug` and `with_debug`.",
          args:          [],
          opts:          nil,
          accepts_block: false,
          examples:      ["
puts current_debug # Print out the current debug setting"]




      def current_arg_checks
        __thread_locals.get(:sonic_pi_mod_sound_check_synth_args)
      end
      doc name:          :current_arg_checks,
          introduced:    Version.new(2,0,0),
          summary:       "Get current arg checking status",
          usage_example: "current_arg_checks",
          doc:           "Returns the current arg checking setting (`true` or `false`).

This can be set via the fns `use_arg_checks` and `with_arg_checks`.",
          args:          [],
          opts:          nil,
          accepts_block: false,
          examples:      ["
puts current_arg_checks # Print out the current arg check setting"]




      def set_volume!(vol, now=false, silent=false)
        @mod_sound_studio.set_volume vol, now, silent
      end
      doc name:          :set_volume!,
          introduced:    Version.new(2,0,0),
          summary:       "Set volume globally",
          usage_example: "set_volume! 0.5",
          doc:           "Set the volume to `vol`, a value between `0` and `1` inclusive. Values outside that range are trimmed. Default is `1`.

This is the fader *after* the main limiter, so it cannot change how anything sounds, only how loud it comes out. Use it to match a PA or an audio interface without altering the mix. It matches the Volume dial in the audio preferences.

To make the mix louder and denser instead, use `set_drive!`, which pushes the mix into the limiter.",
          args:          [[:vol, :number]],
          opts:          nil,
          accepts_block: false,
          modifies_env: true,
          examples:      ["
set_volume! 0.5 # Halve the output level without changing the mix",

        "set_volume! 2 # Out of range, so sets volume to 1"
      ]


      def set_drive!(amount, now=false, silent=false)
        amount = 0 if amount < 0
        amount = 1 if amount > 1
        # Linear in dB across the Drive control's range: 0 is 0.25x
        # (-12 dB), 0.5 is unity, 1 is 4x (+12 dB).
        gain = 0.25 * (16 ** amount)
        @mod_sound_studio.set_drive gain, now, silent
      end
      doc name:          :set_drive!,
          introduced:    Version.new(5,0,0),
          summary:       "Set drive globally",
          usage_example: "set_drive! 0.75",
          doc:           "Set the drive to `amount`, a value between `0` and `1` inclusive. Values outside that range are trimmed. Default is `0.5`.

Drive is the gain into the main limiter, so it controls how hard the mix is pushed into it: raise it and the mix gets louder and denser, but its character changes too. The scale is even in decibels: `0` is a quarter of unity gain (-12 dB), `0.5` is unity and `1` is four times unity (+12 dB). It matches the Drive control in the audio preferences; watch the level meter there to see what it costs.

To change how loud the output is without altering the mix at all, use `set_volume!`, which is the fader after the limiter.",
          args:          [[:amount, :number]],
          opts:          nil,
          accepts_block: false,
          modifies_env: true,
          examples:      ["
set_drive! 0.5 # Reset drive to unity gain",

        "set_drive! 0.75 # Push the mix 6 dB harder into the limiter",

        "set_drive! 1 # Maximum squash: 12 dB into the limiter"
      ]




      def sample_loaded?(*args)
        filts_and_sources, _ = sample_split_filts_and_opts(args)
        path = resolve_sample_path(filts_and_sources)

        path = File.expand_path(path)
        return @mod_sound_studio.sample_loaded?(path)
      end

      doc name:          :sample_loaded?,
          arg_kinds:     [:sample],
          introduced:    Version.new(2,2,0),
          summary:       "Test if sample was pre-loaded",
          usage_example: "sample_loaded? :loop_amen",
          doc:           "Given a path to a `.wav`, `.wave`, `.aif`, `.aiff`, `.ogg`, `.oga`, `.flac` or `.mp3` file, returns `true` if the sample has already been loaded.",
          args:          [[:path, :string]],
          opts:          nil,
          accepts_block: false,
          examples:      ["
load_sample :elec_blip # :elec_blip is now loaded and ready to play as a sample
puts sample_loaded? :elec_blip # prints true because it has been pre-loaded
puts sample_loaded? :misc_burp # prints false because it has not been loaded"]


      def load_sample(*args)
        filts_and_sources, _ = sample_split_filts_and_opts(args)
        path = sample_find_candidates(filts_and_sources)[0]
        load_sample_at_path path
      end
      doc name:          :load_sample,
          arg_kinds:     [:sample],
          introduced:    Version.new(2,0,0),
          summary:       "Pre-load first matching sample",
          usage_example: "load_sample :loop_amen",
          doc:           "Given a path to a `.wav`, `.wave`, `.aif`, `.aiff`, `.ogg`, `.oga`, `.flac` or `.mp3` file, pre-loads the sample into memory.

You may also specify the same set of source and filter pre-args available to `sample` itself. `load_sample` will then load the first matching sample. Use `load_samples` to load all matching samples. See `sample`'s docs for more information." ,
          args:          [[:path, :string]],
          opts:          nil,
          accepts_block: false,
          examples:      ["
load_sample :elec_blip # :elec_blip is now loaded and ready to play as a sample
sample :elec_blip # No delay takes place when attempting to trigger it",

"# Using source and filter pre-args
dir = \"/path/to/sample/dir\"
load_sample dir # loads first matching sample in \"/path/to/sample/dir\"
load_sample dir, 1 # loads sample with index 1 in \"/path/to/sample/dir\"
load_sample dir, :foo # loads sample with name \"foo\" in \"/path/to/sample/dir\"
load_sample dir, \"quux\" # loads first sample with file name containing \"quux\" in \"/path/to/sample/dir\"
load_sample dir, /[Bb]ar/ # loads first sample which matches regex /[Bb]ar/ in \"/path/to/sample/dir\"
"      ]


      def load_samples(*args)
        filts_and_sources, _ = sample_split_filts_and_opts(args)
        paths = sample_find_candidates(filts_and_sources)
        paths.map do |p|
          load_sample_at_path p
        end
      end
      doc name:          :load_samples,
          arg_kinds:     [:sample],
          introduced:    Version.new(2,0,0),
          summary:       "Pre-load all matching samples",
          usage_example: "load_samples [:bd_haus, :loop_amen]",
          doc:           "Given a directory containing multiple `.wav`, `.wave`, `.aif`, `.aiff`, `.ogg`, `.oga`, `.flac` or `.mp3` files, pre-loads all the samples into memory.

 You may also specify the same set of source and filter pre-args available to `sample` itself. `load_samples` will load all matching samples (not just the sample `sample` would play given the same opts) - see `sample`'s docs for more information." ,
          args:          [[:paths, :list]],
          opts:          nil,
          accepts_block: false,
          examples:      ["
 load_samples :elec_blip # :elec_blip is now loaded and ready to play as a sample
 sample :elec_blip # No delay takes place when attempting to trigger it",

 "# Using source and filter pre-args
 dir = \"/path/to/sample/dir\"
 load_samples dir # loads all samples in \"/path/to/sample/dir\"
 load_samples dir, 1 # loads sample with index 1 in \"/path/to/sample/dir\"
 load_samples dir, :foo # loads sample with name \"foo\" in \"/path/to/sample/dir\"
 load_samples dir, \"quux\" # loads all samples with file names containing \"quux\" in \"/path/to/sample/dir\"
 load_samples dir, /[Bb]ar/ # loads all samples which match regex /[Bb]ar/ in \"/path/to/sample/dir\"

 "]






      def load_sample_at_path(path)
        case path
        when String
          raise "Attempted to load sample with an empty string as path" if path.empty?
          path = File.expand_path(path)
          info, cached = @mod_sound_studio.load_sample(path)
          __info "Loaded sample #{unify_tilde_dir(path).inspect}" unless cached
          return info
        when Numeric
          freesound(path)
        else
          raise "Unknown sample description: #{path.inspect}\n expected a string containing a path."
        end
      end




      def sample_info(*args)
        sample_buffer(*args)
      end
      doc name:          :sample_info,
          arg_kinds:     [:sample],
          introduced:    Version.new(2,0,0),
          summary:       "Get sample information",
          usage_example: "sample_info :loop_amen",
          doc:           "Alias for the `load_sample` method. Loads sample if necessary and returns sample information.",
          args:          [[:path, :string]],
          opts:          nil,
          accepts_block: false,
          examples:      ["see load_sample"]




      def sample_buffer(*args)
        filts_and_sources, _ = sample_split_filts_and_opts(args)
        path = resolve_sample_path(filts_and_sources)
        load_sample_at_path(path)
      end
      doc name:          :sample_buffer,
          arg_kinds:     [:sample],
          introduced:    Version.new(2,0,0),
          summary:       "Get sample data",
          usage_example: "sample_buffer(:loop_amen)",
          doc:           "Alias for the `load_sample` method. Loads sample if necessary and returns buffer information.",
          args:          [[:path, :string]],
          opts:          nil,
          accepts_block: false,
          examples:      ["see load_sample"]


      def sample_duration(*args)
        filts_and_sources, args_a = sample_split_filts_and_opts(args)
        path = resolve_sample_path(filts_and_sources)

        if path.nil?
            raise ArgumentError.new("Error calling sample_duration: filters matched no samples")
        end

        dur = load_sample_at_path(path).duration
        args_h = merge_synth_arg_maps_array(args_a)

        normalise_and_resolve_sample_args(path, args_h, nil, true)

        start = args_h[:start] || 0
        start = [1, [0, start].max].min
        finish = args_h[:finish] || 1
        finish = [1, [0, finish].max].min
        rate = args_h[:rate] || 1

        if finish > start
          len = finish - start
        else
          len = start - finish
        end

        real_dur = dur * 1.0/(rate.abs) * len

        if args_h.has_key?(:sustain) && args_h[:sustain] != -1
          attack = [0, args_h[:attack].to_f].max
          decay = [0, args_h[:decay].to_f].max
          sustain = [0, args_h[:sustain].to_f].max
          release = [0, args_h[:release].to_f].max
          real_dur = [attack + decay + sustain + release, real_dur].min
        end

        if __thread_locals.get(:sonic_pi_spider_arg_bpm_scaling)
          return real_dur.to_f / __get_spider_sleep_mul
        else
          return real_dur
        end
      end

      doc name:          :sample_duration,
          arg_kinds:     [:sample],
          introduced:    Version.new(2,0,0),
          summary:       "Get duration of sample in beats",
          usage_example: "sample_duration :loop_amen",
          doc:           "Given the name of a loaded sample, or a path to a `.wav`, `.wave`, `.aif`, `.aiff`, `.ogg`, `.oga`, `.flac` or `.mp3` file returns the length of time in beats that the sample would play for. `sample_duration` understands and accounts for all the opts you can pass to `sample` which have an effect on the playback duration such as `rate:`. The time returned is scaled to the current BPM.

*Note:* avoid using `sample_duration` to set the sleep time in `live_loop`s, prefer stretching the sample with the `beat_stretch:` opt or changing the BPM instead. See the examples below for details.",
          args:          [[:path, :string]],
          opts:          {:rate    => "Rate modifier. For example, doubling the rate will halve the duration.",
                          :start   => "Start position of sample playback as a value from 0 to 1",
                          :finish  => "Finish position of sample playback as a value from 0 to 1",
                          :attack  => "Duration of the attack phase of the envelope.",
                          :decay   => "Duration of the decay phase of the envelope.",
                          :sustain => "Duration of the sustain phase of the envelope.",
                          :release => "Duration of the release phase of the envelope.",
                          :beat_stretch  => "Change the rate of the sample so that its new duration matches the specified number of beats.",
                          :pitch_stretch => "Change the rate of the sample so that its new duration matches the specified number of beats but attempt to preserve pitch.",
                          :rpitch        => "Change the rate to shift the pitch up or down the specified number of MIDI notes."},

          accepts_block: false,
          examples:      ["
# Simple use
puts sample_duration(:loop_garzul) # returns 16.0 because this sample is 8 seconds long
                                   # (16 beats at the default BPM of 120)
",

"
# The result is scaled to the current BPM
use_bpm 60
puts sample_duration(:loop_garzul) # => 8.0
use_bpm 90
puts sample_duration(:loop_garzul) # => 12.0
use_bpm 21
puts sample_duration(:loop_garzul) # => 2.8
",

"
# Avoid using sample_duration to set the sleep time in live_loops

live_loop :avoid_this do               # It is possible to use sample_duration to drive the frequency of a live loop.
  with_fx :slicer do                   # However, if you're using a rhythmical sample such as a drum beat and it isn't
    sample :loop_amen                  # in the same BPM as the current BPM, then the FX such as this slicer will be
    sleep sample_duration(:loop_amen)  # badly out of sync. This is because the slicer slices at the current BPM and
  end                                  # this live_loop is looping at a different BPM (that of the sample)
end

live_loop :prefer_this do              # Instead prefer to set the BPM of the live_loop to match the sample. It has
  use_sample_bpm :loop_amen            # two benefits. Now our sleep is a nice and simple 1 (as it's one beat).
  with_fx :slicer do                   # Also, our slicer now works with the beat and sounds much better.
    sample :loop_amen
    sleep 1
  end
end

live_loop :or_this do                  # Alternatively we can beat_stretch the sample to match the current BPM. This has the
  with_fx :slicer do                   # side effect of changing the rate of the sample (and hence the pitch). However, the
    sample :loop_amen, beat_stretch: 2 # FX works nicely in time and the sleep time is also a simple 2.
    sleep 2
  end
end
",

"
# The standard sample opts are also honoured

use_bpm 60                                                        # One beat is now one second

                                                                  # Playing a sample at standard speed will return standard length
sample_duration :loop_garzul, rate: 1                             # => 8.0

                                                                  # Playing a sample at half speed will double duration
sample_duration :loop_garzul, rate: 0.5                           # => 16.0

                                                                  # Playing a sample at double speed will halve duration
sample_duration :loop_garzul, rate: 2                             # => 4.0

                                                                  # Playing a sample backwards at double speed will halve duration
sample_duration :loop_garzul, rate: -2                            # => 4.0

                                                                  # Without an explicit sustain: opt attack: just affects amplitude not duration
sample_duration :loop_garzul, attack: 1                           # => 8.0
sample_duration :loop_garzul, attack: 100                         # => 8.0
sample_duration :loop_garzul, attack: 0                           # => 8.0

                                                                  # Without an explicit sustain: opt release: just affects amplitude not duration
sample_duration :loop_garzul, release: 1                          # => 8.0
sample_duration :loop_garzul, release: 100                        # => 8.0
sample_duration :loop_garzul, release: 0                          # => 8.0

                                                                  # Without an explicit sustain: opt decay: just affects amplitude not duration
sample_duration :loop_garzul, decay: 1                            # => 8.0
sample_duration :loop_garzul, decay: 100                          # => 8.0
sample_duration :loop_garzul, decay: 0                            # => 8.0

                                                                  # With an explicit sustain: opt, if the attack + decay + sustain + release envelope
                                                                  # duration is less than the sample duration time, the envelope will shorten the
                                                                  # sample time.
sample_duration :loop_garzul, sustain: 0, attack: 0.5             # => 0.5
sample_duration :loop_garzul, sustain: 0, decay: 0.1              # => 0.1
sample_duration :loop_garzul, sustain: 0, release: 1              # => 1.0
sample_duration :loop_garzul, sustain: 2, attack: 0.5, release: 1 # => 3.5

                                                                  # If the envelope duration is longer than the sample it will not affect the
                                                                  # sample duration
sample_duration :loop_garzul, sustain: 0, attack: 8, release: 3   # => 8


                                                                  # All other opts are taken into account before the comparison with the envelope opts.
sample_duration :loop_garzul, rate: 10                            # => 0.8
sample_duration :loop_garzul, sustain: 0, attack: 0.9, rate: 10   # => 0.8 (The duration of the sample is less than the envelope length so wins)


                                                                  # The rpitch: opt will modify the rate to shift the pitch of the sample up and down
                                                                  # and therefore affects duration.
sample_duration :loop_garzul, rpitch: 12                          # => 4.0
sample_duration :loop_garzul, rpitch: -12                         # => 16

                                                                  # The rpitch: and rate: opts combine together.
sample_duration :loop_garzul, rpitch: 12, rate: 2                 # => 2.0

                                                                  # The beat_stretch: opt stretches the sample so that its duration matches the value.
                                                                  # It also combines with rate:
sample_duration :loop_garzul, beat_stretch: 3                     # => 3.0
sample_duration :loop_garzul, beat_stretch: 3, rate: 0.5          # => 6.0

                                                                  # The pitch_stretch: opt acts identically to beat_stretch when just considering sample
                                                                  # duration.
sample_duration :loop_garzul, pitch_stretch: 3                    # => 3.0
sample_duration :loop_garzul, pitch_stretch: 3, rate: 0.5         # => 6.0

                                                                  # The start: and finish: opts can also shorten the sample duration and also combine
                                                                  # with other opts such as rate:
sample_duration :loop_garzul, start: 0.5                          # => 4.0
sample_duration :loop_garzul, start: 0.5, finish: 0.75            # => 2.0
sample_duration :loop_garzul, finish: 0.5, start: 0.75            # => 2.0
sample_duration :loop_garzul, rate: 2, finish: 0.5, start: 0.75 # => 1.0
",
"
# Triggering samples one after another

sample :loop_amen                    # start the :loop_amen sample
sleep sample_duration(:loop_amen)    # wait for the duration of :loop_amen before
sample :loop_amen                    # starting it again
"



      ]

      def sample_split_filts_and_opts(args)
        idx = args.find_index {|el| el.is_a?(Hash)}
        if idx
          filts_and_sources =  args[0...idx]
          opts = args[idx..-1]
        else
          filts_and_sources =  args
          opts = {}
        end

        filts_and_sources.map! do |f|
          if f.is_a? SampleBuffer
            f.path
          else
            f
          end
        end

        # remove any nils
        filts_and_sources.compact!

        return filts_and_sources, opts
      end

      def resolve_sample_paths(filts_and_sources)
        return filts_and_sources if filts_and_sources.size == 1 && filts_and_sources[0].is_a?(Buffer)
        sample_find_candidates(filts_and_sources)
      end

      def resolve_sample_path(filts_and_sources)
        resolve_sample_paths(filts_and_sources)[0]
      end




      def sample_paths(*args)
        filts_and_sources, _ = sample_split_filts_and_opts(args)
        resolve_sample_paths(filts_and_sources).ring
      end
      doc name:          :sample_paths,
          introduced:    Version.new(2,10,0),
          summary:       "Sample Pack Filter Resolution",
          usage_example: "sample_paths \"/path/to/samples/\"",
          doc:           "Accepts the same pre-args and opts as `sample` and returns a ring of matched sample paths.",
          args:          [[:pre_args, :source_and_filter_types]],
          returns:       :ring,
          opts:          nil,
          accepts_block: false,
          examples:      ["
sample_paths \"/path/to/samples/\" #=> ring of all top-level samples in /path/to/samples",
"
sample_paths \"/path/to/samples/**\" #=> ring of all nested samples in /path/to/samples",
"
sample_paths \"/path/to/samples/\", \"foo\" #=> ring of all samples in /path/to/samples
                                                containing the string \"foo\" in their filename."     ]




      def sample(*args, &blk)
        filts_and_sources, args_a = sample_split_filts_and_opts(args)
        args_h = merge_synth_arg_maps_array(args_a)
        tls = __thread_locals.get(:sonic_pi_mod_sound_sample_defaults) || {}

        args_h = tls.merge(args_h).to_h

        if filts_and_sources.size == 0
          if args_h.has_key?(:path)
            # handle case where sample receives only opts
            path = resolve_sample_path([args_h.delete(:path)])
          else
            __delayed_message "sample #{filts_and_sources.inspect}\n           - no match found, skipping."
            return BlankNode.new(args_h)
          end
        else
          path = resolve_sample_path(filts_and_sources)
        end

        if path == nil
          __delayed_message "sample #{filts_and_sources.inspect}\n           - no match found, skipping."
          return BlankNode.new(args_h)
        end

        path = unify_tilde_dir(path) if path.is_a? String

        # Combine thread local defaults here as
        # normalise_and_resolve_synth_args has only been taught about
        # synth thread local defaults

        if @mod_sound_studio.sample_loaded?(path)
          res_node = trigger_sampler path, args_h
        else
          # The loader thread's backtrace lacks the user's frame, so capture
          # the flash location here or the first trigger never flashes.
          flash_ws, flash_line = __caller_workspace_line
          res = Promise.new
          in_thread do
            node = trigger_sampler path, args_h
            __delayed_flash(flash_ws, flash_line) if flash_ws && !node.is_a?(BlankNode)
            res.deliver!(node)
          end
          res_node = LazyNode.new(res)
        end

        if block_given?
          in_thread do
            blk.call(res_node)
          end
        end
        res_node
      end

      doc name:          :sample,
          arg_kinds:     [:sample],
          introduced:    Version.new(2,0,0),
          summary:       "Trigger sample",
          usage_example: "sample :loop_amen",
          doc:           "Play back a recorded sound file (sample). Sonic Pi comes with lots of great samples included (see the section under help) but you can also load and play `.wav`, `.wave`, `.aif`, `.aiff`, `.ogg`, `.oga`, `.flac` or `.mp3` files from anywhere on your computer too. To play a built-in sample use the corresponding keyword such as `sample :bd_haus`. To play any file on your computer use a full path such as `sample \"/path/to/sample.wav\"`.

There are many opts for manipulating the playback. For example, the `rate:` opt affects both the speed and the pitch of the playback. To control the rate of the sample in a pitch-meaningful way take a look at the `rpitch:` opt.

The sampler synth has three separate envelopes - one for amplitude, one for a low pass filter and another for a high pass filter. These work very similar to the standard synth envelopes except for two major differences. Firstly, the envelope times do not stretch or shrink to match the BPM. Secondly, the sustain time by default stretches to make the envelope fit the length of the sample. This is explained in detail in the tutorial.

As a shorthand you may set `duration:` instead of `sustain:` (just as with `play`). This sets the *total* length of the amplitude envelope (`attack:` + `decay:` + `sustain:` + `release:`), so `duration:` picks the `sustain:` for you. Note that this can only ever make a sample play for *less* than its natural length: if the requested duration is longer than the sample, the sample simply plays through to its natural end (there is no silent padding, and any `release:` scheduled beyond that point is not heard). To make a sample last for a specific number of beats by changing its speed instead, use `beat_stretch:`.

Samples are loaded on-the-fly when first requested (and subsequently remembered). If the sample loading process takes longer than the schedule ahead time, the sample trigger will be skipped rather than be played late and out of time. To avoid this you may preload any samples you wish to work with using `load_sample` or `load_samples`.

It is possible to set the `start:` and `finish:` positions within the sample to play only a sub-section of it. These values can be automatically chosen based on an onset detection algorithm which will essentially isolate each individual drum or synth hit in the sample and let you access each one by an integer index (floats will be rounded to the nearest integer value). See the `onset:` docstring and examples for more information.

Finally, the sampler supports a powerful filtering system to make it easier to work with large folders of samples. The filter commands must be used before the first standard opt. There are six kinds of filter parameters you may use:

1. Folder strings - `\"/foo/bar\"` - which will add all samples within the folder to the set of candidates.
2. Recursive folder strings - `\"/foo/bar/**\"` - Folder strings ending with `**` will add all samples contained within all subfolders (searched recursively).
3. Sample strings - `\"/path/to/sample.wav\"` - which will add the specific sample to the set of candidates.
4. Other strings - `\"foobar\"` - which will filter the candidates based on whether the filename contains the string.
5. Regular expressions - `/b[aA]z.*/` - which will filter the candidates based on whether the regular expression matches the filename.
6. Keywords - `:quux` - will filter the candidates based on whether the keyword is a direct match of the filename (without extension).
7. Numbers - `0` - will select the candidate with that index (wrapping round like a ring if necessary).
8. Lists of the above - `[\"/foo/bar\", \"baz\", /0-9.*/]` - will recurse down and work through the internal filter parameters as if they were in the top level.
9. Lambdas - `lambda {|s| [s.choose] }` - the ultimate power tool for filters. Allows you to create a custom fn which receives a list of candidates as an arg and which should return a new list of candidates (this may be smaller, larger, re-ordered it's up to you).

By combining commands which add to the candidates and then filtering those candidates it is possible to work with folders full of samples in very powerful ways. Note that the specific ordering of filter parameters is irrelevant with the exception of the numbers - in which case the last number is the index. All the candidates will be gathered first before the filters are applied.
",

          args:          [[:name_or_path, :symbol_or_string]],
          opts:          {:rate          => "Rate with which to play back the sample. Higher rates mean an increase in pitch and a decrease in duration. Default is 1.",
                          :beat_stretch  => "Stretch (or shrink) the sample to last for exactly the specified number of beats. Please note - this does *not* keep the pitch constant and is essentially the same as modifying the rate directly.",
                          :pitch_stretch => "Stretch (or shrink) the sample to last for exactly the specified number of beats. This attempts to keep the pitch constant using the `pitch:` opt. Note, it's very likely you'll need to experiment with the `window_size:`, `pitch_dis:` and `time_dis:` opts depending on the sample and the amount you'd like to stretch/shrink from original size.",
                          :attack        => "Time to reach full volume. Default is 0.",
                          :sustain       => "Time to stay at full volume. Default is to stretch to length of sample (minus attack and release times).",
                          :duration      => "Total length of the amplitude envelope (attack + decay + sustain + release), used to set `sustain:` automatically. Can only shorten a sample, never lengthen it (a longer duration than the sample just plays the whole sample). See `beat_stretch:` to change a sample's length by altering its speed.",
                          :release       => "Time (from the end of the sample) to go from full amplitude to 0. Default is 0.",
                          :start         => "Position in sample as a fraction between 0 and 1 to start playback. Default is 0.",
                          :finish        => "Position in sample as a fraction between 0 and 1 to end playback. Default is 1.",
                          :pan           => "Stereo position of audio. -1 is left ear only, 1 is right ear only, and values in between position the sound accordingly. Default is 0.",
                          :amp           => "Amplitude of playback.",
                          :pre_amp           => "Amplitude multiplier which takes place immediately before any internal FX such as the low pass filter, compressor or pitch modification. Use this opt if you want to overload the compressor.",
                          :onset         => "Analyse the sample with an onset detection algorithm and automatically set or override the `start:` and `finish:` opts to play the nth onset only. Allows you to treat a rhythm sample as a palette of individual drum/synth hits. If `start:` or `finish:` opts are used in addition to `onset:` then they will work within the onset rather than the whole sample. Floats are rounded to the nearest whole number.",
                          :on            => "If specified and false/nil/0 will stop the sample from being played. Ensures all opts are evaluated.",
                          :slice         => "Divides the sample duration evenly into `num_slices:` sections (defaults to 16) and set the `start:` and `finish:` opts to play the nth slice only. If `start:` or `finish:` opts are used in addition to `slice:` then they will work within the slice rather than the whole sample. Use the envelope opts to remove any clicks introduced if the slice boundary is in the middle of a sound. Also consider `onset:` as an alternative to `slice:`. If `onset:` is also used then the slices will be within the onset rather than the whole sample. Floats are rounded to the nearest whole number.",
                          :num_slices         => "Number of slices to divide the sample into when using the `slice:` opt. Defaults to 16. Floats are rounded to the nearest whole number.",
                          :norm              => "Normalise the audio (make quieter parts of the sample louder and louder parts quieter) - this is similar to the normaliser FX. This may emphasise any clicks caused by clipping.",
                          :lpf               => "Cutoff value of the built-in low pass filter (lpf) in MIDI notes. Unless specified, the lpf is *not* added to the signal chain.",
                          :lpf_init_level => "The initial low pass filter envelope value as a MIDI note. This envelope is bypassed if no lpf env opts are specified. Default value is to match the `lpf_min:` opt.",
                          :lpf_attack_level  => "The peak lpf cutoff (value of cutoff at peak of attack) as a MIDI note. Default value is to match the `lpf_decay_level:` opt.",
                          :lpf_decay_level   => "The level of lpf cutoff after the decay phase as a MIDI note. Default value is to match the `lpf_sustain_level:` opt.",
                          :lpf_sustain_level => "The sustain cutoff (value of lpf cutoff at sustain time) as a MIDI note. Default value is to match the `lpf_release_level:` opt.",
                          :lpf_release_level => "The final value of the low pass filter envelope as a MIDI note. This envelope is bypassed if no lpf env opts are specified. Default value is to match the `lpf:` opt.",
                          :lpf_attack        => "Attack time for lpf cutoff filter. Amount of time (in beats) for sound to reach full cutoff value. Default value is set to match amp envelope's attack value.",
                          :lpf_decay         => "Decay time for lpf cutoff filter. Amount of time (in beats) for sound to move from full cutoff value (cutoff attack level) to the cutoff sustain level. Default value is set to match amp envelope's decay value.",
                          :lpf_sustain       =>  "Amount of time for lpf cutoff value to remain at sustain level in beats. When -1 (the default) will auto-stretch.",
                          :lpf_release       => "Amount of time (in beats) for sound to move from lpf cutoff sustain value to lpf cutoff min value. Default value is set to match amp envelope's release value.",
                          :lpf_min           => "Starting value of the lpf cutoff envelope. Default is 30.",
                          :lpf_env_curve     => "Select the shape of the curve between levels in the lpf cutoff envelope. 1=linear, 2=exponential, 3=sine, 4=welch, 6=squared, 7=cubed.",
                          :hpf               => "Cutoff value of the built-in high pass filter (hpf) in MIDI notes. Unless specified, the hpf is *not* added to the signal chain.",
                          :hpf_init_level => "The initial high pass filter envelope value as a MIDI note. This envelope is bypassed if no hpf env opts are specified. Default value is set to 130.",
                          :hpf_attack_level  => "The peak hpf cutoff (value of cutoff at peak of attack) as a MIDI note. Default value is to match the `hpf_decay_level:` opt.",
                          :hpf_decay_level   => "The level of hpf cutoff after the decay phase as a MIDI note. Default value is to match the `hpf_sustain_level:` opt.",
                          :hpf_sustain_level => "The sustain cutoff (value of hpf cutoff at sustain time) as a MIDI note. Default value is to match the `hpf_release_level:` opt.",
                          :hpf_release_level => "The sustain hpf cutoff (value of hpf cutoff at sustain time) as a MIDI note. Default value is to match the `hpf:` opt.",
                          :hpf_attack        => "Attack time for hpf cutoff filter. Amount of time (in beats) for sound to reach full cutoff value. Default value is set to match amp envelope's attack value.",
                          :hpf_decay         => "Decay time for hpf cutoff filter. Amount of time (in beats) for sound to move from full cutoff value (cutoff attack level) to the cutoff sustain level. Default value is set to match amp envelope's decay value.",
                          :hpf_sustain       =>  "Amount of time for hpf cutoff value to remain at sustain level in beats. When -1 (the default) will auto-stretch.",
                          :hpf_release       => "Amount of time (in beats) for sound to move from hpf cutoff sustain value to hpf cutoff min value. Default value is set to match amp envelope's release value.",
                          :hpf_env_curve     => "Select the shape of the curve between levels in the hpf cutoff envelope. 1=linear, 2=exponential, 3=sine, 4=welch, 6=squared, 7=cubed.",
                          :hpf_max           => "Maximum value of the high pass filter envelope. Default is 200.",
                          :rpitch        => "Rate modified pitch. Multiplies the rate by the appropriate ratio to shift up or down the specified amount in MIDI notes. Please note - this does *not* keep the duration and rhythmical rate constant and is essentially the same as modifying the rate directly.",
                          :pitch         => "Pitch adjustment in semitones. 1 is up a semitone, 12 is up an octave, -12 is down an octave etc. Maximum upper limit of 24 (up 2 octaves). Lower limit of -72 (down 6 octaves). Decimal numbers can be used for fine tuning.",
                          :window_size   => "Pitch shift-specific opt - only honoured if the `pitch:` opt is used. Pitch shift works by chopping the input into tiny slices, then playing these slices at a higher or lower rate. If we make the slices small enough and overlap them, it sounds like the original sound with the pitch changed. The window_size is the length of the slices and is measured in seconds. It needs to be around 0.2 (200ms) or greater for pitched sounds like guitar or bass, and needs to be around 0.02 (20ms) or lower for percussive sounds like drum loops. You can experiment with this to get the best sound for your input.",
                          :pitch_dis     => "Pitch shift-specific opt - only honoured if the `pitch:` opt is used. Pitch dispersion - how much random variation in pitch to add. Using a low value like 0.001 can help to \"soften up\" the metallic sounds, especially on drum loops. To be really technical, pitch_dispersion is the maximum random deviation of the pitch from the pitch ratio (which is set by the `pitch:` opt).",
                          :time_dis      => "Pitch shift-specific opt - only honoured if the `pitch:` opt is used. Time dispersion - how much random delay before playing each grain (measured in seconds). Again, low values here like 0.001 can help to soften up metallic sounds introduced by the effect. Large values are also fun as they can make soundscapes and textures from the input, although you will most likely lose the rhythm of the original. NB - This won't have an effect if it's larger than window_size.",


                          :compress => "Enable the compressor. This sits at the end of the internal FX chain immediately before the `amp:` opt. Therefore to drive the compressor use the `pre_amp:` opt which will amplify the signal before it hits any internal FX. The compressor compresses the dynamic range of the incoming signal. Equivalent to automatically turning the amp down when the signal gets too loud and then back up again when it's quiet. Useful for ensuring the containing signal doesn't overwhelm other aspects of the sound. Also a general purpose hard-knee dynamic range processor which can be tuned via the opts to both expand and compress the signal.",

                          :threshold => "Threshold value determining the break point between slope_below and slope_above. Only valid if the compressor is enabled by turning on the `compress:` opt.",

                          :slope_below => "Slope of the amplitude curve below the threshold. A value of 1 means that the output of signals with amplitude below the threshold will be unaffected. Greater values will magnify and smaller values will attenuate the signal. Only valid if the compressor is enabled by turning on the `compress:` opt.",
                          :slope_above => "Slope of the amplitude curve above the threshold. A value of 1 means that the output of signals with amplitude above the threshold will be unaffected. Greater values will magnify and smaller values will attenuate the signal. Only valid if the compressor is enabled by turning on the `compress:` opt.",

                          :clamp_time => "Time taken for the amplitude adjustments to kick in fully (in seconds). This is usually pretty small (not much more than 10 milliseconds). Also known as the time of the attack phase. Only valid if the compressor is enabled by turning on the `compress:` opt.",

                          :relax_time => "Time taken for the amplitude adjustments to be released. Usually a little longer than clamp_time. If both times are too short, you can get some (possibly unwanted) artefacts. Also known as the time of the release phase. Only valid if the compressor is enabled by turning on the `compress:` opt.",


                          :slide      => "Default slide time in beats for all slide opts. Individually specified slide opts will override this value.",
                          :path       => "Path of the sample to play. Typically this opt is rarely used instead of the more powerful source/filter system. However it can be useful when working with pre-made opt maps."},
          accepts_block:  true,
          intro_fn:       true,
          examples:      ["
# Play a built-in sample
sample :loop_amen # Plays the Amen break",
        "
# Play two samples at the same time
# with incredible timing accuracy
sample :loop_amen
sample :ambi_lunar_land # Note, for timing guarantees select the pref:
                        #   Studio -> Synths and FX -> Enforce timing guarantees",
        "
# Create a simple repeating bass drum
live_loop :bass do
  sample :bd_haus
  sleep 1
end",
        "
# Create a more complex rhythm with multiple live loops:
live_loop :rhythm do
  sample :tabla_ghe3 if (spread 5, 7).tick
  sleep 0.25
end
live_loop :bd, sync: :rhythm do
  sample :bd_haus, lpf: 90, amp: 2
  sleep 1
end",
        "
# Change the playback speed of the sample using rate:
sample :loop_amen, rate: 0.5 # Play the Amen break at half speed
                             # for old school hip-hop",
        "
# Speed things up
sample :loop_amen, rate: 1.5 # Play the Amen break at 1.5x speed
                             # for a jungle/gabba sound",
        "
# Go backwards
sample :loop_amen, rate: -1 # Negative rates play the sample backwards",
        "
# Fast rewind
sample :loop_amen, rate: -3 # Play backwards at 3x speed for a fast rewind effect",
        "
# Start mid sample
sample :loop_amen, start: 0.5 # Start playback half way through",
        "
# Finish mid sample
sample :loop_amen, finish: 0.5 # Finish playback half way through",
        "
# Play part of a sample
sample :loop_amen, start: 0.125, finish: 0.25 # Play the second eighth of the sample",
        "
# Finishing before the start plays backwards
sample :loop_amen, start: 0.25, finish: 0.125 # Play the second eighth of the sample backwards",
        "
# Play a section of a sample at quarter speed backwards
sample :loop_amen, start: 0.125, finish: 0.25, rate: -0.25 # Play the second eighth of the
                                                           # amen break backwards at a
                                                           # quarter speed",
        "
# Control a sample synchronously
s = sample :loop_amen, lpf: 70
sleep 1
control s, lpf: 130
sleep 1
synth :dsaw, note: :e3 # This is triggered 1s from start",

" # Controlling a sample asynchronously
sample :loop_amen, lpf: 70 do |s|
  sleep 2                                # This block is run in an implicit in_thread
  control s, lpf: 130                    # and therefore is asynchronous
end
sleep 1
synth :dsaw, note: :e3 # This is triggered 0.5s from start",

        "
# Play with slices
sample :loop_garzul, slice: 0      # => play the first 16th of the sample
sleep 1
4.times do
  sample :loop_garzul, slice: 1    # => play the second 16th of the sample 4 times
  sleep 0.25
end
sample :loop_garzul, slice: 4, num_slices: 4, rate: -1      # => play the final quarter backwards
",
        "
# Build a simple beat slicer
use_sample_bpm :loop_amen                    # Set the BPM to match the amen break sample
live_loop :beat_slicer do
  n = 8                                      # Specify number of slices
                                             # (try changing to 2, 4, 6, 16 or 32)
  s = rand_i n                               # Choose a random slice within range
  sample :loop_amen, slice: s, num_slices: n # Play the specific part of the sample
  sleep 1.0/n                                # Sleep for the duration of the slice
end",
        "
# Play with the built-in low pass filter, high pass filter and compressor
sample :loop_amen, lpf: 80, hpf: 70, compress: 1, pre_amp: 10 # Make the amen break sound punchy.",
        "
# Use the cutoff filter envelopes
sample :loop_garzul, lpf_attack: 16 # Sweep the low pass filter up over 16 beats
sleep 16
sample :loop_garzul, hpf_attack: 16 # Sweep the high pass filter down over 16 beats",
        "
# Sample stretching
puts sample_duration :loop_industrial                   # => 1.76694
puts sample_duration :loop_industrial, beat_stretch: 2  # => 2
live_loop :industrial do
  sample :loop_industrial, beat_stretch: 2              # Stretch the sample to make it 2 beats long
  sleep 2                                               # This now loops perfectly.
                                                        # However, note that stretching/shrinking
                                                        # also modifies the pitch.
end",
        "
# Sample shrinking
puts sample_duration :loop_garzul                       # => 16
puts sample_duration :loop_garzul, beat_stretch: 12     # => 12
live_loop :garzul do
  sample :loop_garzul, beat_stretch: 12                 # As :loop_garzul is longer than 12 beats
                                                        # it is shrunk to fit. This increases the
                                                        # pitch.
  sleep 12
end",
        "
# Sample stretching matches the BPM
use_bpm 30                                              # Set the BPM to 30
puts sample_duration :loop_garzul                       # => 4.0 (at 30 BPM the sample lasts for 4 beats)
puts sample_duration :loop_garzul, beat_stretch: 6      # => 6.0
live_loop :garzul do
  sample :loop_garzul, beat_stretch: 6                  # The sample is stretched to match 6 beats at 30 BPM
  sleep 6
end",
        "
# External samples
sample \"/path/to/sample.wav\"                          # Play any Wav, Aif, Ogg, Oga, or FLAC sample on your computer
                                                        # by simply passing a string representing the full
                                                        # path",
        "
# Sample pack filtering
dir = \"/path/to/dir/of/samples\"                       # You can easily work with a directory of samples
sample dir                                              # Play the first sample in the directory
                                                        # (it is sorted alphabetically)
sample dir, 1                                           # Play the second sample in the directory
sample dir, 99                                          # Play the 100th sample in the directory, or if there
                                                        # are fewer, treat the directory like a ring and keep
                                                        # wrapping the index round until a sample is found.
                                                        # For example, if there are 90 samples, the 10th sample
                                                        # is played (index 9).
sample dir, \"120\"                                     # Play the first sample in the directory that contains
                                                        # the substring \"120\".
                                                        # For example, this may be \"beat1_120_rave.wav\"
sample dir, \"120\", 1                                  # Play the second sample in the directory that contains
                                                        # the substring \"120\".
                                                        # For example, this may be \"beat2_120_rave.wav\"
sample dir, /beat[0-9]/                                 # Play the first sample in the directory that matches
                                                        # the regular expression /beat[0-9]/.
                                                        # For example, this may be \"beat0_100_trance.wav\"
                                                        # You may use the full power of Ruby's regular expression
                                                        # system here: http://ruby-doc.org/core-2.1.1/Regexp.html
sample dir, /beat[0-9]0/, \"100\"                       # Play the first sample in the directory that both matches
                                                        # the regular expression /beat[0-9]0/ and contains the
                                                        # the substring \"100\".
                                                        # For example, this may be \"beat10_100_rave.wav\"",
        "
# Filtering built-in samples
                                                        # If you don't pass a directory source, you can filter over
                                                        # the built-in samples.
sample \"tabla_\"                                       # Play the first built-in sample that contains the substring
                                                        # \"tabla\"
sample \"tabla_\", 2                                    # Play the third built-in sample that contains the substring
                                                        # \"tabla\"",
        "
# Play with whole directories of samples
load_samples \"tabla_\"                                 # You may pass any of the source/filter options to load_samples
                                                        # to load all matching samples. This will load all the built-in
                                                        # samples containing the substring \"tabla_\"
live_loop :tabla do
  sample \"tabla_\", tick                               # Treat the matching samples as a ring and tick through them
  sleep 0.25
end",
        "
# Specify multiple sources
dir1 = \"/path/to/sample/directory\"
dir2 = \"/path/to/other/sample/directory\"
sample dir1, dir2, \"foo\"                              # Match the first sample that contains the string \"foo\" out of
                                                        # all the samples in dir1 and dir2 combined.
                                                        # Note that the sources must be listed before any filters.",
        "
# List contents recursively
dir = \"/path/to/sample/directory\"                     # By default the list of all top-level samples within the directory
                                                        # is considered.
dir_recursive = \"/path/to/sample/directory/**\"        # However, if you finish your directory string with ** then if that
                                                        # directory contains other directories then the samples within the
                                                        # subdirectories and their subsubdirectories in turn are considered.
sample dir, 0                                           # Play the first top-level sample in the directory
sample dir_recursive, 0                                 # Play the first sample found after combining all samples found in
                                                        # the directory and all directories within it recursively.
                                                        # Note that if there are many sub directories this may take some time
                                                        # to execute. However, the result is cached so subsequent calls will
                                                        # be fast.",
        "
# Bespoke filters
filter = lambda do |candidates|                         # If the built-in String, Regexp and index filters are not sufficient
  [candidates.choose]                                   # you may write your own. They need to be a function which takes a list
end                                                     # of paths to samples and return a list of samples. This one returns a
                                                        # list of a single randomly selected sample.
8.times do
  sample \"drum_\", filter                              # Play 8 randomly selected samples from the built-in sample set that also
  sleep 0.5                                             # contain the substring \"drum_\"
end",
        "
# Basic Onset Detection

sample :loop_tabla, start: 0, finish: 0.00763           # If you know the right start: and finish: values, you can extract a
                                                        # single drum hit from a longer sample. However, finding these values
                                                        # can be very time consuming.
sleep 2
                                                        # Instead of specifying the start: and finish: values manually you can
                                                        # use the onset: option to find them for you using an integer index.
sample :loop_tabla, onset: 0                            # onset: 0 will set the start: and finish: values so that the first
                                                        # percussive sound (something that shifts from quiet to loud quickly)
                                                        # is picked out.
sleep 2

sample :loop_tabla, onset: 1                            # We can easily find the second percussive sound in the sample with
                                                        # onset: 1",

        "

# Ticking through onsets

                                                        # The onsets are actually a ring so the index will wrap around. This
                                                        # means that if there are only 8 onsets in a sample, specifying an
                                                        # onset of 100 will still return one of the 8 onsets. This means we
                                                        # can use tick to work through each onset in sequence. This allows us
                                                        # to redefine the rhythm and tempo of a sample


live_loop :tabla do
  use_bpm 50                                            # We can choose our own BPM here - it doesn't need to match the sample
  sample :loop_tabla, onset: tick                       # tick through each onset in sequence
  sleep [0.125, 0.25].choose                            # randomly choose a delay between onset triggers
end
",
        "
# Random Onset Triggering
                                                        # We can easily pick a random onset using the pick fn
use_bpm 50
live_loop :tabla do
  sample :loop_tabla, onset: pick                       # Each time round the live loop we now trigger a random onset
  sleep [0.125, 0.25].choose                            # creating an infinite stream of randomly selected drums
end


        ",
        "
# Repeatable Random Onsets
                                                        # Instead of an infinite stream of choices, we can combine iteration
                                                        # and use_random_seed to create repeatable riffs:
live_loop :tabla do
  use_random_seed 30000                                 # every 8 times, reset the random seed, this resets the riff
  8.times do
    sample :loop_tabla, onset: pick
    sleep [0.25, 0.5].choose
  end
end

",
        "
#  Random Onset Duration
                                                            # Each onset has a variable length (determined by the sample contents).
                                                            # Therefore, if you wish to ensure each onset has a specific length it
                                                            # is necessary to use the sample's amplitude envelope.
                                                            # As the sample's envelope automatically changes the sustain: value to
                                                            # match the duration - you also need to override this with a value of 0.
live_loop :tabla do
  sample :loop_tabla, onset: pick, sustain: 0, release: 0.2 # Each drum onset will now be no longer than 0.2. Note that the envelope
                                                            # for a sample only determines the maximum duration of a sample trigger.
                                                            # If the actual audible duration of the onset is smaller than 0.2 then
                                                            # it will *not* be extended.
  sleep [0.25, 0.5].choose
end

",
        "
# Onset lambdas

                                                        # The onset index can be a lambda as well as an integer. If a lambda is
                                                        # given, it will be passed a ring of all of the onsets as an argument.
                                                        # This will be a ring of maps:

l = lambda {|c| puts c ; c[0]}                          # define a lambda which accepts a single argument, prints it and
                                                        # returns the first value. This particular example is essentially
                                                        # the same as using onset: 0 with the side effect of also printing out
                                                        # the full ring of onsets:

sample :loop_tabla, onset: l                            # (ring {:start=>0.0, :finish=>0.015110842894865981, :index=>0}, {:start=>0.015110842894865981, :finish=>0.030374580804422135, :index=>1}...)

                                                        # We are therefore free to define this lambda to do anything we want.
                                                        # This gives us very powerful control over the choice of onset. It is
                                                        # unlikely you will use this frequently, but it is a powerful tool
                                                        # that's there when you need it.

",
        "
sample :loop_tabla, onset: 1                                         # Plays the 2nd onset (the first onset would have index 0)

                                                                     # Will override opts with: {start: 0.0151, finish: 0.0304}
                                                                     # (these values are specific to the :loop_tabla sample and
                                                                     # will vary for different samples)

",
        "
sample :loop_tabla, onset: 1, slice: 0, num_slices: 1                # Plays the 2nd onset. This behaves the same as not specifying
                                                                     # a slice as we select the first of one slices.

                                                                     # Will override opts with: {start: 0.0151, finish: 0.0304}
                                                                     # (these values are specific to the :loop_tabla sample and
                                                                     # will vary for different samples)

",
        "
sample :loop_tabla, onset: 1, slice: 0, num_slices: 2                # This plays the first half of the 2nd onset.
                                                                     # This is because  we split that onset into two slices and
                                                                     # play just the first slice (with index 0).

                                                                     # Will override opts with: {start: 0.0151, finish: 0.0227}
                                                                     # (these values are specific to the :loop_tabla sample and
                                                                     # will vary for different samples)
",
        "
sample :loop_tabla, onset: 1, slice: 0, num_slices: 4                # This plays the first quarter of the 2nd onset.
                                                                     # This is because we split that onset into four slices and
                                                                     # play just the first slice (with index 0).

                                                                     # Will override opts with: {start: 0.0151, finish: 0.0189}
                                                                     # (these values are specific to the :loop_tabla sample and
                                                                     # will vary for different samples)

sample :loop_tabla, onset: 1, slice: 0, num_slices: 4, finish: 0.5   # Will play the first 1/8th of the 2nd onset.
                                                                     # This is because we split that specific onset into 4 slices
                                                                     # and then only play the first half of the first slice.

                                                                     # Will override opts with: {start: 0.0151, finish: 0.017}
                                                                     # (these values are specific to the :loop_tabla sample and
                                                                     # will vary for different samples)

sample :loop_tabla, onset: 1, slice: 0, num_slices: 4, finish: 0.0, start: 0.5   # Will play the first 1/8th of the 2nd onset backwards..
                                                                                 # This is because we split that specific onset into 4 slices
                                                                                 # and then only play from the first half of the first slice
                                                                                 # back to the beginning.

                                                                                 # Will override opts with: {start: 0.017, finish: 0.0151}
                                                                                 # (these values are specific to the :loop_tabla sample and
                                                                                 # will vary for different samples)
"]




      def status
        @mod_sound_studio.status
      end
      doc name:          :status,
          introduced:    Version.new(2,0,0),
          summary:       "Get server status",
          usage_example: "status",
          doc:           "This returns a Hash of information about the synthesis environment. Mostly used for debugging purposes.",
          args:          [],
          opts:          nil,
          accepts_block: false,
          examples:      ["
puts status # Returns something similar to:
            # {
            #   :ugens=>10,
            #   :synths=>1,
            #   :groups=>7,
            #   :sdefs=>61,
            #   :avg_cpu=>0.20156468451023102,
            #   :peak_cpu=>0.36655542254447937,
            #   :nom_samp_rate=>44100.0,
            #   :act_samp_rate=>44099.9998411752,
            #   :audio_busses=>2,
            #   :control_busses=>0
            # }
"]


      def control(*args)

        if (!args.first.is_a?(SonicPi::Node || !args.first.nil?))
          # we haven't specified a node to control - take it from the TL
            node = __thread_locals.get(:sonic_pi_local_last_triggered_node)
        else
            node = args.shift
        end
        return nil if node.nil?

        raise "You may only control a SynthNode. You tried to control a #{node.class}: #{node.inspect}" unless node.is_a?(Node)
        args_h = resolve_synth_opts_hash_or_array(args)
        args_h = args_h.to_h
        return nil unless should_trigger?(args_h)

        info = node.info
        defaults = info ? info.arg_defaults : {}

        if node.info
          args_h = info.munge_opts(@mod_sound_studio, args_h)
          resolve_midi_args!(args_h, info)
          resolve_buffer_args!(args_h, info)
          add_arg_slide_times!(args_h, info)
          scale_time_args_to_bpm!(args_h, info, false)
        end

        if node.is_a?(ChordGroup)
          note = args_h.delete(:note)
          notes = args_h.delete(:notes)
          notes = note if note && !notes
          normalise_args! args_h, defaults
          # don't normalise notes key as it is special
          # when controlling ChordGroups.
          # TODO: remove this hard coded behaviour
          if notes
            notes = [notes] unless is_list_like?(notes)
            args_h[:notes] = notes.map{|n| normalise_transpose_and_tune_note_from_args(n, args_h)}
          end
        else
          note = args_h[:note]
          if note
            note = normalise_transpose_and_tune_note_from_args(note, args_h)
            args_h[:note] = note
          end
          normalise_args! args_h, defaults
        end

        if __thread_locals.get(:sonic_pi_mod_sound_check_synth_args)
          info.ctl_validate!(args_h) if info
        end

        unless __system_thread_locals.get(:sonic_pi_spider_real_time_mode)
          if __thread_locals.get(:sonic_pi_mod_sound_timing_guarantees)
            unless in_good_time?
              __delayed_message "!! Out of time, skipping: control node #{node.id}, #{arg_h_pp(args_h)}"
              return node
            end
          end
        end
        node.control args_h
        __delayed_flash_from_caller unless node.is_a?(BlankNode) || node.destroyed?

        unless __thread_locals.get(:sonic_pi_mod_sound_synth_silent)
          __delayed_message "control node #{node.id}, #{arg_h_pp(args_h)}" unless node.is_a?(BlankNode)
        end
        return node
      end
      doc name:          :control,
          introduced:    Version.new(2,0,0),
          summary:       "Control running synth",
          usage_example: "control my_node, cutoff: 70",
          doc:           "Control a running synth node by passing new parameters to it. A synth node represents a running synth and can be obtained by assigning the return value of a call to play or sample or by specifying a parameter to the do/end block of an FX. You may modify any of the parameters you can set when triggering the synth, sample or FX. See documentation for opt details. If the synth to control is a chord, then control will change all the notes of that chord group at once to a new target set of notes - see example. Also, you may use the on: opt to conditionally trigger the control - see the docs for the `synth` and `sample` fns for more information.

If no synth to control is specified, then the last synth triggered by the current (or parent) thread will be controlled - see example below.",
          args:          [[:node, :synth_node]],
          opts:          {},
          accepts_block: false,
          examples:      ["
## Basic control

my_node = play 50, release: 10, cutoff: 60 # play note 50 with release of 10 and cutoff of 60. Assign return value to variable my_node
sleep 2 # Sleep for a second
control my_node, cutoff: 70 # Now modify cutoff from 60 to 70, sound is still playing
sleep 2 # Sleep for another second
control my_node, cutoff: 90 # Now modify cutoff from 70 to 90, sound is still playing",
        "
## Combining control with slide opts allows you to create nice transitions.

s = synth :prophet, note: :e1, cutoff: 70, cutoff_slide: 16, release: 16 # start synth and specify slide time for cutoff opt
control s, cutoff: 130 # Change the cutoff value with a control.
                       # Cutoff will now slide over 16 beats from 70 to 130",

        "
## Use a short slide time and many controls to create a sliding melody

notes = (scale :e3, :minor_pentatonic, num_octaves: 2).shuffle # get a random ordering of a scale

s = synth :beep, note: :e3, sustain: 16, note_slide: 0.1 # Start our synth running with a long sustain and short note slide time
64.times do
  control s, note: notes.tick                            # Keep quickly changing the note by ticking through notes repeatedly
  sleep 0.25
end
",

        "
## Controlling FX

with_fx :bitcrusher, sample_rate: 1000, sample_rate_slide: 16 do |bc| # Start FX but also use the handy || goalposts
                                                                      # to grab a handle on the running FX. We can call
                                                                      # our handle anything we want. Here we've called it bc
  sample :loop_garzul, rate: 1
  control bc, sample_rate: 5000                                       # We can use our handle bc now just like we used s in the
                                                                      # previous example to modify the FX as it runs.
end",
        "
## Controlling chords

cg = play (chord :e4, :minor), sustain: 4  # start a chord
sleep 2
control cg, notes: (chord :c3, :major)     # transition to new chord.
                                           # Each note in the original chord is mapped onto
                                           # the equivalent in the new chord.
",
        "
## Sliding between chords

cg = play (chord :e4, :minor), sustain: 8, note_slide: 6  # start a chord
sleep 2
control cg, notes: (chord :c3, :major)                    # slide to new chord.
                                                          # Each note in the original chord is mapped onto
                                                          # the equivalent in the new chord.
",
        "
## Sliding from a larger to smaller chord

cg = play (chord :e3, :m13), sustain: 8, note_slide: 6  # start a chord with 7 notes
sleep 2
control cg, notes: (chord :c3, :major)                    # slide to new chord with fewer notes (3)
                                                          # Each note in the original chord is mapped onto
                                                          # the equivalent in the new chord using ring-like indexing.
                                                          # This means that the 4th note in the original chord will
                                                          # be mapped onto the 1st note in the second chord and so-on.
",
        "
## Sliding from a smaller to larger chord
cg = play (chord :c3, :major), sustain: 8, note_slide: 6  # start a chord with 3 notes
sleep 2
control cg, notes: (chord :e3, :m13)                     # slide to new chord with more notes (7)
                                                          # Each note in the original chord is mapped onto
                                                          # the equivalent in the new chord.
                                                          # This means that the 4th note in the new chord
                                                          # will not sound as there is no 4th note in the
                                                          # original chord.
",

        "
## Changing the slide rate

s = synth :prophet, note: :e1, release: 16, cutoff: 70, cutoff_slide: 16 # Start a synth playing with a long cutoff slide
sleep 2                                                                  # wait 2 beats
control s, cutoff: 130                                                   # change the cutoff so it starts sliding slowly
sleep 6                                                                  # wait for 6 beats
control s, cutoff_slide: 2                                               # Change the cutoff_slide - the cutoff now slides more quickly to 130
                                                                         # it will now take 2 beats to slide from its *current* value
                                                                         # (somewhere between 70 and 130) to 130
",

        "
## Controlling the last triggered synth

synth :prophet, note: :e1, release: 16                                 # Every time a synth is triggered, Sonic Pi automatically remembers the node
sleep 2
16.times do
  control note: (octs :e1, 3).tick                                     # This means we don't need to use an explicit variable to control the synth
  sleep 0.25                                                           # we last triggered.
end",
        "
## Controlling multiple synths without variables

synth :beep, release: 8                  # Trigger a beep synth
sleep 0.2
control note: :e5                        # Control last triggered synth (:beep)
sleep 1
synth :dsaw, release: 8                  # Next, trigger a dsaw synth
sleep 0.2
control note: :e4                        # Control last triggered synth (:dsaw)

"

      ]




      def kill(node)
        in_good_time?
        return nil if node.nil?

        alive = node.live?
        node.kill
        unless __thread_locals.get(:sonic_pi_mod_sound_synth_silent)
          if alive
            __delayed_message "killing sound #{node.id}"
          else
            __delayed_message "not killing sound #{node.id} (already killed)"
          end
        end
      end
      doc name:          :kill,
          introduced:    Version.new(2,0,0),
          summary:       "Kill synth",
          usage_example: "kill my_node",
          doc:           "Kill a running synth sound or sample. In order to kill a sound, you need to have stored a reference to it in a variable.",
          args:          [[:node, :synth_node]],
          opts:          {},
          accepts_block: false,
          examples:      ["
# store a reference to a running synth in a variable called foo:
foo = play 50, release: 8
sleep 2
# foo is still playing, but we can kill it early:
kill foo
",
        "bar = sample :loop_amen
sleep 1
kill bar"]




      def sample_names(group)
        g = Synths::BaseInfo.grouped_samples[group]
        raise "Unknown sample group #{group.inspect}" unless g
        g[:samples].sort.ring
      end
      doc name:          :sample_names,
          introduced:    Version.new(2,0,0),
          summary:       "Get sample names",
          usage_example: "sample_names :loop",
          doc:           "Return a ring of sample names for the specified group",
          args:          [[:group, :symbol]],
          returns:        :ring,
          opts:          nil,
          accepts_block: false,
          memoize:       true,
          examples:      []




      def all_sample_names
        Synths::BaseInfo.all_samples.sort.ring
      end
      doc name:          :all_sample_names,
          introduced:    Version.new(2,0,0),
          summary:       "Get all sample names",
          usage_example: "all_sample_names",
          doc:           "Return a list of all the sample names available",
          args:          [],
          opts:          nil,
          accepts_block: false,
          memoize:       true,
          examples:      []




      def sample_groups
        Synths::BaseInfo.grouped_samples.keys.sort.ring
      end
      doc name:          :sample_groups,
          introduced:    Version.new(2,0,0),
          summary:       "Get all sample groups",
          usage_example: "sample_groups",
          doc:           "Return a list of all the sample groups available",
          args:          [],
          opts:          nil,
          accepts_block: false,
          memoize:       true,
          examples:      []




      def synth_names
        Synths::BaseInfo.all_synths.sort.ring
      end
      doc name:          :synth_names,
          introduced:    Version.new(2,9,0),
          summary:       "Get all synth names",
          usage_example: "synth_names",
          doc:           "Return a list of all the synths available",
          args:          [],
          opts:          nil,
          accepts_block: false,
          memoize:       true,
          examples:      []


      def fx_names
        Synths::BaseInfo.all_fx.sort.ring
      end
      doc name:          :fx_names,
          introduced:    Version.new(2,10,0),
          summary:       "Get all FX names",
          usage_example: "fx_names",
          doc:           "Return a list of all the FX available",
          args:          [],
          opts:          nil,
          accepts_block: false,
          memoize:       true,
          examples:      []

      def load_synthdef(path=Paths.synthdef.path)
        raise "load_synthdef file path argument must be a valid path to a synth design. Got an empty string." if path.empty?
        path = File.expand_path(path)

        if !File.exist?(path)
          raise "load_synthdef requires a valid .scsyndef file. The following file could not be found: #{path.inspect}"
        elsif !File.file?(path)
          raise "load_synthdef requires a .scsyndef file. You passed the folder: #{path}
 (Consider using load_synthdefs to load a whole folder of synths)"
        elsif File.extname(path) != '.scsyndef'
          raise "load_synthdef file path argument must have the extension .scsyndef. Got: #{File.basename(path)}"
        else
          @mod_sound_studio.load_synthdef(path)
          __info "Loaded synthdef: #{path}"
        end
      end
      doc name:          :load_synthdef,
          introduced:    Version.new(4,0,0),
          summary:       "Load a single external synthdef",
          usage_example: "load_synthdef \"/path/to/synth.scsyndef\"",
          doc:           "Load a pre-compiled synth design from the specified file. This is useful if you wish to use your own SuperCollider synthesiser designs within Sonic Pi.

## Important notes

The binary file containing the synth design must have the extension `.scsyndef`.

You may not trigger external synthdefs unless you enable the following GUI preference:

```
Studio -> Synths and FX -> Enable external synths and FX
```

If you wish your synth to work with Sonic Pi's automatic stereo sound infrastructure *you need to ensure your synth outputs a stereo signal* to an audio bus with an index specified by a synth arg named `out_bus`. Also, Sonic Pi makes no automatic attempt to free a synth once triggered, so to behave like the built-in synths, your synth needs to automatically free itself. For example, the following synth would work nicely:


    (
    SynthDef(\\piTest,
             {|freq = 200, amp = 1, out_bus = 0 |
               Out.ar(out_bus,
                      SinOsc.ar([freq,freq],0,0.5)* Line.kr(1, 0, 5, amp, doneAction: 2))}
    ).writeDefFile(\"/Users/sam/Desktop/\")
    )


    ",
      args:          [[:path, :string]],
      opts:          nil,
      accepts_block: false,
      examples:      ["load_synthdef \"~/Desktop/my_noises/whoosh.scsyndef\" # Load whoosh synthdef design."]


      def load_synthdefs(path=Paths.synthdef_path)
        raise "load_synthdefs argument must be a valid path to a synth design. Got an empty string." if path.empty?
        path = File.expand_path(path)
        raise "No directory or file exists called #{path.inspect}" unless File.exist? path
        if File.file?(path)
          load_synthdef(path)
        else
          @mod_sound_studio.load_synthdefs(path)
          sep = "   - "
          synthdefs = Dir.glob(path + "/*.scsyndef").join("#{sep}\n")
          __info "Loaded synthdefs in path: #{path}
#{sep}#{synthdefs}"
        end
      end
      doc name:          :load_synthdefs,
          introduced:    Version.new(2,0,0),
          summary:       "Load external synthdefs",
          usage_example: "load_synthdefs \"/path/to/synthdefs/\"",
          doc:           "Load all pre-compiled synth designs in the specified directory. This is useful if you wish to use your own SuperCollider synthesiser designs within Sonic Pi.

## Important notes

Only files with the extension `.scsyndef` within the specified directory will be loaded.

You may not trigger external synthdefs unless you enable the following GUI preference:

```
Studio -> Synths and FX -> Enable external synths and FX
```

If you wish your synth to work with Sonic Pi's automatic stereo sound infrastructure *you need to ensure your synth outputs a stereo signal* to an audio bus with an index specified by a synth arg named `out_bus`. Also, Sonic Pi makes no automatic attempt to free a synth once triggered, so to behave like the built-in synths, your synth needs to automatically free itself. For example, the following synth would work nicely:


    (
    SynthDef(\\piTest,
             {|freq = 200, amp = 1, out_bus = 0 |
               Out.ar(out_bus,
                      SinOsc.ar([freq,freq],0,0.5)* Line.kr(1, 0, 5, amp, doneAction: 2))}
    ).writeDefFile(\"/Users/sam/Desktop/\")
    )


    ",
      args:          [[:path, :string]],
      opts:          nil,
      accepts_block: false,
      examples:      ["load_synthdefs \"~/Desktop/my_noises\" # Load all synthdefs in my_noises folder"]

      private

      def init_tuning
        @tuning = Tuning.new
      end

      def normalise_args!(args_h, defaults={})
        args_h.keys.each do |k|
          v = args_h[k]
          case v
          when Numeric, Buffer
            # do nothing
          when Proc
            res = v.call
            case res
            when TrueClass
              args_h[k] = 1.0
            when FalseClass
              args_h[k] = 0.0
            when NilClass
              args_h[k] = nil
            else
              begin
                args_h[k] = res.to_f
              rescue
                raise "Unable to normalise argument with key #{k.inspect} and value #{res.inspect}"
              end
            end
          when Symbol
            # Allow vals to be keys to other vals
            # But only one level deep...
            args_h[k] = (args_h[v] || defaults[v]).to_f
          when TrueClass
            args_h[k] = 1.0
          when FalseClass
            args_h[k] = 0.0
          when NilClass
            args_h[k] = nil
          else
            begin
              args_h[k] = v.to_f
            rescue
              raise "Unable to normalise argument with key #{k.inspect} and value #{v.inspect}"
            end
          end
        end
        args_h
      end

      # TODO - this method doesn't seem to be used
      def find_sample_with_path(path)
        ["wav", "wave", "aif", "aiff","flac", "ogg", "oga", "mp3"].each do |ext|
          full = "#{path}.#{ext}"
          return full if File.exist?(full)
        end
        return nil
      end

      def complex_sampler_args?(args_h)
        # break out early if any of the 'complex' keys exist in the
        # args map:
        return false if args_h.empty?
        return !(args_h.keys - @simple_sampler_args).empty?
      end


      def resolve_specific_sampler(num_chans, args_h)
        if complex_sampler_args?(args_h)
          #complex
          (num_chans == 1) ? :mono_player : :stereo_player
        else
          #basic
          (num_chans == 1) ? :basic_mono_player : :basic_stereo_player
        end
      end

      def buffer_save(buffer, path)
        @mod_sound_studio.save_buffer!(buffer, path)
      end

      # Block the calling thread until the studio is past any in-flight
      # cold-swap reinit. User code that lands here while reinit is mid-
      # rebuild (e.g. user just changed audio device and pressed Run)
      # would otherwise touch nil mixer_group / missing synthdefs and
      # crash inside ChainNode#initialize ('undefined method args for
      # nil'). Reinit normally takes ~0.25s; the 20s ceiling is a sanity
      # bound, only fires if reinit itself is wedged.
      def __ensure_audio_studio_ready!
        return unless @mod_sound_studio
        unless @mod_sound_studio.wait_for_reboot_complete(20)
          raise "Audio reinitialisation did not complete within 20 seconds — aborting trigger"
        end
      end

      def trigger_sampler(path, args_h, group=current_group)
        # Studio-ready check is delegated to the trigger_synth call at
        # the end of this method so an on:false sample is a fast no-op.
        args_h = args_h.to_h
        case path
        when Buffer
          buf_info = path
          if buf_info.path
            path = buf_info.path
          else
            #path = path[0]
            path = "unknown"
          end
        else
          buf_info = load_sample_at_path(path)
        end
        sn = resolve_specific_sampler(buf_info.num_chans, args_h)

        info = Synths::SynthInfo.get_info(sn)
        args_h = normalise_and_resolve_sample_args(path, args_h, info)

        buf_id = buf_info.id
        unless __system_thread_locals.get(:sonic_pi_spider_real_time_mode)
          if __thread_locals.get(:sonic_pi_mod_sound_timing_guarantees)
            unless in_good_time?
              if args_h.empty?
                __delayed_message "!! Out of time, skipping: sample #{path.inspect}"
              else
                __delayed_message "!! Out of time, skipping: sample #{path.inspect}, #{arg_h_pp(args_h)}"
              end
              return BlankNode.new(args_h)
            end
          end
        end


        unless __thread_locals.get(:sonic_pi_mod_sound_synth_silent)
          if args_h.empty?
            __delayed_message "sample #{File.dirname(path).inspect},\n           #{File.basename(path).inspect}"
          else
            __delayed_message "sample #{File.dirname(path).inspect},\n           #{File.basename(path).inspect}, #{arg_h_pp(args_h)}"

          end
        end
        add_arg_slide_times!(args_h, info)
        args_h[:buf] = buf_id
        node = trigger_synth(sn, args_h, group, info)
        __delayed_flash_from_caller unless node.is_a?(BlankNode)
        return node
      end


      def trigger_inst(synth_name, args_h, info=nil, group=current_group)
        processed_args = normalise_and_resolve_synth_args(args_h, info, true)

        unless __system_thread_locals.get(:sonic_pi_spider_real_time_mode)
          if __thread_locals.get(:sonic_pi_mod_sound_timing_guarantees)
            unless in_good_time?
              __delayed_message "!! Out of time, skipping: synth #{synth_name.inspect}, #{arg_h_pp(processed_args)}"

              return BlankNode.new(args_h)
            end
          end
        end


        unless __thread_locals.get(:sonic_pi_mod_sound_synth_silent)
          __delayed_message "synth #{synth_name.inspect}, #{arg_h_pp(processed_args)}"
        end
        add_arg_slide_times!(processed_args, info) if info
        out_bus = current_out_bus
        node = trigger_synth(synth_name, processed_args, group, info, false, out_bus)
        __delayed_flash_from_caller unless node.is_a?(BlankNode)
        node
      end

      def trigger_chord(synth_name, notes, args_a_or_h, group=current_group)
        # Studio-ready check is delegated to the per-note trigger_synth
        # below so an entirely on:false chord never blocks on reinit.
        sn = synth_name.to_sym
        info = Synths::SynthInfo.get_info(sn)
        args_h = resolve_synth_opts_hash_or_array(args_a_or_h)
        args_h = normalise_and_resolve_synth_args(args_h, info, true)

        chord_group = @mod_sound_studio.new_group(:tail, group, "CHORD")
        cg = ChordGroup.new(chord_group, notes, info)

        unless __system_thread_locals.get(:sonic_pi_spider_real_time_mode)
          if __thread_locals.get(:sonic_pi_mod_sound_timing_guarantees)
            unless in_good_time?
              __delayed_message "!! Out of time, skipping: synth #{sn.inspect}, #{arg_h_pp({note: notes}.merge(args_h))}"
              return BlankNode.new(args_h)
            end
          end
        end

        unless __thread_locals.get(:sonic_pi_mod_sound_synth_silent)
          __delayed_message "synth #{sn.inspect}, #{arg_h_pp({note: notes}.merge(args_h))}"
        end
        # Scale down amplitude based on number of notes in chord
        amp = args_h[:amp] || 1.0
        args_h[:amp] = amp.to_f / notes.size

        nodes = []

        notes.each do |note|
          if note
            args_h[:note] = note
            nodes << trigger_synth(synth_name, args_h.dup, cg, info)
          end
        end
        cg.sub_nodes = nodes
        __delayed_flash_from_caller if nodes.any? { |n| !n.is_a?(BlankNode) }

        # TODO: ensure this behaviour gets moved to the group functionality once built
        __thread_locals.set(:sonic_pi_local_last_triggered_node, cg)
        cg
      end

      def trigger_fx(synth_name, args_h, info, in_bus, group=current_group, now=false, t_minus_delta=false)
        __ensure_audio_studio_ready!
        args_h = normalise_and_resolve_synth_args(args_h, info, false)
        add_arg_slide_times!(args_h, info)
        out_bus = current_out_bus
        n = trigger_synth(synth_name, args_h, group, info, now, out_bus, t_minus_delta, :tail)
        # Defensive: if trigger_synth returned nil (e.g. /g_new failed
        # silently because `group` is a stale-World reference captured
        # by with_fx before a cold-swap), don't crash the live_loop
        # with NoMethodError on nil.args inside ChainNode#initialize.
        # Return a BlankNode (no scsynth-side effect, no audible
        # output for this iteration). Live_loop survives; next
        # iteration re-enters with_fx and gets fresh refs.
        unless n
          STDOUT.puts "[trigger_fx] trigger_synth returned nil for '#{synth_name}' " \
                      "(likely cold-swap mid-with_fx — group=#{group.inspect}); " \
                      "returning BlankNode to keep live_loop alive"
          STDOUT.flush
          return BlankNode.new(args_h)
        end
        FXNode.new(n, in_bus, out_bus)
      end

      # Function that actually triggers synths now that all args are resolved
      def trigger_synth(synth_name, args_h, group, info, now=false, out_bus=nil, t_minus_delta=false, pos=:tail)
        add_out_bus_and_rand_buf!(args_h, out_bus, info)

        synth_name = info ? info.scsynth_name : synth_name

        validate_if_necessary! info, args_h
        return BlankNode.new(args_h) unless should_trigger?(args_h)

        __ensure_audio_studio_ready!
        ensure_good_timing!

        __no_kill_block do

          info.on_start(@mod_sound_studio, args_h) if info
          s = @mod_sound_studio.trigger_synth synth_name, group, args_h, info, now, t_minus_delta, pos

          fx_tracker = __system_thread_locals.get(:sonic_pi_local_mod_fx_tracker)
          tl_tracker = __current_tracker
          fx_tracker.synth_started(s) if fx_tracker

          tl_tracker.synth_started(s)

          s.on_next_move do
            fx_tracker.synth_finished(s) if fx_tracker
            tl_tracker.synth_finished(s)
          end

          s.on_destroyed do
            if info
              Thread.new do
                info.on_finish(@mod_sound_studio, args_h)
              end
            end
            fx_tracker.synth_finished(s) if fx_tracker
            tl_tracker.synth_finished(s)
          end
          __thread_locals.set(:sonic_pi_local_last_triggered_node, s)
          s
        end
      end


      def trigger_live_synth(synth_name, args_h, group, info, now=false, out_bus=nil, t_minus_delta=false, pos=:tail, live_id=nil)
        add_out_bus_and_rand_buf!(args_h, out_bus, info)

        synth_name = info ? info.scsynth_name : synth_name

        validate_if_necessary! info, args_h
        return BlankNode.new(args_h) unless should_trigger?(args_h)

        __ensure_audio_studio_ready!
        ensure_good_timing!

        fx_tracker = __system_thread_locals.get(:sonic_pi_local_mod_fx_tracker)
        tl_tracker = __current_tracker
        stud = @mod_sound_studio
        group_id = group.id

        on_move_blk = lambda do |sn|
          sn.on_next_move do |args|
            # check to see if this move is a move from the latest group
            if args[1] > group_id
              fx_tracker.synth_finished([sn, group_id]) if fx_tracker
              tl_tracker.synth_finished([sn, group_id]) if tl_tracker
            else
              :keep_on_move_lambda
            end
          end
        end

        pre_trig_blk = lambda do |sn|
          fx_tracker.synth_started([sn, group_id]) if fx_tracker
          tl_tracker.synth_started([sn, group_id]) if tl_tracker

          sn.on_destroyed(:sonic_pi_live_synth_finish) do
            if info
              Thread.new do
                info.on_finish(stud, args_h)
              end
            end
            fx_tracker.synth_finished([sn, group_id]) if fx_tracker
            tl_tracker.synth_finished([sn, group_id]) if tl_tracker
          end
        end

        s = nil
        __no_kill_block do

          info.on_start(@mod_sound_studio, args_h) if info

        s = @mod_sound_studio.trigger_live_synth live_id, synth_name, group, args_h, info, now, t_minus_delta, pos, pre_trig_blk, on_move_blk

        __thread_locals.set(:sonic_pi_local_last_triggered_node, s)
        end
        s

      end

      def add_out_bus_and_rand_buf!(args_h, out_bus=nil, info=nil)
        out_bus = current_out_bus unless out_bus
        args_h["out_bus"] = out_bus.to_i
      end

      def calculate_sustain!(args, defaults)
        if args.has_key? :duration and not(args.has_key? :sustain)
          attack = args.fetch(:attack, defaults.fetch(:attack, 0))
          decay = args.fetch(:decay, defaults.fetch(:decay, 0))
          release = args.fetch(:release, defaults.fetch(:release, 0))
          duration = args[:duration]

          sustain = duration - (attack + decay + release)
          args[:sustain] = [0, sustain].max
          args.delete :duration
        end
      end

      def normalise_and_resolve_sample_args(path, args_h, info, combine_tls=false)
        purge_nil_vals!(args_h)
        defaults = info ? info.arg_defaults : {}
        t_l_args = __thread_locals.get(:sonic_pi_mod_sound_sample_defaults) || {}
        t_l_args.each do |k, v|
          args_h[k] = v unless args_h.has_key? k || v.nil?
        end

        stretch_duration = args_h[:beat_stretch]
        if stretch_duration
          raise "beat_stretch: opt needs to be a positive number. Got: #{stretch_duration.inspect}" unless stretch_duration.is_a?(Numeric) && stretch_duration > 0
          stretch_duration = stretch_duration.to_f
          rate = args_h[:rate] || 1
          dur = sample_buffer(path).duration
          args_h[:rate] = (1.0 / stretch_duration) * rate * (current_bpm / (60.0 / dur))
        end

        pitch_stretch_duration = args_h[:pitch_stretch]
        if pitch_stretch_duration
          raise "pitch_stretch: opt needs to be a positive number. Got: #{pitch_stretch_duration.inspect}" unless pitch_stretch_duration.is_a?(Numeric) && pitch_stretch_duration > 0
          pitch_stretch_duration = pitch_stretch_duration.to_f
          rate = args_h[:rate] || 1
          dur = sample_buffer(path).duration
          new_rate = (1.0 / pitch_stretch_duration) * (current_bpm / (60.0 / dur))
          pitch_shift = ratio_to_pitch(new_rate)
          args_h[:rate] = new_rate * rate
          args_h[:pitch] = args_h[:pitch].to_f - pitch_shift
        end

        rate_pitch = args_h[:rpitch]
        if rate_pitch
          new_rate = pitch_to_ratio(rate_pitch.to_f)
          args_h[:rate] = new_rate * (args_h[:rate] || 1)
        end

        orig_start_opt = (args_h[:start]  || 0)
        orig_finish_opt = (args_h[:finish] || 1)

        onset_idx = args_h[:onset]
        if onset_idx
          begin
            onsets = sample_buffer(path).onset_slices
          rescue Exception => e
            # Keep the raw backtrace out of the user-facing message - the error
            # card shows the backtrace separately in its details pane.
            raise "Unable to find onset for sample with path #{path}: #{e.message}"
          end

          if onset_idx.is_a? Numeric
            onset_idx = onset_idx.round
            onset = onsets[onset_idx]
          elsif onset_idx.is_a? Proc
            onset = onset_idx.call(onsets)
            onset = onset[0] if is_list_like?(onset)
            raise "Result of onset: proc should be a Map such as {:start => 0, :finish => 0.125}. Got: #{onset.inspect}" unless onset.respond_to?(:has_key?) && onset[:start].is_a?(Numeric) && onset[:finish].is_a?(Numeric)
          else
            raise "Unknown sample onset: value. Expected a number or a proc. Got #{onset_idx.inspect}"
          end
          onset_dur    = onset[:finish] - onset[:start]
          onset_start  = onset[:start]
          onset_finish = onset[:finish]

          args_h[:start]  = onset_start + (orig_start_opt * onset_dur)
          args_h[:finish] = [onset_start + (orig_finish_opt * onset_dur), 1].min
          args_h[:onset]  = onset[:index] if onset[:index]
        end

        slice_idx = args_h[:slice]
        if slice_idx
          num_slices = args_h.fetch(:num_slices, 16).round
          slice_start = args_h[:start] || 0
          slice_finish = args_h[:finish] || 1
          raise "Sample opt num_slices: needs to be greater than 0. Got: #{num_slices}" unless num_slices.is_a?(Numeric) && num_slices > 0
          if onset_idx
            # find slices within the onset
            slices = sample_buffer(path).slices(num_slices, onset_start, onset_finish)
          else
            # find slices across the whole sample
            slices = sample_buffer(path).slices(num_slices)
          end

          if slice_idx.is_a? Numeric
            slice_idx = slice_idx.round
            slice = slices[slice_idx]
          elsif slice_idx.is_a? Proc
            slice = slice_idx.call(slices)
            slice = slice[0] if is_list_like?(slice)
            raise "Result of slice: proc should be a Map such as {:start => 0, :finish => 0.125}. Got: #{slice.inspect}" unless slice.respond_to?(:has_key?) && slice[:start].is_a?(Numeric) && slice[:finish].is_a?(Numeric)
          else
            raise "Unknown sample slice: value. Expected a number or a proc. Got #{slice_idx.inspect}"
          end

          slice_dur    = slice[:finish] - slice[:start]
          slice_start  = slice[:start]  + (orig_start_opt * slice_dur)
          slice_finish = slice[:start] + (orig_finish_opt * slice_dur)

          args_h[:start]  = slice_start
          args_h[:finish] = [slice_finish, 1].min
          args_h[:slice]  = slice[:index] if slice[:index]
        end

        if info
          args_h = info.munge_opts(@mod_sound_studio, args_h)
          resolve_midi_args!(args_h, info)
          resolve_buffer_args!(args_h, info)
        end

        normalise_args!(args_h, defaults)
        # duration: is a shorthand for the total envelope length, converted to a
        # concrete sustain: (see #1497). This overrides the sampler's default
        # sustain: -1 ("play the whole buffer"), gating the sample to duration
        # beats - exactly as duration: works for play/synth. When neither
        # duration: nor sustain: is given, sustain stays -1 and the whole sample
        # plays as before.
        calculate_sustain!(args_h, defaults)
        scale_time_args_to_bpm!(args_h, info, true) if info && __thread_locals.get(:sonic_pi_spider_arg_bpm_scaling)
        args_h
      end



      def normalise_and_resolve_synth_args(args_h, info, combine_tls=false)
        purge_nil_vals!(args_h)
        defaults = info ? info.arg_defaults : {}
        if combine_tls
          t_l_args = __thread_locals.get(:sonic_pi_mod_sound_synth_defaults) || {}
          t_l_args.each do |k, v|
            args_h[k] = v unless args_h.has_key? k || v.nil?
          end
        end


        if info
          args_h = info.munge_opts(@mod_sound_studio, args_h)
          resolve_midi_args!(args_h, info)
          resolve_buffer_args!(args_h, info)
        end

        normalise_args!(args_h, defaults)
        calculate_sustain!(args_h, defaults)
        scale_time_args_to_bpm!(args_h, info, true) if info && __thread_locals.get(:sonic_pi_spider_arg_bpm_scaling)

        args_h
      end

      def current_job_id
        __system_thread_locals.get :sonic_pi_spider_job_id
      end

      def current_job_mixer
        job_mixer(current_job_id)
      end


      def current_group
        # Generation check: if a cold-swap fired since we cached, the
        # cached group ref points at a dead-World scsynth node and
        # using it would silently drop /g_new on the floor. Refetch
        # from default_job_synth_group which now sees the cleared
        # @job_groups (post-nuke) and creates a fresh group in the
        # new World.
        cur_gen = @cold_swap_generation.value
        cached_gen = __system_thread_locals.get(:sonic_pi_mod_sound_job_group_gen)
        if cached_gen == cur_gen && (g = __system_thread_locals.get(:sonic_pi_mod_sound_job_group))
          return g
        end
        g = default_job_synth_group(current_job_id)
        __system_thread_locals.set :sonic_pi_mod_sound_job_group, g
        __system_thread_locals.set :sonic_pi_mod_sound_job_group_gen, cur_gen
        g
      end

      def default_job_synth_group(job_id)
        @job_group_mutex.synchronize do
          g = @job_groups[job_id]
          return g if g

          g = @mod_sound_studio.new_synth_group(job_id)

          @job_groups[job_id] = g
        end
      end

      def current_out_bus
        # The thread-local is set externally (by with_fx, line ~1873)
        # to redirect output to an FX's input bus. We don't set it
        # here — if absent, fall back to the job's main bus (which
        # goes via @job_busses, cleared by __nuke_job_scsynth_state! on
        # cold swap so it auto-reallocates fresh).
        #
        # BUT: if a with_fx-set thread-local IS present and was set
        # BEFORE the most recent cold swap, the bus ID it points at
        # is dead. Treat as if not set so we fall through to
        # current_job_bus and get a fresh allocation in the new
        # World.
        current_bus = __system_thread_locals.get(:sonic_pi_mod_sound_synth_out_bus)
        if current_bus
          cached_gen = __system_thread_locals.get(:sonic_pi_mod_sound_synth_out_bus_gen)
          if cached_gen == @cold_swap_generation.value
            return current_bus
          end
          # Stale — fall through to current_job_bus
        end
        current_job_bus
      end

      def current_job_bus
        job_bus(current_job_id)
      end

      def job_bus(job_id)
        new_bus = nil

        @job_busses_mutex.synchronize do
          b = @job_busses[job_id]
          return b if b



          begin
            new_bus = @mod_sound_studio.new_fx_bus
          rescue AllocationError
            raise "All busses allocated - unable to create audio bus for job"
          end

          @job_busses[job_id] = new_bus
        end
        ## ensure job mixer has started
        job_mixer(job_id)
        return new_bus
      end

      def job_mixer(job_id)
        @job_mixers_mutex.synchronize do
          m = @job_mixers[job_id]
          return m if m
        end

        args_h = {
          "in_bus" => job_bus(job_id).to_i,
          "amp" => 0.3
        }

        sn = "basic_mixer"
        info = Synths::SynthInfo.get_info(sn)
        defaults = info.arg_defaults
        synth_name = info.scsynth_name

        combined_args = defaults.merge(args_h)
        combined_args["out_bus"] = @mod_sound_studio.mixer_bus.to_i

        validate_if_necessary! info, combined_args

        group = @mod_sound_studio.mixer_group

        n = @mod_sound_studio.trigger_synth synth_name, group, combined_args, info, true, false, :head

        mix_n = ChainNode.new(n)

        @job_mixers_mutex.synchronize do
          @job_mixers[job_id] = mix_n
        end

        return mix_n
      end

      def free_job_bus(job_id)
        @job_busses_mutex.synchronize do
          bus = @job_busses.delete(job_id)
          bus.free if bus
        end
      end

      def shutdown_job_mixer(job_id)
        mixer = nil
        @job_mixers_mutex.synchronize do
          mixer = @job_mixers.delete(job_id)
        end

        fade_out_time = 1
        if mixer
          mixer.ctl_now amp_slide: fade_out_time
          Kernel.sleep 0.1
          mixer.ctl_now amp: 0
          Kernel.sleep fade_out_time
          mixer.kill(true)
        else
          # Mixer must have already been asked to shutdown.
          # Block this thread for a longer amount of time
          # to make sure it doesn't overtake the first thread
          # and kill the group if called from a hook call..
          Kernel.sleep fade_out_time + 0.5
        end
      end

      def kill_job_group(job_id)
        @job_group_mutex.synchronize do
          group = @job_groups.delete(job_id)
          group.kill(true) if group
        end
      end

      def validate_if_necessary!(info, args_h)
        if info &&
            __thread_locals.get(:sonic_pi_mod_sound_check_synth_args)
          info.validate!(args_h)
        end
      end

      def ensure_good_timing!
        return true if __thread_locals.get(:sonic_pi_mod_sound_disable_timing_warnings)
#        raise "Timing Exception: thread got too far behind time." if time_diff > 1.1
      end

      def time_diff
        # negative values mean we're ahead of time
        # positive values mean we're behind time
        vt  = __get_spider_time
        sat = current_sched_ahead_time
        compensated = (Time.now - sat)
        (compensated - vt).to_f
      end

      def in_good_time?(error_window=0)

        diff = time_diff

        # # relax constsraints a little if we have timing guarantees disabled
        # diff -= 0.2 unless __thread_locals.get(:sonic_pi_mod_sound_timing_guarantees)a
        if diff < error_window
          return true
        else
          if diff < 1.1
            return false
          else
            raise "Timing Exception: thread got too far behind time."
          end
        end
      end

      def current_synth_name
        __thread_locals.get(:sonic_pi_mod_sound_current_synth_name) ||
        __thread_locals.set(:sonic_pi_mod_sound_current_synth_name, :beep)
      end

      def set_current_synth(name)
        __thread_locals.set(:sonic_pi_mod_sound_current_synth_name, name)
      end

      def scale_time_args_to_bpm!(args_h, info, force_add = true)
        # some of the args in args_h need to be scaled to match the
        # current bpm. Check in info to see if that's necessary and if
        # so, scale them.
        args_h = args_h.to_h
        new_args = {}
        if force_add
          defaults = info.arg_defaults
          # force_add is true so we need to ensure that we scale args
          # that haven't been explicitly passed as the synth arg
          # defaults have no idea of BPM.
          info.bpm_scale_args.each do |arg_name|
            val = args_h[arg_name] || defaults[arg_name]
            # perform a lookup in defaults if necessary
            # allows defaults to be keys one level deep
            # see .normalise_args!
            val = (args_h[val] || defaults[val]) if val.is_a?(Symbol)
            scaled_val = val * __get_spider_sleep_mul

            default = defaults[arg_name]
            if (args_h.has_key?(arg_name))
              # if we already have a value for arg_name,
              # then clobber it with the scaled value
              new_args[arg_name] = scaled_val
            else
              # add scaled val to new_args
              # unless the scaled value is the default value
              # (in which case we don't need to send it across
              # the wire)
              new_args[arg_name] = scaled_val unless default == scaled_val
            end
          end
        else
          # only scale the args that have been passed.
          info.bpm_scale_args.each do |arg_name, default|
            new_args[arg_name] = args_h[arg_name] * __get_spider_sleep_mul if args_h.has_key?(arg_name)

          end
        end
        args_h.merge!(new_args)
      end

      def resolve_midi_args!(args_h, info)
        info.midi_args.each do |arg_name|
          if args_h.has_key? arg_name
            args_h[arg_name] = note(args_h[arg_name])
          end
        end
        args_h
      end

      def resolve_buffer_args!(args_h, info)
        info.buffer_args.each do |arg_name|
          if args_h.has_key? arg_name
            buffer_opt = args_h[arg_name]

            case buffer_opt
            when Buffer
              # do nothing
            when String, Symbol
              buf = buffer(buffer_opt)
              raise "Unable to initialise buffer #{buffer_opt.inspect}" unless buf
              args_h[:buffer] = buf
            when Array, SonicPi::Core::SPVector
              raise "buffer: opt should only contain 2 elements. You supplied: #{buf.size} - #{buf.inspect}" unless buffer_opt.size == 2
              buf = buffer(*buffer_opt)
              raise "Unable to initialise buffer #{buffer_opt.inspect}" unless buf
              args_h[:buffer] = buf

            else
              raise "Unknown value for buffer: opt - #{buf.inspect}. Expected one of :foo, \"foo\" or [:foo, 3]"
            end
          end
        end
        args_h
      end

      def add_arg_slide_times!(args_h, info)
        default_slide_time = args_h[:slide]
        if info && default_slide_time
          info.slide_args.each do |k|
            args_h[k] = default_slide_time unless args_h.has_key?(k)
          end
        end
        args_h
      end

      def normalise_tuning(n)
        if tuning_info = __thread_locals.get(:sonic_pi_mod_sound_tuning)
          tuning_system, fundamental_sym = tuning_info
          if tuning_system != :equal
            return @tuning.resolve_tuning(n, tuning_system, fundamental_sym)
          end
        end
        n
      end

      def normalise_transpose_and_tune_note_from_args(n, args_h)
        n = n || args_h[:note]

        n = n.call if n.is_a? Proc
        n = n[0] if is_list_like?(n) && n.size == 1
        n = note(n) unless n.is_a? Numeric

        if shift = __thread_locals.get(:sonic_pi_mod_sound_transpose)
          n += shift
        end

        if octave_shift = __thread_locals.get(:sonic_pi_mod_sound_octave_shift)
          n += (12 * octave_shift)
        end

        if cent_shift = __thread_locals.get(:sonic_pi_mod_sound_cent_tuning)
          n += (cent_shift / 100.0)
        end

        if instance_variable_defined?(:@mod_sound_studio)
          n += (@mod_sound_studio.cent_tuning / 100.0)
        end

        n += args_h[:pitch].to_f

        n = normalise_tuning(n)
        return n
      end

      def sample_find_candidates(*args)
        @sample_loader.find_candidates(*args)
      end

      def use_freesound_token(token)
        raise ArgumentError, "freesound token should be a string." unless token.is_a? String
        __thread_locals.set(:sonic_pi_freesound_token, token)
      end

      def freesound_path(id)
        cache_dir = home_dir + '/freesound/'
        ensure_dir(cache_dir)

        cache_file = cache_dir + "freesound-" + id.to_s + ".ogg"

        return cache_file if File.exists?(cache_file)

        __info "Caching freesound #{id}..."

        in_thread(name: "download_freesound_#{id}".to_sym) do
          token = __thread_locals.get(:sonic_pi_freesound_token)
          apiURL = "http://freesound.org/apiv2/sounds/#{id}/?" +
                   URI::encode_www_form(:fields => 'previews',
                                        :token => token)

          resp = Net::HTTP.get_response(URI(apiURL))
          case resp
          when Net::HTTPSuccess then
            if resp['Content-Type'] != 'application/json' then
              raise "Unexpected info content type for freesound #{id}: " + resp['Content-Type']
            end

            downloadURL = MultiJson.load(resp.body)['previews']['preview-hq-ogg']

            resp = Net::HTTP.get_response(URI(downloadURL))
            case resp
            when Net::HTTPSuccess then
              if resp['Content-Type'] != 'audio/ogg' then
                raise "Unexpected download content type for freesound #{id}: " + resp['Content-Type']
              end

              open(cache_file, 'wb') do |file|
                file.write(resp.body)
              end
              __info "Freesound #{id} loaded and ready to fire!"
            else
              __info "Failed to download freesound #{id}: " + resp.value
            end
          else
            __info "Failed to get download info for freesound #{id}: " + resp.value
          end
        end
        return nil
      end
      doc name:          :freesound_path,
          introduced:    Version.new(2,1,0),
          summary:       "Return local path for sound from freesound.org",
          doc:           "Download and cache a sample by ID from freesound.org. Returns path as string if cached. If not cached, returns nil and starts a background thread to download the sample.",
          args:          [[:id, :number]],
          opts:          nil,
          accepts_block: false,
          examples:      ["
puts freesound_path(250129)    # preloads a freesound and prints its local path, such as '/home/user/.sonic_pi/freesound/250129.ogg'"]

      def freesound(id, *opts)
        path = freesound_path(id)
        arg_h = resolve_synth_opts_hash_or_array(opts)
        fallback = arg_h[:fallback]

        if path
          sample path
        elsif fallback
          raise "Freesound fallback must be a symbol" unless fallback.is_a? Symbol
          __info "Freesound #{id} not yet loaded, playing #{fallback}"
          sample fallback
        else
          __info "Freesound #{id} not yet loaded, skipping"
        end

      end
      doc name:          :freesound,
          introduced:    Version.new(2,1,0),
          summary:       "Play sample from freesound.org",
          doc:           "Fetch from cache (or download then cache) a sample by ID from freesound.org, and then play it.",
          args:          [[:id, :number]],
          opts:          {:fallback => "Symbol representing built-in sample to play if the freesound id isn't yet downloaded"},
          accepts_block: false,
          examples:      ["
freesound(250129)  # takes time to download the first time, but then the sample is cached locally
",
"
loop do
  freesound 27130
  sleep sample_duration(27130)
end
"
]
    end
  end
end
