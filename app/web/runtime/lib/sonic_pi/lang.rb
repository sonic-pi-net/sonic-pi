# SPDX-License-Identifier: AGPL-3.0-or-later
# The language: the verbs a program calls, over the scheduler's current
# thread. One object serves every thread, as Sonic Pi's runtime does; what
# differs per thread lives on the Process.
module SonicPi
  # what play returns when nothing sounds (a rest, or should_trigger? said no): native's BlankNode, which answers
  # every node's question as a node already gone
  class BlankNode
    attr_reader :args
    def initialize(args) = (@args = args)
    def name = nil
    def to_s = "#<SonicPi::BlankNode>"
    def inspect = to_s
    def kill(now = false) = self
    def pause(now = false) = self
    def run(now = false) = self
    def ctl(*args) = self
    def ctl_now(*args) = self
    def control(*args) = self
    def live? = false
    def destroyed? = true
    def paused? = false
    def running? = false
    def state = :destroyed
    def blank_node? = true
  end

  class SynthNode
    attr_reader :name, :args, :info, :id, :ref
    # when the synth ends (logical time; nil: not known, as a live_audio's is until it is stopped or moves), or for an
    # fx, its with_fx frame
    attr_accessor :ends_at, :frame
    attr_accessor :frame_place   # live_audio's: the fx it sounds into (Scheduler#live_place)
    attr_accessor :job           # the run whose place in the engine it is in (Scheduler#track)
    # live: the engine's reports about the node, which a host passes in (Scheduler#node_event). The state is
    # :pending until the engine reports that the node started, then :running, :paused while it is switched off,
    # and :destroyed once it has ended. It is :refused when scsynth failed to make the node. engine_started_at is
    # the time of the /n_go report, and engine_ended_at the time of the /n_end or the refusal.
    attr_reader :engine_state, :engine_started_at, :engine_ended_at
    # live, following the engine's reports: the moment the runtime itself ended the sound (a stop, a kill, a
    # live_audio that moved, an engine made again), on the session's clock (Scheduler#end_sound)
    attr_accessor :gone_at
    def initialize(name, args, info = nil, id = nil, ref = nil)
      @name = name
      @args = args
      @info = info
      @id = id
      @ref = ref
      @engine_state = :pending
    end
    def to_s = "#<SonicPi::Node @name=#{@name}>"
    def engine_reported(report, at)
      case report
      when :go  then @engine_state = :running; @engine_started_at ||= at
      when :on  then @engine_state = :running
      when :off then @engine_state = :paused
      when :end then @engine_state = :destroyed; @engine_ended_at = at
      when :refused then @engine_state = :refused; @engine_ended_at = at
      end
    end

    # native's Node: what a program can do with the sound play gave it — as the language's own kill and control
    # (so they are recorded and logged as those are), pause and run, and what state it is in
    def kill(now = false) = (SonicPi.current_lang.kill(self, false); self)
    def control(*args) = (SonicPi.current_lang.__control([self, *args], false); self)
    def ctl(*args) = control(*args)
    def ctl_now(*args) = control(*args)
    def pause(now = false) = (SonicPi.current_lang.__node_run(self, false); @paused = true; self)
    def run(now = false) = (SonicPi.current_lang.__node_run(self, true); @paused = false; self)
    def destroyed? = @killed || SonicPi.current_lang.__node_ended?(self)
    def live? = !destroyed?
    def paused? = !destroyed? && !!@paused
    def running? = !destroyed? && !@paused
    def state = destroyed? ? :destroyed : @paused ? :paused : :running
    def killed! = (@killed = true)
    def to_i = @id.to_i
    def to_f = @id.to_f
    def blank_node? = false
  end

  class Language
    include SonicPi::RandVerbs
    def initialize(sched)
      @sched = sched
    end

    # A bare name that is nothing is a NameError in Ruby and a NoMethodError
    # in mruby; the trace says one thing for both.
    def method_missing(name, *args, &blk)
      if args.empty? && !blk
        raise NameError, "undefined local variable or method '#{name}'"
      end
      raise NoMethodError, "undefined method '#{name}'"
    end

    def respond_to_missing?(name, include_private = false) = false

    # ── The thread at hand ────────────────────────────────────────────────

    def __p = @sched.current
    def __rand = __p.rand
    def __local(k) = __p.locals[k]
    def __set_local(k, v) = (__p.locals[k] = v)
    # Runs the block with a local set to v, then puts back the value it had. A block can be left before its end (by
    # break, return or throw, or by an error the program rescues) and the thread then carries on, so whatever a with_
    # fn changes for its block has to be put back in an ensure.
    def __with_local(k, v)
      old = __local(k)
      __set_local(k, v)
      begin
        yield
      ensure
        __set_local(k, old)
      end
    end

    # ── Output ────────────────────────────────────────────────────────────

    def puts(*msgs)
      @sched.output_line(__p, msgs.map { |m| SonicPi.log_inspect(m) }.join(" "))
      nil
    end
    alias_method :print, :puts

    def __log(text) = @sched.log_line(__p, text)

    # A sample's buffer as its host loads it: by its name, which the web's engine serves from its sample base. A host
    # with files names it by its path instead (native.rb).
    def __buffer_file(path) = Samples.basename(path)

    # ── Time ──────────────────────────────────────────────────────────────

    def sleep(beats)
      # no thread wakes from a sleep without end, or from one of no length at all: an error, as it is in Sonic Pi
      raise FloatDomainError, beats.to_s if beats.is_a?(Float) && !beats.finite?
      p = __p
      own = beats / p.density      # an error for what is no number
      p.slept = true if beats != 0
      from = p.time
      over = __time_state { |s| s.sleep(beats.to_f) }
      p.beat += own   # the beat it wakes on, shown while it sleeps; on Link the session says it again then
      if over
        # Sonic Pi's sleep wakes 0.2s early, and not at all under 0.2s (Process#wall)
        wakes = @sched.session.wakes(p.ts)
        p.wall = wakes - 0.2 if wakes - p.wall - 0.2 >= 0.200001
        p.time = wakes - p.start
        @sched.rt_sleep(p, from, beats)
        @sched.rest(p, :sleeping)
      else
        @sched.see(p)
      end
      raise SonicPi::Stop if @sched.stop_after && p.time > @sched.stop_after
      nil
    end

    def current_beat = __p.beat
    def current_bpm = __p.bpm_value
    def current_time = __p.time
    def current_bpm_mode = (__p.bpm == :link ? :link : __p.bpm_value)

    def __resolve_bpm(bpm)
      return :link if bpm == :link
      raise ArgumentError, "use_bpm's bpm must be a number or :link, got: #{bpm.inspect}" unless bpm.is_a?(Numeric)
      bpm
    end

    def __change_bpm!(bpm)
      p = __p
      return if p.bpm == :link && bpm == :link
      __time_state { |s| s.bpm(bpm == :link ? 0.0 : bpm.to_f) }
      p.bpm = bpm
      @sched.see(p)
    end

    # What the session refuses, as the error a program sees.
    def __time_state
      yield @sched.session
    rescue SonicPi::TimeState::Refused => e
      case e.message
      when "past" then raise SonicPi::Lang::Core::TimingError, "You can't set or cue in the past. This thread has gone back in time with a sleep or a time_warp of less than 0, and other threads may have looked there already."
      when "endless" then raise SonicPi::Lang::Core::ZeroTimeLoopError, "loop did not sleep! These loops cue each other for ever, and time never moves on."
      when "warped" then raise SonicPi::Lang::Core::TimeTravelError, "Calling sync within a time_warp is not supported. "
      when "ahead" then raise SonicPi::Lang::Core::TimingError, "Sadly, you may not time_warp into the future to call get, then bring the result back in time to now."
      when "too_far_back" then raise SonicPi::Lang::Core::TimingError, "You can't get from that far back. Time State only remembers the last 32 beats."
      when "bad_number" then raise ArgumentError, "That is not a number time can go by."
      else raise
      end
    end

    def use_bpm(bpm, *args, &block)
      raise ArgumentError, "use_bpm does not work with a block. Perhaps you meant with_bpm" if block
      __change_bpm!(__resolve_bpm(bpm))
    end

    def with_bpm(bpm, *args, &block)
      raise ArgumentError, "with_bpm must be called with a do/end block. Perhaps you meant use_bpm" unless block
      bpm = __resolve_bpm(bpm)
      # the tempo as it was set: current_bpm has any density multiplied in, and setting that would multiply it in again
      prev = __p.bpm
      use_bpm bpm
      begin
        block.call
      ensure
        use_bpm prev
      end
    end

    def use_bpm_mul(mul, &block)
      raise ArgumentError, "use_bpm_mul must not be called with a block. Perhaps you meant with_bpm_mul" if block
      raise ArgumentError, "use_bpm_mul's mul should be a positive value. You tried to use: #{mul}" unless mul > 0
      @sched.set_density(__p, (__p.density * mul).to_f)
    end

    def with_bpm_mul(mul, &block)
      raise ArgumentError, "with_bpm_mul must be called with a do/end block. Perhaps you meant use_bpm_mul" unless block
      raise ArgumentError, "with_bpm_mul's mul should be a positive value. You tried to use: #{mul}" unless mul > 0
      __with_density(mul) { block.call }
    end

    def __with_density(d)
      prev = __p.density
      @sched.set_density(__p, (prev * d).to_f)
      begin
        yield
      ensure
        @sched.set_density(__p, prev)
      end
    end

    def density(d, &block)
      raise ArgumentError, "density must be called with a do/end block." unless block
      raise ArgumentError, "density must be a positive number. Got: #{d.inspect}." unless d.is_a?(Numeric) && d > 0
      reps = d < 1 ? 1.0 : d
      __with_density(d) do
        if block.arity == 0
          reps.times { block.call }
        else
          reps.times { |idx| block.call(idx) }
        end
      end
    end

    # A time_warp's block: the thread is where it was once it is over.
    def __with_preserved_time
      p = __p
      beat = p.beat
      was = @sched.session.warp
      begin
        yield
      ensure
        @sched.session.unwarp(was)
        p.beat = beat
        @sched.see(p)
      end
    end

    def time_warp(times = 0, params = nil, &block)
      raise ArgumentError, "time_warp requires a do/end block" unless block
      p = __p
      prev_slept, prev_synced = p.slept, p.synced
      had_params = params
      times = [times] if times.is_a?(Numeric)
      params ||= times
      params_size = params.size
      already = p.in_time_warp
      p.in_time_warp = true
      begin
        times.each_with_index do |delta, idx|
          __with_preserved_time do
            sleep delta
            case block.arity
            when 0 then block.call
            when 1 then block.call(params[idx % params_size])
            when 2 then had_params ? block.call(delta, params[idx % params_size]) : block.call(delta, idx)
            when 3 then block.call(delta, params[idx % params_size], idx)
            else raise ArgumentError, "block for time_warp should only accept 0, 1, 2 or 3 parameters. You gave: #{block.arity}."
            end
          end
        end
      ensure
        # left set, the warp would have every later sleep return at once, and a live_loop would never give way
        p.in_time_warp = already
        p.synced, p.slept = prev_synced, prev_slept
      end
      nil
    end

    def at(times = 0, params = nil, &block)
      raise ArgumentError, "at must be called with a do/end block" unless block
      had_params = params
      times = [times] if times.is_a?(Numeric)
      params ||= times
      params_size = params.size
      times.each_with_index do |t, idx|
        __thread do
          sleep t
          case block.arity
          when 0 then block.call
          when 1 then block.call(params[idx % params_size])
          when 2 then had_params ? block.call(t, params[idx % params_size]) : block.call(t, idx)
          when 3 then block.call(t, params[idx % params_size], idx)
          else raise ArgumentError, "block for at should only accept 0, 1, 2 or 3 parameters. You gave: #{block.arity}."
          end
        end
      end
    end

    # ── Threads ───────────────────────────────────────────────────────────

    # The program's in_thread: its thread lights the block's header and end as it starts, after any delay: or sync:,
    # and the page keeps them lit while the thread runs (alive-lines.js), as a live_loop's are while it goes round.
    def in_thread(*opts, &block)
      line = @sched.line_of(__p)
      lines = line && block && @sched.block_lines(block, line)
      return __thread(*opts, &block) unless lines
      __thread(*opts) do
        @sched.record_flash(__p, line, lines, "thread")
        block.call
      end
    end

    # A thread the runtime starts for a verb of its own (at, live_loop, with_afx, a sample's loading), which lights
    # nothing of its own: the verb that started it lights what it does.
    def __thread(*opts, &block)
      args_h = resolve_synth_opts_hash_or_array(opts)
      delay = args_h[:delay]
      raise ArgumentError, "in_thread's delay: opt must be a number, got #{delay.inspect}" if delay && !delay.is_a?(Numeric)
      priority = __priority("in_thread", args_h[:priority])
      args_h = args_h.merge(priority: priority) if priority
      @sched.spawn(self, args_h, &block)
    end

    PRIORITIES = { low: 2, medium: 5, high: 8 }
    # A priority: opt as a number, or nil for none given: the thread then has that of the one it is in.
    def __priority(verb, given)
      return nil if given.nil?
      n = given.is_a?(Symbol) ? PRIORITIES[given] : given
      raise ArgumentError, "#{verb}'s priority: opt must be a whole number from 0 to 9, or :low, :medium or :high, got #{given.inspect}" unless n.is_a?(Integer) && n >= 0 && n <= 9
      n
    end

    def loop(&block)
      raise ArgumentError, "loop needs a block" unless block
      p = __p
      while true
        p.synced = false
        p.slept = false
        block.call
        raise SonicPi::Lang::Core::ZeroTimeLoopError, "loop did not sleep or sync!" unless p.slept || p.synced
      end
    end

    def stop = raise(SonicPi::Stop)

    # User functions live on this one object, so every thread sees them.
    # A name that is already a verb of the language is refused, as Sonic Pi
    # refuses it; a name a program defined before is simply replaced.
    def define(name, &block)
      raise ArgumentError, "define must be called with a do/end block" unless block
      __define(name, &block)
      name.to_sym
    end

    # A call runs what a get would find: the newest body from before this moment, or one the thread defined itself. So
    # that a call costs no more than any other method's, the method is the newest body, except at the very moment of a
    # define. Then each thread puts in the bodies it is to have as its turn begins (__see_definitions), which the session
    # says. @__bodies has the newest of each, with its number, and @__fresh the others that a thread may still want.
    def __define(name, once = false, &block)
      name = name.to_sym
      already = __user_methods.include?(name)
      if !already && respond_to?(name)
        raise ArgumentError, "A function called #{name} is already part of Sonic Pi's core API. Please choose another name."
      end
      if name.to_s[0] >= "A" && name.to_s[0] <= "Z"
        __log("Warning - defined function '#{name}' starts with a capital letter and may not behave as expected. Please start functions with a lower-case letter.")
      end
      which = (@__defined = (@__defined || -1) + 1)
      @sched.session.define(name.to_s, which, once)
      __user_methods << name unless already
      @__bodies ||= {}
      was = @__bodies[name]
      others = ((@__fresh ||= {})[name] ||= {})
      others[was[0]] = was[1] if was
      @__bodies[name] = [which, block]
      __put_in(name, block)
    end

    def __put_in(name, block) = singleton_class.send(:define_method, name, &block)

    def __see_definitions
      return if @__fresh.nil? || @__fresh.empty?
      @__fresh.keys.each do |name|
        newest, block = @__bodies[name]
        which, before = @sched.session.defined(name.to_s)
        if which.nil?
          singleton_class.send(:remove_method, name) if singleton_class.method_defined?(name, false)   # not there yet, for this thread
        else
          __put_in(name, which == newest ? block : @__fresh[name][which])
          @__fresh.delete(name) if which == newest && before
        end
      end
    end

    def __user_methods = (@__user_methods ||= [])

    # defonce: the block runs once, in the thread that comes to it first, and keeps its settings to itself. Any other
    # thread that comes to it waits until it is done.
    def defonce(name, *opts, &block)
      raise ArgumentError, "defonce must be called with a do/end block" unless block
      args_h = resolve_synth_opts_hash_or_array(opts)
      name = name.to_sym
      p = __p
      while (found = __time_state { |s| s.once(name.to_s, !!args_h[:override]) }) == 3
        @sched.rest(p, :waiting)
        p.synced = true
      end
      return nil unless found == 0
      locals, density, rand, bpm, ahead = p.locals, p.density, p.rand, p.bpm, p.own_sched_ahead
      p.locals = locals.dup
      SonicPi::Rand.current = p.rand = rand.aside
      kept = false
      begin
        val = block.call
        kept = true
      ensure
        p.locals = locals
        SonicPi::Rand.current = p.rand = rand
        @sched.set_density(p, density)
        @sched.set_ahead(p, ahead)
        __change_bpm!(bpm)
        @sched.session.once_failed(name.to_s) unless kept
      end
      __define(name, true) { val }
      nil
    end

    def live_loop(name = nil, *args, &block)
      raise ArgumentError, "live_loop needs to have a unique name. For example: live_loop :foo" unless name
      raise ArgumentError, "live_loop's name needs to be a string or symbol, got: #{name.inspect}. Example usage: live_loop :foo" unless name.is_a?(Symbol) || name.is_a?(String)
      ll_name = "live_loop_#{name}".to_sym
      raise ArgumentError, "live_loop #{name.inspect} must be called with a do/end block" unless block
      args_h = resolve_synth_opts_hash_or_array(args)
      sync_sym = args_h[:sync]
      sync_bpm_sym = args_h[:sync_bpm]
      sync_sym = nil if sync_bpm_sym
      raise SonicPi::Lang::Core::LiveLockError, "livelock detection - live_loop cannot sync with itself - please choose another sync name for live_loop #{name.inspect}" if name == sync_sym || name == sync_bpm_sym
      delay = args_h[:delay]
      raise ArgumentError, "live_loop's delay: opt must be a number, got #{delay.inspect}" if delay && !delay.is_a?(Numeric)
      priority = __priority("live_loop", args_h[:priority])
      auto_cue = args_h.key?(:auto_cue) ? args_h[:auto_cue] : true
      # out: the host's stereo output the loop's sound leaves by, named by its left channel: 1, 3, 5 (Scheduler#loop_out). One the host
      # does not have is the main pair, so a piece written for a DAW's outputs plays anywhere.
      out = args_h[:out]
      raise ArgumentError, "live_loop's out: opt must be a whole number from 1, got #{out.inspect}" unless out.nil? || (out.is_a?(Integer) && out >= 1)
      raise ArgumentError, "live_loop's out: opt is the left channel of a pair of outputs (1, 3, 5, ...), got #{out}. Did you mean #{out - 1} or #{out + 1}?" if out && out.even?
      if out && !@sched.output?(out)
        __log("live_loop #{name.inspect}: there is no output #{out}/#{out + 1} here, so out: #{out} plays on the main output")
        out = 1
      end
      # its header and its end lit each time round, as native's: the lines as this Run has them, so a redefinition
      # lights its own. Each time round its code is this Run's, whichever run started the loop's thread (another
      # buffer, another card): what it plays is this code's line, and this Run's (Process#code_job).
      ll_line = @sched.line_of(__p)
      ll_lines = @sched.block_lines(block, ll_line)
      ll_file = __p.file
      ll_job = __p.code_job
      raise ArgumentError, "Live loop block must only accept 0 or 1 args" unless block.arity == 0 || block.arity == 1
      __define(ll_name) do |a|
        p = __p
        p.file = ll_file
        p.code_job = ll_job
        @sched.record_flash(p, ll_line, ll_lines, "block")
        block.arity == 0 ? block.call : block.call(a)
      end
      existing = @sched.named_process(ll_name)
      if existing
        wanted = priority || __p.priority
        existing.next_priority = wanted == existing.priority ? nil : wanted   # from the top of its next time round
        existing.redefs += 1                    # a Run that redefines a running loop: same thread, new code
        @sched.loop_out(existing, out)          # to the output it now names
        @sched.move_loop(existing, __p)         # and into the with_fx it is run from
        @sched.reroute_loop(existing, __p)
      end
      scope_num = @sched.scope_slot(ll_name)
      __thread(name: ll_name, delay: delay, sync: sync_sym, sync_bpm: sync_bpm_sym, priority: priority) do
        res = args_h.key?(:init) ? args_h[:init] : 0
        use_random_seed args_h[:seed] if args_h[:seed]
        @sched.loop_out(__p, out)
        __p.out_moved = false
        run_loop = lambda do
          loop do
            @sched.again(__p) if __p.next_priority
            __live_loop_cue(name) if auto_cue
            res = send(ll_name, res)
          end
        end
        begin
          if scope_num
            __with_fx(:scope_out, [{ scope_num: scope_num }], false) { run_loop.call }   # every live_loop feeds a scope
          else
            run_loop.call
          end
        ensure
          @sched.release_scope_slot(ll_name)
        end
      end
    end

    # ── Cues ──────────────────────────────────────────────────────────────

    def __cue_segment(s) = s.to_s.each_char.map { |c| " #*,?/[]{}".include?(c) ? "_" : c }.join

    # The addresses worked out for each symbol, kept because a program asks for the same few over and over. Symbols can
    # be made without end, so past NAMES_KEPT they start again.
    NAMES_KEPT = 1024
    CUE_ADDRESSES = { "cue" => {}, "set" => {} }
    SYNC_ADDRESSES = {}
    def __kept_name(names, k)
      names.clear if names.size >= NAMES_KEPT
      names[k] = yield.freeze
    end

    def __cue_address(k, prefix = "cue")
      if k.is_a?(Symbol) && (names = CUE_ADDRESSES[prefix])
        return names[k] || __kept_name(names, k) { __new_cue_address(k, prefix) }
      end
      __new_cue_address(k, prefix)
    end

    def __new_cue_address(k, prefix)
      s = k.to_s
      s = s.start_with?("/") ? s : "/#{prefix}/#{s}"
      s.each_char.map { |c| " #*,?[]{}".include?(c) ? "_" : c }.join
    end

    def __sync_addresses(k)
      if k.is_a?(Symbol)
        return SYNC_ADDRESSES[k] || __kept_name(SYNC_ADDRESSES, k) do
          name = __cue_segment(k)
          ["/cue/#{name}".freeze, "/set/#{name}".freeze, "/live_loop/#{name}".freeze]
        end
      end
      s = k.to_s
      [s.start_with?("/") ? s : "/cue/#{s}"]
    end

    # cue's args, as native checks them: a map's keys symbols and its values already immutable; a list's each made
    # so (native's cue, lang/core.rb), or it says which one it could not take
    IMMUTABLE_TYPES = "Must be immutable -  currently accepted types: numbers, symbols, booleans, nil and frozen strings, or vectors/rings/frozen arrays/maps of immutable values"
    def cue(k, *opts)
      val = if opts.size == 1 && opts[0].is_a?(Hash)
              opts[0].each do |key, v|
                raise ArgumentError, "Invalid cue key type. Must be a Symbol" unless key.is_a?(Symbol)
                raise ArgumentError, "Invalid cue argument #{v.inspect} with key #{key.inspect} due to unrecognised type: (#{v.class}). #{IMMUTABLE_TYPES}" unless TimeState.safe?(v)
              end
              opts[0]
            else
              opts.each_with_index do |v, idx|
                v = TimeState.make_safe(v)
                raise ArgumentError, "Invalid cue argument #{v.inspect} in position #{idx} due to unrecognised type: (#{v.class}). #{IMMUTABLE_TYPES}" unless TimeState.safe?(v)
              end
              opts
            end
      __log("cue #{k.inspect}, #{SonicPi.log_inspect(val)}") unless __local(:suppress_cue_logging)
      address = __cue_address(k)
      __time_state { @sched.cue(__p, address, val) }
      nil
    end

    def __live_loop_cue(name) = @sched.cue(__p, "/live_loop/#{name}", [])

    def sync(*args)
      __sync_event(*args).val
    end

    def sync_bpm(*args)
      params, opts = split_params_and_merge_opts_array(args)
      opts[:bpm_sync] = true
      sync(*params, opts)
    end

    def __sync_event(*args)
      p = __p
      raise SonicPi::Lang::Core::TimeTravelError, "Calling sync within a time_warp is not supported. " if p.in_time_warp
      params, opts = split_params_and_merge_opts_array(args)
      k = params[0]
      bpm_sync = truthy?(opts[:bpm_sync])
      addresses = __sync_addresses(k)
      cue_id = k.is_a?(Symbol) ? "/{cue,set,live_loop}/#{__cue_segment(k)}" : addresses[0]
      __log("sync #{k.inspect}") unless __local(:suppress_cue_logging)
      @sched.rt_sync(p, addresses)
      ev = __time_state { @sched.wait_for_cue(p, addresses) }
      p.synced = true
      # on Link the thread is at Link's beat for the cue's moment, whatever beat the cue carried (Scheduler#see)
      __change_bpm!(ev.bpm) if bpm_sync
      p.beat = ev.beat unless p.bpm == :link
      if bpm_sync
        __log("synced #{cue_id.inspect}. Inheriting bpm of #{SonicPi.log_inspect(current_bpm)} ") unless __local(:suppress_cue_logging)
      else
        __log("synced #{cue_id.inspect} ") unless __local(:suppress_cue_logging)
      end
      ev
    end

    # ── Tick ──────────────────────────────────────────────────────────────

    DEFAULT_TICK = :___sonic_pi_default_tick_key___

    def __tick_args(k, args)
      k = k.to_sym if k.is_a?(String)
      if k.is_a?(Symbol)
        opts = args.first || {}
      else
        opts = k
        k = DEFAULT_TICK
      end
      raise "Tick key must be a symbol, got #{k.class}: #{k.inspect}" unless k.is_a?(Symbol)
      raise "Tick opts must be key value pairs, got: #{opts.inspect}" unless opts.is_a?(Hash)
      [k, opts]
    end

    def tick(k = DEFAULT_TICK, *args)
      k, opts = __tick_args(k, args)
      step = opts[:step] || 1
      offset = opts[:offset] || 0
      counters = __p.counters
      if counters[k]
        next_val = counters[k][1]
        counters[k] = [next_val + step - 1, next_val + step]
        next_val + step - 1 + offset
      else
        counters[k] = [step - 1, step]
        step - 1 + offset
      end
    end

    # A list says which element it gave (ring.rb tick, look): the page lights it where the list is written.
    def __looked(written, index) = @sched.record_look(__p, written, index)

    def look(k = DEFAULT_TICK, *args)
      return args[1] if args[1].is_a?(Numeric) && args.size == 1
      k, opts = __tick_args(k, args)
      offset = opts[:offset] || 0
      c = __p.counters[k]
      (c ? c[0] : 0) + offset
    end

    def tick_set(k = DEFAULT_TICK, v = nil)
      if k.is_a?(Numeric)
        v = k
        k = DEFAULT_TICK
      end
      raise "Tick key must be a symbol, got #{k.class}: #{k.inspect}" unless k.is_a?(Symbol)
      raise "Tick value must be a number, got #{v.class}: #{v.inspect}" unless v.is_a?(Numeric)
      __p.counters[k] = [v, v]
      v
    end

    def tick_reset(k = DEFAULT_TICK)
      k = k.to_sym if k.is_a?(String)
      __p.counters.delete(k)
      nil
    end

    def tick_reset_all
      __p.counters.clear
      nil
    end

    # ── Notes, chords, scales ─────────────────────────────────────────────

    def note(n, *args)
      case n
      when Numeric then return n                # as Sonic Pi: a number is itself, whatever the opts
      when Symbol then return nil if n == :r || n == :rest
      when NilClass then return nil
      when Proc then return note(n.call, *args)
      when Hash then raise "Unable to create a note from the Map: #{n.inspect}"
      end
      return Note.midi(n) if args.empty?
      octave = resolve_synth_opts_hash_or_array(args)[:octave]
      return Note.midi(n) unless octave
      # the octave: opt sets the octave outright, whatever the name had (Note.resolve_midi_note)
      raise InvalidOctaveError, "Invalid octave: #{octave.inspect}, expecting a number" unless octave.is_a?(Numeric)
      (Note.midi(n) % 12) + (octave.to_i * 12) + 12
    end

    def chord(tonic_or_name, *opts)
      tonic = 0
      name = :minor
      if opts.size == 0 || (opts.size == 1 && opts[0].is_a?(Hash))
        name = tonic_or_name
      else
        tonic = tonic_or_name
        name = opts.shift
      end
      return [] unless tonic
      opts = resolve_synth_opts_hash_or_array(opts)
      c = if is_list_like?(tonic)
            raise "List passed as parameter to chord needs two elements i.e. (chord [:e3, :minor]), you passed: #{tonic.inspect}" unless tonic.size == 2
            Theory.chord(tonic[0], tonic[1], opts[:num_octaves])
          else
            Theory.chord(tonic, name, opts[:num_octaves])
          end
      return chord_invert(c, opts[:invert]).ring if opts[:invert]   # as native: the inversion, then the ring
      SonicPi::Ring.new(c)
    end

    def scale(tonic_or_name, name_or_opts = nil, opts = nil)
      if name_or_opts.nil? || name_or_opts.is_a?(Hash)
        tonic = 0
        name = tonic_or_name
        num_octaves = (name_or_opts.is_a?(Hash) && name_or_opts[:num_octaves]) || 1
      else
        tonic = tonic_or_name
        name = name_or_opts
        num_octaves = (opts.is_a?(Hash) && opts[:num_octaves]) || 1
      end
      SonicPi::Ring.new(Theory.scale(tonic, name, num_octaves))
    end

    # ── Synths ────────────────────────────────────────────────────────────

    def current_synth = __local(:synth)
    def current_synth_name = __local(:synth)

    def use_synth(synth_name, *args, &block)
      raise "use_synth does not accept opts such as #{arg_h_pp(resolve_synth_opts_hash_or_array(args))}. \n Consider using use_synth_defaults." unless args.empty?
      raise "use_synth does not work with a do/end block. Perhaps you meant with_synth" if block
      __set_local(:synth, synth_name)
    end

    def with_synth(synth_name, *args, &block)
      raise "with_synth does not accept opts such as #{arg_h_pp(resolve_synth_opts_hash_or_array(args))}. \n Consider using with_synth_defaults." unless args.empty?
      raise "with_synth must be called with a do/end block. Perhaps you meant use_synth" unless block
      __with_local(:synth, synth_name) { block.call }
    end

    def use_synth_defaults(*args, &block)
      raise "use_synth_defaults does not work with a block. Perhaps you meant with_synth_defaults" if block
      __set_local(:synth_defaults, resolve_synth_opts_hash_or_array(args).dup)
    end

    def use_merged_synth_defaults(*args, &block)
      raise "use_merged_synth_defaults does not work with a block. Perhaps you meant with_merged_synth_defaults" if block
      __set_local(:synth_defaults, (__local(:synth_defaults) || {}).merge(resolve_synth_opts_hash_or_array(args)))
    end

    def with_synth_defaults(*args, &block)
      raise "with_synth_defaults must be called with a do/end block" unless block
      __with_local(:synth_defaults, resolve_synth_opts_hash_or_array(args).dup) { block.call }
    end

    def with_merged_synth_defaults(*args, &block)
      raise "with_merged_synth_defaults must be called with a do/end block" unless block
      __with_local(:synth_defaults, (__local(:synth_defaults) || {}).merge(resolve_synth_opts_hash_or_array(args))) { block.call }
    end

    def current_synth_defaults = __local(:synth_defaults)

    def use_transpose(shift, &block)
      raise "use_transpose does not work with a do/end block. Perhaps you meant with_transpose" if block
      raise "Transpose value must be a number, got #{shift.inspect}" unless shift.is_a?(Numeric)
      __set_local(:transpose, shift)
    end

    def with_transpose(shift, &block)
      raise "with_transpose requires a do/end block. Perhaps you meant use_transpose" unless block
      raise "Transpose value must be a number, got #{shift.inspect}" unless shift.is_a?(Numeric)
      __with_local(:transpose, shift) { block.call }
    end

    def use_octave(shift, &block)
      raise "use_octave does not work with a do/end block. Perhaps you meant with_octave" if block
      raise "Octave shift must be a number, got #{shift.inspect}" unless shift.is_a?(Numeric)
      __set_local(:octave_shift, shift)
    end

    def with_octave(shift, &block)
      raise "with_octave requires a do/end block. Perhaps you meant use_octave" unless block
      raise "Octave shift must be a number, got #{shift.inspect}" unless shift.is_a?(Numeric)
      __with_local(:octave_shift, shift) { block.call }
    end

    def use_cent_tuning(shift, &block)
      raise "use_cent_tuning does not work with a do/end block. Perhaps you meant with_cent_tuning" if block
      raise "Cent tuning value must be a number, got #{shift.inspect}" unless shift.is_a?(Numeric)
      __set_local(:cent_tuning, shift)
    end

    def with_cent_tuning(shift, &block)
      raise "with_cent_tuning requires a do/end block. Perhaps you meant use_cent_tuning" unless block
      raise "Cent tuning value must be a number, got #{shift.inspect}" unless shift.is_a?(Numeric)
      __with_local(:cent_tuning, shift) { block.call }
    end

    # the app's "Warn about unknown opts", on a run's first line as Safe mode's use_arg_checks is (__check_opts!)
    def __warn_unknown_opts(v) = __set_local(:warn_unknown_opts, !!v)

    def use_arg_checks(v, &block)
      raise "use_arg_checks does not work with a do/end block. Perhaps you meant with_arg_checks" if block
      __set_local(:check_synth_args, !!v)
    end

    def with_arg_checks(v, &block)
      raise "with_arg_checks requires a do/end block. Perhaps you meant use_arg_checks" unless block
      __with_local(:check_synth_args, v) { block.call }
    end

    def use_arg_bpm_scaling(v, &block)
      raise "use_arg_bpm_scaling does not work with a do/end block. Perhaps you meant with_arg_bpm_scaling" if block
      __set_local(:arg_bpm_scaling, v)
    end

    def with_arg_bpm_scaling(v, &block)
      raise "with_arg_bpm_scaling requires a do/end block. Perhaps you meant use_arg_bpm_scaling" unless block
      __with_local(:arg_bpm_scaling, v) { block.call }
    end

    def set_sched_ahead_time!(t = DEFAULT_SCHED_AHEAD)
      raise ArgumentError, "sched ahead time must be a number, got #{t.inspect}" unless t.is_a?(Numeric)
      __time_state { |s| s.set_lead(t.to_f) }   # the session's (set_ is global, as use_ is the thread's own)
      @sched.see(__p)
      t.to_f
    end

    # Native's use_real_time is "use_sched_ahead_time 0", so asking for a lead again is no longer real time.
    def use_sched_ahead_time(t)
      raise ArgumentError, "sched ahead time must be a number, got #{t.inspect}" unless t.is_a?(Numeric)
      @sched.set_ahead(__p, t.to_f)
      __set_local(:real_time, t.to_f == 0.0 ? true : nil)
    end

    def current_sched_ahead_time = __p.sched_ahead

    # An fx around a block (Scheduler's FxFrame): its synth starts, then the
    # block's sounds, and the threads it starts, go into it; it is freed once
    # they have all ended and its kill_delay has passed.
    def with_fx(fx_name, *args, &block) = __with_fx(fx_name, args, true, &block)

    # with_fx, its header and its end lit as it starts (native's __delayed_flash_block_from_caller) when it is the
    # program's: the scope_out every live_loop plays through is the runtime's, and with_afx's thread holds no line of
    # the program
    def __with_fx(fx_name, args, flashed, &block)
      raise ArgumentError, "with_fx must be called with a do/end block" unless block
      raise "with_fx block must only accept 0 or 1 args" unless block.arity == 0 || block.arity == 1
      args_h = resolve_synth_opts_hash_or_array(args)
      args_h[:reps] = 1 unless args_h[:reps]
      reps = args_h[:reps]
      if fx_name == :none || !__should_trigger?(args_h)
        node = BlankNode.new(args_h)
        return reps.times { block.arity == 0 ? block.call : block.call(node) }
      end
      fx_name = fx_name.to_sym
      info = SonicPi::Data::FX[fx_name] or raise "Unknown FX #{fx_name.inspect}"
      __check_opts!("FX", fx_name, info, args_h, FX_OWN_OPTS)
      p = __p
      frame = @sched.open_fx(p)
      res = nil
      begin
        node = __trigger_fx(fx_name, args_h, frame)
        frame.kill_delay = __fx_kill_delay(fx_name, node.args, info)
        @sched.enter_fx(p, frame, node)
        if flashed
          line = @sched.line_of(p)
          @sched.record_flash(p, line, @sched.block_lines(block, line), "fx")
        end
        reps.times { res = block.arity == 0 ? block.call : block.call(node) }
      ensure
        @sched.close_fx(p, frame)
      end
      res
    end

    # Sonic Pi's kill_delay: the opt, or as long as the fx's tail needs given
    # its opts as sent (so tempo-scaled), or 1.
    def __fx_kill_delay(name, args, info)
      return args[:kill_delay] if args[:kill_delay].is_a?(Numeric)
      d = info[:defaults] || {}
      case name
      when :reverb then [(args[:room] || d[:room]) * 10 + 1, 11].min
      when :gverb then args[:release] || d[:release]
      when :echo then args[:decay] || d[:decay]
      when :ping_pong then Math.log(0.01) / Math.log(args[:feedback] || d[:feedback]) * (args[:phase] || d[:phase])
      else info[:kill_delay] || 1
      end
    end

    # How long a synth sounds before its envelope frees it: attack, decay,
    # sustain and release, as sent. A sample player's sustain of -1 (its own
    # default) is the rest of its stretch of the buffer at its rate.
    def __node_lifetime(args_h, info, sample = nil)
      d = info[:defaults] || {}
      attack, decay, release = __opt_f(args_h, d, :attack, 0), __opt_f(args_h, d, :decay, 0), __opt_f(args_h, d, :release, 0)
      sustain = __opt_f(args_h, d, :sustain, 0)
      if sample
        rate = __opt_f(args_h, d, :rate, 1).abs
        return 1.0e9 if rate == 0
        length = sample.duration
        length *= (__opt_f(args_h, d, :finish, 1) - __opt_f(args_h, d, :start, 0)).abs unless info[:scsynth_name].include?("basic_")
        sustain = length / rate - attack - release - decay if args_h[:sustain].nil? || args_h[:sustain] == -1
      end
      attack + decay + (sustain > 0 ? sustain : 0) + release
    end

    # args_h[k], or the synth's default for k, as a float. dflt when neither is a number.
    def __opt_f(args_h, defaults, k, dflt)
      v = args_h[k]
      v = defaults[k] if v.nil?
      v.is_a?(Numeric) ? v.to_f : dflt
    end

    def play(n, *args, &blk)
      raise "Play expects a note to play. If you want to make a sound with a sample or buffer, you can just use 'sample ...' or 'sample buffer(...)'" if n.is_a?(SynthNode)
      if n.is_a?(Hash) && args.empty?
        synth(nil, n, &blk)
      else
        synth(nil, { note: n }, *args, &blk)
      end
    end

    def synth(synth_name, *args, &blk)
      synth_name = current_synth unless synth_name
      sn_sym = synth_name.to_sym
      info = SonicPi::Data::SYNTHS[sn_sym]
      external = !info && __local(:external_synths)
      unless info || external
        raise "Unknown synth #{sn_sym.inspect}: it is a synthdef you loaded, so turn on Enable external synths in the Preferences (or use_external_synths true) to play it" if SonicPi.external_synthdefs&.key?(sn_sym)
        raise "Unknown synth #{sn_sym.inspect}"
      end
      info ||= __external_synth_info(sn_sym)   # use_external_synths: a loaded synthdef of its own (lang_more.rb)
      args_h = resolve_synth_opts_hash_or_array(args)
      tls = __local(:synth_defaults) || {}
      args_h = tls.merge(args_h)
      __check_opts!("synth", sn_sym, info, args_h, SYNTH_OWN_OPTS) unless external
      if Note.rest?(args_h[:note]) && (args_h.key?(:note) || !args_h.key?(:notes)) && (!external || args_h.key?(:note))   # an external synth may take no note at all (freq:, say): only an explicit rest rests
        if args_h.key?(:note) || args.empty?
          __log("synth #{sn_sym.inspect}, {note: :rest}") unless __local(:synth_silent)
          return BlankNode.new(args_h)
        end
      end
      return __trigger_inst(sn_sym, args_h, info) if external   # its opts as given: no notes, chords or tuning of ours
      notes = args_h[:notes] || args_h[:note]
      if is_list_like?(notes)
        args_h.delete(:notes)
        args_h.delete(:note)
        shifted = notes.map { |x| __resolve_note(x, args_h) }
        return __trigger_chord(sn_sym, shifted, args_h)
      end
      n = args_h[:note] || info[:defaults][:note] || 52
      args_h[:note] = __resolve_note(n, args_h)
      res_node = __trigger_inst(sn_sym, args_h, info)
      if blk
        __thread(internal: true) { blk.call(res_node) }
      end
      res_node
    end

    def play_chord(notes, *args)
      raise "play_chord expects a list of notes such as [70, 75, 82], got #{notes.inspect}" unless is_list_like?(notes)
      args_h = resolve_synth_opts_hash_or_array(args)
      shifted = notes.map { |x| __resolve_note(x, args_h) }
      __trigger_chord(current_synth_name.to_sym, shifted, args_h)
    end

    def play_pattern_timed(notes, times, *args)
      if is_list_like?(times)
        # As rings, a written list of notes or times keeps its position in the code (written.rb), and Ring#__looked
        # lights each element there as it is played, the same way tick does
        notes = notes.ring
        t = times.ring
        opts = args.last.is_a?(Hash) ? args.last : {}
        explicit_length = opts.key?(:sustain) || opts.key?(:duration)
        match_total = !explicit_length && [:attack, :decay, :release, :attack_level, :decay_level, :sustain_level, :env_curve].any? { |o| opts.key?(o) }
        notes.size.times do |idx|
          n = notes.__looked(idx)
          duration = t.__looked(idx)
          kwargs = opts.dup
          kwargs.each { |k, v| kwargs[k] = v.to_a.ring[idx] if is_list_like?(v) }
          if match_total
            kwargs[:duration] = duration
          elsif !explicit_length
            kwargs[:sustain] = duration
          end
          play(n, kwargs)
          sleep(duration)
        end
      else
        play_pattern_timed(notes, [times], *args)
      end
    end

    def play_pattern(notes, *args) = play_pattern_timed(notes, 1, *args)

    def __resolve_note(n, args_h)
      n = n || args_h[:note]
      n = n.call if n.is_a?(Proc)
      n = n[0] if is_list_like?(n) && n.size == 1
      n = note(n) unless n.is_a?(Numeric)
      n += __local(:transpose) if __local(:transpose)
      n += 12 * __local(:octave_shift) if __local(:octave_shift)
      n += __local(:cent_tuning) / 100.0 if __local(:cent_tuning)
      n += @sched.cent_tuning / 100.0     # the studio's cent tuning (set_cent_tuning!)
      n += args_h[:pitch].to_f
      tuning = __local(:tuning)
      n = SonicPi::Tuning.resolve(n, tuning[0], tuning[1]) if tuning && tuning[0] != :equal
      n
    end

    # use_timing_guarantees: a sound that would arrive late is not played, and says so, as native's in_good_time?
    # has it (a thread more than 1.1s behind is an error there too)
    # True when timing_guarantees is on and the thread is behind time: the caller then skips the sound. The block
    # returns the text for the log line. It is only called when the sound is skipped, so a sound in time builds no
    # text here.
    def __out_of_time?
      return false unless __local(:timing_guarantees)
      behind = @sched.behind(__p)
      return false if behind < 0
      raise "Timing Exception: thread got too far behind time." if behind >= 1.1
      __log("!! Out of time, skipping: #{yield}")
      true
    end

    def __trigger_inst(sn, args_h, info)
      processed = __normalise_and_resolve(args_h, info, true)
      return BlankNode.new(args_h) if __out_of_time? { "synth #{sn.inspect}, #{arg_h_pp(processed)}" }
      __log("synth #{sn.inspect}, #{arg_h_pp(processed)}") unless __local(:synth_silent)
      __add_slide_times!(processed, info)
      node = __trigger_synth(sn, processed, info)
      @sched.flash_here(__p, "sound") unless node.is_a?(BlankNode)
      node
    end

    def __trigger_chord(sn, notes, args_h)
      info = SonicPi::Data::SYNTHS[sn]
      args_h = __normalise_and_resolve(resolve_synth_opts_hash_or_array(args_h), info, true)
      return BlankNode.new(args_h) if __out_of_time? { "synth #{sn.inspect}, #{arg_h_pp({ note: notes }.merge(args_h))}" }
      __log("synth #{sn.inspect}, #{arg_h_pp({ note: notes }.merge(args_h))}") unless __local(:synth_silent)
      amp = args_h[:amp] || 1.0
      args_h[:amp] = amp.to_f / notes.size
      nodes = []
      notes.each do |n|
        next unless n
        args_h[:note] = n
        nodes << __trigger_synth(sn, args_h.dup, info)
      end
      @sched.flash_here(__p, "sound") unless nodes.all? { |n| n.is_a?(BlankNode) }   # a chord's line, once
      group = ChordGroup.new(nodes, notes, info)
      __set_local(:last_node, group)
      group
    end

    def __trigger_fx(name, args_h, frame = nil)
      info = SonicPi::Data::FX[name] or raise "Unknown FX #{name.inspect}"
      args_h = args_h.dup
      args_h[:reps] = 1 unless args_h.key?(:reps)     # before the tempo-scaled args, where Sonic Pi puts it
      args_h = __normalise_and_resolve(args_h, info, false)
      __add_slide_times!(args_h, info)
      __trigger_synth(name, args_h, info, !info[:logical_clock], false, frame)   # most fx start now; some ride the logical clock
    end

    # track: a synth or sample the program may control without naming it
    # (control with no node takes the last one); an fx is not. frame: the
    # with_fx frame, when this is its fx; sample: the buffer a player plays.
    def __trigger_synth(sn, args_h, info, now = false, track = true, frame = nil, sample = nil)
      scsynth = info[:scsynth_name]
      __validate!(info, args_h, sn) if __local(:check_synth_args)
      return BlankNode.new(args_h) unless __should_trigger?(args_h)
      # as native's on_start: the studio's random stream, which slicer, panslicer and wobble toss their probability:
      # coins with (and winwood_lead sets its lfo's phase from), named as a sample is: Scheduler#audio_buffer numbers
      # it, and the sound waits for it to load
      args_h[:rand_buf] = Rand::FILES[:white] if info[:rand_buf]
      recorded = {}
      keys = args_h.keys
      vals = args_h.values
      i = 0
      n = keys.size
      while i < n
        recorded[keys[i].to_s] = vals[i]
        i += 1
      end
      p = __p
      id = @sched.next_node_id
      @sched.record_event(p, { synth: scsynth, args: recorded, now: now }, id, frame)
      node = SynthNode.new(scsynth, args_h, info, id, { t: p.time.round(6), thread: p.id, sa: p.sched_ahead })   # sa: its thread's, for a trace's frame (Scheduler#trace_ref)
      if frame
        node.frame = frame
      else
        node.ends_at = p.start + p.time + p.sched_ahead + __node_lifetime(args_h, info, sample)   # on the session's clock
      end
      @sched.track(p, node)
      __set_local(:last_node, node) if track
      node
    end

    def __should_trigger?(args_h)
      return true unless args_h.key?(:on)
      truthy?(args_h.delete(:on))
    end

    # the opts a call takes over its synth's own: those play/synth, with_fx and sample handle themselves
    SYNTH_OWN_OPTS = [:note, :notes, :on, :slide, :pitch, :duration].freeze
    FX_OWN_OPTS = [:reps, :kill_delay, :on, :slide].freeze
    SAMPLE_OWN_OPTS = [:on, :slide, :pitch, :duration, :rate, :beat_stretch, :pitch_stretch, :rpitch, :onset, :slice,
                       :num_slices, :path, :start, :finish, :norm, :lpf_min, :hpf_max, :window_size, :pitch_dis, :time_dis].freeze

    # every opt any synth, FX or sample takes
    def self.all_opts
      @all_opts ||= begin
        h = {}
        [SonicPi::Data::SYNTHS, SonicPi::Data::FX].each { |t| t.each_value { |i| i[:defaults].each_key { |k| h[k] = true }; (i[:aliases] || {}).each_key { |k| h[k] = true } } }
        (SYNTH_OWN_OPTS + FX_OWN_OPTS + SAMPLE_OWN_OPTS).each { |k| h[k] = true }
        h
      end
    end

    # With the app's "Warn about unknown opts" on (its Preferences, apart from Safe mode: native says nothing of an opt
    # a synth does not have): an opt that no synth, FX or sample takes is most likely a misspelling (cutof:), which
    # would otherwise do nothing, silently. It is still ignored, as Sonic Pi ignores it (the tutorial says so), and the
    # code plays on, but it is said: a warning record the app shows with its did-you-mean, once for each opt on each
    # line of a run. One some other synth takes (cutoff: to :beep) is let by without a word: code passes such opts to
    # whichever synth is playing.
    def __check_opts!(kind, name, info, args_h, own)
      return unless __local(:warn_unknown_opts) && info && !info[:external]
      args_h.each_key do |k|
        next if own.include?(k) || info[:defaults].key?(k) || (info[:aliases] || {}).key?(k) || Language.all_opts.key?(k)
        p = __p
        seen = (@warned_opts ||= {})
        key = "#{p.file}:#{@sched.line_of(p)}:#{k}"
        next if seen[key]
        seen[key] = true
        seen.delete(seen.keys.first) while seen.size > 500
        message = "Unknown opt #{k}: for #{kind} #{name.inspect}"
        __log("#{message} - ignored")
        @sched.rt_record(p, { kind: "warning", class: "UnknownOpt", message: message })
      end
    end

    # Safe mode's checks. The rules are native's own (runtime/data/synths.rb, from its SynthInfo) and so is the
    # judgement: validation.rb is native's file, copied here by scripts/gen-synth-data.rb, and native calls the same
    # one through its lambdas. Nothing here interprets a rule; the words come from the rule too.
    def __validate!(info, args_h, name = nil)
      rules = info[:rules]
      return unless rules
      args_h.each do |arg, v|
        (rules[arg] || []).each do |rule|
          next if SonicPi::Validation.ok?(rule, v, args_h)
          # the opt as the program wrote it, where it was renamed on the way in (cutoff: is lpf: on the sample
          # players): the message is native's, which names the opt the synth has, and the fault carries both so the
          # error card can point at the word that is actually in the code
          wrote = nil
          (info[:aliases] || {}).each { |from, to| wrote = from if to == arg }
          raise SonicPi::Validation.error(arg, rule, v, { as: wrote, synth: name })
        end
      end
    end

    def __normalise_and_resolve(args_h, info, combine_tls)
      args_h = args_h.dup
      __drop_nil_opts!(args_h)
      defaults = info ? info[:defaults] : {}
      __fill_opts!(args_h, __local(:synth_defaults)) if combine_tls
      __alias_opts!(args_h, info) if info
      __resolve_midi_args!(args_h, info) if info
      __normalise_args!(args_h, defaults)
      __calculate_sustain!(args_h, defaults)
      __scale_time_args!(args_h, info) if info && __local(:arg_bpm_scaling)
      args_h
    end

    # an opt that is a pitch (cutoff:, lpf:, centre: …, the synth's own list) takes a note name as play does:
    # cutoff: :e5 is 76, as native's resolve_midi_args! has it (synths, fx and control; a sample's are not)
    # __normalise_and_resolve and __normalise_sample_args run for every sound, with the helpers below. They walk
    # hashes and arrays with `while` and an index: mruby's each, map and delete_if are written in Ruby and call a
    # block for every element (map calls two).

    # Deletes the opts whose value is nil.
    def __drop_nil_opts!(args_h)
      keys = args_h.keys
      i = 0
      n = keys.size
      while i < n
        k = keys[i]
        i += 1
        args_h.delete(k) if args_h[k].nil?
      end
    end

    # Copies into args_h each opt of `from` that args_h does not have and whose value is not nil. `from` is a
    # thread's synth_defaults or sample_defaults, or nil.
    def __fill_opts!(args_h, from)
      return unless from
      keys = from.keys
      vals = from.values
      i = 0
      n = keys.size
      while i < n
        k = keys[i]
        v = vals[i]
        i += 1
        args_h[k] = v unless args_h.key?(k) || v.nil?
      end
    end

    def __resolve_midi_args!(args_h, info)
      midi = info[:midi_args]
      if midi
        i = 0
        n = midi.size
        while i < n
          a = midi[i]
          i += 1
          args_h[a] = note(args_h[a]) if args_h.key?(a)
        end
      end
      args_h
    end

    def __normalise_args!(args_h, defaults)
      keys = args_h.keys
      i = 0
      n = keys.size
      while i < n
        k = keys[i]
        i += 1
        v = args_h[k]
        v = v.call if v.is_a?(Proc)
        case v
        when Numeric then next
        when Symbol then args_h[k] = (args_h[v] || defaults[v]).to_f
        when TrueClass then args_h[k] = 1.0
        when FalseClass then args_h[k] = 0.0
        when NilClass then args_h[k] = nil
        else
          begin
            args_h[k] = v.to_f
          rescue
            raise "Unable to normalise argument with key #{k.inspect} and value #{v.inspect}"
          end
        end
      end
    end

    def __calculate_sustain!(args, defaults)
      if args.key?(:duration) && !args.key?(:sustain)
        attack = args.fetch(:attack, defaults.fetch(:attack, 0))
        decay = args.fetch(:decay, defaults.fetch(:decay, 0))
        release = args.fetch(:release, defaults.fetch(:release, 0))
        sustain = args[:duration] - (attack + decay + release)
        args[:sustain] = [0, sustain].max
        args.delete(:duration)
      end
    end

    # Times are beats: at any tempo but 60 they reach the server in seconds,
    # and a default that changes under the tempo is sent too.
    def __scale_time_args!(args_h, info)
      defaults = info[:defaults]
      mul = __p.sleep_mul
      new_args = {}
      scaled_args = info[:bpm_scale_args]
      i = 0
      n = scaled_args.size
      while i < n
        arg = scaled_args[i]
        i += 1
        val = args_h.key?(arg) ? args_h[arg] : defaults[arg]
        val = (args_h[val] || defaults[val]) if val.is_a?(Symbol)
        scaled = val * mul
        if args_h.key?(arg)
          new_args[arg] = scaled
        else
          new_args[arg] = scaled unless defaults[arg] == scaled
        end
      end
      keys = new_args.keys
      vals = new_args.values
      i = 0
      n = keys.size
      while i < n
        args_h[keys[i]] = vals[i]
        i += 1
      end
    end

    def __add_slide_times!(args_h, info)
      slide = args_h[:slide]
      return unless slide
      info[:slide_args].each { |k| args_h[k] = slide unless args_h.key?(k) }
    end


    # ── Samples ───────────────────────────────────────────────────────────

    SIMPLE_SAMPLER_ARGS = [:amp, :amp_slide, :amp_slide_shape, :amp_slide_curve, :pan, :pan_slide, :pan_slide_shape, :pan_slide_curve,
                           :cutoff, :cutoff_slide, :cutoff_slide_shape, :cutoff_slide_curve, :lpf, :lpf_slide, :lpf_slide_shape, :lpf_slide_curve,
                           :hpf, :hpf_slide, :hpf_slide_shape, :hpf_slide_curve, :rate, :slide, :beat_stretch, :rpitch, :attack, :decay,
                           :sustain, :release, :attack_level, :decay_level, :sustain_level, :env_curve]

    def pitch_to_ratio(m) = 2.0 ** (m.to_f / 12.0)
    def ratio_to_pitch(r) = 12.0 * Math.log2(r.abs.to_f)

    def __sample_split(args)
      idx = args.index { |el| el.is_a?(Hash) }
      if idx
        filts = args[0, idx]
        opts = args[idx..]
      else
        filts = args
        opts = {}
      end
      filts = filts.map { |f| f.is_a?(Samples::Info) ? f.path : f }.compact
      [filts, opts]
    end

    def sample_find_candidates(*args) = Samples.find_candidates(args)
    def resolve_sample_paths(filts) = Samples.find_candidates(filts)
    def resolve_sample_path(filts) = resolve_sample_paths(filts)[0]

    def sample_paths(*args)
      filts, _ = __sample_split(args)
      SonicPi::Ring.new(resolve_sample_paths(filts))
    end

    def __load_sample_at_path(path)
      raise "Unknown sample description: #{path.inspect}\n expected a string containing a path." unless path.is_a?(String)
      raise "Attempted to load sample with an empty string as path" if path.empty?
      path = Samples.expand(path)
      info = Samples.info(path) or raise "Could not find sample: #{path}"
      unless Samples.loaded?(path)
        Samples.mark_loaded(path)
        @sched.record_load(__p, __buffer_file(path))
      end
      info
    end

    def sample_loaded?(*args)
      filts, _ = __sample_split(args)
      path = resolve_sample_path(filts)
      Samples.loaded?(Samples.expand(path))
    end

    def load_sample(*args)
      filts, _ = __sample_split(args)
      __load_sample_at_path(sample_find_candidates(filts)[0])
    end

    # load_samples takes names, and lists and rings of names (load_samples sample_names(:ambi)), each loaded on
    # its own, as Sonic Pi does (lang/sound.rb load_samples); a lone filter set loads every match.
    def load_samples(*args)
      if args.any? { |a| a.is_a?(Array) || a.is_a?(SonicPi::Ring) }
        args.each { |a| a.is_a?(Array) || a.is_a?(SonicPi::Ring) ? load_samples(*a.to_a) : load_sample(a) }
        return nil
      end
      filts, _ = __sample_split(args)
      sample_find_candidates(filts).map { |p| __load_sample_at_path(p) }
    end

    def sample_buffer(*args)
      filts, _ = __sample_split(args)
      __load_sample_at_path(resolve_sample_path(filts))
    end
    alias_method :sample_info, :sample_buffer

    def sample_duration(*args)
      filts, args_a = __sample_split(args)
      path = resolve_sample_path(filts)
      raise ArgumentError, "Error calling sample_duration: filters matched no samples" if path.nil?
      dur = __load_sample_at_path(path).duration
      args_h = merge_synth_arg_maps_array(args_a)
      __normalise_sample_args(path, args_h, nil, true)
      start = [1, [0, args_h[:start] || 0].max].min
      finish = [1, [0, args_h[:finish] || 1].max].min
      rate = args_h[:rate] || 1
      len = finish > start ? finish - start : start - finish
      real_dur = dur * 1.0 / rate.abs * len
      if args_h.key?(:sustain) && args_h[:sustain] != -1
        attack = [0, args_h[:attack].to_f].max
        decay = [0, args_h[:decay].to_f].max
        sustain = [0, args_h[:sustain].to_f].max
        release = [0, args_h[:release].to_f].max
        real_dur = [attack + decay + sustain + release, real_dur].min
      end
      __local(:arg_bpm_scaling) ? real_dur.to_f / __p.sleep_mul : real_dur
    end

    def sample_names(group)
      g = SonicPi::Data::SAMPLE_GROUPS[group.to_sym] or raise "Unknown sample group #{group.inspect}"
      SonicPi::Ring.new(g[:samples].sort)
    end

    def all_sample_names = SonicPi::Ring.new(SonicPi::Data::SAMPLE_GROUPS.values.map { |g| g[:samples] }.flatten.sort)
    def sample_groups = SonicPi::Ring.new(SonicPi::Data::SAMPLE_GROUPS.keys.sort)

    def use_sample_defaults(*args, &block)
      raise "use_sample_defaults does not work with a block. Perhaps you meant with_sample_defaults" if block
      __set_local(:sample_defaults, resolve_synth_opts_hash_or_array(args).dup)
    end

    def use_merged_sample_defaults(*args, &block)
      raise "use_merged_sample_defaults does not work with a block. Perhaps you meant with_merged_sample_defaults" if block
      __set_local(:sample_defaults, (__local(:sample_defaults) || {}).merge(resolve_synth_opts_hash_or_array(args)))
    end

    def with_sample_defaults(*args, &block)
      raise "with_sample_defaults must be called with a do/end block" unless block
      __with_local(:sample_defaults, resolve_synth_opts_hash_or_array(args).dup) { block.call }
    end

    def with_merged_sample_defaults(*args, &block)
      raise "with_merged_sample_defaults must be called with a do/end block" unless block
      __with_local(:sample_defaults, (__local(:sample_defaults) || {}).merge(resolve_synth_opts_hash_or_array(args))) { block.call }
    end

    def current_sample_defaults = __local(:sample_defaults)

    def use_sample_bpm(sample_name, *args)
      args_h = resolve_synth_opts_hash_or_array(args)
      num_beats = args_h[:num_beats] || 1
      sd = __with_local(:arg_bpm_scaling, false) { sample_duration(sample_name, *args) }
      use_bpm(num_beats * (60.0 / sd))
    end

    def with_sample_bpm(sample_name, *args, &block)
      raise "with_sample_bpm must be called with a do/end block" unless block
      args_h = resolve_synth_opts_hash_or_array(args)
      num_beats = args_h[:num_beats] || 1
      sd = sample_buffer(sample_name).duration
      with_bpm(num_beats * (60.0 / sd), &block)
    end

    def __filts_for_log(filts)
      SonicPi.log_inspect(filts.map { |f| f.is_a?(String) && Samples.builtin_dir && f.start_with?(Samples.builtin_dir) ? "<samples>" + f[Samples.builtin_dir.size..] : f })
    end

    def sample(*args, &blk)
      filts, args_a = __sample_split(args)
      args_h = merge_synth_arg_maps_array(args_a)
      args_h = (__local(:sample_defaults) || {}).merge(args_h)
      if filts.size == 0
        if args_h.key?(:path)
          path = resolve_sample_path([args_h.delete(:path)])
        else
          __log("sample #{__filts_for_log(filts)}\n           - no match found, skipping.")
          return BlankNode.new(args_h)
        end
      else
        path = resolve_sample_path(filts)
      end
      if path.nil?
        # with the arg checks on (the app's runs, as native's GUI turns them on), a sample named that there is none of
        # is an error, not a skip: a misspelt name is the likelier story than a search meant to find nothing
        raise "Unknown sample #{filts[0].inspect}" if __local(:check_synth_args) && filts.size == 1 && filts[0].is_a?(Symbol)
        __log("sample #{__filts_for_log(filts)}\n           - no match found, skipping.")
        return BlankNode.new(args_h)
      end
      __check_opts!("sample", filts[0].is_a?(Symbol) ? filts[0] : :sample, SonicPi::Data::SYNTHS[:stereo_player], args_h, SAMPLE_OWN_OPTS)
      if Samples.loaded?(Samples.expand(path))
        res_node = __trigger_sampler(path, args_h)
      else
        # Sonic Pi loads a new sample in a thread of its own and plays it
        # from there; the thread's path is part of what programs can see.
        res_node = nil
        @sched.aside { res_node = __trigger_sampler(path, args_h) }
      end
      __thread(internal: true) { blk.call(res_node) } if blk
      res_node
    end

    def __complex_sampler_args?(args_h)
      return false if args_h.empty?
      !(args_h.keys - SIMPLE_SAMPLER_ARGS).empty?
    end

    def __trigger_sampler(path, args_h)
      args_h = args_h.dup
      info = __load_sample_at_path(path)
      sn = if __complex_sampler_args?(args_h)
             info.num_chans == 1 ? :mono_player : :stereo_player
           else
             info.num_chans == 1 ? :basic_mono_player : :basic_stereo_player
           end
      synth_info = SonicPi::Data::SYNTHS[sn]
      args_h = __normalise_sample_args(path, args_h, synth_info)
      return BlankNode.new(args_h) if __out_of_time? { args_h.empty? ? "sample #{Samples.basename(path).inspect}" : "sample #{Samples.basename(path).inspect}, #{arg_h_pp(args_h)}" }
      dir = Samples.dirname(path)
      dir = "<samples>" if dir == Samples.builtin_dir     # the trace never carries a machine path
      if args_h.empty?
        __log("sample #{dir.inspect},\n           #{Samples.basename(path).inspect}") unless __local(:synth_silent)
      else
        __log("sample #{dir.inspect},\n           #{Samples.basename(path).inspect}, #{arg_h_pp(args_h)}") unless __local(:synth_silent)
      end
      __add_slide_times!(args_h, synth_info)
      args_h[:buf] = __buffer_file(path)
      node = __trigger_synth(sn, args_h, synth_info, false, true, nil, info)
      @sched.flash_here(__p, "sound") unless node.is_a?(BlankNode)
      node
    end

    def __normalise_sample_args(path, args_h, info, combine_tls = false)
      __drop_nil_opts!(args_h)
      defaults = info ? info[:defaults] : {}
      __fill_opts!(args_h, __local(:sample_defaults))
      if (stretch = args_h[:beat_stretch])
        raise "beat_stretch: opt needs to be a positive number. Got: #{stretch.inspect}" unless stretch.is_a?(Numeric) && stretch > 0
        rate = args_h[:rate] || 1
        dur = sample_buffer(path).duration
        args_h[:rate] = (1.0 / stretch.to_f) * rate * (current_bpm / (60.0 / dur))
      end
      if (pstretch = args_h[:pitch_stretch])
        raise "pitch_stretch: opt needs to be a positive number. Got: #{pstretch.inspect}" unless pstretch.is_a?(Numeric) && pstretch > 0
        rate = args_h[:rate] || 1
        dur = sample_buffer(path).duration
        new_rate = (1.0 / pstretch.to_f) * (current_bpm / (60.0 / dur))
        args_h[:rate] = new_rate * rate
        args_h[:pitch] = args_h[:pitch].to_f - ratio_to_pitch(new_rate)
      end
      if (rpitch = args_h[:rpitch])
        args_h[:rate] = pitch_to_ratio(rpitch.to_f) * (args_h[:rate] || 1)
      end
      orig_start = args_h[:start] || 0
      orig_finish = args_h[:finish] || 1
      onset_idx = args_h[:onset]
      onset_start = onset_finish = nil
      if onset_idx
        onsets = sample_buffer(path).onset_slices
        if onset_idx.is_a?(Numeric)
          onset = onsets[onset_idx.round]
        elsif onset_idx.is_a?(Proc)
          onset = onset_idx.call(onsets)
          onset = onset[0] if is_list_like?(onset)
          raise "Result of onset: proc should be a Map such as {:start => 0, :finish => 0.125}. Got: #{onset.inspect}" unless onset.respond_to?(:key?) && onset[:start].is_a?(Numeric) && onset[:finish].is_a?(Numeric)
        else
          raise "Unknown sample onset: value. Expected a number or a proc. Got #{onset_idx.inspect}"
        end
        onset_dur = onset[:finish] - onset[:start]
        onset_start = onset[:start]
        onset_finish = onset[:finish]
        args_h[:start] = onset_start + (orig_start * onset_dur)
        args_h[:finish] = [onset_start + (orig_finish * onset_dur), 1].min
        args_h[:onset] = onset[:index] if onset[:index]
      end
      if (slice_idx = args_h[:slice])
        num_slices = args_h.fetch(:num_slices, 16).round
        raise "Sample opt num_slices: needs to be greater than 0. Got: #{num_slices}" unless num_slices.is_a?(Numeric) && num_slices > 0
        slices = onset_idx ? sample_buffer(path).slices(num_slices, onset_start, onset_finish) : sample_buffer(path).slices(num_slices)
        if slice_idx.is_a?(Numeric)
          slice = slices[slice_idx.round]
        elsif slice_idx.is_a?(Proc)
          slice = slice_idx.call(slices)
          slice = slice[0] if is_list_like?(slice)
          raise "Result of slice: proc should be a Map such as {:start => 0, :finish => 0.125}. Got: #{slice.inspect}" unless slice.respond_to?(:key?) && slice[:start].is_a?(Numeric) && slice[:finish].is_a?(Numeric)
        else
          raise "Unknown sample slice: value. Expected a number or a proc. Got #{slice_idx.inspect}"
        end
        slice_dur = slice[:finish] - slice[:start]
        args_h[:start] = slice[:start] + (orig_start * slice_dur)
        args_h[:finish] = [slice[:start] + (orig_finish * slice_dur), 1].min
        args_h[:slice] = slice[:index] if slice[:index]
      end
      __alias_opts!(args_h, info) if info
      __normalise_args!(args_h, defaults)
      __calculate_sustain!(args_h, defaults)
      __scale_time_args!(args_h, info) if info && __local(:arg_bpm_scaling)
      args_h
    end

    # A synth's opt aliases (cutoff: for lpf: on the sample players), as
    # its munge_opts applies them.
    def __alias_opts!(args_h, info)
      aliases = info[:aliases] or return
      keys = aliases.keys
      vals = aliases.values
      i = 0
      n = keys.size
      while i < n
        from = keys[i]
        to = vals[i]
        i += 1
        if args_h.key?(from) && !args_h.key?(to)
          args_h[to] = args_h[from]
          args_h.delete(from)
        end
      end
    end

    # ── Not in the web build ──────────────────────────────────────────────

    # There is no OSC on the web: these say so, rather than failing as
    # undefined methods.
    def __no_osc(name) = raise("#{name} is never on the web: a browser cannot send or receive OSC (it travels over UDP)")
    def osc(*_args) = __no_osc(:osc)

    # native's tracks (v6.0) host audio plugins, which only the desktop app can run: each says so, and the two that
    # only ask answer truly (there are no tracks here, and no current one)
    NO_TRACKS = "tracks host audio plugins (Surge and the like), which only the desktop app can run"
    def __no_tracks(name) = raise("#{name} is never on the web: #{NO_TRACKS}")
    def tracks = SonicPi::Ring.new([])
    def current_track = nil
    %i[live_track use_track with_track with_send track_midi track_midi_note_on track_midi_note_off track_midi_cc
       track_midi_pitch_bend track_midi_all_notes_off track_control].each do |fn|
      define_method(fn) { |*_args, &_block| __no_tracks(fn) }
    end
    def osc_send(*_args) = __no_osc(:osc_send)
    def use_osc(*_args) = __no_osc(:use_osc)
    def with_osc(*_args, &_block) = __no_osc(:with_osc)
    def use_osc_logging(*_args) = __no_osc(:use_osc_logging)
    def with_osc_logging(*_args, &_block) = __no_osc(:with_osc_logging)

    # ── Debug, real time, pitch conversions ───────────────────────────────

    # use_debug false silences the synth and sample echoes, as in Sonic Pi.
    def use_debug(v, &block)
      raise "use_debug does not work with a do/end block. Perhaps you meant with_debug" if block
      __set_local(:synth_silent, !v)
    end

    def with_debug(v, &block)
      raise "with_debug requires a do/end block. Perhaps you meant use_debug" unless block
      __with_local(:synth_silent, !v) { block.call }
    end

    # This thread schedules with no ahead time.
    #
    # Both of native's thread locals, as native sets them (core.rb use_real_time): the ahead time, and the flag
    # saying this thread asked for none. The flag is not the same fact twice — a sound from such a thread leaves
    # at the moment it was asked for, so it is always a shade past its time by the time it goes, and native
    # exempts exactly these from every lateness check it makes (sound.rb, "unless real_time_mode"). Without the
    # flag nothing downstream can tell a sound that was never given any lead from one that lost it.
    def use_real_time
      @sched.set_ahead(__p, 0.0)
      __set_local(:real_time, true)
      nil
    end

    def hz_to_midi(freq) = (12 * (Math.log(freq * 0.0022727272727) / Math.log(2))) + 69

    def midi_to_hz(n)
      midi_num = note(n)
      raise "Invalid argument to midi_to_hz. Expected a note or a number, got: #{n.inspect}" unless midi_num.is_a?(Numeric)
      440.0 * (2 ** ((midi_num - 69) / 12.0))
    end

    # ── Helpers from Sonic Pi's util ──────────────────────────────────────

    def is_list_like?(o) = o.is_a?(Array) || o.is_a?(SonicPi::Ring)

    def resolve_synth_opts_hash_or_array(opts)
      case opts
      when Hash then opts
      when Array, SonicPi::Ring then merge_synth_arg_maps_array(opts)
      when NilClass then {}
      else raise "Invalid options. Options should either be an even list of key value pairs, a single Hash or nil. Got #{opts.inspect}"
      end
    end

    def merge_synth_arg_maps_array(opts_a)
      return opts_a if opts_a.is_a?(Hash)
      opts_a = opts_a.to_a
      res = {}
      idx = 0
      size = opts_a.size
      while idx < size && opts_a[idx].is_a?(Hash)
        res = res.merge(opts_a[idx])
        idx += 1
      end
      return res if idx == size
      left = opts_a[idx..]
      raise "There must be an even number of trailing synth args" unless left.size.even?
      h = {}
      (0...left.size).step(2) { |i| h[left[i]] = left[i + 1] }
      res.merge(h)
    end

    def split_params_and_merge_opts_array(opts_a)
      return [[], opts_a] if opts_a.is_a?(Hash)
      opts_a = opts_a.to_a
      params = []
      idx = 0
      while idx < opts_a.size && !opts_a[idx].is_a?(Hash)
        params << opts_a[idx]
        idx += 1
      end
      return [params, {}] if idx == opts_a.size
      [params, merge_synth_arg_maps_array(opts_a[idx..])]
    end

    def truthy?(val)
      case val
      when Numeric then val != 0
      when NilClass, FalseClass then false
      when Proc then truthy?(val.call)
      else true
      end
    end

    def arg_h_pp(arg_h)
      s = "{"
      keys = arg_h.keys
      vals = arg_h.values
      i = 0
      n = keys.size
      while i < n
        k = keys[i]
        v = vals[i]
        i += 1
        next unless v
        rounded = v.is_a?(Float) ? SonicPi::FloatFormat.to_s(v.round(4)) : SonicPi.log_inspect(v)
        s += "#{k}: #{rounded}, "
      end
      s = s[0, s.size - 2] if s.end_with?(", ")
      s + "}"
    end
  end
end
