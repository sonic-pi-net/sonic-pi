# SPDX-License-Identifier: AGPL-3.0-or-later
# Sonic Pi's threads without threads: every thread is a fiber with its own
# logical clock, and one scheduler runs whichever is due next. Nothing waits
# on a wall clock; a sleep is a jump in logical time, so a whole program runs
# in an instant and its trace is the same every time.
#
# What is kept faithful to Sonic Pi:
#   * a thread's identity is its spawn path (the run is [0], the program's
#     body [0, 0], its children [0, 0, n] in spawn order);
#   * a spawned thread runs at once, until it first sleeps, syncs or ends,
#     and only then does the parent carry on (CRuby's threads do this, and
#     programs can see it);
#   * threads due at the same instant run in the order they became due;
#   * cues and syncs order by (time, priority, thread path, delta), so a
#     sync sees a cue at its own instant only when the cue sorts after it.
module SonicPi
  class << self
    attr_accessor :current_process
    # Link's timeline, the session's: beat 0 sounds a schedule-ahead after the
    # first run's start (link_origin), until the tempo changes; then it runs
    # on from link_anchor, [the session's time the tempo last changed (as it
    # sounds), the beat then]. That schedule-ahead is the session's when the
    # first run started (link_ahead), which is when that run's first sound
    # went out: the default on the web and in a trace, and a host's own where
    # it sets one before the first run (a plugin's).
    attr_accessor :link_origin, :link_anchor
    attr_writer :link_ahead
    def link_ahead = @link_ahead || DEFAULT_SCHED_AHEAD
    # The session's schedule-ahead (set_sched_ahead_time!): every thread's, but one that has set its own
    # (use_sched_ahead_time, with_sched_ahead_time, use_real_time). A plain global: set, it holds from then on, for
    # the threads already running as for the runs to come.
    attr_writer :sched_ahead
    def sched_ahead = @sched_ahead || DEFAULT_SCHED_AHEAD
    # Whether the session plays, where a host says (a plugin's DAW): true or false, and nil where nothing says. And
    # the moment it last began to, on the session's clock as it sounds; nil when it is stopped, and when the word
    # that it plays came too late to say when (Scheduler#set_link_playing).
    attr_accessor :link_playing, :link_playing_since
  end

  # One Sonic Pi thread.
  class Process
    attr_accessor :path, :name, :fiber, :time, :beat, :bpm, :density, :locals, :rand,
                  :spawned, :delta, :priority, :slept, :synced, :in_time_warp, :counters,
                  :last_sync, :wake_time, :seq, :done, :own_sched_ahead, :start, :file,
                  :state_cache, :wait_line, :time_warp_start,
                  :uid, :parent_uid, :state, :ended_at, :active_at, :events, :redefs, :errored,
                  :parent, :members, :fx, :nodes, :body_end, :subtree_at,
                  :reset_to,
                  :spawn_line,  # the line it was started from: its own when its fiber holds no frame of the program's (a sample's loading thread)
                  :group,       # the group its run belongs to (a card's, a buffer's): a thread is born into its parent's, and a live loop follows the run that redefines it
                  :out,         # the host's stereo output its sound leaves by, named by its left channel (1 the main pair, 3 the next): a live loop's out:, and a thread is born into its parent's
                  :out_root,    # the thread whose out: that is (a live loop's), or nil: its sound leaves from there, past any with_fx around it (Scheduler#sink_of)
                  :out_moved,   # its out: changed as it was redefined, and its fx has not been handed over yet (Scheduler#loop_out)
                  :code_job     # the run whose code it runs, as its file is that code's: its own run's, or in a live loop the run that last defined it (Language#live_loop); what it records names that run, with that code's line
    # Where the thread is on the wall clock, on the session's clock (its job's
    # start plus logical time, so threads of different runs compare; a trace's
    # one job starts at 0). Sonic Pi's sleep
    # wakes 0.2s before the time it sleeps to, and does not sleep at all when
    # that would be under 0.2s from now (Lang::Core#sleep); a sync wakes when
    # the cue is made. Only with_fx sees it: an fx is freed on the wall clock.
    attr_accessor :wall

    def initialize(path, name, parent)
      @path = path
      @name = name
      @parent = parent
      @wall = parent ? parent.wall : 0.0
      @fx = parent && parent.fx     # the with_fx the thread is in (an FxFrame)
      @members = []                 # the threads it started: a node's members, as a block's are
      @nodes = []                   # the sounds it made: a thread is done once they end
      if parent
        @time = parent.time
        @beat = parent.beat
        @bpm = parent.bpm
        @density = parent.density
        @locals = parent.locals.dup     # settings are values, never shared structure
        @priority = parent.priority
        @own_sched_ahead = parent.own_sched_ahead   # a use_sched_ahead_time is inherited; the session's is read live
        @start = parent.start
        @file = parent.file
      else
        @time = 0.0
        @beat = 0.0
        @bpm = :link
        @density = 1.0
        @locals = {}
        @priority = 0
        @start = 0.0        # the job's start on the host clock (RT); a trace starts at 0
        @file = "run"
      end
      @group = parent ? parent.group : 0
      @code_job = parent ? parent.code_job : path[0]
      @out = parent ? parent.out : 1
      @out_root = parent && parent.out_root
      @spawned = 0
      @delta = 0
      @slept = false
      @synced = false
      @in_time_warp = false
      @counters = {}
      @done = false
      @state_cache = []     # what this thread set since it last slept: a get sees it at once
      @state = :running
      @events = 0
      @redefs = 0
    end

    def id = (@id ||= @path.join("."))      # a thread's path never changes
    # its own schedule-ahead when it has set one (nil when it has not), else the session's
    def sched_ahead = @own_sched_ahead || SonicPi.sched_ahead
    def sched_ahead=(t)
      @own_sched_ahead = t
    end
    def bpm_value = (@bpm == :link ? SonicPi.link_bpm : @bpm) * @density
    def sleep_mul = 60.0 / bpm_value

    # Logical time and beat after a sleep of beat_delta beats. On the Link
    # timeline (the default, a steady 60 bpm in the oracle) time is the
    # beat's clock time less the sched-ahead, measured from a start whose
    # own first sound went out the session's sched-ahead of then after it
    # (SonicPi.link_ahead); on a numeric tempo it moves by beats times the
    # beat length.
    def advance!(beat_delta)
      new_beat = @beat + (beat_delta / @density)
      if @bpm == :link
        @time = link_time_at_beat(new_beat)
      else
        @time = @time + beat_delta * sleep_mul
      end
      @beat = new_beat.to_f
    end

    # This job's logical time for a beat on Link's timeline, and the beat for a
    # time. The timeline is the session's (SonicPi.link_origin, link_anchor),
    # so every run keeps to one beat grid, as Link's does. The first run of a
    # session, and a trace's one run, keep the plain arithmetic.
    def link_time_at_beat(beat)
      link = SonicPi.link_bpm
      anchor = SonicPi.link_anchor
      origin = SonicPi.link_origin || @start
      if anchor
        (anchor[0] - @start + (beat - anchor[1]) * 60.0 / link - sched_ahead).to_f
      elsif @start == origin
        ((link == 60.0 ? beat : beat * 60.0 / link) - sched_ahead + SonicPi.link_ahead).to_f
      else
        (origin - @start + beat * 60.0 / link - sched_ahead + SonicPi.link_ahead).to_f
      end
    end

    def link_beat_at_time(time)
      link = SonicPi.link_bpm
      anchor = SonicPi.link_anchor
      heard = @start + time + sched_ahead
      return anchor[1] + (heard - anchor[0]) * link / 60.0 if anchor
      (heard - (SonicPi.link_origin || @start) - SonicPi.link_ahead) * link / 60.0
    end

    # On the plain arithmetic: the session's first run, before any tempo change.
    def link_plain? = SonicPi.link_anchor.nil? && @start == (SonicPi.link_origin || @start)

    # Ordered on the session's clock: a job's logical time from its start, so a
    # cue from one run and a sync in another compare as Sonic Pi's wall-clock
    # spider times do. A trace's one job starts at 0, so nothing changes there.
    def key(priority = @priority) = [@start + @time, priority, @path, @delta]
  end

  # A cue that happened, or the point a sync waits from.
  class CueEvent
    attr_reader :time, :priority, :path, :delta, :beat, :bpm, :address
    attr_accessor :wall     # the cuer's wall clock when it cued (see Process#wall)
    # the value as bytes (time_state.rb), and as frozen values once asked for: nothing can change what was stored
    def val = (@val_decoded ||= [TimeState.decode(@bytes)])[0]

    def initialize(time, priority, path, delta, beat, bpm, address, val)
      @time = time
      @priority = priority
      @path = path
      @delta = delta
      @beat = beat
      @bpm = bpm
      @address = address
      @bytes = TimeState.encode(val)
    end

    def key = [@time, @priority, @path, @delta]

    def self.compare(a, b)
      return a[0] <=> b[0] unless a[0] == b[0]
      return a[1] <=> b[1] unless a[1] == b[1]
      c = compare_paths(a[2], b[2])
      return c unless c == 0
      a[3] <=> b[3]
    end

    def self.compare_paths(a, b)
      a.each_with_index do |el, idx|
        return 1 if idx >= b.size
        return -1 if el < b[idx]
        return 1 if el > b[idx]
      end
      b.size > a.size ? -1 : 0
    end
  end

  # One with_fx block. Sonic Pi frees its fx (with_fx's GC thread) once the
  # block has ended, every thread the block's own thread started in it has
  # ended along with all of theirs (a thread is done only when its own sounds
  # have ended), and every sound the block's own thread made in it has ended
  # (a nested fx ends when it is freed); then it waits kill_delay. All of
  # that is on the wall clock (Process#wall), and the free reaches the engine
  # the default schedule-ahead later, which is when the fx node ends.
  class FxFrame
    # A with_fx block is a node of the tree like a thread is: what it started are its members, what it played
    # its nodes, and the end of its own code its body_end, so the one subtree walk (Scheduler#subtree_end)
    # decides when it is over, as it does for a thread and a group.
    attr_accessor :owner, :parent, :node, :ref, :kill_delay, :free_at,
                  :members, :nodes, :subtree_at, :bus, :group, :synths
    # when a live loop last moved out: the fx waited for it until then; and, live, the engine time before
    # which its group must not be freed (the handover of the loop's own fx out of it is still under way)
    attr_accessor :released_at, :free_not_before
    # a loop's own fx after a hand-over (move_loop): the node id the page first
    # knew it by, which its fx_free names
    attr_accessor :first_node
    # RT, for the threads view: its row, its line, when it opened (engine clock)
    attr_accessor :uid, :line, :opened_at
    # RT: scope is true for a live loop's scope fx (sonic-pi-fx_scope_out), which has no row in the table. hang is
    # the uid of the row this fx's row hangs from (Scheduler#hang_from), set in open_fx.
    attr_accessor :scope, :hang
    # RT: when a stop freed it (Scheduler#stop_where, stop_job), on the engine's clock: its end, where no free_at is
    attr_accessor :gone_at

    def initialize(owner, parent)
      @owner = owner
      @parent = parent
      @kill_delay = 1
      @members = []       # threads the block started (or live loops moved into it)
      @nodes = []         # sounds the block's own thread made
    end
    attr_accessor :block_end
    alias body_end block_end   # the walk's name for the end of the block's own code

    def node_end = @gone_at || (@free_at && @free_at + @owner.sched_ahead)   # heard a schedule-ahead after, its thread's
  end

  # What a sound needs from the engine, numbered here so the sound's OSC can
  # name it the moment it is made: each synthdef by index, each sample file
  # by buffer number. The numbers last as long as the engine does (a live
  # session booting again keeps them), and the host is told a name the first
  # time it is numbered, and loads it. A host that loads a sample before a
  # program asks for it numbers it with claim_buffer, and needs no telling.
  module EngineIds
    FIRST_BUFFER = 100
    @synthdefs = {}
    @buffers = {}
    @next_buffer = FIRST_BUFFER

    def self.synthdef(name)
      @synthdefs[name] || begin
        i = @synthdefs[name] = @synthdefs.size
        Native.host("/sonic-pi/synthdef", i, name)
        i
      end
    end

    def self.buffer(file)
      @buffers[file] || begin
        n = claim_buffer(file)
        Native.host("/sonic-pi/sample", n, file)
        n
      end
    end

    def self.claim_buffer(file) = (@buffers[file] ||= (@next_buffer += 1) - 1)
    def self.free_buffer(file) = @buffers.delete(file)
  end

  # RT: a run, as the engine has it (Scheduler#job_place). Its threads, each until it is over; and, once it has
  # sounded, its place in the engine: its group, holding the group its sounds go in (a with_fx block's groups inside
  # that) and then its basic_mixer, which takes its own bus down to the studio's mixer, as native's job mixer does.
  class Job
    attr_reader :id, :threads
    attr_accessor :group, :synths, :mixer, :bus
    attr_reader :outs           # its place on each output after the main pair it has sounded on: output → [mixer, bus]
    attr_accessor :ended        # the latest end of its threads that are over
    attr_accessor :hold_until   # not freed before this (engine clock): something is still leaving it
    attr_accessor :free_at      # when it goes, once every thread is over

    def initialize(id)
      @id = id
      @threads = []
      @outs = {}
      @ended = 0.0
    end
  end

  class Scheduler
    attr_reader :events, :errors, :output, :log, :current

    def initialize
      @queue = []          # processes due to run: [wake_time, seq, process]
      @seq = 0
      @history = CueHistory.new   # every cue, filed under its address (cue_history.rb)
      @waiters = []        # [process, key, addresses]
      @named = {}          # live named threads
      @scope_slots = {}    # live_loop name → scope number
      @events = []
      @errors = []
      @output = []
      @log = []
      @current = nil
      @cent_tuning = 0
      @time_warp = 0.0
      @volume = 1.0
      @drive = 1.0
      @outputs = 2         # the host's output channels (outputs=)
      @out_mixers = {}     # RT: the mixer of each output in use after the main pair: output → [node, bus]
      @mixer_opts = {}     # RT: what set_mixer_control! has set, for a mixer made later
      @node_id = 0
      @uid = 0
      @procs = {}           # RT: threads by uid. forget_ended deletes a thread LINGER seconds after it ends. Read by table_pass and stop_where
      @fx_open = []         # with_fx frames not yet freed
      @fx_pending = []      # of those, the ones whose block has ended
      @fx_frees = []        # RT: [engine time, frame] frees not sent yet
      @node_frees = []      # RT: [engine time, node id] sounds a group's stop fades, freed at the end of the fade
      @group_parent = {}    # group → the group it sits in (group_under): a stop reaches a group and every group under it
      @group_uid = {}       # group → its uid in the process table, where it is a row of its own (KIND_GROUP), the runs hanging from it
      @busses = []          # RT: [bus, free from] busses to use again
      @bus_used = {}        # RT: the busses handed out and not given back
      @next_bus = BUS_FIRST
      @jobs = {}            # RT: job id → Job, until it has gone from the engine
      @epoch = nil          # RT: the group every run since the last Stop is in (job_place)
      @fx_gone = []         # RT: fx freed a moment ago, still shown
      @sounds = []          # RT: [uid, thread, frame, node, line, start, KIND_SYNTH or KIND_SAMPLE, uid of its row's parent] per sound. forget_ended deletes a sound SOUND_LINGER seconds after it ends. Read by table_pass and stop_where
      @forget_at = 0.0      # RT: session time of the next forget_ended pass
      @table_next = nil     # RT: process_table's time for table_changes_at; a call that changes the table's rows clears it
      @engine_nodes = {}    # RT: node id → the node made with it, until the engine reports its end (node_event)
      @engine_reports = false   # RT: whether a report about a node has ever been passed in
      @reached = 0.0        # RT: the latest session time any thread has run at (cue_time)
    end

    # ── Running ───────────────────────────────────────────────────────────
    #
    # Two modes over one queue. NRT (run): resume the next due thread at
    # once; logical time is only a number, and a program that never ends is
    # traced up to max_time. RT (start_job + step): a thread is resumed when
    # the host's clock reaches its wake time less its schedule-ahead, and
    # step says when to come back. The scheduler never sleeps itself; the
    # host owns the one real wait.

    # A trace has a horizon: a program that never ends (a live_loop with no
    # stop) is traced up to max_time of logical time, and a thread that
    # spins without sleeping is cut off by the event cap. Both are recorded
    # as a runtime error so the trace says it was cut short.
    attr_accessor :max_time, :max_events, :lang, :cent_tuning, :volume, :drive
    # The global time warp, in seconds: every message to the engine, and every
    # record's time, that much later (earlier when negative), as Sonic Pi's
    # set_global_timewarp! shifts every sound, OSC and MIDI message.
    attr_accessor :time_warp
    # The Global Time Warp's range in seconds: the slider's, -250..999 ms (app/web/app/src/index.html, lk-warp-slider;
    # native's sonicpimetro.cpp). Adapter#time_warp= holds every warp to it. A warp far outside it had no use, and at
    # around -1e24 ms and beyond the lead (below) is so large that a thread's sleeps no longer move its time on in a
    # double, so a loop ran for ever.
    TIME_WARP_MIN = -0.25
    TIME_WARP_MAX = 0.999
    attr_reader :live
    # RT: whether a sound is over when the engine reports its end (sound_end). A host with an engine sets it.
    attr_accessor :follow_node_reports

    # How far ahead of the host's clock the threads run: a warp below 0, the whole of it. A sound goes to the engine
    # a schedule-ahead and the warp after its thread's time, so with a warp of -100 ms and a schedule-ahead of 25 a
    # thread run at its own time is 75 ms too late for its sound. Run this much sooner, its sound is in good time. A
    # run then starts, and a cue from outside arrives, this far on as well: the threads have run to there.
    def lead = @time_warp && @time_warp < 0 ? -@time_warp : 0.0

    # RT: every record leaves as it is made, as OSC for the page (sp_host.c's
    # GUI stream), and every sound as the OSC the engine plays (its audio
    # stream), each saying which line of the program it came from.
    def live=(on)
      @live = on && SonicPi.const_defined?(:Native) && SonicPi::Native.respond_to?(:gui)
      @line_lookup = @live && SonicPi::Native.respond_to?(:line)
    end
    # A spec's horizon (its `# horizon: N` line): a thread whose sleep takes
    # it past N seconds of logical time stops there, as the oracle's does.
    attr_accessor :stop_after

    # NRT: runs one job to its end (or the horizon). The run itself is
    # thread [0]; the program is its first child, spawned with seed 0, the
    # way Sonic Pi's spider does it.
    # runs: the program, and any the spec runs again after it, each [when, its text].
    def run(lang, tables, file, runs, &program)
      @lang = lang
      @tables = tables
      @cut_short = nil
      runs = runs.each_with_index.to_a
      until (@queue.empty? && runs.empty?) || @cut_short
        @queue.sort! { |a, b| (ta = a[2].start + a[0]) == (tb = b[2].start + b[0]) ? a[1] <=> b[1] : ta <=> tb }
        due = @queue.empty? ? nil : @queue[0][2].start + @queue[0][0]
        if !runs.empty? && (due.nil? || runs[0][0][0] <= due)
          (at, text), id = runs.shift
          start_job_process(id, at, file) { program.call(text) }
          next
        end
        break if @max_time && due > @max_time
        _, _, p = @queue.shift
        resume(lang, p, nil)
      end
      # Anyone still waiting on a sync that never came is abandoned, as in
      # Sonic Pi a run like that never completes.
      @errors << { class: "SonicPi::TraceCutShort", message: @cut_short, line: -1, thread: "0", name: "" } if @cut_short
    end

    # RT: starts a job at the host's time now. Its head runs at once, up to
    # its first sleep, as a Run does in Sonic Pi. Returns the job's id.
    def start_job(lang, tables, now, file, group = 0, &program)
      @table_next = nil
      forget_ended(now)
      @lang = lang
      @tables = tables
      @next_job ||= 0
      id = @next_job
      @next_job += 1
      start_job_process(id, now + lead, file, group, &program)
      id
    end

    def start_job_process(id, start, file, group = 0, &program)
      @jobs[id] = Job.new(id) if @live
      job = Process.new([id], nil, nil)
      job.group = group
      register(job, group_uid(group) || -1)   # a run hangs from its group in the table
      job.rand = SonicPi::Rand::State.new(@tables, 0, 0, nil, 0)
      job.locals = default_locals
      job.start = start
      job.wall = start
      reached(start)
      job.file = file
      # Link's timeline is the session's: its first run starts on beat 0, and a
      # later run at the beat Link has when it starts, as a Run in Sonic Pi
      # takes Link's beat; so a sync across runs keeps both on one beat grid.
      unless SonicPi.link_origin
        SonicPi.link_origin = start
        SonicPi.link_ahead = SonicPi.sched_ahead
      end
      job.beat = job.link_beat_at_time(0.0) unless job.link_plain?
      @current = job
      SonicPi.current_process = job
      spawn(@lang, { seed: 0 }, &program)
    end

    # RT: runs every thread whose wake time the host's clock has reached, and
    # a record it makes sounds its schedule-ahead after that (Sonic Pi's
    # spider time plus sched_ahead_time): so a run's first beat leaves with
    # the same headroom as every other. Returns when the host should call
    # again (on that clock), or nil when nothing is waiting.
    def step(now)
      @table_next = nil
      @now = now
      forget_ended(now)
      # an end the engine reported since the last step may let a with_fx go
      if @ends_reported
        @ends_reported = false
        settle_fx
      end
      ahead = lead
      loop do
        break if @queue.empty?
        # by when each is due on the session's clock: a wake time is its own
        # run's, and runs start at different moments
        @queue.sort! do |a, b|
          ta = a[2].start + a[0]
          tb = b[2].start + b[0]
          ta == tb ? a[1] <=> b[1] : ta <=> tb
        end
        wake, _, p = @queue[0]
        break if p.start + wake > now + ahead
        @queue.shift
        reached(p.start + wake)
        resume(@lang, p, nil)
      end
      send_fx_frees(now)
      free_jobs(now) if @live
      prune_history!
      # When to be called again: the earliest wake time in the queue, less the lead, or the earliest pending free,
      # less FREE_LEAD. nil when there is neither.
      nxt = nil
      i = 0
      n = @queue.size
      while i < n
        e = @queue[i]
        i += 1
        t = e[2].start + e[0] - ahead
        nxt = t if nxt.nil? || t < nxt
      end
      i = 0
      n = @fx_frees.size
      while i < n
        t = @fx_frees[i][0] - FREE_LEAD
        i += 1
        nxt = t if nxt.nil? || t < nxt
      end
      i = 0
      n = @node_frees.size
      while i < n
        t = @node_frees[i][0] - FREE_LEAD
        i += 1
        nxt = t if nxt.nil? || t < nxt
      end
      nxt
    end

    # Link's tempo changes at `at` (the session's clock, as it sounds): every
    # job's beat carries on from where it is then, at the new tempo, as Link's
    # timeline does (SuperSonic's ClockworkClock#setBpm keeps the beat at the
    # moment of change), and a thread sleeping on the timeline wakes at its
    # beat's new time, as Sonic Pi's link_sleep has it.
    def set_link_bpm(bpm, at)
      old = SonicPi.link_bpm
      if SonicPi.link_origin || SonicPi.link_anchor
        anchor = SonicPi.link_anchor
        beat = anchor ? anchor[1] + (at - anchor[0]) * old / 60.0 : (at - SonicPi.link_origin - SonicPi.link_ahead) * old / 60.0
        SonicPi.link_anchor = [at, beat]
      end
      SonicPi.link_bpm = bpm.to_f
      retime_link_sleepers
    end

    # The session's timeline as its host keeps it (a plugin's DAW, through the
    # engine's clock): `beat` sounds at `at` on the session's clock, at `bpm`
    # from there on. The host says it before the first run, so every job's
    # beats are the host's, and again whenever it moves.
    #
    # A new tempo is followed at once: a thread sleeping on the timeline wakes
    # at its beat's new time. A jump of the count moves no thread (the host's
    # transport started, its playhead moved): every thread on the timeline has
    # its beat moved by the jump, so it wakes when it would have and sleeps on
    # from there. Only a wait for the count itself (`link`) lands a thread on
    # the count as it now is.
    def set_link_grid(bpm, at, beat)
      bpm, at, beat = bpm.to_f, at.to_f, beat.to_f
      jump = link_jump(bpm, at, beat)
      tempo_is_new = bpm != SonicPi.link_bpm
      SonicPi.link_bpm = bpm
      SonicPi.link_anchor = [at, beat]
      @procs.each_value { |p| p.beat += jump if p.bpm == :link } unless jump == 0.0
      retime_link_sleepers if tempo_is_new
      nil
    end

    # Two readings of the count for one moment that are this close, in beats, are the same beat: what is between
    # them is rounding.
    LINK_SAME_BEAT = 1e-9
    # The word of a new tempo reaches here no later than this after the tempo came in, in seconds.
    LINK_TEMPO_NEWS_SECS = 1.0

    # How far the count jumps as the session's timeline becomes this one: its beat for `at` as it will be, less its
    # beat for `at` as it was. 0.0 where no count was kept yet, and where a new tempo is all that is between the two.
    # A new tempo holds the beat that is playing as it comes in, so the two counts agree at that moment, and `at` is
    # a schedule-ahead from now: they agree no longer before `at` than that and the time the word took.
    def link_jump(bpm, at, beat)
      anchor = SonicPi.link_anchor
      origin = SonicPi.link_origin
      rate = SonicPi.link_bpm / 60.0
      was = if anchor then anchor[1] + (at - anchor[0]) * rate
            elsif origin then (at - origin - SonicPi.link_ahead) * rate
            end
      return 0.0 unless was
      jump = beat - was
      return 0.0 if jump.abs <= LINK_SAME_BEAT
      faster = bpm / 60.0 - rate
      return jump if faster == 0.0
      agreed = jump / faster          # how long before `at` the two counts agree, in seconds
      agreed >= 0.0 && agreed <= SonicPi.sched_ahead + LINK_TEMPO_NEWS_SECS ? 0.0 : jump
    end

    # Whether the session plays, as its host says (a plugin's DAW), at `now` on the session's clock; and, when it
    # plays, `since`: the moment it began to, as it sounds, or nil when the word came too late to say. A change is
    # the cue "/link/start" or "/link/stop", as a Link session's is on the desktop; the host's first word is where
    # it stands, and is no cue.
    def set_link_playing(playing, now, since = nil)
      was = SonicPi.link_playing
      SonicPi.link_playing = playing
      SonicPi.link_playing_since = playing ? since : nil
      external_cue(playing ? "/link/start" : "/link/stop", [], now) unless was.nil? || was == playing
      nil
    end

    def retime_link_sleepers
      return nil unless SonicPi.link_anchor
      @queue.each do |entry|
        q = entry[2]
        next unless q.bpm == :link && !q.in_time_warp && q.state == :sleeping
        next if q.beat < SonicPi.link_anchor[1]                  # due before the change: it sounds as it was
        entry[0] = q.wake_time = q.time = q.link_time_at_beat(q.beat)
      end
      nil
    end

    # RT: the host lost `seconds` (a dialog held the page, the audio was suspended, the clock jumped):
    # everything still to come moves that much later, so the music carries on from where it was rather
    # than racing to catch up. Every process's start, the fx frees waiting, and Link's origin and anchor.
    def hold(seconds)
      @table_next = nil
      return if seconds <= 0
      @reached += seconds
      @procs.each_value { |p| p.start += seconds }
      @fx_frees.each { |entry| entry[0] += seconds }
      @node_frees.each { |entry| entry[0] += seconds }
      @jobs.each_value do |j|
        j.free_at += seconds if j.free_at
        j.hold_until += seconds if j.hold_until
      end
      SonicPi.link_origin += seconds if SonicPi.link_origin
      SonicPi.link_anchor = [SonicPi.link_anchor[0] + seconds, SonicPi.link_anchor[1]] if SonicPi.link_anchor
      nil
    end

    # RT: every job stops where it stands; nothing is resumed again. Nothing is sent: the host empties the engine's
    # schedule, and then what the runs are sounding fades out and goes (silence).
    def stop_all
      @table_next = nil
      @procs.each_value { |p| __stopped(p) }
      @queue.clear
      @waiters.clear
      @named.clear
      @scope_slots.clear
      @pending = {}
      @fx_open.clear            # their groups are in the runs' places, which silence frees, and their busses with them
      @fx_pending.clear
      @fx_frees.clear
      @node_frees.clear
      @fx_gone.clear
      @sounds.clear
      SonicPi.live_audio_nodes&.clear   # live_audio's synths go with the runs: the next call starts one afresh
    end

    # RT: after a Stop, once the host has emptied the engine's schedule: what the runs are sounding fades out over
    # `fade` seconds and goes, as native's Stop does it: each run's mixer turned down, and every run since the last
    # Stop (its epoch) moved into DYING, which is emptied as the fade ends. The studio stays. Emptied after every
    # Stop, DYING needs no word of what an earlier Stop left in it: the schedule that held that one's free was
    # emptied with this. `since`: the engine's clock before the host emptied the schedule. What was due after it (an
    # fx's free, a run's) never happened, so its bus waits for DYING too.
    def silence(fade, since, now)
      @table_next = nil
      return unless @live && @studio
      at = now + fade + GROUP_FREE_GRACE
      if @epoch
        @jobs.each_value do |j|
          Native.n_set(IMMEDIATE, -1, NODE_BASE + j.mixer, { "amp" => 0.0, "amp_slide" => fade }) if j.mixer
          j.outs.each_value { |(mixer, _)| Native.n_set(IMMEDIATE, -1, NODE_BASE + mixer, { "amp" => 0.0, "amp_slide" => fade }) }
        end
        Native.n_order(IMMEDIATE, 1, DYING, NODE_BASE + @epoch)
        @epoch = nil
      end
      Native.g_free_all(at, DYING)
      @bus_used.each_key { |b| @busses << [b, at] }
      @bus_used.clear
      @busses.each { |entry| entry[1] = at if entry[1] > since }
      @jobs.clear
      nil
    end

    # RT: the engine was made again (a recovery rebuilt it): nothing made in the old one is in it, the studio
    # included, so the next sound makes it again.
    def engine_lost
      @table_next = nil
      @studio = false
      @out_mixers.clear
      @mixer_opts.clear
      @epoch = nil
      @jobs.clear
      @busses.clear
      @bus_used.clear
      @next_bus = BUS_FIRST
      # the new engine has none of them, so it reports no end for them: each is over now
      if @follow_node_reports
        @engine_nodes.each_value { |n| end_sound(n, @now || 0.0) }
        @ends_reported = true
      end
      @engine_nodes.clear
      nil
    end

    # ── The engine's reports about its nodes ──────────────────────────────
    #
    # RT. The engine reports to a client that has sent /notify when each node starts (/n_go), ends (/n_end), is switched
    # off and on (/n_off, /n_on) and moves (/n_move). The host passes each report in with the node's id in the
    # engine and the time the engine wrote it: the start of the block it happened in, on the session's clock. A
    # report is recorded on the node the runtime made with that id (SynthNode#engine_state). A report about any
    # other node is dropped: the studio's nodes, the groups, a node the host made, a node already reported ended.
    # :refused is scsynth's /supersonic/node/refused: /s_new failed (the id is in use, there is no memory for the
    # node, or scsynth has no synthdef of that name). scsynth sends no /n_go or /n_end for that node, so node_event
    # treats :refused as the node's end.
    NODE_REPORTS = [:go, :end, :on, :off, :move, :refused].freeze   # sp_host.h's SP_NODE_*, in that order
    def node_event(kind, engine_id, at)
      @table_next = nil
      @engine_reports = true
      report = kind.is_a?(Integer) && kind >= 0 ? NODE_REPORTS[kind] : nil
      node = report && @engine_nodes[engine_id - NODE_BASE] or return nil
      node.engine_reported(report, at)
      if report == :end || report == :refused
        @engine_nodes.delete(node.id)
        @ends_reported = true if @follow_node_reports
      end
      nil
    end

    # ── When a sound is over ──────────────────────────────────────────────
    #
    # The end of a sound, on the clock native receives /n_end on (the session's), or nil while it is not known. Every
    # wait on a sound reads it through node_end: a with_fx's free, a thread's and a run's end, a name's hold.
    #
    # With no engine to report it (a trace; a host that has not set follow_node_reports) it is the end worked out
    # when the sound was made, from its envelope (Language#__node_lifetime).
    #
    # Following the engine, it is NODE_END_DELAY after the time in the engine's report of the end, and nil until
    # that report has been passed in. The delay is longer than a report takes to reach the runtime (a host's
    # buffer, and the host's thread passing it on), so by the time the session's clock is at the end the report is
    # in. A reader takes nil as "later than now", so the moment a report arrives never changes an outcome: the
    # same program gives the same messages at any host buffer size, live or rendered offline. Threads run `lead`
    # ahead of the clock under a negative time warp, so the end is that much later too. An end the runtime
    # itself decided (end_sound) counts as soon as it is decided, when it is the earlier.
    NODE_END_DELAY = 0.25
    def sound_end(n)
      return n.ends_at unless @follow_node_reports
      e = n.engine_ended_at && n.engine_ended_at + NODE_END_DELAY + lead
      g = n.gone_at
      e && g ? (e < g ? e : g) : e || g
    end
    # whether the sound is not over by `at`
    def sounding?(n, at) = (e = sound_end(n)).nil? || e > at
    # The runtime ends a sound itself at `at`: a stop, a kill, a live_audio that moved. A sound over sooner is left.
    def end_sound(n, at)
      if @follow_node_reports then n.gone_at = at if n.gone_at.nil? || at < n.gone_at
      elsif !n.frame && (n.ends_at.nil? || at < n.ends_at) then n.ends_at = at
      end
    end

    def engine_node(engine_id) = @engine_nodes[engine_id - NODE_BASE]
    # A node the runtime has made in the engine. A node made again with the same id (a live_audio that moved)
    # takes the place of the one before it. A host that passes no reports in never reports an end, so until a
    # first report has come no more than ENGINE_NODES_UNREPORTED are kept, and the oldest goes first.
    ENGINE_NODES_UNREPORTED = 1024
    def engine_node_made(node)
      return unless @live && node.id
      @engine_nodes.delete(node.id)   # made again: it goes to the end, as the newest
      @engine_nodes[node.id] = node
      @engine_nodes.shift if !@engine_reports && @engine_nodes.size > ENGINE_NODES_UNREPORTED
    end

    # RT: one job stops where it stands; the others carry on.
    def stop_job(id)
      @table_next = nil
      @procs.each_value { |p| __stopped(p) if p.path[0] == id }
      @queue.reject! { |(_, _, p)| p.path[0] == id }
      @waiters.reject! { |(p, _, _)| p.path[0] == id }
      @named.delete_if { |_, p| p.path[0] == id }
      # its fx go now, with whatever is still sounding in them
      gone = @fx_open.select { |f| f.owner.path[0] == id }
      @fx_open -= gone
      @fx_pending -= gone
      sent, @fx_frees = @fx_frees.partition { |(_, f)| f.owner.path[0] == id }
      frames = gone + sent.map { |(_, f)| f }
      frames.each { |f| held_by?(f, frames) ? free_fx_with(f, @now || 0.0, 0.0) : free_fx_now(f) }
      settle_fx
      nil
    end

    # An fx block inside another of `frames` (its group is in that one's, however deep): it goes when that one does,
    # and a free of its own after would name a group already gone.
    def held_by?(f, frames)
      q = f.parent
      while q
        return true if q.group && q.bus && frames.include?(q)
        q = q.parent
      end
      false
    end

    # an fx block that goes with the one it is in: at `at`, its bus back from `from`
    def free_fx_with(f, at, from)
      f.gone_at = at
      release_bus(f.bus, from)
    end

    # RT: a group stops — every thread born into it or moved into it, wherever its run began. What is sounding
    # goes gently: its fx and its bare sounds are turned down over `fade` seconds and freed as the fade ends (at
    # once when fade is 0). A group is a unit the GUI stops by: a buffer's runs are one, so its Stop reaches a loop
    # a second run of it redefined and nothing else. The cards' runs share one; a card stops by its runs (stop_run).
    GROUP_FREE_GRACE = 0.05
    # Groups nest: a group under another goes when that one is stopped (a buffer's
    # under the buffers', a track's buffers under the track). Refuses to put a group under itself or under one of its
    # own descendants: group ids can come from a saved project (the plugin's armed buffers), and within? would loop
    # forever on a cycle when stopping a group or building the process table.
    def group_under(group, parent)
      return if within?(parent, group)
      @group_parent[group] = parent
      group_uid(parent)
      group_uid(group)
    end

    # A group's uid: given the first time the group is seen (a run in it, or nesting), so the table can show it
    def group_uid(group)
      return nil if group.nil? || group == 0
      @group_uid[group] ||= (@uid += 1)
    end

    def within?(group, ancestor)
      g = group
      while g
        return true if g == ancestor
        g = @group_parent[g]
      end
      false
    end

    def stop_group(group, fade, now) = stop_where(->(p) { within?(p.group, group) }, fade, now)

    # A subtree stops: the thread with this uid (a run's, a live loop's, an in_thread's) and every thread under it,
    # or an fx block's (its uid): the threads started inside it and its sounds. Every block that spawns or scopes
    # is a node of the one tree, so any of them can be stopped as one, with the same fade.
    def stop_subtree(uid, fade, now)
      frame = (@fx_open + @fx_pending).find { |f| f.uid == uid }
      if frame
        roots = frame.members
        stop_where(->(p) { roots.any? { |r| descends?(p, r) } }, fade, now, [frame])
      else
        root = @procs[uid] or return nil
        stop_where(->(p) { descends?(p, root) }, fade, now)
      end
    end

    # A run stops, by its job: the run's threads and every thread under them, with their fx and their sounds, as any
    # subtree does. What is under a run is what the tree says: a live loop a later run redefined has moved under
    # that run (move_loop), so it goes with the run that last said what it plays, and not with the run it was born
    # in — which is what stop_job goes by. A card is its runs, and its Stop is this, for each (ui/deck.js). A run
    # that is over and gone from the table, or that never was, is nothing to stop.
    def stop_run(id, fade, now)
      root = @procs.each_value.find { |p| p.path.size == 1 && p.path[0] == id } or return nil
      stop_where(->(p) { descends?(p, root) }, fade, now)
    end

    def descends?(p, root)
      q = p
      while q
        return true if q.equal?(root)
        q = q.parent
      end
      false
    end

    # The stop itself, over the threads `of` picks: they stop now; their fx (and any `frames` given) and their bare
    # sounds are turned down over `fade` and freed at its end, or freed at once when there is no fade.
    def stop_where(of, fade, now, frames_too = [])
      @table_next = nil
      mine = @procs.each_value.select(&of)
      mine.each { |p| __stopped(p) }
      @queue.reject! { |(_, _, p)| of.call(p) }
      @waiters.reject! { |(p, _, _)| of.call(p) }
      @named.delete_if { |_, p| of.call(p) }
      gone = @fx_open.select { |f| of.call(f.owner) || frames_too.include?(f) }
      @fx_open -= gone
      @fx_pending -= gone
      sent, @fx_frees = @fx_frees.partition { |(_, f)| of.call(f.owner) || frames_too.include?(f) }
      frames = gone + sent.map { |(_, f)| f }
      inside = ->(p, frame) { of.call(p) || (frame && frames.include?(frame)) }
      if fade > 0 && @live
        at = now + fade + GROUP_FREE_GRACE
        frames.each do |f|
          next unless f.group
          Native.n_set(0.0, -1, NODE_BASE + f.node.id, { "amp" => 0.0, "amp_slide" => fade }) if f.node
          next free_fx_with(f, at, at) if held_by?(f, frames)
          f.gone_at = at
          @fx_frees << [at, f]
        end
        # a sound outside any fx of its own plays into its run's place: turned down itself, and freed after, unless it
        # ends by itself first (a free then would name a node gone)
        @sounds.each do |(_, p, frame, node, _, _)|
          next unless inside.call(p, frame) && sounding?(node, now)
          outlives = sounding?(node, at)
          end_sound(node, at) if outlives
          next if frame && frames.include?(frame)   # inside one of the group's fx: it goes with the fx
          Native.n_set(0.0, -1, NODE_BASE + node.id, { "amp" => 0.0, "amp_slide" => fade })
          @node_frees << [at, node.id] if outlives
        end
      else
        frames.each { |f| held_by?(f, frames) ? free_fx_with(f, now, 0.0) : free_fx_now(f, now) }
        @sounds.each { |(_, p, frame, node, _, _)| end_sound(node, now) if inside.call(p, frame) && sounding?(node, now) }
      end
      settle_fx
      nil
    end

    # The thread and all it started join a group (a live loop redefined from another run's, and its members).
    def regroup(p, group)
      p.group = group
      p.members.each { |c| regroup(c, group) }
    end

    def __stopped(p)
      return if p.ended_at || p.path.size == 1
      p.state = :stopped
      p.ended_at = p.start + p.time
      p.body_end ||= p.wall
    end

    # ── The process table ─────────────────────────────────────────────────
    #
    # RT: every thread as a row of numbers, for the page to read straight out
    # of the runtime's memory (sp_process_table): no JSON, no copies of
    # strings. Names travel once per thread, in the GUI stream. A finished thread
    # stays a moment so the page can show it ending.
    PROCESS_STATES = { running: 0, sleeping: 1, waiting: 2, done: 3, error: 4, stopped: 5 }
    LINGER = 2.5

    # The thread holding a name, asked from a thread at this wall clock. A
    # named thread keeps its name until it is done: its body has ended and
    # so have its own sounds (Sonic Pi takes it off the job only after its
    # tracker), which is on the wall clock too.
    def named_process(name, wall = nil)
      p = @named[name] or return nil
      return p if wall.nil? || holds_name?(p, wall)
      @named.delete(name)
      nil
    end

    def holds_name?(p, wall)
      return true unless p.done
      e = p.body_end
      p.nodes.each do |n|
        x = node_end(n)
        return true if x.nil?
        e = x if x > e
      end
      e > wall
    end

    # RT: walks @procs, @sounds, @fx_open and @fx_gone and works out which entries have expired: a thread LINGER
    # seconds after ended_at, a sound SOUND_LINGER seconds after its end, a freed fx LINGER seconds after free_at.
    # Expiry is computed from `now` and the entries alone, so process_table(now) returns the same rows whether or
    # not it was called before.
    #
    # With `rows`, appends the table's rows for the entries that have not expired, and modifies nothing.
    # process_table must not modify @procs or @sounds: stop_where, stop_job, hold and set_link_grid iterate them.
    # With `forget`, deletes the expired entries (forget_ended). Returns the time the table next changes without
    # a tick, or nil if it does not (table_changes_at).
    #
    # The lists are walked with `while` and an index. mruby's each, each_value and reject! are written in Ruby and
    # call a block for every element, which costs more here than the work done on the element.
    def table_pass(now, rows, forget = false)
      procs = @procs.values
      count = procs.size
      # Keep a thread until LINGER seconds after ended_at. Job threads (path.size == 1) go in `runs` and are
      # decided below.
      keep = {}
      runs = []
      i = 0
      while i < count
        p = procs[i]
        i += 1
        if p.path.size == 1 then runs << p
        elsif !(p.ended_at && now - p.ended_at > LINGER) then keep[p.uid] = true
        end
      end
      # One loop over @sounds. It collects the sounds that have not expired, with the end of each in `ends` (nil
      # until the end is known), keeps each one's thread, marks the groups that have a sound still sounding, and
      # finds when a sound next ends or leaves the table. The end is the one the table shows: the engine's time for
      # it when the engine is followed (engine_ended_at, with no NODE_END_DELAY, or gone_at if that is earlier),
      # else ends_at.
      sounds = []
      ends = []
      live_groups = {}
      at = nil
      follow = @follow_node_reports
      all = @sounds
      i = 0
      n = all.size
      while i < n
        s = all[i]
        i += 1
        node = s[3]
        if follow
          e = node.engine_ended_at
          g = node.gone_at
          e = g if g && (e.nil? || g < e)
        else
          e = node.ends_at
        end
        next if e && now - e > SOUND_LINGER
        sounds << s
        ends << e
        p = s[1]
        keep[p.uid] = true if @procs[p.uid]
        live_groups[p.group] = true if e.nil? || e > now
        next if e.nil?   # no end known: the table changes when the engine's report is passed in, or the sound is stopped
        at = e if e > now && (at.nil? || e < at)
        t = e + SOUND_LINGER + TABLE_LEFT   # gone once it is over SOUND_LINGER past
        at = t if t > now && (at.nil? || t < at)
      end
      # The fx: every open one, then the freed ones that have not expired (gone). frees[i] is when fxs[i] was
      # freed, or nil. Keep each one's owner thread.
      fxs = []
      frees = []
      open = @fx_open
      i = 0
      n = open.size
      while i < n
        f = open[i]
        i += 1
        fxs << f
        frees << (f.free_at && f.free_at + f.owner.sched_ahead)
        keep[f.owner.uid] = true if f.uid && @procs[f.owner.uid]
      end
      gone = []
      freed_fx = @fx_gone
      i = 0
      n = freed_fx.size
      while i < n
        f = freed_fx[i]
        i += 1
        t = f.free_at + f.owner.sched_ahead
        next if now - t > LINGER
        gone << f
        fxs << f
        frees << t
        keep[f.owner.uid] = true if f.uid && @procs[f.owner.uid]
      end
      # A thread's ancestors stay while it does, finished or not, so the tree
      # keeps its shape: a run's main thread ends long before its live loops.
      i = 0
      while i < count
        p = procs[i]
        i += 1
        next unless keep[p.uid]
        q = @procs[p.parent_uid]
        while q && !keep[q.uid]
          keep[q.uid] = true
          q = @procs[q.parent_uid]
        end
      end
      # Per job, over the kept threads: alive[j] is set if one has not ended, and ended[j] is the latest ended_at.
      # The job's row is built from them. Keep the job thread while alive[j], and until LINGER seconds after
      # ended[j].
      alive = {}
      ended = {}
      i = 0
      while i < count
        p = procs[i]
        i += 1
        next if p.path.size == 1 || !keep[p.uid]
        j = p.path[0]
        if p.ended_at
          ended[j] = p.ended_at if ended[j].nil? || p.ended_at > ended[j]
        else
          alive[j] = true
        end
      end
      i = 0
      n = runs.size
      while i < n
        p = runs[i]
        i += 1
        j = p.path[0]
        keep[p.uid] = true if alive[j] || (ended[j] && now - ended[j] <= LINGER)
      end
      if keep.size < count
        kept = []
        i = 0
        while i < count
          p = procs[i]
          i += 1
          if keep[p.uid] then kept << p elsif forget then @procs.delete(p.uid) end
        end
        procs = kept
        count = procs.size
      end
      if forget
        @sounds = sounds
        @fx_gone = gone
      end
      i = 0
      while i < count
        p = procs[i]
        i += 1
        next unless p.ended_at
        t = p.ended_at + LINGER + TABLE_LEFT
        at = t if t > now && (at.nil? || t < at)
      end
      i = 0
      n = fxs.size
      while i < n
        freed = frees[i]
        i += 1
        next unless freed
        at = freed if freed > now && (at.nil? || freed < at)
        t = freed + LINGER + TABLE_LEFT
        at = t if t > now && (at.nil? || t < at)
      end
      return at unless rows

      # The groups first, as the containers the runs hang from: live (0) while anything of theirs is, else over (3).
      i = 0
      while i < count
        p = procs[i]
        i += 1
        live_groups[p.group] = true if p.path.size > 1 && !p.ended_at
      end
      i = 0
      n = open.size
      while i < n
        live_groups[open[i].owner.group] = true
        i += 1
      end
      @group_uid.each do |g, uid|
        going = live_groups.any? { |lg, _| within?(lg, g) }
        parent = @group_parent[g] ? (@group_uid[@group_parent[g]] || -1) : -1
        rows.push(uid, parent, -1, KIND_GROUP, going ? 0 : 3, -1, -1.0, 0.0, 0.0, -1.0, 0, 0, -1.0, -1, g)
      end
      i = 0
      while i < count
        p = procs[i]
        i += 1
        job = p.path.size == 1
        kind = if job then 0
               elsif p.path.size == 2 then 1
               elsif p.name && p.name.to_s.start_with?("live_loop_") then 2
               elsif p.name then 3
               else 4
               end
        state = job ? (alive[p.path[0]] ? 0 : 3) : PROCESS_STATES[p.state]
        ended_at = job ? (alive[p.path[0]] ? nil : ended[p.path[0]]) : p.ended_at
        wake = p.state == :sleeping && !job ? p.start + p.wake_time : -1.0
        rows.push(p.uid, thread_parent(p), p.path[0], kind, state, p.wait_line || -1, wake, p.beat, p.bpm_value,
                  p.active_at || -1.0, p.events, p.redefs, ended_at || -1.0, -1, p.group)
      end
      # A with_fx block: running (0), its block ended and waiting on its
      # threads and sounds (1), freed (3). node: its fx, whose record names it.
      # Its free's time is known as soon as its last sound's end is, often as its block ends and seconds before the
      # free (its kill_delay): it is freed once that time has come, not once it is known. Marked freed at once, an
      # echo inside a live loop went out in the editor (alive-lines.js) while its tail still sounded.
      i = 0
      n = fxs.size
      while i < n
        f = fxs[i]
        freed = frees[i]
        i += 1
        next unless f.uid && keep[f.owner.uid] && !f.scope
        o = f.owner
        state = freed && freed <= now ? 3 : f.block_end ? 1 : 0
        rows.push(f.uid, f.hang, o.path[0], KIND_FX, state, f.line || -1, -1.0, 0.0, 0.0,
                  f.opened_at, f.members.size, 0, freed || -1.0, f.node ? f.node.id : -1, o.group)
      end
      # Sound rows: state 0 while sounding, 3 once ended. Only the newest MAX_SOUNDS sounds get a row. @sounds
      # keeps the older ones because stop_where fades every sound of the run it stops.
      n = sounds.size
      i = n > MAX_SOUNDS ? n - MAX_SOUNDS : 0
      while i < n
        uid, p, _, node, line, start, kind, hang = sounds[i]
        finish = ends[i]   # nil: the engine is followed and has not reported the end
        i += 1
        next unless keep[p.uid]
        rows.push(uid, hang, p.path[0], kind, finish && now >= finish ? 3 : 0, line || -1, -1.0, 0.0, 0.0,
                  start, 0, 0, finish || -1.0, node.id, p.group)
      end
      at
    end

    def process_table(now)
      rows = []
      @table_next = table_pass(now, rows) || -1.0
      rows
    end

    # RT: deletes the expired entries of @procs, @sounds and @fx_gone (table_pass). step and start_job call it.
    # Entries are only added during a tick or a run's start, so the lists stay bounded in a host that never calls
    # process_table.
    #
    # Runs at most once per FORGET_SPACING seconds of session time. Each run walks all three lists, and until the
    # next run process_table also walks the entries that expired in between. Counting interpreter instructions on
    # four busy pieces with the table read 30 times a second, 1 s was the cheapest of 0.03, 0.1, 0.25, 0.5 and 1.
    FORGET_SPACING = 1.0
    def forget_ended(now)
      return unless @live && now >= @forget_at
      @forget_at = now + FORGET_SPACING
      table_pass(now, nil, true)
    end

    # RT: when the table next changes with nothing run: a sound ending, an
    # fx freed, or what has ended leaving it (LINGER, SOUND_LINGER). A host
    # that sends the table on (a plugin's page) calls this after it has read
    # the table, and reads it again at the time returned: a program that only
    # waits needs no tick, and its last sounds end all the same. -1.0: nothing
    # more until something runs.
    #
    # Called straight after process_table, it returns the time that read worked out, for the `now` of that read. A
    # change between that `now` and this call's is then a time already reached, so the host reads the table again
    # at once. Called with no read before it (a host that never reads the table), it makes the pass itself.
    def table_changes_at(now)
      at = @table_next
      @table_next = nil
      at || table_pass(now, nil) || -1.0
    end
    TABLE_LEFT = 0.001

    KIND_FX = 6
    KIND_SYNTH = 7
    KIND_SAMPLE = 8
    KIND_GROUP = 9
    SOUND_LINGER = 1.0
    MAX_SOUNDS = 300

    # Where the threads view hangs what `owner` made inside `frame`: from the
    # innermost with_fx block of owner's own it is in (a live loop's scope fx
    # is not shown), else from owner itself.
    #
    # For a sound and for an fx, track and open_fx call this once and store the uid, and table_pass uses the
    # stored uid. The result does not change afterwards: the walk only visits frames owned by `owner`, whose uid
    # and scope are set before anything is made inside them. move_loop changes the parent of a loop's outermost
    # own frame, and the walk stops at that parent because the loop does not own it. For a thread, thread_parent
    # calls this on every read, because move_loop changes the loop's parent thread.
    def hang_from(frame, owner)
      f = frame
      while f && f.owner.equal?(owner)
        return f.uid unless f.scope
        f = f.parent
      end
      owner.uid
    end

    # A thread hangs from the with_fx block it was started in, or moved into.
    def thread_parent(p)
      return p.parent_uid unless p.parent && p.path.size > 1
      f = p.fx
      f = f.parent while f && f.owner.equal?(p)
      hang_from(f, p.parent)
    end

    def register(p, parent_uid)
      p.uid = (@uid += 1)
      p.parent_uid = parent_uid
      @procs[p.uid] = p if @live
    end

    def idle? = @queue.empty? && @waiters.empty?


    def check_cap!(p)
      return unless @max_events && @events.size >= @max_events && !@cut_short
      @cut_short = "trace stopped after #{@max_events} events at logical time #{p.time.round(3)}"
      raise SonicPi::Stop
    end

    def default_locals
      { synth: :beep, transpose: nil, octave_shift: nil, cent_tuning: nil,
        arg_bpm_scaling: true, check_synth_args: nil, warn_unknown_opts: nil, new_thread_idx: 0 }
    end

    # Starts a thread from the current one and runs it until it first waits.
    def spawn(lang, opts, &block)
      parent = @current
      name = opts[:name]            # as given: Sonic Pi keeps "drums" and :drums apart
      if name && named_process(name, parent.wall)
        # Sonic Pi's __info goes to the GUI, not the log the trace records
        return nil
      end
      path = parent.path + [parent.spawned]
      parent.spawned += 1
      child = Process.new(path, name, parent)
      register(child, parent.uid)
      @jobs[path[0]]&.threads&.push(child) if @live   # its run is not over while it is not
      prune_threads(parent.members, parent.wall) if parent.members.size > 64
      parent.members << child
      # every with_fx block the parent is in, of its own, waits for the child
      f = parent.fx
      while f && f.owner.equal?(parent)
        prune_threads(f.members, parent.wall) if f.members.size > 64
        f.members << child
        f = f.parent
      end
      child.rand = parent.rand.child(opts[:seed])
      # what reset puts back (Sonic Pi's ThreadLocal keeps the vars a thread
      # began with): its settings, density and random stream, the source as
      # inherited, which may be none; the thread itself draws from :white then
      child.reset_to = [child.locals.dup, child.density, child.rand.dup]
      child.rand.source ||= :white
      @named[name] = child if name
      child.spawn_line = line_of(child)   # asked in the parent's fiber: the line the thread starts from
      # the last field: 1 for a thread the runtime starts for itself (a sample's loading, a play's block), which a
      # view shows as part of its parent, not as a thread of the program's
      Native.gui(:thread_start, child.uid, live_time(child), child.code_job, line_of(child), child.time.round(6), child.beat.round(6), child.id, child.name, parent.id, opts[:internal] ? 1 : 0) if @live
      delay = opts[:delay]
      sync_sym = opts[:sync_bpm] ? nil : opts[:sync]
      sync_bpm_sym = opts[:sync_bpm]
      child.fiber = Fiber.new do
        begin
          lang.sleep(delay) if delay
          lang.sync(sync_sym) if sync_sym
          lang.sync_bpm(sync_bpm_sym) if sync_bpm_sym
          block.call
        rescue SonicPi::Stop
          log_line(child, "Stopped internal thread") unless child.name
        rescue Exception => e
          child.errored = true
          record_error(child, e, child.file)
        end
        Native.gui(:thread_end, child.uid, live_time(child), child.code_job, 0, child.time.round(6), child.beat.round(6)) if @live
        [:done]
      end
      if opts[:defer]
        # A live_loop's thread spends its first moment setting up its fx in
        # Sonic Pi, and the parent wins that race: it runs on before the
        # loop's body does. So the loop starts when the parent next waits.
        child.wake_time = child.time
        child.state = :sleeping
        @queue << [child.wake_time, (@seq += 1), child]
      else
        resume(lang, child, nil)
      end
      child
    end

    # Gives a process the run until it next waits, then deals with why.
    def resume(lang, p, value)
      saved = @current
      @current = p
      SonicPi.current_process = p
      SonicPi::Rand.current = p.rand
      p.state = :running
      p.active_at = p.start + p.time
      loop do
        result = p.fiber.resume(value)
        value = nil
        case result[0]
        when :sleep
          p.state = :sleeping
          p.wake_time = result[1]
          @queue << [p.wake_time, (@seq += 1), p]
          break
        when :sync
          key, addresses = result[1], result[2]
          ev = @history.after(key, addresses)
          if ev
            value = ev          # the cue already happened later in order: carry straight on
            p.wall = ev.wall if ev.wall && ev.wall > p.wall
            reached(ev.time)
            next
          end
          p.state = :waiting
          @waiters << [p, key, addresses]
          break
        when :done
          p.state = p.errored ? :error : :done
          p.ended_at = p.start + p.time
          p.done = true
          p.body_end = p.wall
          # the name goes now if nothing it played still sounds; otherwise when it is next asked for
          @named.delete(p.name) if p.name && @named[p.name].equal?(p) && !holds_name?(p, p.wall)
          settle_fx
          break
        end
      end
      @current = saved
      SonicPi.current_process = saved
      SonicPi::Rand.current = saved ? saved.rand : nil
    end

    # ── Cues ──────────────────────────────────────────────────────────────

    # sync's addresses may be OSC patterns, as native's are: * (within a part), ?, [abc] or [!abc], {a,b}.
    # sync "/midi:*/note_on" takes a note from any MIDI device.
    ADDRESS_PATTERN = /[*?\[{]/
    @address_res = {}
    def self.address_re(pat)
      @address_res[pat] ||= begin
        out = +"\\A"
        i = 0
        while i < pat.size
          c = pat[i]
          case c
          when "*" then out << "[^/]*"
          when "?" then out << "[^/]"
          when "["
            j = pat.index("]", i) || pat.size
            body = pat[(i + 1)...j]
            body = "^" + body[1..] if body.start_with?("!")
            out << "[" << body.gsub("\\", "\\\\") << "]"
            i = j
          when "{"
            j = pat.index("}", i) || pat.size
            out << "(?:" << pat[(i + 1)...j].split(",").map { |alt| Regexp.escape(alt) }.join("|") << ")"
            i = j
          else out << Regexp.escape(c)
          end
          i += 1
        end
        Regexp.new(out << "\\z")
      end
    end
    def address_hit?(addresses, address)
      addresses.any? { |a| a == address || (a.match?(ADDRESS_PATTERN) && Scheduler.address_re(a).match?(address)) }
    end

    # The part of the schedule-ahead kept for a sound to reach the engine in, when a cue from outside starts it.
    CUE_HEADROOM = 0.01
    # Added to @reached for a cue that would otherwise be at or before it: native's CueStamper::EPSILON.
    CUE_STEP = 0.000001

    def reached(time)
      @reached = time if time > @reached
    end

    # The threads' time for a cue from outside: `arrived`, when it happened, so that notes are as far apart as they
    # were played however late each is handled. Three limits:
    #   - no later than `now`;
    #   - no earlier than a sound it starts can still be on time for: the schedule-ahead, less CUE_HEADROOM;
    #   - after the latest time a thread has run at. A sync that began by then takes only later cues, so an earlier
    #     time would lose the note, and a get by then has already been answered without it.
    def cue_time(now, arrived)
      ahead = SonicPi.sched_ahead - CUE_HEADROOM
      oldest = ahead > 0 ? now - ahead : now
      arrived = now if arrived > now
      arrived = oldest if arrived < oldest
      at = arrived + lead
      at > @reached ? at : @reached + CUE_STEP
    end

    # A cue from outside the program — a MIDI message the page heard — at the moment it arrived: into the Time
    # State as a program's cue goes, waking the syncs that wait on its address. It sorts ahead of a program's own
    # cues at the same instant, as native's incoming events do. `now` is the host's clock as it hands the cue over,
    # and `arrived` when the cue happened, on the same clock (cue_time).
    def external_cue(address, val, now, arrived = now)
      @external_seq = (@external_seq || 0) + 1
      at = cue_time(now, arrived)
      # Its tempo is the session's clock, as a cue from a thread at the default carries: no thread sent it, so it has
      # no tempo of its own, and sync_bpm on one puts the thread on that clock, as native has it (runtime.rb
      # __register_outside_cue). A fixed 60 made a loop syncing its tempo on a MIDI note fall to 60.
      ev = CueEvent.new(at, -100, [], @external_seq, 0, :link, address, val)
      ev.wall = at
      @history.add(ev)
      # A cue from outside — a MIDI controller, the host — is recorded like any other, so the GUI hears about it
      # the same way and has one inbound path for cues rather than drawing the ones it happens to have sent
      # itself. Its thread is nobody's: uid 0, no line.
      # no thread, no run, and so no time within one: the GUI leaves that column empty for a cue from outside
      Native.gui(:cue, 0, at - lead, 0, nil, nil, 0.0, address, SonicPi.log_inspect(val)) if @live
      woken = @waiters.select { |(_, key, addresses)| address_hit?(addresses, address) && CueEvent.compare(ev.key, key) > 0 }
      @waiters -= woken
      @pending ||= {}
      woken.each do |(w, _, _)|
        w.wake_time = ev.time - w.start
        w.wall = at if at > w.wall
        @pending[w] = ev
        @queue << [w.wake_time, (@seq += 1), w]
      end
      ev
    end

    def cue(p, priority, address, val)
      ev = CueEvent.new(p.start + p.time, priority, p.path, p.delta, p.beat, p.bpm, address, val)
      p.delta += 1
      ev.wall = p.wall
      @history.add(ev)
      # every cue to the GUI's cue log, a live loop's each time round included, as native lists them
      Native.gui(:cue, p.uid, live_time(p), p.code_job, line_of(p), p.time.round(6), p.beat.round(6), address, SonicPi.log_inspect(val)) if @live
      woken = @waiters.select { |(_, key, addresses)| address_hit?(addresses, address) && CueEvent.compare(ev.key, key) > 0 }
      @waiters -= woken
      @pending ||= {}
      woken.each do |(w, _, _)|
        w.wake_time = ev.time - w.start
        w.wall = p.wall if p.wall > w.wall
        @pending[w] = ev
        @queue << [w.wake_time, (@seq += 1), w]
      end
      ev
    end

    # RT: what no waiting or sleeping thread can still sync on goes, address by
    # address; the newest cue at each address stays, for get.
    #
    # The horizon is the earliest moment a thread can still be at: no thread is
    # before it, so no sync or get can ask about a cue older than it. With
    # nothing queued and nobody waiting there is no such moment, and nothing
    # running to ask at all — then only the newest at each address is worth
    # keeping, since the next run starts after every cue here.
    def prune_history!
      horizon = nil
      i = 0
      n = @queue.size
      while i < n
        p = @queue[i][2]
        i += 1
        t = p.start + p.time
        horizon = t if horizon.nil? || t < horizon
      end
      i = 0
      n = @waiters.size
      while i < n
        t = @waiters[i][1][0]
        i += 1
        horizon = t if horizon.nil? || t < horizon
      end
      @history.trim!(horizon)
    end

    # What a woken sync receives when its process runs again.
    def take_pending(p)
      return nil unless @pending
      @pending.delete(p)
    end

    def wait_for_cue(key, addresses)
      ev = Fiber.yield([:sync, key, addresses])
      ev || take_pending(@current)
    end

    # ── live_loop scopes (Sonic Pi gives each live loop a scope slot) ─────

    def scope_slot(ll_name)
      return @scope_slots[ll_name] if @scope_slots[ll_name]
      used = @scope_slots.values
      slot = (10..31).find { |s| !used.include?(s) }
      @scope_slots[ll_name] = slot if slot
      slot
    end

    def release_scope_slot(ll_name) = @scope_slots.delete(ll_name)

    # ── The trace ─────────────────────────────────────────────────────────

    # RT sends each record as OSC (Native.gui: the thread's uid, the record's
    # time on the host's clock, its job and line, then the kind's own fields,
    # which web/gui-stream.js reads back); NRT keeps it for the trace.
    # A sound in a with_fx says which fx it goes into (`fx`: that fx's
    # trigger); an fx starting says the same of the fx around it. frame: the
    # new fx's own, when this is one.
    # A trace's frame: what is heard is timed by when it is heard, counted from the run's beat grid (its start and the
    # default schedule-ahead), so a trace is the same whatever the default: a thread on the default is at its own
    # logical time, one with a schedule-ahead of its own (use_real_time, use_sched_ahead_time) that much off it. The
    # oracle records its traces in the same frame (oracle/harness/oracle.rb). What isn't heard (a cue, a load, a log)
    # stays on the thread's clock.
    def trace_t(p) = (p.time + p.sched_ahead - DEFAULT_SCHED_AHEAD).round(6)
    # a synth or fx named by its trigger (a control's of:, a sound's fx:), in the same frame; its schedule-ahead dropped
    def trace_ref(r)
      return r unless r.is_a?(Hash) && r.key?(:sa)
      out = r.reject { |k, _| k == :sa }
      out[:t] = (r[:t] + r[:sa] - DEFAULT_SCHED_AHEAD).round(6) if r[:sa]
      out
    end

    def record_event(p, h, node = nil, frame = nil)
      p.events += 1
      into = p.fx && p.fx.ref
      if @live
        # the last field: a real-time thread's sound, which goes immediately (audio_time)
        Native.gui(:synth, p.uid, live_time(p), p.code_job, line_of(p), p.time.round(6), p.beat.round(6), h[:synth], h[:now], node, h[:args],
                   into && into[:t], into && into[:thread], into && into[:synth], p.sched_ahead.zero?)
        audio_s_new(p, h, node, frame) if node
      else
        ev = { kind: "synth", t: trace_t(p), beat: p.beat.round(6), thread: p.id, name: p.name.to_s }.merge(h)
        ev[:fx] = trace_ref(into) if into
        @events << ev
      end
      check_cap!(p)
    end

    def next_node_id = (@node_id += 1)

    # A control or kill names the synth it acts on by that synth's trigger:
    # its logical time and thread (and, live, its node id).
    # In native Sonic Pi, Node#ctl sends nothing when the node is destroyed. Following the engine's reports, a
    # control for a node whose SynthNode#destroyed? is true is not sent and makes no record for the page: scsynth
    # has no node to set and would reply /fail. Without the reports the end is the one the runtime works out, which
    # is wrong for some synths, so the control is sent.
    def record_control(p, node, args)
      return if @follow_node_reports && node.destroyed?
      if @live
        Native.gui(:control, p.uid, live_time(p), p.code_job, line_of(p), p.time.round(6), p.beat.round(6), node.name, node.ref[:t], node.ref[:thread], node.id, args, p.sched_ahead.zero?)
        audio_n_set(p, node, args)
      else
        @events << { kind: "control", t: trace_t(p), beat: p.beat.round(6), thread: p.id, name: p.name.to_s, synth: node.name, of: trace_ref(node.ref), args: args }
      end
      check_cap!(p)
    end

    def record_kill(p, node)
      # the synth ends when the kill reaches the engine, if it had not already
      end_sound(node, p.start + p.time + p.sched_ahead)
      if @live
        Native.gui(:kill, p.uid, live_time(p), p.code_job, line_of(p), p.time.round(6), p.beat.round(6), node.name, node.ref[:t], node.ref[:thread], node.id, p.sched_ahead.zero?)
        audio_n_free(p, node)
      else
        @events << { kind: "kill", t: trace_t(p), beat: p.beat.round(6), thread: p.id, name: p.name.to_s, synth: node.name, of: trace_ref(node.ref) }
      end
    end

    # a node paused or run again (native's node.pause and node.run): the engine's /n_run when live; a trace keeps no
    # event for it, as the oracle's does not
    def record_run(p, node, on)
      Native.n_run(audio_time(p), NODE_BASE + node.id, on ? 1 : 0) if @live && node.id
    end

    def record_midi(p, path, args)
      p.events += 1
      if @live
        Native.gui(:midi, p.uid, live_time(p), p.code_job, line_of(p), p.time.round(6), p.beat.round(6), path, args)
      else
        @events << { kind: "midi", t: trace_t(p), beat: p.beat.round(6), thread: p.id, name: p.name.to_s, path: path, args: args }
      end
      check_cap!(p)
    end

    # RT only: what the page shows about a run as it happens (threads
    # starting and ending, sleeps, syncs, cues, studio settings). A trace
    # does not keep these.
    def rt_record(p, h)
      return unless @live
      Native.gui(:record, p.uid, live_time(p), p.code_job, line_of(p), p.time.round(6), p.beat.round(6), h)
    end

    def rt_sleep(p, from, beats)
      return unless @live
      p.wait_line = line_of(p)
      Native.gui(:sleep, p.uid, p.start + from + p.sched_ahead + @time_warp, p.code_job, p.wait_line, from.round(6), p.beat.round(6), beats, p.time.round(6))
    end

    def rt_sync(p, addresses)
      return unless @live
      p.wait_line = line_of(p)
      Native.gui(:sync, p.uid, live_time(p), p.code_job, p.wait_line, p.time.round(6), p.beat.round(6), addresses)
    end

    # A record's time on the host's clock: when it sounds.
    def live_time(p) = p.start + p.time + p.sched_ahead + @time_warp
    # the engine's output level as it last said (/sonic-pi/amp: [time, amp]): current_amp; [0.0, 1.0] until it does
    def amp = @amp || [0.0, 1.0]
    # Send the page a flash record (main.js onRecord), which lights `lines` in the editor, or on the card that ran
    # the code, at the thread's time, as native's __delayed_flash does. Live runs only: traces have no flash records,
    # as the oracle's have none. One record per thing that flashes: a sound, a control, a MIDI or OSC message, a
    # live_loop going round, a with_fx or an in_thread starting. `line` is line_of(p) as it runs, the same line its
    # synth and fx records have; `lines` is every line to light, `line` included. alive-lines.js finds the nodes made
    # on `line` at this time and keeps all of `lines` lit until they end, or, for a live_loop or an in_thread, while
    # its thread runs. `by` sets the gutter dot's colour: "sound" (synth, chord, sample), "control", "midi", "osc",
    # "block" (live_loop: header and end), "fx" (with_fx: header and end) or "thread" (in_thread: header and end).
    def record_flash(p, line, lines, by)
      Native.gui(:flash, p.uid, live_time(p), p.code_job, line, p.time.round(6), p.beat.round(6), by, lines) if @live && line
    end

    # Flash the statement the thread is at. A sound written over several lines runs on the line its call starts
    # on (line_of), and statement_lines gives all of them.
    def flash_here(p, by)
      line = line_of(p)
      record_flash(p, line, statement_lines(p.file, line), by) if line
    end

    # An element a written list gave as it was ticked, looked up or chosen from (ring.rb): `written`, the list's
    # place, [line, column, its elements' places] (written.rb), and which written element. The page lights the
    # element there (src/look-spans.js). Live only, as a flash is; the record's line is the list's, not the line
    # that read it, then the list's column and the element's line, column, and the line and column of its end.
    def record_look(p, written, index)
      return unless @live && (element = written[2][index])
      Native.gui(:look, p.uid, live_time(p), p.code_job, written[0], p.time.round(6), p.beat.round(6), written[1], *element)
    end

    # The lines of the statement `line` is part of, first to last (remember_statements). `line` alone when the
    # run's statements are not kept, or the line is in no statement.
    def statement_lines(file, line)
      table = @statements && @statements[file]
      (table && table[line]) || [line]
    end

    # The line a block of the program ends on, when that is after `line`, the one it opens on: the end a live_loop and
    # a with_fx light with their header, as native's __block_end_line. Nil for a block on one line.
    def end_line_of(block, line)
      return nil unless @line_lookup && line
      last = SonicPi::Native.block_end_line(block)
      last && last > line ? last : nil
    end

    # A block's header line and its end line, or just the header for a block on one line, for record_flash: live_loop
    # sends them each time round, with_fx when it starts.
    def block_lines(block, line) = [line, end_line_of(block, line)].compact

    attr_writer :amp
    # how far a thread's next sound is behind the host's clock, in seconds (negative: in good time), as native's
    # time_diff; a trace has no clock, and is never behind
    def behind(p) = @live && @now ? @now - live_time(p) : -1.0

    # The line a thread is at in the program: its fiber's frame there, or, when it has none (a sample's loading
    # thread runs the language's own block), the line it was started from.
    def line_of(p) = @line_lookup ? (SonicPi::Native.line(p.file) || p.spawn_line) : nil

    # ── with_fx (see FxFrame) ─────────────────────────────────────────────

    # A with_fx block begins, inside whatever the thread is in now. Live, it
    # gets its groups and its bus (none left: the block plays without it).
    def open_fx(p)
      f = FxFrame.new(p, p.fx)
      if @live
        f.group = next_node_id
        f.synths = next_node_id
        f.bus = alloc_bus(p.start + p.time)
        f.uid = (@uid += 1)
        f.line = line_of(p)
        f.opened_at = p.start + p.time
        f.hang = hang_from(f.parent, p)
      end
      @fx_open << f
      f
    end

    # The fx is running: from here the block's sounds and threads go into it.
    def enter_fx(p, f, node)
      f.node = node
      f.scope = node.name == "sonic-pi-fx_scope_out"
      f.ref = { t: node.ref[:t], thread: node.ref[:thread], synth: node.name, sa: node.ref[:sa] }
      p.fx = f
    end

    def close_fx(p, f)
      f.block_end = p.wall
      p.fx = f.parent
      @fx_pending << f
      settle_fx
    end

    # A sound the thread made: its thread, and the with_fx block the thread
    # is in of its own, wait for it to end.
    def track(p, node)
      node.job = p.path[0]
      engine_node_made(node)
      @sounds << [(@uid += 1), p, p.fx, node, line_of(p), live_time(p), node.name.end_with?("_player") ? KIND_SAMPLE : KIND_SYNTH, hang_from(p.fx, p)] if @live && !node.frame
      prune_nodes(p.nodes, p.wall) if p.nodes.size > 64
      p.nodes << node
      f = p.fx
      return unless f && f.owner.equal?(p)
      prune_nodes(f.nodes, p.wall) if f.nodes.size > 64
      f.nodes << node
    end

    # What has ended by a thread's wall clock can no longer decide when it or
    # its with_fx is done, which is later still.
    def prune_nodes(nodes, wall) = nodes.reject! { |n| (e = node_end(n)) && e <= wall }
    def prune_threads(threads, wall) = threads.reject! { |c| (e = subtree_end(c)) && e <= wall }

    def node_end(n) = n.frame ? n.frame.node_end : sound_end(n)

    # When a thread is done and every thread it started is too.
    def subtree_end(p)
      return p.subtree_at if p.subtree_at
      t = p.body_end or return nil
      p.nodes.each { |n| e = node_end(n) or return nil; t = e if e > t }
      p.members.each { |c| e = subtree_end(c) or return nil; t = e if e > t }
      p.subtree_at = t
    end

    def fx_free_at(f)
      t = subtree_end(f) or return nil   # the same walk a thread's end takes: its block, its sounds, its threads
      t = f.released_at if f.released_at && f.released_at > t
      f.free_at = t + f.kill_delay
    end

    # Frees every ended block that can be, and again while a free lets an
    # outer one go.
    def settle_fx
      loop do
        freed = @fx_pending.select { |f| fx_free_at(f) }
        break if freed.empty?
        @fx_pending -= freed
        @fx_open -= freed
        freed.each { |f| fx_freed(f) }
      end
    end

    # The free is on the wall clock, which the oracle only nears (a few
    # milliseconds late), so specs match its time within a tolerance. Past a
    # horizon it is not recorded, as the oracle stops before it.
    def fx_freed(f)
      o = f.owner
      t = (f.free_at - o.start).round(6)      # on its job's clock, as a trace's times are
      shown = f.ref && !(@stop_after && t - DEFAULT_SCHED_AHEAD > @stop_after)   # the horizon, in the trace's frame (the oracle's)
      if @live
        at = f.free_at + o.sched_ahead + @time_warp   # heard as its thread's sounds are
        at = f.free_not_before if f.free_not_before && f.free_not_before > at
        @fx_frees << [at, f] if f.group
        @fx_gone << f if f.uid
        # in the trace's frame, as the NRT event below: the page times it by `at`; t and of are the trace's own
        Native.gui(:fx_free, o.uid, at, o.code_job, nil, (t - DEFAULT_SCHED_AHEAD).round(6), trace_ref(f.ref)[:t], f.ref[:thread], f.ref[:synth], f.first_node || f.node.id) if shown
      elsif shown
        # heard at its wall-clock moment: in the trace's frame, less the default schedule-ahead (trace_t)
        @events << { kind: "fx_free", t: (t - DEFAULT_SCHED_AHEAD).round(6), thread: o.id, name: o.name.to_s, synth: f.ref[:synth], of: trace_ref(f.ref) }
      end
    end

    # This runtime's rule, not native's (which leaves a running loop where it is): a
    # live_loop run again from inside another with_fx, or from outside any,
    # moves there. The fx it was in stops waiting for it, the one around the
    # call waits instead, and the loop's own fx (its scope's, and any its
    # body is inside) move with it, so its sound follows.
    #
    # The loop stays where it is, as native's does, in two cases. In both, the move would put a cycle in the parent
    # links of the loop's thread or of the loop's fx:
    # - `caller` is the loop's thread or a thread descended from it (live_loop :a called again in the body of
    #   live_loop :a). loop.parent would be a thread whose ancestors include the loop, and regroup, which recurses
    #   through members, would not return.
    # - `caller` is inside a with_fx block of the loop's. A thread can be there without being descended from the
    #   loop: the live loop that started it owned no fx then (scope_slot had no slot free) and was moved away
    #   afterwards. own.parent = to would set the parent of the loop's outermost fx to that fx or to an fx inside
    #   it.
    def move_loop(loop, caller)
      return if loop.done
      q = caller
      while q
        return if q.equal?(loop)
        q = q.parent
      end
      g = caller.fx
      while g
        return if g.owner.equal?(loop)
        g = g.parent
      end
      own = nil
      from = loop.fx
      while from && from.owner.equal?(loop)
        own = from
        from = from.parent
      end
      to = caller.fx
      return if from.equal?(to)
      # the fx it leaves stops waiting for it; live, its engine group is not freed before the handover out of it is
      # over (fx_freed): freed sooner, it would take the loop's synths group with it, and every sound after would go
      # to a dead node. The record keeps the trace's time.
      @fx_open.each do |f|
        next unless f.members.delete(loop)
        f.subtree_at = nil
        f.released_at = caller.wall if f.released_at.nil? || caller.wall > f.released_at
        f.free_not_before = live_time(caller) + HANDOVER + 0.1 if @live
      end
      # the fx the loop was in through a thread that started it wait for it no longer either
      q = loop.parent
      while q
        q.subtree_at = nil
        q = q.parent
      end
      g = to
      while g && g.owner.equal?(caller)
        g.members << loop
        g.subtree_at = nil   # a loop moved in: the block is not over while it plays
        g = g.parent
      end
      loop.parent.members.delete(loop) if loop.parent
      caller.members << loop
      loop.parent = caller
      loop.parent_uid = caller.uid
      regroup(loop, caller.group)
      own ? own.parent = to : loop.fx = to
      if @live
        into = loop.out_root ? nil : sink(to)
        # When the fx it moves into starts: a Run's sounds, that fx among them,
        # are scheduled sched_ahead out, and moved at once the loop would play
        # into a bus nothing reads until then (a hit cut, the next one lost).
        if own && own.bus && own.node
          place = job_place(loop, caller.start + caller.time)
          handover_fx(own, into, live_time(caller), place, job_bus(place, loop.out, caller.start + caller.time))
          loop.out_moved = false
        end
        Native.gui(:loop_move, caller.uid, live_time(caller), caller.code_job, line_of(caller), caller.time.round(6), caller.beat.round(6), loop.id,
                   to && to.ref && to.ref[:t], to && to.ref && to.ref[:thread], to && to.ref && to.ref[:synth], loop.uid)
      else
        ev = { kind: "loop_move", t: caller.time.round(6), beat: caller.beat.round(6), thread: caller.id, name: caller.name.to_s, loop: loop.id }
        ev[:fx] = trace_ref(to.ref) if to
        @events << ev
      end
      settle_fx
    end

    # The move made inaudible. A loop's sound leaves through its own fx's one
    # node (its scope_out); switching that node's out_bus is a step in the
    # waveform on both sides — the old fx's input cut mid-cycle, the new fx
    # starting mid-cycle with fresh state — heard as a click. So a second
    # scope_out is made in the new place, reading the same bus, and the two
    # cross over in HANDOVER seconds as the new fx starts; then the old node
    # goes, and the loop's synths group moves under the new one, ahead of it,
    # before the fx it was in is freed. The page keys the loop's scope on the
    # node it first saw (first_node), so the slot carries on unbroken.
    HANDOVER = 0.03
    def handover_fx(own, into, at, place, bus)
      out = into ? into.bus : bus
      target = into ? NODE_BASE + into.synths : NODE_BASE + place.synths
      old_node, old_group = own.node, own.group
      group = next_node_id
      node = SynthNode.new(old_node.name, old_node.args, old_node.info, next_node_id, old_node.ref)
      node.frame = own
      engine_node_made(node)
      own.first_node ||= old_node.id
      # the new node now, silent, so a sound the loop makes before the fade finds its place
      Native.g_new(IMMEDIATE, NODE_BASE + group, 1, target)
      Native.s_new(IMMEDIATE, EngineIds.synthdef(node.name), -1, node.name, NODE_BASE + node.id,
                   node.args.merge("in_bus" => own.bus, "out_bus" => out, "amp" => 0.0), 1, NODE_BASE + group)
      Native.n_set(at, -1, NODE_BASE + node.id, { "amp" => (node.args["amp"] || 1.0).to_f, "amp_slide" => HANDOVER })
      Native.n_set(at, -1, NODE_BASE + old_node.id, { "amp" => 0.0, "amp_slide" => HANDOVER })
      later = at + HANDOVER + 0.05
      Native.n_order(later, 0, NODE_BASE + group, NODE_BASE + own.synths)
      Native.n_free(later, NODE_BASE + old_node.id)
      Native.n_free(later, NODE_BASE + old_group)
      own.group = group
      own.node = node
    end

    # ── The audio stream (RT): each sound as the OSC the engine plays ─────
    #
    # Sent as the record is made, for the record's own time. Sonic Pi's node
    # tree: a sound in a with_fx plays into that block's bus from the tail of
    # its synths group; the block's own group is at the tail of the group of
    # whatever it is in (the studio's synths group at the top), with its
    # synths group at its head and the fx after them. Groups and an fx that
    # starts now go at the thread's moment, so they are there before the
    # block's first sound.
    #
    # Nothing plays straight to the speakers. As in Sonic Pi's studio, each
    # run has a bus of its own, its basic_mixer takes that down to 0.3 into
    # the mixer bus, and sonic-pi-mixer (pre_amp, filters, limiter) plays that
    # out. The studio is made once for the engine and stays, as native's does:
    # a Stop fades and frees the runs, never the studio (silence), and a run
    # that is over goes by itself (free_jobs). Only an engine made again has
    # it made again (engine_lost). The tree:
    #
    #   STUDIO_SYNTHS    DYING (the runs a Stop is fading), then the epoch (every run since the last Stop)
    #     a run's group  the group its sounds go in (with_fx blocks' groups inside it), then its basic_mixer
    #   STUDIO_MIXER     sonic-pi-mixer
    NODE_BASE = 10000     # the runtime's node ids, clear of SuperSonic's own
    BUS_FIRST = 66        # the busses fx and runs use, after the mixer's
    STUDIO_SYNTHS = 1001  # the group every run is in
    STUDIO_MIXER = 1000   # the group the studio's mixer is in, after it
    MIXER_NODE = 1002     # sonic-pi-mixer
    DYING = 1003          # the runs a Stop is fading, freed together as the fade ends
    MIXER_BUS = 64        # into sonic-pi-mixer: clear of the engine's outs and ins, which come first and are at most
                          # 48 (the plugin's 32 outs to a host's tracks and its 16 ins from them)
    JOB_MIXER_AMP = 0.3   # Lang::Sound#job_mixer's
    JOB_FREE_DELAY = 1.0  # a run that is over goes this long after its last sound: native fades its mixer for a second first

    # The studio, before the engine's first sound: once, however many Stops there are.
    def ensure_studio(now)
      return if @studio
      @studio = true
      structure do
        Native.g_new(studio_time(now), STUDIO_SYNTHS, 0, 0)
        Native.g_new(studio_time(now), STUDIO_MIXER, 3, STUDIO_SYNTHS)
        Native.g_new(studio_time(now), DYING, 0, STUDIO_SYNTHS)
        Native.s_new(studio_time(now), EngineIds.synthdef("sonic-pi-mixer"), -1, "sonic-pi-mixer", MIXER_NODE,
                     { "in_bus" => MIXER_BUS, "amp" => @volume.to_f, "pre_amp" => @drive.to_f }, 0, STUDIO_MIXER)
      end
    end

    # What is sent inside the block is structure (Native.structure): nodes this scheduler records as made and names
    # again later (@studio, @epoch, a Job's group and mixer). A host holding sounds back for a load drops them on a
    # Stop, and must not drop these, or a later message names a node the engine never had.
    def structure
      Native.structure(true)
      yield
    ensure
      Native.structure(false)
    end

    # The studio's mixer set from a program (set_volume!, set_drive!): at the thread's moment, as native's node_ctl
    # is, or at once (now). A studio not made yet is made with the values.
    def mixer_set(p, opts, now = false)
      return unless @live && @studio
      at = now ? IMMEDIATE : audio_time(p)
      Native.n_set(at, -1, MIXER_NODE, opts)
      @out_mixers.each_value { |(node, _)| Native.n_set(at, -1, NODE_BASE + node, opts) }
    end

    # Volume and Drive from the host's dials, as native's reach its server (/mixer-output-volume, /mixer-drive): at
    # once, held to the dials' ranges (Volume 0 to 1, Drive a gain of 0.25 to 4). A value that is no number changes
    # nothing.
    def host_volume=(v)
      v = v.to_f
      return unless v.finite?
      @volume = v.clamp(0.0, 1.0)
      mixer_set(nil, { "amp" => @volume }, true)
    end

    def host_drive=(gain)
      gain = gain.to_f
      return unless gain.finite?
      @drive = gain.clamp(0.25, 4.0)
      mixer_set(nil, { "pre_amp" => @drive }, true)
    end

    # The mixer's other controls from a program (set_mixer_control!). Unlike Volume and Drive they are not held for a
    # studio made later, so the studio is made first if nothing has sounded yet: the controls then hold for the run's
    # first sound.
    def mixer_control(p, opts, now = false)
      return unless @live
      ensure_studio(now)
      @mixer_opts.update(opts)
      mixer_set(p, opts, now)
    end

    # The mixer's controls as it is made (reset_mixer!): native's defaults (runtime/data, from its MainMixer), but
    # Volume and Drive where the dials and set_volume!/set_drive! left them, and not the two switches set_mixer_control!
    # does not set (force_mono, invert_stereo: native's preferences). Native's sends all of its defaults, so Volume and
    # Drive go back to 100% there, behind the dials.
    MIXER_NOT_RESET = %i[force_mono invert_stereo amp pre_amp].freeze
    def mixer_reset(p)
      opts = {}
      Data::MIXER.each { |k, v| opts[k.to_s] = v.to_f unless MIXER_NOT_RESET.include?(k) }
      opts["amp"] = @volume.to_f
      opts["pre_amp"] = @drive.to_f
      mixer_control(p, opts)
    end

    # The place in the engine of a thread's run, made before the run's first sound: its group, at the tail of the
    # epoch's, holding the group its sounds go in and then its basic_mixer, on a bus of its own. A thread's run is
    # the one it began in, wherever it has moved since, as a thread's job is natively.
    def job_place(p, now)
      id = p.path[0]
      j = @jobs[id]
      unless j
        # an engine made again under a run still going (engine_lost with no Stop): that run is kept to the next Stop
        j = @jobs[id] = Job.new(id)
        j.hold_until = Float::INFINITY
      end
      return j if j.group
      ensure_studio(now)
      bus = alloc_bus(now) or raise "All busses allocated - unable to create audio bus for job"
      j.bus = bus
      structure do
        unless @epoch
          @epoch = next_node_id
          Native.g_new(studio_time(now), NODE_BASE + @epoch, 1, STUDIO_SYNTHS)
        end
        j.group = next_node_id
        j.synths = next_node_id
        j.mixer = next_node_id
        Native.g_new(studio_time(now), NODE_BASE + j.group, 1, NODE_BASE + @epoch)
        Native.g_new(studio_time(now), NODE_BASE + j.synths, 0, NODE_BASE + j.group)
        Native.s_new(studio_time(now), EngineIds.synthdef("sonic-pi-basic_mixer"), -1, "sonic-pi-basic_mixer", NODE_BASE + j.mixer,
                     { "in_bus" => bus, "out_bus" => MIXER_BUS, "amp" => JOB_MIXER_AMP }, 1, NODE_BASE + j.group)
      end
      j
    end

    # A run is over once every thread of it is, its sounds and fx included, wherever they sounded; JOB_FREE_DELAY
    # later its group goes with everything in it, and its bus comes back. Seen as the host ticks: a run over while
    # nothing ticks goes at the next tick, or with the next Stop.
    def free_jobs(now)
      @jobs.delete_if do |_, j|
        unless j.free_at
          e = job_end(j) or next false
          e = j.hold_until if j.hold_until && j.hold_until > e
          j.free_at = e + JOB_FREE_DELAY + (@time_warp > 0 ? @time_warp : 0.0)
        end
        next false if j.free_at > now
        if j.group
          Native.n_free(IMMEDIATE, NODE_BASE + j.group)
          release_bus(j.bus, now)
          j.outs.each_value { |(_, bus)| release_bus(bus, now) }
        end
        true
      end
    end

    # When a run's last thread is over, or nil while one is not. A thread that is over is let go of, its end kept.
    def job_end(j)
      threads = j.threads
      going = []
      i = 0
      n = threads.size
      while i < n
        p = threads[i]
        i += 1
        e = thread_end(p)
        if e
          j.ended = e if e > j.ended
        else
          going << p
        end
      end
      threads.replace(going) if going.size < n
      going.empty? ? j.ended : nil
    end

    # When a thread is over: its own code, and every sound and fx it made (subtree_end without the threads it
    # started, which are its run's threads too), or nil while it is not.
    def thread_end(p)
      t = p.body_end or return nil
      p.nodes.each { |n| e = node_end(n) or return nil; t = e if e > t }
      t
    end

    # Something is still leaving a run's place until `at` (a live_audio moved on to another run's): the run is not
    # freed before then.
    def hold_job(id, at)
      j = @jobs[id] or return
      j.hold_until = at if j.hold_until.nil? || at > j.hold_until
    end
    BUS_LAST = 1024       # as many as web/sonic_pi.js boots SuperSonic with
    FREE_LEAD = 1.0       # an fx's free leaves this long before it is due

    # the buffer a sound names by its file: a player's sample (buf), or the random stream a synth tosses its coins
    # with (rand_buf, which no player takes). The host sends it as its number, and the sound waits for it to load.
    def audio_buffer(args)
      file = args["buf"] || args[:buf] || args["rand_buf"] || args[:rand_buf]
      file.is_a?(String) ? EngineIds.buffer(file) : -1
    end

    # The block whose bus a sound goes into: the nearest that has one.
    def sink(f)
      f = f.parent while f && !f.bus
      f
    end

    # The block a thread's sound goes into. A thread with an out: of its own (a live loop's, and the threads it
    # starts) plays into the blocks opened inside it, and past any around it: out: is where its sound leaves, as a
    # sound_out_stereo fx inside the loop would have it.
    def sink_of(p)
      root = p.out_root
      f = p.fx
      while f
        return nil if root && !started_by?(f.owner, root)
        return f if f.bus || !@live   # a trace has no busses
        f = f.parent
      end
      nil
    end

    # a thread is `root`, or one started inside it
    def started_by?(q, root)
      q = q.parent while q && !q.equal?(root)
      !q.nil?
    end

    # ── out: (a live loop's) ──────────────────────────────────────────────
    #
    # The host's stereo outputs, each named by the left of its two channels, as a DAW lists a plugin's (1/2, 3/4,
    # 5/6) and as sound_out_stereo's output: has them: 1 the main pair, 3 the engine's channels 3 and 4. Each one in use has a sonic-pi-mixer of its own after the studio's, so a loop sounds the same
    # on whichever it leaves by: the limiter, the filters, Volume and Drive, and what set_mixer_control! sets, which
    # reach every one. Only the limiter's scope is the main pair's alone. A run has a basic_mixer into each it has
    # sounded on, at the 0.3 it has into the main pair's, and a Stop fades them all. A mixer is made at an output's
    # first sound and stays with the studio.

    # How many output channels the host has (a browser 2, the plugin 32).
    def outputs=(channels)
      @outputs = channels.to_i.clamp(2, MIXER_BUS)
    end

    def output?(n) = n + 1 <= @outputs

    # A live loop's out: as it is defined (Language#live_loop): nil leaves it where its parent's sound goes.
    def loop_out(loop, n)
      root = n ? loop : (loop.parent && loop.parent.out_root)
      n ||= loop.parent ? loop.parent.out : 1
      loop.out_moved = true unless loop.out == n && loop.out_root.equal?(root)
      loop.out = n
      loop.out_root = root
    end

    # A redefined loop whose out: changed, and which move_loop did not move: its fx crosses over to the new output,
    # as it does to a new with_fx.
    def reroute_loop(loop, caller)
      return unless loop.out_moved
      loop.out_moved = false
      return unless @live && !loop.done
      own = nil
      f = loop.fx
      while f && f.owner.equal?(loop)
        own = f
        f = f.parent
      end
      return unless own && own.bus && own.node
      now = caller.start + caller.time
      place = job_place(loop, now)
      handover_fx(own, sink_of_frame(loop, f), live_time(caller), place, job_bus(place, loop.out, now))
    end

    def sink_of_frame(loop, f) = loop.out_root ? nil : sink(f)

    # The bus a run's sound leaves by for an output: its own, or one with a basic_mixer into that output's mixer.
    def job_bus(j, n, now)
      return j.bus if n == 1
      had = j.outs[n]
      return had[1] if had
      into = out_mixer_bus(n, now) or return j.bus
      bus = alloc_bus(now) or return j.bus
      mixer = next_node_id
      structure do
        Native.s_new(studio_time(now), EngineIds.synthdef("sonic-pi-basic_mixer"), -1, "sonic-pi-basic_mixer", NODE_BASE + mixer,
                     { "in_bus" => bus, "out_bus" => into, "amp" => JOB_MIXER_AMP }, 1, NODE_BASE + j.group)
      end
      j.outs[n] = [mixer, bus]
      bus
    end

    # The bus into an output's mixer, made now if this is the output's first sound. Its bus is the studio's, as
    # MIXER_BUS is: not one a Stop gives back.
    def out_mixer_bus(n, now)
      had = @out_mixers[n]
      return had[1] if had
      return nil if @next_bus + 1 >= BUS_LAST
      bus = @next_bus
      @next_bus += 2
      node = next_node_id
      opts = { "in_bus" => bus, "out_bus" => n - 1, "pre_limiter_scope_num" => -1 }
      opts.update(@mixer_opts)
      opts["amp"] = @volume.to_f
      opts["pre_amp"] = @drive.to_f
      structure do
        Native.s_new(studio_time(now), EngineIds.synthdef("sonic-pi-mixer"), -1, "sonic-pi-mixer", NODE_BASE + node, opts, 1, STUDIO_MIXER)
      end
      @out_mixers[n] = [node, bus]
      bus
    end

    # The time for a message that goes at a thread's moment rather than a
    # schedule-ahead after it (a block's groups, an fx that starts now, a
    # loop moving): immediately (0 is OSC's "immediately", host/sp_host.c),
    # as Sonic Pi sends them. Stamped with the thread's moment they would
    # reach the engine a few milliseconds after it and every one count as
    # late, a with_fx inside a live_loop adding a few each time round.
    # Immediate bundles run in the order they arrive, so a move still
    # follows the groups it moves into.
    IMMEDIATE = 0.0
    def studio_time(_now) = IMMEDIATE

    # A sound's time on the wire: a schedule-ahead after its thread's moment, or, for a thread that asked for real
    # time (use_real_time, with_real_time: no schedule-ahead), immediately. Its moment is now: stamped with it, the
    # bundle would reach the engine a moment after and every note count as late (a docs keyboard's, a MIDI
    # controller's), so the count would not say when something really is late. It sounds the same: at once.
    def audio_time(p) = p.sched_ahead.zero? ? IMMEDIATE : live_time(p)

    def alloc_bus(now)
      i = @busses.index { |(_, from)| from <= now }
      if i
        bus = @busses.delete_at(i)[0]
      else
        return nil if @next_bus + 1 >= BUS_LAST
        bus = @next_bus
        @next_bus += 2
      end
      @bus_used[bus] = true
      bus
    end

    # a bus back for use once its node is gone: `from`, when the free reaches the engine
    def release_bus(bus, from)
      return unless bus && @bus_used.delete(bus)
      @busses << [bus, from]
    end

    def audio_s_new(p, h, node, frame = nil)
      synth = h[:synth]
      args = h[:args]
      now = p.start + p.time
      job = job_place(p, now)
      into = sink_of(p)
      out = into ? into.bus : job_bus(job, p.out, now)
      target = into ? NODE_BASE + into.synths : NODE_BASE + job.synths
      if frame
        return unless frame.bus
        Native.g_new(studio_time(now), NODE_BASE + frame.group, 1, target)
        Native.g_new(studio_time(now), NODE_BASE + frame.synths, 0, NODE_BASE + frame.group)
        Native.s_new(h[:now] ? studio_time(now) : audio_time(p), EngineIds.synthdef(synth), audio_buffer(args), synth, NODE_BASE + node,
                     args.merge("in_bus" => frame.bus, "out_bus" => out), 1, NODE_BASE + frame.group)
      else
        # inside a block, at the tail of its synths; outside any, at the head of its run's
        Native.s_new(audio_time(p), EngineIds.synthdef(synth), audio_buffer(args), synth, NODE_BASE + node, args.merge("out_bus" => out), into ? 1 : 0, target)
      end
    end

    def audio_n_set(p, node, args)
      return unless args.is_a?(Hash)
      Native.n_set(audio_time(p), audio_buffer(args), NODE_BASE + node.id, args)
    end

    def audio_n_free(p, node)
      Native.n_free(audio_time(p), NODE_BASE + node.id)
    end

    # Frees due within the lead leave, and their busses come back once the
    # free has reached the engine.
    def send_fx_frees(now)
      due, @fx_frees = @fx_frees.partition { |(at, _)| at - FREE_LEAD <= now }
      due.each do |(at, f)|
        Native.n_free(at, NODE_BASE + f.group)
        release_bus(f.bus, at)
      end
      nodes, @node_frees = @node_frees.partition { |(at, _)| at - FREE_LEAD <= now }
      nodes.each { |(at, id)| Native.n_free(at, NODE_BASE + id) }
    end

    def free_fx_now(f, now = @now || 0.0)
      return unless @live && f.group
      f.gone_at = now
      Native.n_free(0.0, NODE_BASE + f.group)
      release_bus(f.bus, 0.0)
    end

    # A sample freed: the page hears of it, and the engine lets its buffer go.
    def sample_freed(p, file)
      rt_record(p, { kind: "sample_free", path: file })
      return unless @live
      n = EngineIds.free_buffer(file)
      Native.host("/sonic-pi/sample_free", n, file) if n
    end

    # The latest value set for one of these addresses strictly before this
    # thread's moment (Sonic Pi's time state).
    def get_event(p, addresses)
      @history.before(p.key, addresses)
    end

    # run_code: the code as a job of its own, starting at the caller's moment.
    def run_code(lang, code, from)
      saved = @current
      @next_job ||= 1
      id = @next_job
      @next_job += 1
      file = "run_code-#{id}"
      remember_source(file, code)
      start_job_process(id, from.start + from.time, file) { lang.instance_eval(read_run_code(file, code), file, 1) }
      @current = saved
      SonicPi.current_process = saved
      SonicPi::Rand.current = saved ? saved.rand : nil
      id
    end

    def record_load(p, path)
      if @live
        Native.gui(:sample_load, p.uid, live_time(p), p.code_job, line_of(p), p.time.round(6), p.beat.round(6), path)
        EngineIds.buffer(path)
      else
        @events << { kind: "sample_load", t: p.time.round(6), beat: p.beat.round(6), thread: p.id, name: p.name.to_s, path: path }
      end
    end

    # live_audio (lang_more.rb): a synth that lasts until stopped, one a name, kept across runs. Its place is the fx
    # it sounds into (none: the run's bus).
    def live_place(p) = sink_of(p)

    # Called again from another place, it moves there rather than starting over, as native's trigger_live_synth does:
    # its out_bus set to the new place's with the opts of the call, and the node put among that place's synths. The fx
    # it leaves may end once it has gone.
    def live_move(p, node, place, args)
      end_sound(node, p.start + p.time + p.sched_ahead)
      into = place && place.ref
      unless @live
        ev = { kind: "live_move", t: trace_t(p), beat: p.beat.round(6), thread: p.id, name: p.name.to_s, synth: node.name, of: trace_ref(node.ref), args: args }
        ev[:fx] = trace_ref(into) if into
        @events << ev
        return
      end
      Native.gui(:live_move, p.uid, live_time(p), p.code_job, line_of(p), p.time.round(6), p.beat.round(6), node.name, node.ref[:t], node.ref[:thread], node.id, args,
                 into && into[:t], into && into[:thread], into && into[:synth], p.sched_ahead.zero?)
      at = audio_time(p)
      job = job_place(p, p.start + p.time)   # outside any fx: into the caller's run, which has it from now on
      hold_job(node.job, at + GROUP_FREE_GRACE) if node.job && node.job != job.id   # the run it leaves keeps it until it has gone
      bus = place ? place.bus : job_bus(job, p.out, p.start + p.time)
      Native.n_set(at, -1, NODE_BASE + node.id, args.merge("out_bus" => bus.to_f))
      Native.n_order(at, place ? 1 : 0, NODE_BASE + (place ? place.synths : job.synths), NODE_BASE + node.id)
    end

    # The page opens the sound card's input (getUserMedia) for live_audio: this many channels, from input 1
    # A trace has no event for it, as the oracle's has none.
    def record_audio_in(p, channels)
      Native.host("/sonic-pi/audio-in", channels, "") if @live
    end

    # A synthdef from a URL (load_synthdef): the page fetches it and hands it to the engine (sonic_pi.js)
    def record_synthdef_load(p, url)
      if @live
        Native.host("/sonic-pi/synthdef-url", 0, url)
      else
        @events << { kind: "synthdef_load", t: p.time.round(6), beat: p.beat.round(6), thread: p.id, name: p.name.to_s, url: url }
      end
    end

    # Output and log lines share Sonic Pi's message path, whose run time is
    # rounded to four places for the GUI.
    def output_line(p, text)
      if @live
        Native.gui(:output, p.uid, live_time(p), p.code_job, line_of(p), p.time.round(4), text)
      else
        @output << { t: p.time.round(4), thread: p.id, name: p.name.to_s, text: text }
      end
    end

    def log_line(p, text)
      if @live
        Native.gui(:log, p.uid, live_time(p), p.code_job, line_of(p), p.time.round(4), text)
      else
        @log << { t: p.time.round(4), thread: p.id, name: p.name.to_s, text: text }
      end
    end

    # a run's code by its file (run-3), for the column of a syntax error in it (record_error); the last few only.
    # Kept here, not in a wrapper round the eval: code evaluated from a string sees the locals of the method that
    # evaluates it, so a wrapper's own names (at, e) would become the program's.
    def remember_source(file, code)
      return unless @live
      (@sources ||= {})[file] = code
      @sources.delete(@sources.keys.first) while @sources.size > 16
    end

    # Keeps the lines of each statement of a run's code by its file, for flash_here; the last few runs only.
    # `code` is the text as it is compiled, after the PreParser. Native.statement_lines reads the statements from
    # the compiler's parser (mrbgems/sonic-pi-core).
    def remember_statements(file, code)
      return unless @live
      (@statements ||= {})[file] = Native.statement_lines(code)
      @statements.delete(@statements.keys.first) while @statements.size > 16
    end

    # run_code's text as it is compiled. A separate method, so that the evaluated code sees none of these locals
    # (remember_source).
    def read_run_code(file, code)
      text = SonicPi::PreParser.preparse(code)
      remember_statements(file, text)
      text
    end

    def record_error(p, e, file = p.file)
      line = -1
      (e.backtrace || []).each do |l|
        l = l.split(" ")[0] || ""
        l = l.split("] ")[-1]
        next unless l.start_with?(file + ":")
        line = l[(file.size + 1)..].split(":")[0].to_i
        break
      end
      message = e.message.split("\n")[0].to_s.strip
      # the preparser's refusal names the line in its words ("… (line 3)"): the error card points at it
      line = $1.to_i if e.is_a?(SonicPi::PreParser::PreParseError) && e.message =~ /\(line (\d+)\)/
      # mruby's eval says a syntax error's line only; its parser has the column too, which the error card's caret needs:
      # "line 4: …" becomes "line 4:54: …" (1-based)
      if @live && e.is_a?(SyntaxError) && (src = @sources && @sources[file]) && (at = Native.syntax_at(src))
        message = message.sub(/line \d+: /, "line #{at[0]}:#{at[1]}: ")
      end
      if e.is_a?(NameError)                   # the interpreter's wording, cut to the name (see the oracle harness)
        cut = message.index(" for ")
        message = message[0, cut] if cut
        message = message.tr("`", "'")
      end
      if @live
        # an opt that broke a rule carries the rule itself (SonicPi::OptError): the error card says it in its own
        # words and can offer a value that would do, rather than reading this sentence back apart
        Native.gui(:error, p.uid, live_time(p), p.code_job, line, e.class.name, message,
                   e.is_a?(SonicPi::OptError) ? e.fault : nil)
      else
        @errors << { class: e.class.name, message: message, line: line, thread: p.id, name: p.name.to_s }
      end
    end
  end
end
