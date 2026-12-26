# SPDX-License-Identifier: AGPL-3.0-or-later
# The runtime as an adapter for scripts/check.rb: runs a program and gives
# back its trace as JSON. The same code serves the CLI (bin/trace.rb) and the
# wasm host (host/sp_host.c).
module SonicPi
  class << self
    attr_accessor :current_lang
  end

  class Adapter
    # Within one thread, order is the program's own; across threads at one
    # instant the thread's path decides (as the oracle's trace does). An fx's
    # free comes after what its thread did at that instant: it is made on the
    # wall clock, which is behind.
    def self.ordered(items)
      items.each_with_index.sort_by { |e, i| [e[:t], e[:thread].to_s, e[:kind] == "fx_free" ? 1 : 0, i] }.map { |e, _| e }
    end

    # A spec's runs, as [seconds after the first, its program]: a line `# run again at N` begins the next
    # (specs/README.md "Run again").
    AGAIN = "# run again at "
    def self.runs(code)
      runs = [[0.0, ""]]
      code.each_line do |l|
        runs << [l[AGAIN.size..].to_f, ""] if l.start_with?(AGAIN)
        runs.last[1] << l
      end
      runs
    end

    # max_time: how far into logical time a program that never ends is
    # traced; max_events: the cap on a thread that never sleeps.
    def self.trace(code, file, max_time = 30.0, max_events = 20000)
      SonicPi::Samples.start_run!
      SonicPi.link_bpm = 60.0
      SonicPi.link_origin = nil
      SonicPi.link_anchor = nil
      SonicPi.link_playing = SonicPi.link_playing_since = nil
      SonicPi.link_ahead = nil
      SonicPi.sched_ahead = nil
      SonicPi.live_audio_nodes&.clear
      sched = SonicPi::Scheduler.new
      sched.max_time = max_time
      sched.max_events = max_events
      # A spec may give a horizon in its leading comments: `# horizon: 2.001`.
      code.split("\n").each do |l|
        break unless l.start_with?("#")
        sched.stop_after = l[10..].to_f if l.start_with?("# horizon:")
      end
      lang = SonicPi::Language.new(sched)
      was = SonicPi.current_lang
      SonicPi.current_lang = lang
      # the preparser refuses a program before any of it runs, as native's does: the run's own error, no thread's
      begin
        runs = runs(code).map { |at, text| [at, SonicPi::PreParser.preparse(text)] }
      rescue SonicPi::PreParser::PreParseError => e
        return trace_refused(e)
      end
      sched.run(lang, SonicPi::Rand.tables, file, runs) { |text| lang.instance_eval(text, file, 1) }
      SonicPi.current_lang = was
      errors = sched.errors.sort_by { |e| [e[:line].to_i, e[:thread], e[:class]] }
      JSON.generate({ events: ordered(sched.events), errors: errors, output: ordered(sched.output), log: ordered(sched.log) })
    end

    # The trace of a program refused before any of it ran: `error` as the run's error, in no thread, and nothing
    # else. trace calls it with the PreParser's error. sp_trace (sp_host.c) calls it with the exception
    # mrb_str_new_cstr raised when the program's text could not be a String: ArgumentError for a text of 1,048,576
    # bytes or more (mruby's MRB_STR_LENGTH_MAX).
    def self.trace_refused(error)
      refusal = { class: error.class.name, message: error.message.split("\n")[0].strip, line: -1, thread: "0", name: "" }
      JSON.generate({ events: [], errors: [refusal], output: [], log: [] })
    end
  end

  # RT: one language and one scheduler for a whole session, ticked by the
  # host's clock; every record leaves as OSC as it is made (host/sp_host.c).
  # Runs are jobs: a new Run does not stop the last, and its live_loops
  # take over the running ones by name, as in Sonic Pi.
  module Live
    class << self
      def boot_native
        SonicPi::Samples.start_run!         # a session starts with nothing loaded
        SonicPi.link_bpm = 60.0
        SonicPi.link_origin = nil
        SonicPi.link_anchor = nil
        SonicPi.link_playing = SonicPi.link_playing_since = nil
        SonicPi.link_ahead = nil
        SonicPi.sched_ahead = nil
        SonicPi.live_audio_nodes&.clear     # an engine just made has none of them
        @sched = SonicPi::Scheduler.new
        @sched.live = true
        @lang = SonicPi::Language.new(@sched)
        SonicPi.current_lang = @lang
        @runs = 0
      end

      # a run, in a group (0: none in particular): the cards' runs share one, a buffer's another (Scheduler#stop_group)
      def run(code, now, group = 0)
        file = "run-#{@runs += 1}"
        @sched.remember_source(file, code)
        @sched.start_job(@lang, SonicPi::Rand.tables, now, file, group) { @lang.instance_eval(text_to_run(file, code), file, 1) }
      end

      # The run of a program whose text could not be a String. sp_run and sp_run_group (sp_host.c) call it with the
      # exception mrb_str_new_cstr raised: ArgumentError for a text of 1,048,576 bytes or more (mruby's
      # MRB_STR_LENGTH_MAX). The job starts and ends with that error, so a host reports it as it reports an error
      # in a program.
      def run_refused(error, now, group = 0)
        file = "run-#{@runs += 1}"
        @sched.start_job(@lang, SonicPi::Rand.tables, now, file, group) { raise error }
      end

      # A run's text as it is compiled: after the PreParser, with each written list wrapped in __w(site, ...) by
      # Written.stamp (run_code's text is not stamped: its lines are not the page's). Also keeps the lines of the
      # run's statements for the line flashes. A separate method, so that the evaluated code sees none of these
      # locals.
      def text_to_run(file, code)
        text = SonicPi::PreParser.preparse(code)
        @sched.remember_statements(file, text)
        SonicPi::Written.stamp(file, text)
      end

      def tick(now) = @sched.step(now)
      # the page's Link strip: the tempo (changing at `at`, as it sounds) and the global time warp (seconds)
      def set_link_bpm(bpm, at) = @sched.set_link_bpm(bpm, at)
      # the session's timeline as the host keeps it (a plugin's DAW): `beat` sounds at `at`, at `bpm` from there on
      def set_link_grid(bpm, at, beat) = @sched.set_link_grid(bpm, at, beat)
      # whether the host plays, at `now`; and when it does, the moment it began to (nil: too long ago to say)
      def set_link_playing(playing, now, since) = @sched.set_link_playing(playing, now, since)
      # a cue from outside (MIDI in): its address, its values as "60,100", at `now` on the session's clock, and the
      # time on that clock it happened at (Scheduler#cue_time)
      def external_cue(address, vals, now, arrived) = @sched.external_cue(address, host_values(vals), now, arrived)
      # what a game controller did, as the engine said it (its address and values, tagged as a cue's are): each cue it
      # names, in order, as a cue from outside. Which cues those are is said once for every Sonic Pi, in the server's
      # gamepad_cues.rb, compiled in here as it is (scripts/build-runtime.sh)
      def gamepad_in(address, vals, now)
        GamepadCues.from(address, host_values(vals)).each { |cue| @sched.external_cue(cue[0], cue[1], now) }
      end
      # a host cue's values, each tagged with its kind (web/live-core.js cue): i an integer, f a float, b a boolean,
      # s a string, a unit separator between them
      def host_values(vals)
        vals.to_s.split("\x1f").map do |v|
          x = v[1..] || ""
          case v[0]
          when "i" then x.to_i
          when "f" then x.to_f
          when "b" then x == "1"
          else x
          end
        end
      end
      # The Global Time Warp in seconds, held to Scheduler::TIME_WARP_MIN..TIME_WARP_MAX; a value that is not a finite
      # number is 0. (mruby's clamp takes the two ends, not a Range.)
      def time_warp=(seconds)
        w = seconds.to_f
        @sched.time_warp = w.finite? ? w.clamp(Scheduler::TIME_WARP_MIN, Scheduler::TIME_WARP_MAX) : 0.0
      end
      def time_warp = @sched.time_warp
      # the page's Volume (0 to 1) and Drive (a gain, 1 leaving the mix as it is): the studio's mixer at once
      def volume=(v)
        @sched.host_volume = v
      end
      def drive=(gain)
        @sched.host_drive = gain
      end
      # how many output channels the host has: a live loop's out: reaches the stereo pairs of them
      def outputs=(channels)
        @sched.outputs = channels
      end
      # the host lost this much time: the schedule moves on by it
      def hold(seconds) = @sched.hold(seconds.to_f)
      def stop_all = @sched.stop_all
      # after a Stop, once the host has emptied the engine's schedule: the runs fade out and go (Scheduler#silence)
      def silence(fade, since, now) = @sched.silence(fade.to_f, since.to_f, now.to_f)
      # the engine was made again: nothing made in the old one is in it (Scheduler#engine_lost)
      def engine_lost = @sched.engine_lost
      # a report from the engine about one of its nodes, at the time the engine wrote it (Scheduler#node_event)
      def node_event(kind, id, at) = @sched.node_event(kind, id, at)
      # whether a sound is over when the engine reports its end (Scheduler#sound_end)
      def follow_node_reports(on) = @sched.follow_node_reports = on
      # the node the runtime made with this id in the engine, until the engine reports its end
      def engine_node(id) = @sched.engine_node(id)
      def stop_job(id) = @sched.stop_job(id)
      def stop_group(group, fade, now) = @sched.stop_group(group, fade, now)
      def group_under(group, parent) = @sched.group_under(group, parent)
      def stop_subtree(uid, fade, now) = @sched.stop_subtree(uid, fade, now)
      def stop_run(id, fade, now) = @sched.stop_run(id, fade, now)
      def process_table(now) = @sched.process_table(now)
      def table_changes_at(now) = @sched.table_changes_at(now)

      def stop_after=(seconds)
        @sched.stop_after = seconds
      end
      def idle? = @sched.idle?
    end
  end

  # Just enough JSON to print a trace.
  module JSON
    def self.generate(v)
      case v
      when Hash then "{" + v.map { |k, x| "#{generate(k.to_s)}:#{generate(x)}" }.join(",") + "}"
      when Array then "[" + v.map { |x| generate(x) }.join(",") + "]"
      when String then '"' + v.gsub("\\") { "\\\\" }.gsub('"') { '\\"' }.gsub("\n") { "\\n" }.gsub("\t") { "\\t" } + '"'
      when Float then (v.nan? || v.infinite?) ? "null" : FloatFormat.to_s(v)
      when nil then "null"
      when true, false then v.to_s
      when Integer then v.to_s
      when Symbol then generate(v.to_s)
      else generate(v.to_s)
      end
    end
  end
end
