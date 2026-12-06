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

require_relative "./setup_test"
require "json"
require "rbconfig"
require "socket"
require "stringio"
require "tmpdir"
require_relative "../lib/sonicpi/daemon/process_booter"
require_relative "../lib/sonicpi/engine_secret"
require_relative "./mix/lib/mix_engine"

# How the daemon stops SuperSonic, and what becomes of SuperSonic when the
# daemon is gone.
#
# Until 5.1 the daemon closed SuperSonic's stdin once the secret was written,
# and stopped it with TERM and then KILL. Windows has no TERM, so there the
# engine was always killed outright, without closing its audio device. And a
# daemon that died itself (a crash, a force quit) left the engine running with
# nothing behind it, holding the device and its ports.
#
# From 5.1 the daemon starts SuperSonic with --exit-when-stdin-closes and keeps
# that stdin open. Closing it stops the engine, on every platform, and the
# system closes it when the daemon's process ends, however it ends.
module SonicPi
  class DaemonProcessBooterTester < Minitest::Test
    RUBY = RbConfig.ruby
    # What SuperSonic does with --exit-when-stdin-closes: reads the first line
    # (the secret), then reads its stdin to the end and stops by itself.
    STOPS_WHEN_STDIN_ENDS = 'STDOUT.sync = true; STDIN.gets; puts "up"; STDIN.read; puts "stdin ended"; exit 0'
    # A process that takes no notice of its stdin: only a signal stops it.
    IGNORES_STDIN = 'STDOUT.sync = true; puts "up"; sleep'
    LAUNCHER = File.expand_path("lib/booter_launcher.rb", __dir__)

    # Started as SupersonicBooter is: a line written to its stdin, which is
    # then kept open.
    class KeptOpen < Daemon::ProcessBooter
      def initialize(cmd, args, log_path, grace: nil, stdin_line: "the secret\n")
        @stdin_line = stdin_line
        @keep_stdin_open = true
        @grace = grace
        super(cmd, args, log_path, true, nil, false)
      end

      def stdin_close_grace
        @grace || super
      end

      def exit_status
        @wait_thr.value
      end
    end

    # Started as SpiderBooter is: its stdin closed once its line is written.
    class Closed < Daemon::ProcessBooter
      def initialize(cmd, args, log_path)
        @stdin_line = "the secret\n"
        super(cmd, args, log_path, true, nil, false)
      end
    end

    def setup
      @dir = Dir.mktmpdir("booter")
      @daemon_log = StringIO.new
      Daemon::Util.log_to(@daemon_log)
      @booters = []
      @pids = []
    end

    def teardown
      @booters.each { |b| Process.kill("KILL", b.pid) rescue nil }
      @pids.each { |pid| Process.kill("KILL", pid) rescue nil }
      Daemon::Util.log_to(nil)
      FileUtils.remove_entry(@dir) rescue nil
    end

    def kept_open(code, grace: nil)
      b = KeptOpen.new(RUBY, ["-e", code], File.join(@dir, "kept-#{@booters.size}.log"), grace: grace)
      @booters << b
      assert wait_until(20) { b.log.include?("up") }, "the process never printed \"up\": #{b.log.inspect}"
      b
    end

    # Whether a process is running. On Windows the list from tasklist is read:
    # Process.kill(0, pid) goes on answering yes there for a process that has
    # ended, for as long as any other process holds a handle to it, and a
    # process started after it does (seen on Windows 11, 3 December 2026).
    # Elsewhere Process.kill(0, pid) answers yes for a process that has exited
    # until something waits for it, so its state is read too.
    def running?(pid)
      return `tasklist /FI "PID eq #{pid}" /FO CSV /NH`.include?(%("#{pid}")) if Daemon::Util.os == :windows
      Process.kill(0, pid)
      !exited?(pid)
    rescue Errno::ESRCH
      false
    rescue Errno::EPERM
      true
    end

    # Whether the process has exited and nothing has waited for it yet: state Z.
    # Linux gives the state in /proc/<pid>/stat, after the command's closing
    # bracket. Elsewhere ps gives it. No state at all means its entry went
    # between Process.kill and here.
    def exited?(pid)
      stat = "/proc/#{pid}/stat"
      state = File.exist?(stat) ? File.read(stat).rpartition(")").last.split.first : `ps -o stat= -p #{pid}`.strip[0]
      state.nil? || state == "Z"
    rescue SystemCallError
      true   # its entry went as it was read
    end

    # A process that has exited is not running, whether or not anything has
    # waited for it. An orphan is waited for by the process that adopts it. In a
    # container whose first process is not an init (docker run ... sleep infinity,
    # which is how CI builds the Debian package) nothing waits for it: it stays in
    # the process table, and Process.kill(0, pid) goes on answering yes.
    def test_a_process_that_has_exited_and_not_been_waited_for_is_not_running
      skip "Windows has no fork" if Daemon::Util.os == :windows
      pid = fork { exit!(0) }
      assert wait_until(5) { !running?(pid) }, "the process has exited, and running? still answers yes for it"
    ensure
      Process.wait(pid) rescue nil
    end

    def test_a_process_kept_open_runs_until_kill_closes_its_stdin_and_then_stops_by_itself
      b = kept_open(STOPS_WHEN_STDIN_ENDS)
      assert b.process_running?, "it runs while its stdin is open"
      refute_includes b.log, "stdin ended"

      b.kill

      refute b.process_running?
      status = b.exit_status
      assert status.exited?, "it stopped by itself, not by a signal: #{status.inspect}"
      assert_equal 0, status.exitstatus
      log = @daemon_log.string
      assert_includes log, "shut down after its stdin closed"
      refute_includes log, "Sending TERM"
      refute_includes log, "Sending KILL"
    end

    def test_a_process_that_takes_no_notice_of_its_stdin_is_given_the_grace_and_then_signalled
      b = kept_open(IGNORES_STDIN, grace: 0.3)

      b.kill

      refute b.process_running?
      log = @daemon_log.string
      assert_includes log, "still running 0.3s after its stdin closed"
      # Windows has no TERM: there the next thing is KILL.
      assert_includes log, (Daemon::Util.os == :windows ? "Sending KILL" : "Sending TERM")
    end

    # Spider and the rest: a process that reads its stdin to the end is not held.
    def test_a_process_not_kept_open_has_its_stdin_closed_once_its_line_is_written
      b = Closed.new(RUBY, ["-e", STOPS_WHEN_STDIN_ENDS], File.join(@dir, "closed.log"))
      @booters << b
      assert wait_until(20) { !b.process_running? }, "it read to the end of its stdin and stopped"
      assert wait_until(20) { b.log.include?("stdin ended") }, b.log.inspect
    end

    # The launcher is a separate process that starts both with the daemon's
    # ProcessBooter, then is killed outright, as a daemon that crashes is.
    def launch(kept:, later:)
      r, w = IO.pipe
      spec = File.join(@dir, "launch.json")
      File.write(spec, JSON.generate("kept" => kept, "later" => later))
      launcher = Process.spawn(RUBY, LAUNCHER, spec, out: w)
      w.close
      line = r.gets
      r.close
      flunk "the launcher printed no pids" unless line
      kept_pid, later_pid = line.split.map(&:to_i)
      @pids.push(launcher, kept_pid, later_pid)
      [launcher, kept_pid, later_pid]
    end

    def later_child
      { "cmd" => RUBY, "args" => ["-e", IGNORES_STDIN], "log" => File.join(@dir, "later.log") }
    end

    def read(path)
      File.exist?(path) ? File.read(path) : ""
    end

    # Whether the process's stdin is still open one second on. A process whose
    # stdin has ended prints a line at once, and this waits a second for that
    # line. Against a booter that closes the stdin straight away, the two cases
    # below fail here.
    def stays_up?(log_path, said_when_stdin_ends)
      !wait_until(1) { read(log_path).include?(said_when_stdin_ends) }
    end

    def kill_outright(launcher)
      Process.kill("KILL", launcher)
      Process.wait(launcher)
    end

    # A process started after it must not hold its stdin open: Spider outlives
    # a daemon that is killed, until Spider's watch on the daemon notices.
    def test_when_its_launcher_is_killed_a_process_kept_open_stops_though_one_started_after_it_runs_on
      kept_log = File.join(@dir, "kept.log")
      launcher, kept, later = launch(
        kept: { "cmd" => RUBY, "args" => ["-e", STOPS_WHEN_STDIN_ENDS], "log" => kept_log, "stdin_line" => "the secret\n" },
        later: later_child)
      assert wait_until(20) { read(kept_log).include?("up") }, "the kept-open process never printed \"up\""
      assert stays_up?(kept_log, "stdin ended"), "its stdin is open while its launcher runs: #{read(kept_log).inspect}"
      assert running?(kept), "it runs while its launcher does"
      assert running?(later)

      kill_outright(launcher)

      assert wait_until(20) { !running?(kept) }, "its launcher is gone, so its stdin ended and it stopped: #{read(kept_log).inspect}"
      assert running?(later), "the process started after it is still running, so it did not hold that stdin open"
    end

    # The same with the engine itself, started with the arguments the daemon
    # gives it under SONIC_PI_ENV=test: no audio device is opened.
    def test_supersonic_stops_when_the_process_that_started_it_is_killed
      skip "engine not built at #{MixEngine::ENGINE}" unless File.executable?(MixEngine::ENGINE)
      port = TCPServer.open("127.0.0.1", 0) { |s| s.addr[1] }
      engine_log = File.join(@dir, "supersonic.log")
      launcher, engine, later = launch(
        kept: { "cmd" => MixEngine::ENGINE,
                "args" => ["--headless", "--render-on-request", "-u", port.to_s, "--tcp", port.to_s, "-B", "127.0.0.1", "--exit-when-stdin-closes"],
                "log" => engine_log,
                "stdin_line" => EngineSecret.stdin_line(EngineSecret.generate) },
        later: later_child)
      listening = wait_until(30) { (TCPSocket.new("127.0.0.1", port).close; true) rescue false }
      assert listening, "the engine never listened on #{port}: #{read(engine_log)}"
      assert stays_up?(engine_log, "stdin closed"), "the engine's stdin is open while its launcher runs: #{read(engine_log)}"
      assert running?(engine)

      kill_outright(launcher)

      assert wait_until(30) { !running?(engine) }, "the engine was still running after the process that started it was killed: #{read(engine_log)}"
      assert running?(later)
    end

    # And stopped with kill, it shuts down by itself.
    def test_supersonic_shuts_down_by_itself_when_kill_closes_its_stdin
      skip "engine not built at #{MixEngine::ENGINE}" unless File.executable?(MixEngine::ENGINE)
      port = TCPServer.open("127.0.0.1", 0) { |s| s.addr[1] }
      b = KeptOpen.new(MixEngine::ENGINE,
                       ["--headless", "--render-on-request", "-u", port.to_s, "--tcp", port.to_s, "-B", "127.0.0.1", "--exit-when-stdin-closes"],
                       File.join(@dir, "supersonic.log"), stdin_line: EngineSecret.stdin_line(EngineSecret.generate))
      @booters << b
      listening = wait_until(30) { (TCPSocket.new("127.0.0.1", port).close; true) rescue false }
      assert listening, "the engine never listened on #{port}: #{b.log}"

      b.kill

      refute b.process_running?
      status = b.exit_status
      assert status.exited?, "the engine shut down by itself, not by a signal: #{status.inspect}"
      assert_equal 0, status.exitstatus
      log = @daemon_log.string
      assert_includes log, "shut down after its stdin closed"
      refute_includes log, "Sending TERM"
      refute_includes log, "Sending KILL"
    end
  end
end
