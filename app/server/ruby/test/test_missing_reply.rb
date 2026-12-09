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
require_relative "../lib/sonicpi/studio"
require_relative "./lib/headless_engine"

module SonicPi
  # A reply Spider waits for and never gets (#3605, #3617: "Promise timed out after 3 seconds" on a group's /n_go)
  # has several causes, and the error alone can't tell them apart. Before it gives up, Server#wait_for_reply checks
  # which one it was and logs it in one line. Each case here makes one of them happen to a real headless engine.
  # Skipped when the engine is not built, as the mix tests are.
  #
  # The engine renders on request (HeadlessEngine::Renderer), and Spider counts each wait in the audio rendered, so
  # every case comes out the same on any machine, however loaded. On a timer the 1 s check of a late reply ran out
  # on a busy CI runner before the reply had got through.
  class MissingReplyTester < Minitest::Test
    def setup
      skip "engine not built at #{MixEngine::ENGINE}" unless HeadlessEngine.available?
      @engine = HeadlessEngine.new("missing-reply-test", renders: :on_request)
      @studio = @engine.studio(Queue.new)
      @server = @studio.server
    end

    def teardown
      puts "\n--- #{name}: the engine's log, #{@engine.log} ---", @engine.log_tail unless passed? || @engine.nil?
      release_held rescue nil
      @server&.shutdown rescue nil
      @engine&.stop
      EngineConnection.reset!
    end

    # The engine runs the /g_new, but Spider is no longer registered for its notifications, so the /n_go never comes.
    def test_a_notification_that_never_came
      @server.osc "/notify", 0
      line = missing_reply_line { @server.create_group(:head, 0, "probe") }
      assert_match %r{\A\[reply\] no /n_go for node (\d+) after 3s of audio: }, line
      id = line[/node (\d+)/, 1]
      assert_includes line, "SuperSonic answers a /sync and has node #{id}, so the command ran and only its /n_go was lost"
    end

    # The /g_new never reaches the engine.
    def test_a_command_that_never_ran
      drop_next("/g_new")
      line = missing_reply_line { @server.create_group(:head, 0, "probe") }
      id = line[/node (\d+)/, 1]
      assert_includes line, "SuperSonic answers a /sync but has no node #{id}, so the command never ran"
    end

    # Nothing Spider sends reaches the engine, as when the engine has stalled, so nothing is answered.
    def test_an_engine_that_answers_nothing
      hold_sends
      line = missing_reply_line { @server.create_group(:head, 0, "probe") }
      assert_includes line, "SuperSonic didn't answer a /sync within 1s of audio either"
    end

    # What Spider sends is held back until the time is up, then reaches the engine in order, as when a stalled
    # engine carries on: the /n_go comes during the check. The run goes on with the group, and the line says it was
    # late.
    def test_a_reply_that_came_late
      hold_sends
      @server.on_missing_reply { release_held }
      group = nil
      out, = capture_io { group = @server.create_group(:head, 0, "probe") }
      line = out.lines.grep(/\A\[reply\]/).first.to_s.chomp
      assert_equal "[reply] /n_go for node #{group.id} came late, after 3s of audio (audio source: #{source})", line
    end

    # The wait runs on the thread that hands SuperSonic's replies to Spider, so its /n_go can never be handed over.
    def test_a_wait_on_the_thread_that_delivers_replies
      result = Queue.new
      out, = capture_io do
        @server.add_event_oneshot_handler("/test/wait-here") do |_|
          @server.create_group(:head, 0, "probe")
          result << :no_error
        rescue PromiseTimeoutError
          result << :timed_out
        end
        @server.async_event("/test/wait-here", [])
        assert_equal :timed_out, result.pop(timeout: 30)
      end
      line = out.lines.grep(/\A\[reply\]/).first.to_s.chomp
      assert_match %r{\A\[reply\] no /n_go for node \d+ after 3s of audio: it waited on the thread that delivers SuperSonic's replies, so none could reach it }, line
    end

    # Spider's event thread is held up by a handler that doesn't return, so the /n_go is never handed over.
    def test_an_event_thread_that_is_stuck
      release = Queue.new
      @server.add_event_oneshot_handler("/test/hold") { |_| release.pop }
      @server.async_event("/test/hold", [])
      line = missing_reply_line { @server.create_group(:head, 0, "probe") }
      assert_includes line, "Spider's event thread took no new handler within 5s, so no reply could reach it either"
    ensure
      release&.push(:go)
    end

    # Every line says what the engine said its audio source was, which decides whether the time counted.
    def test_the_line_names_the_audio_source
      @server.osc "/notify", 0
      line = missing_reply_line { @server.create_group(:head, 0, "probe") }
      assert line.end_with?(" (audio source: #{source})"), line
    end

    private

    # What the line names as the audio source: what the engine last sent, if it has sent one.
    def source = @server.audio.source || "not yet known"

    # Runs the block, which must raise the timeout, and returns the one [reply] line it logged.
    def missing_reply_line
      out, = capture_io { assert_raises(PromiseTimeoutError) { yield } }
      lines = out.lines.grep(/\A\[reply\]/).map(&:chomp)
      assert_equal 1, lines.size, "one [reply] line, in:\n#{out}"
      lines.first
    end

    Hold = Struct.new(:on, :messages)

    # From now on, keeps every OSC message Spider sends instead of sending it, until release_held. Spider sends from
    # the test's own thread here (the missing-reply check runs on the thread that waited), so no lock is needed.
    def hold_sends
      hold = @hold = Hold.new(true, [])
      @server.singleton_class.prepend(Module.new do
        define_method(:osc) do |*args|
          next super(*args) unless hold.on
          hold.messages << args
          nil
        end
      end)
    end

    # Sends the messages hold_sends kept, in the order Spider sent them, and stops holding.
    def release_held
      return unless @hold&.on
      @hold.on = false
      @hold.messages.each { |args| @server.osc(*args) }
    end

    # The next OSC message to `address` is never sent.
    def drop_next(address)
      dropped = false
      @server.singleton_class.prepend(Module.new do
        define_method(:osc) do |*args|
          next super(*args) if dropped || args[0] != address
          dropped = true
          nil
        end
      end)
    end
  end
end
