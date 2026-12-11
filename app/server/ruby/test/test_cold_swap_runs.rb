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
  # Which runs a build of the studio stops. The first build stops none: init.rb
  # has already started, and with no audio device a run waits for the build. A
  # later build follows a cold swap, and stops them all.
  #
  # A real Studio against a headless engine that renders on request, as in
  # test_studio_cold_swap.rb. Each run logs :started, then :went_on if it got
  # past its wait, then :ended however it ended, so a test waits for :ended and
  # reads what came before it.
  class ColdSwapRunsTest < Minitest::Test
    HUNG_SECONDS = 60   # a guard against a hung test only

    class RunsLang < MockLang
      attr_reader :errors

      def initialize
        super
        @errors = Queue.new
      end

      # The engine's groups and busses for each run: these runs have none.
      def __nuke_job_scsynth_state!; end

      def __error(e, m = nil)
        @errors << e
      end
    end

    def setup
      skip "engine not built at #{MixEngine::ENGINE}" unless HeadlessEngine.available?
      @engine = HeadlessEngine.new("cold-swap-runs", renders: :on_request)
      @lang = RunsLang.new
      @lang.mod_sound_studio = @studio = @engine.new_studio(@lang.msg_queue)
      @engine.render_audio
      @log = log = Queue.new
      never = Queue.new
      @lang.define_singleton_method(:__test_log) { |x| log << x }
      @lang.define_singleton_method(:__test_wait_forever) { never.pop }
    end

    def teardown
      puts "\n--- #{name}: engine log #{@engine.log} ---", @engine.log_tail unless passed? || @engine.nil?
      @studio&.server&.shutdown rescue nil
      @engine&.stop
      EngineConnection.reset!
    end

    def test_the_first_build_does_not_stop_a_run_waiting_for_it
      start_run "__ensure_audio_studio_ready!"
      assert @lang.__cold_swap_reinit!, "the first build failed; see #{@engine.log}"
      assert_equal [:went_on, :ended], rest_of_run
      assert_empty @lang.errors
    end

    # Connecting a device can rebuild the engine's world before the studio's
    # first build.
    def test_a_cold_swap_before_the_first_build_does_not_stop_a_run_waiting_for_it
      start_run "__ensure_audio_studio_ready!"
      @lang.__cold_swap_halt!
      assert @lang.__cold_swap_reinit!, "the first build failed; see #{@engine.log}"
      assert_equal [:went_on, :ended], rest_of_run
      assert_empty @lang.errors
    end

    def test_a_cold_swap_stops_runs_at_once
      assert @lang.__cold_swap_reinit!, "the first build failed; see #{@engine.log}"
      start_run "__test_wait_forever"
      @lang.__cold_swap_halt!
      assert_equal [:ended], rest_of_run
    end

    def test_the_build_after_a_cold_swap_stops_a_run_started_since
      assert @lang.__cold_swap_reinit!, "the first build failed; see #{@engine.log}"
      @lang.__cold_swap_halt!
      start_run "__test_wait_forever"
      assert @lang.__cold_swap_reinit!, "the second build failed; see #{@engine.log}"
      assert_equal [:ended], rest_of_run
    end

    private

    def start_run(wait)
      @lang.__spider_eval(<<~RUBY, {workspace: "workspace_one"})
        begin
          __test_log :started
          #{wait}
          __test_log :went_on
        ensure
          __test_log :ended
        end
      RUBY
      assert_equal :started, next_logged
    end

    def rest_of_run
      logged = [next_logged]
      logged << next_logged until logged.last == :ended
      logged
    end

    def next_logged
      Timeout.timeout(HUNG_SECONDS) { @log.pop }
    end
  end
end
