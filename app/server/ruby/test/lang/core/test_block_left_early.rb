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

require_relative "../../setup_test"
require_relative "../../../lib/sonicpi/lang/core"
require_relative "../../../lib/sonicpi/lang/sound"
require_relative "../../../lib/sonicpi/lang/midi"

module SonicPi
  # A fn that changes the thread's state for its block puts it back however the
  # block is left: at its end, by break, or by an error the program rescues. The
  # specs in app/web/specs/left_early check what is then heard, in this runtime
  # and in the web's; these check that nothing at all in the thread has changed.
  class BlockLeftEarlyTester < Minitest::Test
    Rescued = Class.new(StandardError)

    FNS = {
      density:                     [2],
      time_warp:                   [0.5],
      tuplets:                     [[[60, 62]]],
      with_arg_bpm_scaling:        [false],
      with_arg_checks:             [:changed],
      with_bpm:                    [240],
      with_bpm_mul:                [2],
      with_cent_tuning:            [50],
      with_cue_logging:            [false],
      with_debug:                  [false],
      with_merged_midi_defaults:   [{channel: 3}],
      with_merged_sample_defaults: [{amp: 0.1}],
      with_merged_synth_defaults:  [{amp: 0.1}],
      with_midi_defaults:          [{channel: 3}],
      with_midi_logging:           [false],
      with_octave:                 [1],
      with_osc:                    ["localhost", 7000],
      with_osc_logging:            [false],
      with_random_seed:            [42],
      with_random_source:          [:pink],
      with_real_time:              [],
      with_sample_bpm:             [:loop_amen],
      with_sample_defaults:        [{amp: 0.1}],
      with_sched_ahead_time:       [2],
      with_synth:                  [:saw],
      with_synth_defaults:         [{amp: 0.1}],
      with_timing_guarantees:      [true],
      with_timing_warnings:        [false],
      with_transpose:              [12],
      with_tuning:                 [:just, :c],
    }

    ELSEWHERE = {
      with_afx:            "with_fx in a thread of its own",
      with_fx:             "needs a studio: app/web/specs/left_early/with_fx.rb",
      with_send:           "with_fx, with a track's input as the effect; needs plugins",
      with_track:          "needs plugins: test/lang/sound/test_tracks.rb",
      with_swing:          "counts with a tick, which stays counted; its time is time_warp's",
      with_sample_pack:    "retired: raises",
      with_sample_pack_as: "retired: raises",
      with_tempo:          "retired: raises",
    }

    # What logging changes for good, inside a block or out, and where the last time_warp began, which is only read
    # inside a time_warp, after it is set.
    NOT_PUT_BACK = [:sonic_pi_local_spider_delayed_messages, :sonic_pi_local_spider_delayed_flashes, :sonic_pi_local_spider_delayed_blocks,
                    :sonic_pi_spider_time_warp_start]

    def setup
      @lang = MockLang.new
      @lang.stubs(:sample_buffer).returns(stub(duration: 2.0))
    end

    # Runs the block in a thread set up as a run sets up its own, at 60 bpm, and gives its value or its error.
    def in_a_run(&blk)
      lang = @lang
      t = Thread.new do
        Thread.current.report_on_exception = false
        lang.instance_eval do
          __set_default_user_thread_locals!
          __system_thread_locals.set(:sonic_pi_spider_bpm, 60.0)
          __change_spider_time_and_beat!(0, 0)
          # what a thread has until these are set
          __change_spider_time_density!(1)
          __system_thread_locals.set_local(:sonic_pi_spider_time_state_cache, [])
        end
        blk.call
      end
      t.value
    end

    def state
      @lang.instance_eval do
        [__thread_locals, __system_thread_locals].map do |tls|
          tls.vars.merge(tls.local_vars).reject { |k, v| v.nil? || NOT_PUT_BACK.include?(k) }
        end
      end
    end

    # Runs every fn, its block left by `leave`, and returns what each failed to put back. Each block is seen to run,
    # and to run with the thread changed.
    def changed_by_each
      FNS.filter_map do |fn, args|
        in_a_run do
          before, inside = state, nil
          yield fn, args, -> { inside = state }
          refute_nil inside, "#{fn} did not run its block"
          refute_equal before, inside, "#{fn} changed nothing for its block"
          after = state
          next if after == before
          "#{fn}: " + before.zip(after).flat_map { |b, a| (b.keys | a.keys).select { |k| b[k] != a[k] }.map { |k| "#{k} #{b[k].inspect} -> #{a[k].inspect}" } }.join(", ")
        end
      end
    end

    def test_every_with_fn_is_here
      fns = @lang.methods.grep(/\Awith_/).sort
      assert_operator fns.size, :>, 30
      assert_empty fns - FNS.keys - ELSEWHERE.keys, "add these to FNS, or say in ELSEWHERE where they are tested"
      assert_empty (FNS.keys + ELSEWHERE.keys).grep(/\Awith_/) - fns, "these are no longer in the language"
    end

    def test_left_by_break
      assert_empty(changed_by_each { |fn, args, ran| @lang.send(fn, *args) { ran.call; break } })
    end

    def test_left_by_an_error
      assert_empty(changed_by_each { |fn, args, ran| assert_raises(Rescued, fn.to_s) { @lang.send(fn, *args) { ran.call; raise Rescued } } })
    end

    def test_left_by_throw
      assert_empty(changed_by_each { |fn, args, ran| catch(:out) { @lang.send(fn, *args) { ran.call; throw :out } } })
    end

    def test_a_fn_returns_what_its_block_does
      skips = [:density, :time_warp, :tuplets]
      (FNS.keys - skips).each do |fn|
        assert_equal :result, in_a_run { @lang.send(fn, *FNS[fn]) { :result } }, fn.to_s
      end
    end

    # A sample that cannot be found must not leave the thread's opts in seconds
    def test_use_sample_bpm_with_no_such_sample
      @lang.stubs(:sample_duration).raises(Rescued)
      in_a_run do
        before = state
        assert_raises(Rescued) { @lang.use_sample_bpm(:missing) }
        assert_equal before, state
      end
    end

    # A stopped run's threads are killed, and a killed thread runs its ensures. It sends nothing more and does not
    # ask for Link's beat, which can mean waiting for an answer from an engine that has gone.
    def test_a_stopped_thread_asks_link_nothing
      asked = Queue.new
      link = @lang.instance_variable_get(:@link_api)
      inside, hold = Queue.new, Queue.new
      lang = @lang
      ended = Queue.new
      t = Thread.new do
        lang.instance_eval do
          __set_default_user_thread_locals!
          __change_spider_time_and_beat!(0, 0)
          __system_thread_locals.set(:sonic_pi_spider_bpm, 60.0)
          use_bpm :link
          link.define_singleton_method(:link_get_beat_at_clock_time) { |*a, **k| asked << Thread.current.status; 0.0 }
          begin
            with_bpm(120) { time_warp(0.5) { inside << true; hold.pop } }
          ensure
            ended << [__thread_killed?, __get_spider_time.to_f, __system_thread_locals.get(:sonic_pi_spider_in_time_warp)]
          end
        end
      end
      inside.pop
      t.kill
      t.join
      assert_equal [true, 0.0, nil], ended.pop
      assert_empty asked
      refute @lang.send(:__thread_killed?)
    end
  end
end
