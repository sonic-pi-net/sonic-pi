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
  # Sonic Pi must start when there is no audio device. Without a device the
  # engine renders no blocks, and it handles scsynth commands only while it
  # renders, so none of the studio's boot commands get a reply until a device
  # appears. These tests check that the studio's boot doesn't give up, and
  # that a run waits in Studio#wait_for_reboot_complete until blocks render
  # and then continues, as it does when a device goes away while Sonic Pi is
  # running. Before this fix the boot gave up after 5 s waiting for the
  # synthdefs to load, and Sonic Pi did not start.
  #
  # The engine is started with --render-on-request (HeadlessEngine renders:
  # :on_request). It renders only when the test sends /clockwork/render, so
  # until then it behaves like an engine with no device, and the tests give
  # the same result on any machine. No audio device is opened.
  class StudioBootWithoutAudioTest < Minitest::Test
    # render_until renders 128 frames at a time and fails after 10 s of
    # rendered audio. Counted in frames, so the limit is the same on every
    # machine.
    STEP_FRAMES = 128
    WAIT_FRAMES = 10 * 48_000
    # Wall-clock guard against a hung engine or connection. A passing test
    # never waits this long: the studio's boot needs no rendered audio.
    HUNG_SECONDS = 60

    def setup
      skip "engine not built at #{MixEngine::ENGINE}" unless HeadlessEngine.available?
      @engine = HeadlessEngine.new("boot-without-audio", renders: :on_request)
      @render_token = 0
    end

    def teardown
      puts "\n--- #{name}: engine log #{@engine.log} ---", @engine.log_tail unless passed? || @engine.nil?
      @studio&.server&.shutdown rescue nil
      @engine&.stop
      EngineConnection.reset!
    end

    def test_studio_boot_does_not_wait_for_rendered_audio
      @studio = Timeout.timeout(HUNG_SECONDS) { @engine.new_studio }
      HeadlessEngine.build(@studio)
      assert_equal "requests", @studio.server.audio.source,
                   "expected audio source 'requests' from an engine started with --render-on-request"
      assert_nil @studio.mixer_group, "no block has rendered, so the engine can't have created the mixer yet"
    end

    def test_a_run_waits_until_blocks_render_then_continues
      @studio = Timeout.timeout(HUNG_SECONDS) { @engine.new_studio }
      HeadlessEngine.build(@studio)   # as Spider does at startup
      run = Thread.new { @studio.wait_for_reboot_complete }
      Timeout.timeout(5) { Thread.pass until !run.alive? || sleeping_in_studio?(run) }
      assert run.alive?, "wait_for_reboot_complete returned before any block rendered"

      render_until { !run.alive? }
      assert run.value, "wait_for_reboot_complete returned false instead of waiting for rendered blocks"
      refute_nil @studio.mixer_group, "blocks rendered but mixer_group is still nil; see #{@engine.log}"
    end

    private

    # True when the thread is asleep with a studio.rb frame on its stack.
    def sleeping_in_studio?(thread)
      thread.status == "sleep" && (thread.backtrace || []).any? { |frame| frame.include?("studio.rb") }
    end

    # Sends /clockwork/render for one 128-frame block at a time until the
    # given block returns true. Uses the studio's connection, because the
    # engine accepts one client.
    def render_until
      rendered = 0
      until yield
        flunk "condition still false after #{WAIT_FRAMES} rendered frames; see #{@engine.log}" if rendered >= WAIT_FRAMES
        rendered += render(STEP_FRAMES)
      end
    end

    # Listens for /clockwork/render.reply with add_listener on the
    # EngineConnection itself, not through the studio's handlers, because the
    # studio's build clears those (nuke_scsynth_state!).
    def render(frames)
      @renders ||= {}.tap do |renders|
        EngineConnection.client("127.0.0.1", @engine.port).add_listener("/clockwork/render.reply") do |args|
          renders.delete(args[1])&.deliver!(args[0])
        end
      end
      token = (@render_token += 1)
      reply = Promise.new
      @renders[token] = reply
      @studio.server.osc("/clockwork/render", frames, token)
      done = reply.get(HUNG_SECONDS)
      assert_equal frames, done, "the engine rendered #{done} of #{frames} frames"
      done
    end
  end
end
