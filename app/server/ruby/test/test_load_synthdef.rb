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

require "fileutils"
require "tmpdir"
require_relative "./setup_test"
require_relative "../lib/sonicpi/atom"
require_relative "../lib/sonicpi/lang/core"
require_relative "../lib/sonicpi/lang/sound"
require_relative "../lib/sonicpi/runtime"
require_relative "../lib/sonicpi/studio"
require_relative "./lib/headless_engine"

module SonicPi
  # The synthdefs a player made, loaded with load_synthdef and
  # load_synthdefs. The files are the ones the web's checks and the plugin's
  # tests load: Sonic Pi's beep under the names whoosh and plain.
  module OwnSynthdefs
    FIXTURES = File.expand_path("../../../web/app/test/fixtures", __dir__)
    WHOOSH = File.join(FIXTURES, "whoosh.scsyndef")
    PLAIN = File.join(FIXTURES, "plain.scsyndef")
    WHOOSH_META = File.join(FIXTURES, "whoosh.json")
  end

  # A real Studio against a headless engine: a synthdef of the player's own
  # is in the engine once loaded, and still there after a rebuild. Skipped
  # when the engine is not built, as the mix tests are. The engine renders on
  # request (HeadlessEngine::Renderer), so each wait counts rendered audio and
  # comes out the same on any machine.
  class LoadSynthdefTester < Minitest::Test
    include OwnSynthdefs

    def setup
      skip "engine not built at #{MixEngine::ENGINE}" unless HeadlessEngine.available?
      @dir = Dir.mktmpdir("sonic-pi-load-synthdef")
      @engine = HeadlessEngine.new("load-synthdef-test", renders: :on_request)
      @messages = Queue.new
      @studio = @engine.studio(@messages)
      @server = @studio.server
    end

    def teardown
      puts "\n--- #{name}: the engine's log, #{@engine.log} ---", @engine.log_tail unless passed? || @engine.nil?
      @server&.shutdown rescue nil
      @engine&.stop
      EngineConnection.reset!
      FileUtils.rm_rf(@dir) if @dir
    end

    def test_a_synthdef_of_your_own_starts_once_it_is_loaded
      refute starts?("whoosh"), "whoosh is not one of Sonic Pi's: it cannot start before it is loaded"
      @studio.load_synthdef(WHOOSH)
      assert starts?("whoosh"), "loaded, whoosh starts"
    end

    # plain in a folder of its own, as the plugin's tests have it
    # (own_synthdefs): the engine's /d_loadDir reads the folders in a folder.
    def test_load_synthdefs_loads_every_synthdef_in_a_folder_and_its_folders
      FileUtils.mkdir_p(File.join(@dir, "more"))
      FileUtils.cp([WHOOSH, WHOOSH_META], @dir)
      FileUtils.cp(PLAIN, File.join(@dir, "more"))
      @studio.load_synthdefs(@dir)
      assert starts?("whoosh"), "whoosh starts"
      assert starts?("plain"), "plain starts"
    end

    # A rebuild (cold_swap_reinit!: a new audio device) reloads what the
    # player loaded (init_studio) by the path it was loaded from, which for
    # load_synthdef is a file.
    def test_load_synthdefs_given_one_file_loads_it
      @studio.load_synthdefs(WHOOSH)
      assert starts?("whoosh"), "whoosh starts"
    end

    def test_a_rebuild_keeps_a_synthdef_of_your_own_and_finishes
      @studio.load_synthdef(WHOOSH)
      @messages.clear
      @studio.cold_swap_reinit!
      said = []
      said << @messages.pop until @messages.empty?
      errors = said.map { |m| m[:val].to_s }.grep(/error/i)
      assert_empty errors, "the rebuild went wrong"
      assert starts?("whoosh"), "after the rebuild, whoosh starts"
    end

    private

    # Whether a synth of `name` starts in the engine (its /n_go). One that is
    # not loaded is refused (/fail /s_new) and never starts: the bound is ten
    # times what a healthy engine takes.
    def starts?(name)
      group = @studio.new_synth_group
      node = @studio.trigger_synth(name, group, {note: 69, release: 0.05}, nil, true)
      node.wait_until_started(2)
      true
    rescue PromiseTimeoutError
      false
    end
  end

  # What load_synthdef and load_synthdefs make of the path they are given,
  # before the studio sees it.
  class LoadSynthdefPathsTester < Minitest::Test
    include OwnSynthdefs

    class Holder
      def initialize(studio)
        @mod_sound_studio = studio
      end
    end

    def setup
      @dir = Dir.mktmpdir("sonic-pi-load-synthdef-paths")
      @studio = mock
      @lang = Holder.new(@studio)
      @lang.extend(Lang::Sound)
      @lang.extend(Lang::Core)
      @lang.extend(RuntimeMethods)
      @lang.stubs(:__info)
      @lang.send(:__set_default_user_thread_locals!)
    end

    def teardown
      FileUtils.rm_rf(@dir) if @dir
    end

    def test_a_synthdef_is_loaded_from_its_path
      @studio.expects(:load_synthdef).with(WHOOSH)
      @lang.load_synthdef WHOOSH
    end

    def test_a_path_from_the_home_folder_is_loaded_from_there
      FileUtils.mkdir_p(File.join(@dir, "synths"))
      FileUtils.cp(WHOOSH, File.join(@dir, "synths"))
      @studio.expects(:load_synthdef).with(File.join(@dir, "synths", "whoosh.scsyndef"))
      with_home(@dir) { @lang.load_synthdef "~/synths/whoosh.scsyndef" }
    end

    def test_a_path_with_nothing_there_is_an_error_naming_it
      @studio.expects(:load_synthdef).never
      gone = File.join(@dir, "gone.scsyndef")
      e = assert_raises(RuntimeError) { @lang.load_synthdef gone }
      assert_includes e.message, gone
    end

    def test_a_folder_is_an_error_that_points_to_load_synthdefs
      @studio.expects(:load_synthdef).never
      e = assert_raises(RuntimeError) { @lang.load_synthdef @dir }
      assert_includes e.message, "load_synthdefs"
    end

    def test_a_file_that_is_not_a_synthdef_is_an_error_saying_what_it_must_be
      @studio.expects(:load_synthdef).never
      e = assert_raises(RuntimeError) { @lang.load_synthdef WHOOSH_META }
      assert_includes e.message, ".scsyndef"
    end

    def test_load_synthdefs_hands_a_folder_to_the_studio
      @studio.expects(:load_synthdefs).with(@dir)
      @lang.load_synthdefs @dir
    end

    def test_load_synthdefs_given_one_file_loads_that_file
      @studio.expects(:load_synthdef).with(WHOOSH)
      @lang.load_synthdefs WHOOSH
    end

    private

    def with_home(dir)
      was = ENV["HOME"]
      ENV["HOME"] = dir
      yield
    ensure
      ENV["HOME"] = was
    end
  end
end
