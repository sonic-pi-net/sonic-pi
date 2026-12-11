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
require "stringio"
require "tmpdir"
require_relative "../lib/sonicpi/daemon/spider_booter"

# How the daemon hands Spider the engine's secret and the token that lets a
# message run code. Every account on the computer can read a process's
# arguments, so both go on its stdin.
module SonicPi
  class DaemonSpiderBooterTester < Minitest::Test
    PORTS = { "spider-listen-to-gui" => 1, "spider-send-to-gui" => 2, "scsynth" => 3,
              "scsynth-send" => 4, "osc-cues" => 5 }.freeze
    TOKEN = -1734567890
    SECRET = EngineSecret.generate

    class Booter < Daemon::SpiderBooter
      def wait_until_exit
        @wait_thr.value
        @io_thr.join
      end
    end

    def setup
      @dir = Dir.mktmpdir("spider-booter")
      Daemon::Util.log_to(StringIO.new)
      # Stands in for Spider: writes what it was given to files and exits.
      server = File.join(@dir, "spider.rb")
      File.write(server, <<~RUBY)
        File.write(File.join(__dir__, "args"), ARGV.join("\\n"))
        File.write(File.join(__dir__, "stdin"), STDIN.read)
      RUBY
      @booter = Booter.new(PORTS, TOKEN, SECRET, server_path: server, log_path: File.join(@dir, "spider.log"))
      @booter.wait_until_exit
    end

    def teardown
      Daemon::Util.log_to(nil)
      FileUtils.remove_entry(@dir) rescue nil
    end

    def given(name)
      File.read(File.join(@dir, name))
    end

    def test_its_arguments_are_the_protocol_and_ports_alone
      assert_equal %w[-u 1 2 3 4 5], given("args").split("\n")
    end

    def test_neither_the_token_nor_the_secret_is_on_its_command_line
      command_line = @booter.args.join(" ")
      assert_includes command_line, "spider.rb"
      refute_includes command_line, TOKEN.abs.to_s
      refute_includes command_line, EngineSecret.hex(SECRET)
    end

    def test_its_stdin_has_the_secret_then_the_token_a_line_each
      assert_equal [EngineSecret.hex(SECRET), TOKEN.to_s], given("stdin").lines(chomp: true)
    end
  end
end
