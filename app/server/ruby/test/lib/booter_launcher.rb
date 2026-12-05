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

# Stands in for the daemon in test_daemon_process_booter.rb: a process of its
# own that starts two others with the daemon's ProcessBooter, in the daemon's
# order, and then waits to be killed.
#
#   ruby booter_launcher.rb <file of JSON>
#
# The JSON names `kept`, started as the daemon starts SuperSonic (a line
# written to its stdin, which is then kept open), and `later`, started after
# it as the daemon starts Spider (its stdin closed). Each is
# {"cmd": ..., "args": [...], "log": <a file for its output>}, and `kept` may
# have "stdin_line". The launcher prints the two pids on one line.

require "json"
require_relative "../../lib/sonicpi/daemon/process_booter"

module BooterLauncher
  class KeptOpen < SonicPi::Daemon::ProcessBooter
    def initialize(spec)
      @stdin_line = spec["stdin_line"]
      @keep_stdin_open = true
      super(spec["cmd"], spec["args"], spec["log"], false, nil, false)
    end
  end
end

spec = JSON.parse(File.read(ARGV.fetch(0)))
SonicPi::Daemon::Util.log_to(nil)
kept = BooterLauncher::KeptOpen.new(spec["kept"])
later = SonicPi::Daemon::ProcessBooter.new(spec["later"]["cmd"], spec["later"]["args"], spec["later"]["log"], false, nil, false)
puts "#{kept.pid} #{later.pid}"
STDOUT.flush
sleep
