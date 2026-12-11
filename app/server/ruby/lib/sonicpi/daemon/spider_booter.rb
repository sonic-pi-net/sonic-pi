#--
# This file is part of Sonic Pi: http://sonic-pi.net
# Full project source: https://github.com/sonic-pi-net/sonic-pi
# License: https://github.com/sonic-pi-net/sonic-pi/blob/main/LICENSE.md
#
# Copyright 2021 by Sam Aaron (http://sam.aaron.name).
# All rights reserved.
#
# Permission is granted for use, copying, modification, and
# distribution of modified versions of this work as long as this
# notice is included.
#++

require_relative "process_booter"
require_relative "../engine_secret"
require_relative "../../../paths"

module SonicPi
  module Daemon
    class SpiderBooter < ProcessBooter
      def initialize(ports, token, engine_secret, server_path: Paths.spider_server_path, log_path: Paths.spider_log_path)
        # RubyGems is not needed on the boot path (all deps are stdlib
        # or vendored) and skipping it shaves several hundred ms off
        # boot. Spider restores it before running any user code.
        args = [
          "--disable=gems",
          "--enable-frozen-string-literal", "-E", "utf-8", "--yjit",
          server_path,
          "-u",
          ports["spider-listen-to-gui"],
          ports["spider-send-to-gui"],
          ports["scsynth"],
          ports["scsynth-send"],
          ports["osc-cues"]
        ]

        # The secret and the token go on Spider's stdin, a line each, and not in
        # its arguments: every account on the computer can read those.
        # ProcessBooter boots in its initialize, so this is set first.
        @stdin_line = SonicPi::EngineSecret.stdin_line(engine_secret) + "#{token}\n"
        # Spider's output is shown live in the GUI (OSC) and kept in spider.log;
        # don't also mirror it into the daemon log.
        super(Paths.ruby_path, args, log_path, false, nil, false)
      end
    end
  end
end
