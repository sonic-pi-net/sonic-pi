#--
# This file is part of Sonic Pi: http://sonic-pi.net
# Full project source: https://github.com/samaaron/sonic-pi
# License: https://github.com/samaaron/sonic-pi/blob/main/LICENSE.md
#
# Copyright 2026 by Sam Aaron (http://sam.aaron.name).
# All rights reserved.
#
# Permission is granted for use, copying, modification, and
# distribution of modified versions of this work as long as this
# notice is included.
#++

require 'minitest/autorun'
require 'minitest/mock'
require_relative '../paths'
require_relative 'mix/lib/mix_engine'

# Checks that the tests run the same engine binary as the server
# (Paths.supersonic_expected_path) instead of keeping their own list of file
# names. test_tcp_osc_client_integration.rb had its own list, which lacked the
# Linux name sonic-pi-supersonic, so its six tests skipped on every Linux run.
class EngineBinaryPathTest < Minitest::Test
  def test_supersonic_expected_path_uses_each_os_binary_name
    { linux: "sonic-pi-supersonic", macos: "Sonic Pi - SuperSonic", windows: "Sonic Pi - SuperSonic.exe" }.each do |os, name|
      SonicPi::Paths.stub(:os, os) do
        path = SonicPi::Paths.supersonic_expected_path
        assert_equal name, File.basename(path), os.to_s
        assert_equal File.absolute_path(SonicPi::Paths.native_path), File.dirname(path), os.to_s
      end
    end
  end

  def test_mix_engine_uses_supersonic_expected_path
    skip "SONIC_PI_MIX_ENGINE is set" if ENV["SONIC_PI_MIX_ENGINE"]
    assert_equal SonicPi::Paths.supersonic_expected_path, SonicPi::MixEngine::ENGINE
  end

  def test_tcp_integration_test_uses_supersonic_expected_path
    skip "SUPERSONIC_BIN is set" if ENV["SUPERSONIC_BIN"]
    source = File.read(File.expand_path("test_tcp_osc_client_integration.rb", __dir__))
    assert_match(/ENGINE = ENV\['SUPERSONIC_BIN'\] \|\| SonicPi::Paths\.supersonic_expected_path/, source,
                 "TcpOscClientIntegrationTest::ENGINE must come from Paths.supersonic_expected_path")
  end
end
