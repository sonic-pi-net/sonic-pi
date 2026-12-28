# SPDX-License-Identifier: AGPL-3.0-or-later
# Safe mode's checks, against native's own.
#
# Native validates a synth's opts by calling the lambdas in its SynthInfo; the runtime here cannot carry a lambda, so
# runtime/data/synths.rb (scripts/gen-synth-data.rb) carries the rules themselves and lang.rb judges them with
# native's own validation.rb. One rule, two runtimes: this runs both over every rule the data holds, at values
# around each boundary, and reports every value they disagree on.
#
#   ruby scripts/check-validations.rb              # against the oracle beside this repository
#   ruby scripts/check-validations.rb path/to/sonic-pi   # against a native checkout of your own
#
# The runtime is the built one, build/runtime/sp-trace (scripts/build-runtime.sh --native), or what ADAPTER names.
#
# It exits non-zero on a disagreement, or on a constraint whose sentence the runtime does not know (a rule the
# runtime cannot read would pass every value, and let a cutoff of 200 play).

require "json"
require "open3"
require "tempfile"

ROOT = File.expand_path("..", __dir__)
ADAPTER = ENV["ADAPTER"] || File.join(ROOT, "build/runtime/sp-trace")
NATIVE = File.expand_path(ARGV[0] || File.join(ROOT, "../.."))
SP = File.join(NATIVE, "app/server/ruby")
$LOAD_PATH.unshift File.join(SP, "lib")
require File.join(SP, "core")
require "sonicpi/synths/synthinfo"

# the values worth trying around a constraint: its own numbers, either side of them, and the usual suspects
def probes(messages)
  values = [-1000, -1.5, -1, -0.5, 0, 0.001, 0.5, 1, 1.5, 2, 5, 100, 130, 131, 1000]
  messages.each do |m|
    m.scan(/-?\d+(?:\.\d+)?(?:e-?\d+)?/i).each do |n|
      f = n.to_f
      values += [f - 1, f - 0.01, f, f + 0.01, f + 1]
    end
  end
  values.uniq.sort
end

# What native says: its lambda, and the sentence it would raise with
def native_cases
  cases = []
  [[SonicPi::Synths::SynthInfo.get_all, "synth"], [SonicPi::Synths::BaseInfo.get_all, "all"]].first(1)
  all = SonicPi::Synths::SynthInfo.get_all
  all.each do |name, info|
    # the same source native's validate! reads, so the slide opts it checks are checked here too
    info.arg_defaults.each_key do |arg|
      msgs = info.arg_validations(arg).map { |v| v[1].to_s }
      next if msgs.empty?
      probes(msgs).each do |v|
        ok = begin
          info.validate!(arg => v)
          true
        rescue StandardError
          false
        end
        cases << { "synth" => name.to_s, "arg" => arg.to_s, "value" => v, "ok" => ok, "rules" => msgs }
      end
    end
  end
  cases
end

cases = native_cases
puts "#{cases.length} values across #{cases.map { |c| [c['synth'], c['arg']] }.uniq.length} opts, from #{NATIVE}"

# What the runtime says: a program that gives the same values to lang.rb's own checker, in the runtime a host ships. It
# prints a letter for each value: y, n, or - for a synth it has no rules for.
program = <<~RUBY
  said = ""
  [
  #{cases.chunk_while { |a, b| a["synth"] == b["synth"] && a["arg"] == b["arg"] }.map { |same|
      "[#{same[0]["synth"].to_sym.inspect}, #{same[0]["arg"].to_sym.inspect}, #{same.map { |c| c["value"] }.inspect}]" }.join(",\n")}
  ].each do |synth, arg, values|
    info = SonicPi::Data::SYNTHS[synth] || SonicPi::Data::FX[synth.to_s.sub("fx_", "").to_sym]
    values.each do |v|
      said << if info
        begin
          __validate!(info, { arg => v })
          "y"
        rescue SonicPi::OptError
          "n"
        end
      else
        "-"
      end
    end
  end
  puts said
RUBY
out, err, status = Tempfile.create(["validations", ".rb"]) do |f|
  f.write(program)
  f.close
  Open3.capture3(*ADAPTER.split(" "), f.path)
end
abort "the runtime's side failed (#{ADAPTER}):\n#{err}#{out[0, 2000]}" unless status.success?
trace = JSON.parse(out)
said = trace["output"].map { |o| o["text"] }.join.delete('"')
abort "the runtime judged #{said.length} of #{cases.length} values: #{trace["errors"].first(3)}" unless said.length == cases.length
ours = said.chars.map { |c| { "y" => true, "n" => false }[c] }
# native's own mixers, and the replace_ names it has for some fx, are not for a program to use
unknown = cases.zip(ours).select { |_, o| o.nil? }.map { |c, _| c["synth"] }.uniq.reject { |n| n =~ /\Afx_replace_|_mixer\z/ }
abort "the runtime has no rules for #{unknown.join(", ")}" unless unknown.empty?
puts "#{ours.count { |o| !o.nil? }} of them judged by the runtime"

bad = []
cases.each_with_index do |c, i|
  next if ours[i].nil? || ours[i] == c["ok"]
  bad << c.merge("ours" => ours[i])
end

if bad.empty?
  puts "every value agrees with native"
  exit 0
end
puts "#{bad.length} disagreements (native → ours):"
bad.first(40).each { |c| puts format("  %-16s %-14s %-8s native=%s ours=%s   %s", c["synth"], c["arg"], c["value"], c["ok"], c["ours"], c["rules"].join("; ")) }
puts "  … and #{bad.length - 40} more" if bad.length > 40
exit 1
