#!/usr/bin/env ruby
# SPDX-License-Identifier: AGPL-3.0-or-later
# Runs every spec through an adapter and compares its trace with the oracle's
# expected trace. With no ADAPTER this re-runs the oracle, which checks the
# specs are deterministic.
#
#   scripts/check.rb                          # all specs, oracle adapter
#   ADAPTER="..." scripts/check.rb specs/play # a runtime under test
#   STRICT_LOG=1 scripts/check.rb             # also require the runtime log to match
#
# events, errors and output must match exactly, and live (the node tree) from an adapter that has an engine's to
# give, as the oracle does and runtime/bin/live-check.mjs checks for the runtime; the runtime log (synth echoes,
# warnings) is reported but only fails the spec with STRICT_LOG=1.
require "json"
require "open3"
ROOT = File.expand_path("..", __dir__)
adapter = ENV["ADAPTER"] || "ruby #{File.join(ROOT, 'oracle/harness/oracle.rb')}"
targets = ARGV.empty? ? [File.join(ROOT, "specs")] : ARGV
specs = targets.flat_map { |t| File.directory?(t) ? Dir[File.join(t, "**/*.rb")] : [t] }.sort
# the oracle cannot pass what a spec pins as the runtime's own (`# expected: by hand`)
by_hand = ->(spec) { File.foreach(spec).take_while { |l| l.start_with?("#") }.any? { |l| l.start_with?("# expected: by hand") } }
specs = specs.reject(&by_hand) unless ENV["ADAPTER"]
jobs = (ENV["JOBS"] || 8).to_i
STRICT = %w[events errors output] + (ENV["STRICT_LOG"] ? %w[log] : [])


def diff(expected, actual)
  lines = []
  (expected.keys | actual.keys).each do |k|
    e, a = expected[k], actual[k]
    next if e == a
    missing = (e || []).reject { |x| (a || []).include?(x) }
    extra = (a || []).reject { |y| (e || []).include?(y) }
    next if missing.empty? && extra.empty?
    lines << "  #{k}:"
    missing.each { |x| lines << "    - #{x.to_json}" }
    extra.each { |x| lines << "    + #{x.to_json}" }
  end
  lines
end

queue = Queue.new; specs.each { |s| queue << s }
results = {}; mu = Mutex.new
Array.new(jobs) do
  Thread.new do
    loop do
      spec = (queue.pop(true) rescue break)
      name = spec.sub(ROOT + "/", "")
      exp_path = spec.sub(/\.rb\z/, ".expected.json")
      unless File.exist?(exp_path)
        mu.synchronize { results[name] = [:missing, ["  no expected trace; run scripts/gen-expected.rb"]] }
        next
      end
      out, err, status = Open3.capture3("#{adapter} #{spec}")
      actual = (JSON.parse(out) rescue nil)
      unless status.success? && actual
        mu.synchronize { results[name] = [:error, (err + out).lines.first(8).map { |l| "  " + l.chomp }] }
        next
      end
      expected = JSON.parse(File.read(exp_path))
      strict = ENV["ADAPTER"] ? STRICT : STRICT + ["live"]
      hard = diff(expected.slice(*strict), actual.slice(*strict))
      soft = STRICT.include?("log") ? [] : diff(expected.slice("log"), actual.slice("log"))
      state = hard.empty? ? (soft.empty? ? :pass : :pass_log_differs) : :fail
      mu.synchronize { results[name] = [state, hard + soft] }
    end
  end
end.each(&:join)

counts = Hash.new(0)
results.sort.each do |name, (status, lines)|
  counts[status] += 1
  label = { pass: "pass", pass_log_differs: "pass (log differs)", fail: "FAIL", error: "ERROR", missing: "MISSING" }[status]
  puts "#{label.ljust(18)} #{name}"
  puts lines unless status == :pass
end
puts
puts counts.map { |k, v| "#{v} #{k}" }.join(", ")
exit (counts[:fail] + counts[:error] + counts[:missing]).zero? ? 0 : 1
