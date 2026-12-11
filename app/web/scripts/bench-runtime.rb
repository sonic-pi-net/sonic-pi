#!/usr/bin/env ruby
# SPDX-License-Identifier: AGPL-3.0-or-later
# Runs programs through sp-bench (runtime/host/sp_bench_main.c), a live session in the runtime a native host ships,
# and prints how long the runtime took over each.
#
#   ruby scripts/bench-runtime.rb                    # every example piece (etc/examples), 60 seconds of music each
#   ruby scripts/bench-runtime.rb a.rb b.rb          # these programs
#   ruby scripts/bench-runtime.rb --seconds 20 --runs 5
#   ruby scripts/bench-runtime.rb --save base        # keep the results as build/bench/base.json
#   ruby scripts/bench-runtime.rb --against base     # print each total beside the one saved as base
#   ruby scripts/bench-runtime.rb -- --link-bpm 60   # with Link at 60 bpm when each program starts (sp-bench: 120)
#
# Build sp-bench first: scripts/build-runtime.sh --bench. Arguments after `--` go to sp-bench as they are.
#
# Each program is run --runs times (3 by default), one run at a time. A program does the same work on every run, so
# the counts and the hash of the bytes it sent must be equal across its runs, and the script stops if they are not.
# Only the times differ. Other work on the machine can only add to a time, so each time printed is the lowest of
# the runs.
#
# The columns are milliseconds, except where named:
#   sounds    sounds sent
#   tick      every sp_tick together: the work of running the program
#   median, p99, longest    one tick, in microseconds
#   table     every read of the process table together
#   collect   the collector, in the time between ticks
#   total     tick + table + collect
#   core %    total as a share of the length of the music: the share of one core the runtime needs to keep up
# With --against, `was` is the total saved under that name and `x` is total / was. A program marked CHANGED sent
# bytes, or read a process table, that differ from the saved run's. A program marked EDITED has a text other than
# the text the saved run measured (`source`, the SHA-256 of the file, is saved with each program): its saved total
# is not printed, and the last line's `was` and `x` leave it out. A saved program with no `source` is compared
# without that check, and the script prints how many there were.
require "digest"
require "json"
require "open3"

ROOT = File.expand_path("..", __dir__)
BENCH = File.join(ROOT, "build/runtime/sp-bench")
EXAMPLES = File.expand_path("../../etc/examples", ROOT)
SAVED = File.join(ROOT, "build/bench")
SAME = %w[reached job ticks frames sounds bytes hash tables table_values table_hash collects memory]            # equal on every run
TIMES = %w[boot_ms head_ms tick_ms tick_median_us tick_p99_us tick_max_us table_ms table_max_us collect_ms collect_max_us]  # lowest of the runs

args, passed = ARGV.dup, []
if (i = args.index("--"))
  passed = args[(i + 1)..]
  args = args[0...i]
end
opt = { "--seconds" => "60", "--runs" => "3", "--save" => nil, "--against" => nil }
programs = []
until args.empty?
  a = args.shift
  if opt.key?(a)
    opt[a] = args.shift or abort "#{a} needs a value"
  elsif a.start_with?("-")
    abort "usage: bench-runtime.rb [--seconds N] [--runs N] [--save NAME] [--against NAME] [program.rb ...] [-- sp-bench arguments]"
  else
    programs << a
  end
end
programs = Dir[File.join(EXAMPLES, "**/*.rb")].sort if programs.empty?
abort "no sp-bench: run scripts/build-runtime.sh --bench" unless File.executable?(BENCH)
runs = opt["--runs"].to_i
was = opt["--against"] && JSON.parse(File.read(File.join(SAVED, "#{opt['--against']}.json")))["programs"]

name_of = ->(file) { File.expand_path(file).start_with?(EXAMPLES + "/") ? File.expand_path(file).sub(EXAMPLES + "/", "").sub(/\.rb\z/, "") : file }
total_of = ->(r) { r["tick_ms"] + r["table_ms"] + r["collect_ms"] }
same_text = ->(w, r) { w["source"].nil? || w["source"] == r["source"] }

head = format("%-28s %6s %8s %7s %7s %8s %8s %8s %8s %6s", "program", "sounds", "tick", "median", "p99", "longest", "table", "collect", "total", "core %")
head += format(" %8s %5s", "was", "x") if was
puts head

results = {}
programs.each do |file|
  name = name_of.(file)
  got = Array.new(runs) do
    out, err, status = Open3.capture3("nice", BENCH, "--seconds", opt["--seconds"], *passed, file)
    unless status.success?
      puts format("%-28s FAILED: %s", name, err.lines.first.to_s.chomp)
      break nil
    end
    JSON.parse(out)
  end
  next unless got
  SAME.each { |k| abort "#{name}: #{k} differs between runs (#{got.map { |r| r[k] }.uniq.join(', ')}): the run is not deterministic" if got.map { |r| r[k] }.uniq.size > 1 }
  r = got.first.slice(*SAME, "fenced", "seconds", "link_bpm")
  TIMES.each { |k| r[k] = got.map { |g| g[k] }.min }
  r["source"] = Digest::SHA256.file(file).hexdigest
  results[name] = r
  total = total_of.(r)
  line = format("%-28s %6d %8.1f %7.0f %7.0f %8.0f %8.1f %8.1f %8.1f %6.2f", name[0, 28], r["sounds"], r["tick_ms"], r["tick_median_us"], r["tick_p99_us"], r["tick_max_us"],
    r["table_ms"], r["collect_ms"], total, r["reached"] > 0 ? total / (r["reached"] * 10) : 0)
  if was
    w = was[name]
    line += if w.nil?
      "        -     -"
    elsif !same_text.(w, r)
      "        -     -  EDITED"
    else
      format(" %8.1f %5.2f%s", total_of.(w), total / total_of.(w), w.values_at("hash", "table_hash") == r.values_at("hash", "table_hash") ? "" : "  CHANGED")
    end
  end
  puts line
  $stdout.flush
end

unless results.empty?
  sum = ->(k) { results.values.sum { |r| r[k] } }
  total = results.values.sum(&total_of)
  line = format("%-28s %6d %8.1f %7s %7s %8.0f %8.1f %8.1f %8.1f %6.2f", "all #{results.size}", sum.("sounds"), sum.("tick_ms"), "", "", results.values.map { |r| r["tick_max_us"] }.max,
    sum.("table_ms"), sum.("collect_ms"), total, total / (sum.("reached") * 10))
  if was
    both = (results.keys & was.keys).select { |n| same_text.(was[n], results[n]) }
    then_, now = both.sum { |n| total_of.(was[n]) }, both.sum { |n| total_of.(results[n]) }
    line += format(" %8.1f %5.2f", then_, now / then_) unless both.empty?
  end
  puts line
  unchecked = was ? (results.keys & was.keys).count { |n| was[n]["source"].nil? } : 0
  puts "no source saved in #{opt['--against']}.json for #{unchecked} of these: an edited text among them is not marked" if unchecked > 0
end

if opt["--save"]
  Dir.mkdir(SAVED) unless Dir.exist?(SAVED)
  path = File.join(SAVED, "#{opt['--save']}.json")
  File.write(path, JSON.pretty_generate("seconds" => opt["--seconds"].to_f, "runs" => runs, "arguments" => passed, "programs" => results) + "\n")
  puts "saved #{path}"
end
