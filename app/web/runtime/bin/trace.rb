# SPDX-License-Identifier: AGPL-3.0-or-later
# The runtime as a command: prints the trace of a program. Runs under mruby
# (an installed one, or our host build) and under ruby.
#
#   mruby runtime/bin/trace.rb specs/random/rrand.rb
#   ADAPTER="mruby runtime/bin/trace.rb" ruby scripts/check.rb specs/random
WEB = File.join(File.dirname(__FILE__), "../..")
# the runtime's Ruby, as the build compiles it (runtime/load-order.txt), then the reader of a sample file's header,
# which a built runtime leaves to its host
order = File.open(File.join(WEB, "runtime/load-order.txt"), "rb") { |io| io.read }.split("\n").reject { |l| l.empty? || l.start_with?("#") }
(order + ["runtime/lib/sonic_pi/audio_meta.rb"]).each do |f|
  path = File.join(WEB, f)
  eval(File.open(path, "rb") { |io| io.read }, nil, path, 1)
end
SonicPi::Rand.tables.load_dir(File.join(File.dirname(__FILE__), "../../../../etc/buffers"))
# The built-in samples: the oracle's folder, described by their headers.
samples_dir = File.expand_path(File.join(File.dirname(__FILE__), "../../../../etc/samples"))
SonicPi::Samples.builtin_dir = samples_dir
SonicPi::Data::ONSETS.each_key do |file|
  path = File.join(samples_dir, file)
  meta = SonicPi::AudioMeta.read(path)
  SonicPi::Samples.install(path, meta[:num_frames], meta[:num_chans], meta[:sample_rate])
  SonicPi::Samples.install_onsets(path, SonicPi::Data::ONSETS[file])
end
Object.const_set(:SAMPLES_DIR, samples_dir)
file = ARGV[0]
STDOUT.write(SonicPi::Adapter.trace(File.open(file, "rb") { |io| io.read }, file) + "\n")
