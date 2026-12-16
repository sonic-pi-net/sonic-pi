# every with_ setting is put back when its block is left by break
use_bpm 120   # at twice the tempo: specs/left_early/settings.rb
puts "before", current_synth, current_synth_defaults, current_sample_defaults, current_transpose, current_octave
puts current_cent_tuning, current_arg_checks, current_debug, current_midi_defaults, current_sched_ahead_time
puts current_random_source, [rand_look, current_random_seed]

with_synth(:saw) { break }
with_synth_defaults(amp: 0.1) { break }
with_merged_synth_defaults(pan: 1) { break }
with_sample_defaults(amp: 0.1) { break }
with_merged_sample_defaults(pan: 1) { break }
with_transpose(12) { break }
with_octave(1) { break }
with_cent_tuning(50) { break }
with_tuning(:just, :c) { break }
with_arg_checks(!current_arg_checks) { break }
with_arg_bpm_scaling(false) { break }
with_debug(!current_debug) { break }
with_midi_defaults(channel: 3) { break }
with_merged_midi_defaults(channel: 4) { break }
with_midi_logging(false) { break }
with_cue_logging(false) { break }
with_timing_warnings(false) { break }
with_timing_guarantees(true) { break }
with_sched_ahead_time(2) { break }
with_real_time { break }
with_random_seed(42) { rand; break }
with_random_source(:pink) { break }

puts "after", current_synth, current_synth_defaults, current_sample_defaults, current_transpose, current_octave
puts current_cent_tuning, current_arg_checks, current_debug, current_midi_defaults, current_sched_ahead_time
puts current_random_source, [rand_look, current_random_seed]
use_bpm 240
play :e4, release: 1
midi_note_on :e4
sample :drum_cowbell
cue :heard
