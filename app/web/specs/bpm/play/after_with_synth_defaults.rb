# a play after with_synth_defaults, in a thread that set none of its own, has no defaults again
use_bpm 120   # at twice the tempo: specs/play/after_with_synth_defaults.rb
with_synth_defaults amp: 0.5 do
  play 60
end
play 61
with_merged_synth_defaults pan: 1 do
  play 62
end
play 63
