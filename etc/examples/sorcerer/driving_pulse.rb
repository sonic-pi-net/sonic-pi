# Coded by Sam Aaron

load_sample :drum_heavy_kick

live_loop :drums do
  sample :drum_heavy_kick, rate: 0.75
  sleep 1
  sample :drum_heavy_kick
  sleep 1
end

live_loop :synths do
  use_synth :mod_pulse
  use_synth_defaults amp: 1, mod_range: 15, cutoff: 80, pulse_width: 0.2, attack: 0.06, release: 1.2,  mod_phase: 0.5, mod_invert_wave: 1
  play 30
  sleep 0.5
  play 38
  sleep 0.5
end
