use_synth :tb303

live_loop :foo do
  sleep 1
end

sync :foo

with_fx :reverb do
  with_fx :slicer, phase: 1, wave: 0, invert_wave: 1 do
    play 50 - 24, cutoff: 120, cutoff_attack: 0.6, res: 0.93, release: 120
  end
end
