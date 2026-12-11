# Coded by Sam Aaron

with_fx :reverb, mix: 0.5 do
  live_loop :oceans do
    s = synth [:bnoise, :cnoise, :gnoise].choose, amp: rrand(0.5, 1.5), attack: rrand(0, 8), sustain: rrand(0, 4), release: rrand(2, 10), cutoff_slide: rrand(0, 10), cutoff: rrand(60, 100), pan: rrand(-1, 1), pan_slide: rrand(2, 10), amp: rrand(0.5, 1)
    control s, pan: rrand(-1, 1), cutoff: rrand(60, 110)
    sleep rrand(4, 8)
  end
end
