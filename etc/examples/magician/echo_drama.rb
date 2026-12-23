# Coded by Sam Aaron

use_synth :tb303
use_random_seed 3
use_debug false

with_fx :reverb do
  with_fx(:echo, phase: 0.5, decay: 8) do
    live_loop :echoes do
      play chord([:b1, :b2, :e1, :e2, :b3, :e3].choose, :minor).choose, cutoff: rrand(40, 100), amp: 0.5, attack: 0, release: rrand(2, 4), cutoff_max: 110
      sleep [0.5, 1, 1, 1, 2, 2].choose
    end
  end
end
