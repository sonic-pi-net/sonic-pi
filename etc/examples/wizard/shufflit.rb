# Coded by Sam Aaron

use_debug false
use_random_seed 667
load_sample :ambi_lunar_land
sleep 2

live_loop :travelling do
  use_synth :beep
  notes = scale(:e3, :minor_pentatonic, num_octaves: 1)
  use_random_seed 679
  tick_reset_all
  with_fx :echo, phase: 0.25, decay: 4, mix: 0.4, reps: 16 do
    sleep 0.5
    play notes.choose, attack: 0, release: 0.2, pan: (range -1, 1, step: 0.125).tick, amp: rrand(2, 2.5)
  end
end

live_loop :comet, auto_cue: false do
  if one_in 4
    sample :ambi_lunar_land
    puts :comet_landing
  end
  sleep 16
end

live_loop :shuff, auto_cue: false do
  with_fx :hpf, cutoff: 10, reps: 8 do
    tick
    sleep 0.5
    sample :bd_tek, amp: factor?(look, 8) ? 6 : 4
    sleep 0.5
    use_synth :tb303
    use_synth_defaults cutoff_attack: 2, cutoff_release: 0, env_curve: 2
    play (knit :e2, 24, :c2, 8).look, release: 3, cutoff: (range 70, 90).look, amp: 2 if factor?(look, 2)
    sample :sn_dub, rate: -1, sustain: 0, release: (knit 0.1, 3, 1, 1).look
  end
end
