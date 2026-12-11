# Coded by Sam Aaron

use_debug false

live_loop :skit do
  with_fx :slicer, phase: 2, invert_wave: 1, wave: 0 do
    with_fx :slicer, wave: 0, phase: 0.5 do
      sample :loop_mika, rate: 1, amp: 2
    end
    sleep 16
  end
end

live_loop :foo, auto_cue: false do
  tick(:note) if factor? tick, 4
  use_synth :square
  density 2 do
    play (knit :c2, 2, :e1, 1, :f3, 1).look(:note), release: 0, attack: 0.5, amp: 1, cutoff: rrand_i(70, 130)
    sleep 1
  end
end

live_loop :kik, auto_cue: false do
  density 1 do
    sample :bd_haus, amp: 2
    sleep 1
  end
end

live_loop :piano, auto_cue: false do
  sleep 8
  with_fx :slicer, phase: 0.5, wave: 1 do
    sleep 8
    sample :ambi_piano, amp: 2
  end
end
