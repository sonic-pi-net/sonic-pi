# Coded by Sam Aaron

use_debug false
notes = (scale :e1, :minor_pentatonic, num_octaves: 2).shuffle

live_loop :rerezzed do
  tick_reset
  t = 0.08   # each slide starts this long before its step and lands on it
  with_fx :bitcrusher do
    s = synth :dsaw, note: :e3, sustain: 16, note_slide: t, release: 0
    64.times do
      sleep 0.25 - t
      control s, note: notes.tick
      sleep t
    end
  end
end

live_loop :industry do
  sample :loop_industrial, beat_stretch: 2
  sleep 2
end

live_loop :drive do
  sample :bd_haus, amp: 3
  sleep 1
end
