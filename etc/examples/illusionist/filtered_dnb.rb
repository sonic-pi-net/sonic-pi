# Coded by Sam Aaron

with_fx :rlpf, cutoff: 10, cutoff_slide: 16 do |c|
  live_loop :dnb do
    sample :bass_dnb_f, amp: 5
    sample :loop_amen, beat_stretch: 4, amp: 5
    sleep 4
    control c, cutoff: rrand(40, 120), cutoff_slide: rrand(4, 16)
  end
end
