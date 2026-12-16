# tuplets and with_swing, which play through density and time_warp, leave the thread's time and tempo as they were
use_bpm 120   # at twice the tempo: specs/left_early/tuplets_and_swing.rb
use_bpm 120
tuplets [60, [61, 62], 63], swing: 0.1 do |n|
  play n
  break if n == 61
end
puts "tuplets", current_bpm, vt
sleep 0.5
play 64
with_swing 0.25, pulse: 1 do
  play 65
  break
end
puts "with_swing", vt
play 66
sleep 0.25
play 67
