# with_bpm inside density, with_bpm_mul or after use_bpm_mul puts back the tempo it found, not that tempo multiplied again
use_bpm 120   # at twice the tempo: specs/sleep/with_bpm_in_density.rb
use_bpm 120
density 2 do
  with_bpm 180 do
    puts "in with_bpm, in density", current_bpm
    play 60
    sleep 1
  end
  puts "in density", current_bpm
  play 62
  sleep 1
end
puts "after density", current_bpm
with_bpm_mul 3 do
  2.times do
    with_bpm(60) { sleep 1 }
    puts "in with_bpm_mul", current_bpm
  end
  with_sample_bpm(:loop_amen) { sleep 1 }
  puts "in with_bpm_mul, after with_sample_bpm", current_bpm
end
puts "after with_bpm_mul", current_bpm
use_bpm_mul 0.5
with_bpm(240) { with_bpm(60) { sleep 1 } }
puts "after use_bpm_mul", current_bpm
play 64
sleep 1
play 65
