# sync inside density, with_bpm_mul or after use_bpm_mul keeps the tempo it found, not that tempo multiplied again
use_bpm 120   # at twice the tempo: specs/sleep/sync_in_density.rb
use_bpm 120
in_thread do
  12.times do
    sleep 1
    cue :x
  end
end
density 2 do
  sync :x
  puts "in density", current_bpm
  play 60
  sleep 0.5
  play 62
end
puts "after density", current_bpm
with_bpm_mul 3 do
  2.times do
    sync :x
    puts "in with_bpm_mul", current_bpm
  end
end
puts "after with_bpm_mul", current_bpm
use_bpm_mul 0.5
sync :x
puts "after use_bpm_mul", current_bpm
play 64
sleep 1
play 65
