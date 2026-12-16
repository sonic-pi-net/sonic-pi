# density, with_bpm_mul, with_bpm and with_sample_bpm put the tempo back when their block is left early
use_bpm 120   # at twice the tempo: specs/left_early/tempo.rb
use_bpm 120
define :density_return do
  density 2 do
    play 60
    return
  end
end

3.times do
  density 2 do
    play 60
    sleep 0.25
    break
  end
end
puts "density, break", current_bpm, vt
density_return
puts "density, return", current_bpm
begin
  density(2) { raise "rescued" }
rescue
  puts "density, error", current_bpm
end
density 2 do
  density(2) { break }
  puts "density in density, break", current_bpm
end
puts "after both", current_bpm

with_bpm_mul(2) { break }
puts "with_bpm_mul, break", current_bpm
begin
  with_bpm_mul(2) { raise "rescued" }
rescue
  puts "with_bpm_mul, error", current_bpm
end

with_bpm 240 do
  play 61
  sleep 0.25
  break
end
puts "with_bpm, break", current_bpm, vt
begin
  with_bpm(240) { raise "rescued" }
rescue
  puts "with_bpm, error", current_bpm
end
with_sample_bpm(:loop_amen) { break }
puts "with_sample_bpm, break", current_bpm

# a sleep and an envelope both follow the tempo
play 62, release: 0.5
sleep 0.5
play 63, release: 0.5
