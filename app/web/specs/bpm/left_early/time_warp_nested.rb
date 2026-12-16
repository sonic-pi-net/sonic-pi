# leaving an inner time_warp early returns to the outer one's time, still in the outer warp
use_bpm 120   # at twice the tempo: specs/left_early/time_warp_nested.rb
time_warp 0.5 do
  time_warp 0.25 do
    play 60
    break
  end
  puts vt
  play 61
  sleep 1
  play 62
  begin
    sync :never
  rescue SonicPi::Lang::Core::TimeTravelError
    puts "still in the outer warp"
  end
end
puts vt
play 63
# of several times, break leaves them all
time_warp [0, 0.25, 0.5] do |t|
  play 70 + t * 4
  break if t == 0.25
end
puts vt
sleep 0.25
play 64
