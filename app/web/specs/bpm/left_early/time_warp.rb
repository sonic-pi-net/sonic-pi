# a time_warp left by break, return, throw or a rescued error puts the thread back at its own time, out of the warp
use_bpm 120   # at twice the tempo: specs/left_early/time_warp.rb
define :left_by_return do
  time_warp 0.5 do
    play 61
    return
  end
end

play 60
time_warp 0.5 do
  play 61
  break
end
puts "break", vt, current_beat
sleep 0.25
play 62

left_by_return
puts "return", vt, current_beat
sleep 0.25
play 63

catch :out do
  time_warp(0.5) { throw :out }
end
puts "throw", vt, current_beat
sleep 0.25
play 64

begin
  time_warp 0.5 do
    play 61
    raise "rescued"
  end
rescue
  puts "error", vt, current_beat
end
sleep 0.25
play 65

# the thread is out of the warp: a sync in one is refused, and a get sees only what has happened by now
in_thread do
  sleep 0.25
  cue :go
end
sync :go
play 66
