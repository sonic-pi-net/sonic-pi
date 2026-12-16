# a live_loop that breaks out of a time_warp keeps its time, round after round
# horizon: 2
live_loop :a do
  time_warp 0.125 do
    play 60 + tick
    break if look.odd?
    play 80
  end
  play 50
  sleep 0.25
  stop if look == 5
end
live_loop :b do
  play 40
  sleep 0.5
  stop if tick == 2
end
