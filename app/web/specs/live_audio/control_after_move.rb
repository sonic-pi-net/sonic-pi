# control with no node reaches the live_audio called last, one that moved as well as one that started
# horizon: 1.6
live_audio :foo
control amp: 0.5
sleep 0.5
with_fx :level do
  play 60, release: 0.1
  live_audio :foo, pan: 0.5
  control amp: 0.2
end
sleep 1
