# expected: by hand
# horizon: 4.001
# A loop's priority: edited as it plays holds from the top of its next time round. It is still the same loop: its ticks go on, and nothing is played twice. Until then :getter sees what :setter set the time before
live_loop :setter do
  set :foo, tick
  play 60 + look, release: 0.1
  sleep 1
end
live_loop :getter do
  puts get(:foo)
  sleep 1
end
# run again at 1.5
live_loop :setter, priority: :high do
  set :foo, tick
  play 60 + look, release: 0.1
  sleep 1
end
