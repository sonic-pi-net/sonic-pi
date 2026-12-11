# live_loop :a called again in the body of live_loop :a: the loop keeps its thread and its scope fx, and plays the second body from its next time round
# horizon: 2.201
live_loop :a do
  play 60, release: 0.2
  live_loop :a do
    play 64, release: 0.2
    sleep 0.5
  end
  sleep 0.5
end
