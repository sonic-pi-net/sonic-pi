# live_loop :a called again in the body of live_loop :a: the loop keeps its thread and its scope fx, and plays the second body from its next time round
# horizon: 2.201
use_bpm 120   # at twice the tempo: specs/in_thread/live_loop_in_its_own_body.rb
live_loop :a do
  play 60, release: 0.2
  live_loop :a do
    play 64, release: 0.2
    sleep 0.5
  end
  sleep 0.5
end
