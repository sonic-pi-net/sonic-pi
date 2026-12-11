# live_loop :a called again inside a with_fx in the body of live_loop :a: the loop does not move into that fx
# horizon: 2.201
use_bpm 120   # at twice the tempo: specs/in_thread/live_loop_in_its_own_fx.rb
live_loop :a do
  with_fx :echo do
    play 60, release: 0.2
    live_loop :a do
      play 64, release: 0.2
      sleep 0.5
    end
    sleep 0.5
  end
end
