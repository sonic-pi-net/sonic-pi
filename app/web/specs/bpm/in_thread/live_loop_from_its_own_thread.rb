# live_loop :a called again inside a with_fx in a thread that live_loop :a started: the loop does not move into that fx, and the fx is freed without waiting for the loop
# horizon: 2.201
use_bpm 120   # at twice the tempo: specs/in_thread/live_loop_from_its_own_thread.rb
live_loop :a do
  play 60, release: 0.2
  in_thread do
    with_fx :echo do
      live_loop :a do
        play 64, release: 0.2
        sleep 0.5
      end
    end
  end
  sleep 0.5
end
