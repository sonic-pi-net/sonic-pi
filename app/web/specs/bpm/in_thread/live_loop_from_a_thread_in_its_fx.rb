# live_loop :a called again from a thread started inside a with_fx in the body of live_loop :a: the loop does not move into that fx
# horizon: 2.201
use_bpm 120   # at twice the tempo: specs/in_thread/live_loop_from_a_thread_in_its_fx.rb
live_loop :a do
  with_fx :reverb do
    play 60, release: 0.2
    in_thread do
      live_loop :a do
        play 64, release: 0.2
        sleep 0.5
      end
    end
    sleep 0.5
  end
end
