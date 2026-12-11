# live_loop :a called again from a thread started inside a with_fx in the body of live_loop :a: the loop does not move into that fx
# horizon: 2.201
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
