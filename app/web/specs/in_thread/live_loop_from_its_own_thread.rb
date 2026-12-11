# live_loop :a called again inside a with_fx in a thread that live_loop :a started: the loop does not move into that fx, and the fx is freed without waiting for the loop
# horizon: 2.201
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
