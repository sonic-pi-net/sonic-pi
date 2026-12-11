# expected: by hand
# horizon: 4.201
# Tau's loop move, which Sonic Pi does not have, never moves a loop into a with_fx block of that loop: live_loop :l called again from a thread inside :l's reverb, which is not descended from :l, leaves :l where it is. The 22 filler loops hold every scope slot, so :l and :m have no scope fx. :m starts the thread inside :l's reverb, and the run then moves :m out (loop_move at 1), so the thread's ancestors are :m and the run
22.times do |i|
  live_loop "filler_#{i}" do
    sleep 1
  end
end
live_loop :l do
  with_fx :reverb do
    play 60, release: 0.1
    live_loop :m do
      if tick == 0
        in_thread do
          sleep 1.5
          live_loop :l do
            play 70, release: 0.1
            sleep 0.5
          end
          sleep 0.25
          play 72, release: 0.1
        end
      end
      play 62, release: 0.1
      sleep 1
    end
    sleep 2
  end
end
sleep 1
live_loop :m do
  play 64, release: 0.1
  sleep 1
end
