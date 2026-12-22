# live_audio in a live_loop, run again with a new amp: the synth takes it as the loop next goes round, once. Sonic Pi
# ignores it, as the loop is still in the run it began in.
# expected: by hand
# horizon: 1.6
live_loop :l do
  live_audio :foo, amp: 0.5
  sleep 0.5
end
# run again at 0.75
live_loop :l do
  live_audio :foo, amp: 0.2
  sleep 0.5
end
