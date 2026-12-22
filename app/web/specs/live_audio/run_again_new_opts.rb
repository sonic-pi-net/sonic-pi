# Run again with a new amp: the same synth plays on, at the new amp
# horizon: 0.6
live_audio :foo
sleep 0.5
# run again at 1
live_audio :foo, amp: 0.3
sleep 0.5
