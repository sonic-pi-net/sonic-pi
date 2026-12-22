# Run again with :stop ends the synth the run before started
# horizon: 0.6
live_audio :foo
sleep 0.5
# run again at 1
live_audio :foo, :stop
sleep 0.5
