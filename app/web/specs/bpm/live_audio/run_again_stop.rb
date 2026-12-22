# Run again with :stop ends the synth the run before started
# horizon: 0.6
use_bpm 120   # at twice the tempo: specs/live_audio/run_again_stop.rb
live_audio :foo
sleep 0.5
# run again at 1
use_bpm 120
live_audio :foo, :stop
sleep 0.5
