# live_audio :name, :stop (or nil) ends that synth alone; one never started is no error; it can start again
# horizon: 2.1
use_bpm 120   # at twice the tempo: specs/live_audio/stop.rb
live_audio :a
live_audio :b
live_audio :c
sleep 0.5
live_audio :a, :stop
live_audio :b, nil
live_audio :d, :stop
sleep 1
live_audio :a, amp: 0.5
sleep 0.5
