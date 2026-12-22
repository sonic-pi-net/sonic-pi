# Run again: an opt left out stays as it was, and one given changes
# horizon: 0.6
use_bpm 120   # at twice the tempo: specs/live_audio/run_again_opts_left_out.rb
live_audio :foo, amp: 0.5, pan: -1, input: 2
sleep 0.5
# run again at 1
use_bpm 120
live_audio :foo, pan: 1
sleep 0.5
# run again at 2
use_bpm 120
live_audio :foo
sleep 0.5
