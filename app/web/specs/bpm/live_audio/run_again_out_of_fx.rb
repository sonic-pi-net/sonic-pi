# Run again with the with_fx taken away: the synth moves out into the new run, and the fx it leaves is freed
# horizon: 2.6
use_bpm 120   # at twice the tempo: specs/live_audio/run_again_out_of_fx.rb
with_fx :level, kill_delay: 0.25 do
  live_audio :foo, amp: 0.5
end
sleep 0.5
# run again at 1
use_bpm 120
live_audio :foo, amp: 0.7
sleep 2.5
