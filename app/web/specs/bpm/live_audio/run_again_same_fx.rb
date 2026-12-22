# Run again with the same with_fx: the synth moves into the new run's fx, with the new opts, and the old fx is freed
# horizon: 2.6
use_bpm 120   # at twice the tempo: specs/live_audio/run_again_same_fx.rb
with_fx :level, kill_delay: 0.25 do
  live_audio :foo, amp: 0.5
end
sleep 0.5
# run again at 1
use_bpm 120
with_fx :level, kill_delay: 0.25 do
  live_audio :foo, amp: 0.7
end
sleep 2.5
