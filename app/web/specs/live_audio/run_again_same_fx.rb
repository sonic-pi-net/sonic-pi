# Run again with the same with_fx: the synth moves into the new run's fx, with the new opts, and the old fx is freed
# horizon: 2.6
with_fx :level, kill_delay: 0.25 do
  live_audio :foo, amp: 0.5
end
sleep 0.5
# run again at 1
with_fx :level, kill_delay: 0.25 do
  live_audio :foo, amp: 0.7
end
sleep 2.5
