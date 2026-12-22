# on: false starts nothing and changes nothing; on: true does both
# horizon: 1.6
live_audio :foo, on: false
sleep 0.5
live_audio :foo, amp: 0.5, on: true
sleep 0.5
with_fx :level do
  live_audio :foo, amp: 0.2, on: false
end
sleep 0.5
