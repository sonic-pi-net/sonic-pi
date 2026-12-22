# on: false starts nothing and changes nothing; on: true does both
# horizon: 1.6
use_bpm 120   # at twice the tempo: specs/live_audio/on.rb
live_audio :foo, on: false
sleep 0.5
live_audio :foo, amp: 0.5, on: true
sleep 0.5
with_fx :level do
  live_audio :foo, amp: 0.2, on: false
end
sleep 0.5
