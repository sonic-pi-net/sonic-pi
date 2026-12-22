# live_audio called again after a with_fx, in the same run, moves out of it, and the fx is freed. Sonic Pi moves it too,
# but then keeps that fx for good: a node only counts as gone from a group when it moves to one made later.
# expected: by hand
# horizon: 2.6
with_fx :level, kill_delay: 0.25 do
  live_audio :foo, amp: 0.5
end
sleep 1
live_audio :foo, amp: 0.2
sleep 1.5
