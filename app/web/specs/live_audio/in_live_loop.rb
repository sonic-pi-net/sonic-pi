# live_audio in a live_loop starts once and plays on as the loop goes round
# horizon: 1.6
live_loop :l do
  live_audio :foo, amp: 0.5
  sleep 0.5
end
