# live_audio called again from an in_thread is in the same run, so plays on as it is; inside a with_fx there it moves
# horizon: 1.6
use_bpm 120   # at twice the tempo: specs/live_audio/from_a_thread.rb
live_audio :foo, amp: 0.5
in_thread do
  sleep 0.5
  live_audio :foo, amp: 0.5
  sleep 0.5
  with_fx :level do
    live_audio :foo, amp: 0.7
  end
end
sleep 1.5
