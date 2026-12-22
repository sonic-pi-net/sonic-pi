# live_audio called again inside a with_fx moves into it, with the opts of that call
# horizon: 1.6
live_audio :foo, amp: 0.5
sleep 0.5
with_fx :level do
  live_audio :foo, amp: 0.2
  sleep 0.5
  with_fx :reverb do
    live_audio :foo, pan: 0.5
    sleep 0.5
  end
end
