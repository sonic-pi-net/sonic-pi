# live_audio called again where it already is takes the opts that changed since the last call; with none changed it is
# left as it is, whatever control did to it since. Sonic Pi ignores the opts of such a call.
# expected: by hand
# horizon: 2.1
live_audio :foo, amp: 0.5, pan: -1
sleep 0.5
live_audio :foo, amp: 0.2, pan: -1
sleep 0.5
control pan: 1
live_audio :foo, amp: 0.2, pan: -1
sleep 0.5
live_audio :foo
sleep 0.5
