# live_audio run again with stereo: true ends the mono synth and starts a stereo one, with that call's opts. Sonic Pi
# keeps the mono synth and gives it the opts: stereo: does nothing until the name is stopped.
# expected: by hand
# horizon: 0.6
live_audio :foo, amp: 0.5
sleep 0.5
# run again at 1
live_audio :foo, stereo: true, pan: 0.5
sleep 0.5
