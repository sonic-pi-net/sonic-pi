# live_audio starts one synth a name, mono or stereo, with the opts it is given
# horizon: 0.6
use_bpm 120   # at twice the tempo: specs/live_audio/start.rb
live_audio :a
live_audio :b, input: 3, amp: 0.5
live_audio :c, stereo: true, pan: -0.5
sleep 0.5
