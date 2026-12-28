# expected: by hand
# horizon: 4.001
# Run again at the very moment the loops come round: each plays the body it had once more, wherever its name comes, and the new one from the next time. A Run between beats is heard on the next one
use_bpm 60
live_loop(:aa) { play 60; sleep 1 }
live_loop(:zz) { play 70; sleep 1 }
# run again at 2
use_bpm 60
live_loop(:aa) { play 61; sleep 1 }
live_loop(:zz) { play 71; sleep 1 }
