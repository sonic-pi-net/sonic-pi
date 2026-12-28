# expected: by hand. On the desktop, on Link, a note between a new schedule-ahead and the next sleep is heard that much
# later than its beat, and so after the notes that follow it. Here it stays on its beat.
# logical time is unaffected by set_sched_ahead_time!
set_sched_ahead_time! 1
play 60
sleep 0.5
play 62
# nor by a thread's own
use_sched_ahead_time 0.5
play 64
with_sched_ahead_time 2 do
  play 65
  sleep 0.5
  play 67
end
play 69
