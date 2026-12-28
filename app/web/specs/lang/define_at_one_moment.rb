# expected: by hand
# What a call runs when another thread defines the function at that very moment: as a get, what was there before it. So a thread's name makes no difference
use_bpm 60
define(:foo) { 1 }
define(:who) { |x, y = 2| return [x, y] if y > 1; :one }
[:aa, :zz].each do |n|
  in_thread(name: n) do
    sleep (n == :aa ? 1 : 3)
    define(:foo) { n == :aa ? 2 : 3 }
    puts [:its_own, foo]                      # 2, 3: its own, on the next line
    in_thread { puts [:one_it_started, foo] } # 2, 3
    cue :changed
  end
end
in_thread(name: :mm) do
  5.times do
    puts [:beside, foo]                       # 1, 1, 2, 2, 3
    sleep 1
  end
end
in_thread(name: :nn) do
  2.times do
    sync :changed
    puts [:woken, foo]                        # 2, 3: it was there before the cue
    sleep 0.5
  end
end
# one with a higher priority goes first, and is seen
in_thread(name: :xx, priority: :high) { sleep 5; define(:foo) { 4 } }
in_thread(name: :bb) { sleep 5; puts [:lower, foo] }                     # 4
# twice at one moment
in_thread(name: :cc) { sleep 6; define(:foo) { 5 }; define(:foo) { 6 }; puts [:twice, foo] }   # 6
in_thread(name: :dd) { sleep 6; puts [:beside_twice, foo]; sleep 1; puts [:after_twice, foo] } # 4, 6
# never defined before: not there yet for anyone else, wherever they come
in_thread(name: :ee) { sleep 8; define(:fresh) { :there } }
in_thread(name: :ff) { sleep 8; begin; puts fresh; rescue NameError; puts :not_yet; end; sleep 1; puts [:then, fresh] }
in_thread(name: :dc) { sleep 8; begin; puts fresh; rescue NameError; puts :not_yet; end }
# arguments and return go as ever, for the one before too
in_thread(name: :gg) { sleep 10; define(:who) { |x| [:new, x] } }
in_thread(name: :hh) { sleep 10; puts [who(1), who(1, 0), who(3, 4)]; sleep 1; puts who(1) }  # [[1, 2], :one, [3, 4]], then [:new, 1]
