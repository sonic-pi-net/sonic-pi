# expected: by hand
# horizon: 2.001
# priority: says which threads go first at one moment, and a get sees what a thread of a higher priority set at that very moment: :getter prints 1 2 3. :early has no priority of its own, so what it sets is seen from the next moment on: the first line is nil
live_loop :setter, priority: :high do
  set :foo, tick + 1
  sleep 1
end
live_loop :early do
  set :bar, tick + 1
  sleep 1
end
live_loop :getter do
  puts get(:foo), get(:bar)
  sleep 1
end
