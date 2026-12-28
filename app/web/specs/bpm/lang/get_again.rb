# a value read again is the same value until it is set again: lists, rings, maps and strings, two names that hold the same, and names with characters an address can't have. What is read can't be changed in place
use_bpm 120   # at twice the tempo: specs/lang/get_again.rb
set :a, [1, 2.5, :x, "s", [3, nil]]
set :b, (ring 1, 2, 3)
set :c, [1, 2, 3]
set :m, {k: [1, 2]}
2.times { puts get(:a), get(:b), get(:c), get(:m)[:k] }
puts get(:b)[4], get(:c)[4].inspect
begin
  get(:c) << 4
rescue => e
  puts "frozen"
end
puts get(:c)
puts get(:c) + [4], get(:b).reverse, get(:b)
set :c, [1, 2, 4]
puts get(:c), get(:b)
set :"odd name?", [7]
puts get(:"odd name?"), get("/set/odd_name_")
cue :c, 9
puts get(:c)
sleep 1
puts get(:c), get(:a)
in_thread do
  puts sync(:go)
  puts sync(:go)
end
sleep 1
cue :go, 1, 2
sleep 1
cue :go, 1, 2
