# a ring read with a range gives what an array does, from the range's first index to its last; take_last gives the whole ring when asked for its size or more
use_bpm 120   # at twice the tempo: specs/lang/ring_ranges.rb
r = (ring 1, 2, 3, 4, 5)
puts r[0..2]
puts r[2..3]
puts r[1...3]
puts r[1..-1]
puts r[-3..-1]
puts r[1..]
puts r[..1]
puts (ring 1, 2, 3).take_last
puts (ring 1, 2, 3).take_last(2)
puts (ring 1, 2, 3).take_last(3)
puts (ring 1, 2, 3).take_last(5)
