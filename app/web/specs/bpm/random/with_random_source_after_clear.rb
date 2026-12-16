# with_random_source after clear, which leaves the thread with no random source set, goes back to none
use_bpm 120   # at twice the tempo: specs/random/with_random_source_after_clear.rb
clear
puts rand_look
with_random_source :pink do
  puts rand_look
end
puts current_random_source, rand_look
play 60
