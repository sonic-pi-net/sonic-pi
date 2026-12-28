# expected: by hand
# defonce evaluates its block once, in the thread that calls it, and then returns that value. Sonic Pi gives the block a thread of its own
defonce :setup do
  puts "evaluating"
  42
end
puts setup
sleep 0.1
puts setup
defonce :setup do
  puts "again?"
  43
end
puts setup
