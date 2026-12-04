# expected: by hand
# a function that calls itself through a block without end is stopped by the interpreter's own depth limit, as an
# error the program can rescue; the run carries on
f = lambda { |n| [1].each { f.call(n + 1) } }
begin
  f.call(0)
rescue SystemStackError
  puts "too deep"
end
play 60
