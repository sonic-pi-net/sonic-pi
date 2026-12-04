# expected: by hand
# an array nested 3,000 deep, asked for its text: the interpreter's own depth limit stops it, as an error the program
# can rescue; the run carries on
a = []
3000.times { a = [a] }
begin
  a.inspect
rescue SystemStackError
  puts "too deep"
end
play 60
