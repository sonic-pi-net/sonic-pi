# expected: by hand
# code nested 3,000 brackets deep, compiled as the program runs: the parser's own nesting limit refuses it, as an error
# the program can rescue; the run carries on
begin
  eval("[" * 3000 + "]" * 3000)
rescue SyntaxError => e
  puts e.message
end
play 60
