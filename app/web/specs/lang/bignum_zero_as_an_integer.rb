# a zero that big-number arithmetic made is 0 wherever an Integer is asked for: a count, an index, a shift; and a
# small number made the same way is that number. OSV-2022-599 (mruby, July 2022): a big number that had come to
# zero keeps no digits, and reading it as an Integer (mrb_bint_as_int, for a method's argument) read digits that
# were not there. Fixed upstream in d2d105b58, which the mruby here has.
big = 18446744073709551616                          # 2**64
bigger = 340282366920938463463374607431768211456    # 2**128
zeros = [
  big - big, big % big, bigger % big, (big * 5) % 5, big * 0, 0 * bigger, -big + big,
  (bigger - bigger) * big, big - 18446744073709551615 - 1, (big * big) - bigger, big & 0, (bigger / big) - big,
]
zeros.each_with_index do |z, i|
  puts "zero #{i}: #{z} #{z == 0} #{z.zero?} #{z + 7} #{z * big}"
  puts "  as a count: [#{"ab" * z}] #{Array.new(z).length} #{[1, 2, 3].first(z).length} #{[4, 5, 6].take(z).length}"
  puts "  as an index: #{[7, 8, 9][z]} #{"xyz"[z]} #{[7, 8, 9].rotate(z)[0]} #{[7, 8, 9].fetch(z)}"
  puts "  as a shift: #{1 << z} #{256 >> z} #{(big << z) == big} #{(bigger >> z) == bigger}"
  puts "  as a start: #{(z..2).to_a.length} #{[10, 20, 30][z, 2].length} #{z.succ}"
end

# small numbers that came out of big arithmetic are Integers like any other
twos = [big + 2 - big, (bigger + 2) % big, (big * 2) / big, bigger / big / 9223372036854775808]
twos.each_with_index do |n, i|
  puts "two #{i}: #{n} [#{"ab" * n}] #{[7, 8, 9][n]} #{1 << n} #{Array.new(n).length} #{"xyz"[n]}"
end

# and one too big to be a count or an index gives nothing, whether by an error or by nil: never some other element
nothing = ->(&ask) { v = begin; ask.call; rescue StandardError; nil; end; v.nil? ? "nothing" : "SOMETHING #{v.inspect}" }
[big, bigger, -big, -bigger].each_with_index do |n, i|
  puts "too big #{i}: #{nothing.() { [7, 8, 9][n] }} #{nothing.() { "xyz"[n] }} #{nothing.() { [7, 8, 9].fetch(n) }} #{nothing.() { ("ab" * n).length }} #{nothing.() { Array.new(n).length }}"
end
