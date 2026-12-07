# Passes a zero made by big-number arithmetic to methods that take an Integer: as a count, an index, a shift and the
# start of a range. Small numbers made the same way are passed too. Until d2d105b58 (July 2022) mruby's mpz_get_int
# did pointer arithmetic on the null digit array of such a zero. That is not the bug that OSV-2022-599 reports:
# bignum_power_zero_as_an_integer.rb covers that one.
use_bpm 120   # at twice the tempo: specs/lang/bignum_zero_as_an_integer.rb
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

# small numbers made by big-number arithmetic, passed to the same methods
twos = [big + 2 - big, (bigger + 2) % big, (big * 2) / big, bigger / big / 9223372036854775808]
twos.each_with_index do |n, i|
  puts "two #{i}: #{n} [#{"ab" * n}] #{[7, 8, 9][n]} #{1 << n} #{Array.new(n).length} #{"xyz"[n]}"
end

# a number too big to be a count or an index must raise an error or give nil, and never give an element
nothing = ->(&ask) { v = begin; ask.call; rescue StandardError; nil; end; v.nil? ? "nothing" : "SOMETHING #{v.inspect}" }
[big, bigger, -big, -bigger].each_with_index do |n, i|
  puts "too big #{i}: #{nothing.() { [7, 8, 9][n] }} #{nothing.() { "xyz"[n] }} #{nothing.() { [7, 8, 9].fetch(n) }} #{nothing.() { ("ab" * n).length }} #{nothing.() { Array.new(n).length }}"
end
