# OSV-2022-599 (mruby, OSS-Fuzz issue 49268, July 2022). mpz_get_int read the second digit of a big number that had
# only one digit allocated. Integer#** and Integer#pow returned such a number when the exponent was 0, and
# mrb_bint_as_int called mpz_get_int on it when it was passed to a method as an index, a count or a shift. mruby
# fixed mpz_get_int in b84bca666, which is in the mruby we build. This spec raises big numbers to the power 0 and
# passes each result to methods that take an Integer.
use_bpm 120   # at twice the tempo: specs/lang/bignum_power_zero_as_an_integer.rb
big = 18446744073709551616                          # 2**64
bigger = 340282366920938463463374607431768211456    # 2**128
ones = [big ** 0, bigger ** 0, (-big) ** 0, (big * bigger) ** 0, (big + 1) ** 0, big.pow(0, 7), bigger.pow(0, big)]
ones.each_with_index do |n, i|
  puts "one #{i}: #{n} #{n == 1} #{n + 7} #{n * big} #{n - 1}"
  puts "  as a count: [#{"ab" * n}] #{Array.new(n).length} #{[1, 2, 3].first(n).length} #{[4, 5, 6].take(n).length}"
  puts "  as an index: #{[7, 8, 9][n]} #{"xyz"[n]} #{[7, 8, 9].rotate(n)[0]} #{[7, 8, 9].fetch(n)}"
  puts "  as a shift: #{1 << n} #{256 >> n} #{(big << n) == big * 2} #{(bigger >> n) == bigger / 2}"
  puts "  as a start: #{(n..2).to_a.length} #{[10, 20, 30][n, 2].length} #{n.succ}"
end

# the same big numbers to the power 1 and 2 are still big
[big, bigger, -big].each_with_index do |n, i|
  puts "power #{i}: #{(n ** 1) == n} #{(n ** 2) == n * n} #{n.pow(1, 1000)} #{n.pow(2, 1000)}"
end
