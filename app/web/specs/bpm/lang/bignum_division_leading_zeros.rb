# OSV-2022-679 (mruby, OSS-Fuzz issue 49845, August 2022). udiv wrote outside its arrays when the dividend had fewer
# digits than the divisor. udiv returns early when ucmp reports that the dividend is smaller than the divisor, but
# ucmp compared the two allocated sizes, and Integer#^ and Integer#& returned a number with zero digits at its top
# when the top digits of their operands cancelled. mruby fixed udiv in 5ccca7e45, which is in the mruby we build.
# This spec makes dividends with ^ and & whose top digits cancel and divides each by longer numbers.
use_bpm 120   # at twice the tempo: specs/lang/bignum_division_leading_zeros.rb
doubled = [1]; 320.times { doubled << doubled.last * 2 }
p2 = ->(n) { doubled[n] }   # 2**n from a table made by doubling: no number here is made by dividing
# puts takes each number as a separate argument. The fuzz target that runs this spec under the sanitizers
# (runtime/fuzz/fuzz_program.c) stops a program after 3,000,000 instructions, and puts of one long string costs
# about 30 instructions a character.
show = ->(how, top, bits, x, y) do
  q, r = x.divmod(y)
  puts how, top, bits, :x, x, :y, y
  puts :q, x / y, :r, x % y, :divmod, q, r, :remainder, x.remainder(y)
  puts :negative_x, -x / y, -x % y, :negative_y, x / -y, x % -y
end

# top: the bit that cancels. bits: the bit that is left, so the dividend is 2**bits, with zero digits above it.
[160, 192, 256].each do |top|
  [70, 96, 100, 127].each do |bits|
    made = {
      xor: (p2.(top) + p2.(bits)) ^ p2.(top),
      and: (p2.(top) + p2.(bits)) & (p2.(top - 1) + p2.(bits)),
      xor_then_add: ((p2.(top) + p2.(bits)) ^ p2.(top)) + 12345,
    }
    made.each do |how, x|
      # divisors longer than the dividend: with every bit of the top digit set, with only its lowest bit set, and
      # one digit and one bit longer than the dividend
      [p2.(128) - 1, p2.(128) + 1, p2.(160) - 1, p2.(bits + 32) - 1, p2.(bits + 33)].each do |y|
        show.(how, top, bits, x, y)
      end
    end
  end
end

# the same dividends divided by shorter numbers and by themselves
[160, 256].each do |top|
  x = (p2.(top) + p2.(100)) ^ p2.(top)
  [3, p2.(32) - 1, p2.(64) + 1, p2.(99), x, x + 1, x - 1].each { |y| show.(:shorter, top, 100, x, y) }
end
