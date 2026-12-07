# Divides one big number by another of the same length and prints the quotient and remainder. OSV-2022-652 (mruby,
# OSS-Fuzz issue 49542, July 2022): when both numbers had the same number of digits, udiv started its loop one step
# too early and read and wrote outside its arrays. mruby fixed udiv in de2ea3c38, which is in the mruby we build.
use_bpm 120   # at twice the tempo: specs/lang/bignum_division_same_size.rb
doubled = [1]; 320.times { doubled << doubled.last * 2 }
p2 = ->(n) { doubled[n] }   # 2**n from a table made by doubling: no number here is made by dividing
# puts takes each number as a separate argument. The fuzz target that runs this spec under the sanitizers
# (runtime/fuzz/fuzz_program.c) stops a program after 3,000,000 instructions, and puts of one long string costs
# about 30 instructions a character.
show = ->(x, y) { puts :x, x, :y, y, :q, x / y, :r, x % y }

# 18 lengths from 33 to 257 bits: most are a multiple of 32 bits, or one bit either side of one
[33, 48, 63, 64, 65, 95, 96, 97, 127, 128, 129, 160, 191, 192, 193, 255, 256, 257].each do |bits|
  top = p2.(bits - 1)                       # the smallest number that long
  all = top * 2 - 1                         # the largest: every bit set
  mid = top + p2.(bits / 2) + 1
  low = top + 1
  alt = top + p2.(bits - 2)                 # the top two bits set
  values = [top, low, mid, alt, all]
  values.each do |x|
    values.each do |y|
      show.(x, y)
    end
  end
end

# the same lengths with the signs Ruby floors by
[64, 65, 96, 128, 129, 192].each do |bits|
  x = p2.(bits) - 3
  y = p2.(bits - 1) + 5
  show.(-x, y)
  show.(x, -y)
  show.(-x, -y)
  show.(-y, x)
end
