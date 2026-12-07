# Divides big numbers by shorter ones and prints the quotient and remainder, and checks that a number built as
# q * y + r divides back into q and r. Until 441c6ea30 (August 2022) the first step of mruby's udiv read the digit
# above the dividend's top digit. That is not the bug that OSV-2022-679 reports: bignum_division_leading_zeros.rb
# covers that one.
use_bpm 120   # at twice the tempo: specs/lang/bignum_division_by_length.rb
doubled = [1]; 320.times { doubled << doubled.last * 2 }
p2 = ->(n) { doubled[n] }   # 2**n from a table made by doubling: no number here is made by dividing
# puts takes each number as a separate argument. The fuzz target that runs this spec under the sanitizers
# (runtime/fuzz/fuzz_program.c) stops a program after 3,000,000 instructions, and puts of one long string costs
# about 30 instructions a character.
show = ->(x, y) { puts :x, x, :y, y, :q, x / y, :r, x % y }

# a divisor of each length, and a dividend from one bit to four digits longer
[17, 32, 33, 64, 65, 96, 128, 129].each do |ybits|
  [1, 15, 16, 17, 31, 32, 33, 63, 64, 65, 96, 128].each do |more|
    xbits = ybits + more
    ys = [p2.(ybits - 1), p2.(ybits - 1) + 1, p2.(ybits) - 1]        # top digit as small, and as large, as it gets
    xs = [p2.(xbits - 1), p2.(xbits) - 1, p2.(xbits - 1) + p2.(ybits - 1)]
    xs.each { |x| ys.each { |y| show.(x, y) } }
  end
end

# a multiple of the divisor, and one less and one more than it
[40, 64, 100, 128, 200].each do |bits|
  y = p2.(bits) - p2.(bits / 2) + 1
  [1, 2, 3, p2.(16), p2.(32) - 1, p2.(64) + 1, y, y + 1].each do |q|
    show.(q * y, y)
    show.(q * y - 1, y)
    show.(q * y + 1, y)
  end
end

# numbers made as q * y + r, from a generator that always gives the same ones, divide back into q and r
seed = 20221107
digits = ->(bits) { v = 0; (bits / 16).times { seed = (seed * 1103515245 + 12345) % 2147483648; v = v * 65536 + (seed / 32768) }; v }
wrong = []
done = 0
[32, 48, 64, 96, 128, 192, 256].each do |ybits|
  [0, 16, 32, 48, 64, 96, 128, 256].each do |qbits|
    12.times do
      y = digits.(ybits) + 1
      q = digits.(qbits)
      r = digits.(ybits - 16)
      r = y - 1 if r >= y
      x = q * y + r
      wrong << "#{x.to_s(16)} / #{y.to_s(16)}" unless x / y == q && x % y == r
      done += 1
    end
  end
end
puts "#{wrong.length} wrong of #{done} #{wrong.first(3).join(" ")}"
