# dividing one big number by another of the same length gives the quotient and remainder Ruby gives. OSV-2022-652
# (mruby, July 2022): when both had the same number of digits, the long division (udiv) began one step before its
# first and read digits that were not there. Fixed upstream in de2ea3c38, which the mruby here has.
p2 = ->(n) { v = 1; n.times { v *= 2 }; v }   # 2**n by doubling: nothing here is made by dividing
show = ->(x, y) { puts "#{x.to_s(16)} / #{y.to_s(16)} = #{(x / y).to_s(16)} r #{(x % y).to_s(16)}" }

# every length a digit can end on (16, 32 and 64 bits), and one bit either side of each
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
