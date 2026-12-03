# dividing a big number by a shorter one, of every length, gives the quotient and remainder Ruby gives; and a number
# built as q * y + r divides back into q and r. OSV-2022-679 (mruby, August 2022): the long division's first step
# read the digit above the dividend's top one, and wrote past the end of it. Fixed upstream in 441c6ea30, which the
# mruby here has.
p2 = ->(n) { v = 1; n.times { v *= 2 }; v }   # 2**n by doubling: nothing here is made by dividing
show = ->(x, y) { puts "#{x.to_s(16)} / #{y.to_s(16)} = #{(x / y).to_s(16)} r #{(x % y).to_s(16)}" }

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
