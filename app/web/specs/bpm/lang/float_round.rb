# Float#round with 1 to 14 digits is Ruby's: a tie's nudge (46.0.round(14) is 46.00000000000001), a number with
# fewer digits than that left as it is, one too small for the digits rounded to 0.0, a negative one rounded to
# zero giving -0.0; with no digits, or digits below 1, the nearest whole number
use_bpm 120   # at twice the tempo: specs/lang/float_round.rb
[46.0, 2.5, -2.5, 0.5, 1.005, 2.675, -2.675, 0.1 + 0.2, 1.0e-20, -1.0e-20, -0.003, -0.004, -0.04, 123456789.12345679, 1.0e16,
 0.0, -0.0, 4503599627370497.0, 0.000123456789, 9.995, -9.995, 1.15, 1.25, 1.35, 5.0e-324, 1.7976931348623157e308].each do |x|
  [1, 2, 6, 14].each { |digits| puts x.round(digits) }
end
puts 2.5.round, -2.5.round, 2.4999.round, 1.5.round(0), 1234.5678.round(-2)
# and 300 numbers a few thousand each side of zero, each to between 1 and 14 digits
seed = 12345
300.times do
  seed = (seed * 1103515245 + 12345) % 2147483648
  x = (seed - 1073741824) / 65536.0 / 7.0
  puts x.round(seed % 14 + 1)
end
