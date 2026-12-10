# SPDX-License-Identifier: AGPL-3.0-or-later
# Ruby prints a Float as the shortest decimal that reads back as the same
# number, in exponent form below 1e-4 and from 1e16. mruby 4.1 finds the same
# digits but goes to exponent form from 1e15 (1794244848942944.5 prints as
# 1.7942448489429445e+15). Programs see floats through puts, so the runtime
# formats them Ruby's way.

# Float#round(digits) is Ruby's too: mrbgems/sonic-pi-core defines it over mruby's.

module SonicPi
  module FloatFormat
    # Under CRuby this is Float#to_s itself; under our mruby it is the C
    # helper in mrbgems/sonic-pi-core, which matches CRuby on 400,000 values
    # where mruby's own to_s lays out one in forty differently. The Ruby
    # version remains for any mruby without the gem, and needs one whose
    # String#to_f is correctly rounded (4.1's is).
    def self.to_s(f)
      return SonicPi::Native.float_to_s(f) if SonicPi.const_defined?(:Native)
      return f.to_s if Object.const_defined?(:RUBY_ENGINE) && RUBY_ENGINE == "ruby"
      pure_to_s(f)
    end

    def self.pure_to_s(f)
      return "NaN" if f.nan?
      return (f > 0 ? "Infinity" : "-Infinity") if f.infinite?
      return (1.0 / f < 0 ? "-0.0" : "0.0") if f == 0.0
      digits = nil
      exp = nil
      (1..17).each do |p|
        s = format("%.#{p - 1}e", f)      # d.ddddde±xx
        if s.to_f == f
          m, e = s.split("e")
          digits = m.delete("-").delete(".")
          exp = e.to_i
          break
        end
      end
      digits = digits[0, digits.size - 1] while digits.size > 1 && digits.end_with?("0")   # by hand, not a Regexp
      sign = f < 0 ? "-" : ""
      # Ruby's thresholds: exponent form below 1e-4, from 1e16, and for a
      # 16-digit integer part with nothing after the point.
      if exp < -4 || exp >= 16 || (exp == 15 && digits.size <= 16)
        mant = digits.size > 1 ? "#{digits[0]}.#{digits[1..]}" : "#{digits}.0"
        "#{sign}#{mant}e#{exp < 0 ? '-' : '+'}#{format('%02d', exp.abs)}"
      elsif exp < 0
        "#{sign}0.#{'0' * (-exp - 1)}#{digits}"
      elsif digits.size <= exp + 1
        "#{sign}#{digits}#{'0' * (exp + 1 - digits.size)}.0"
      else
        "#{sign}#{digits[0..exp]}.#{digits[(exp + 1)..]}"
      end
    end
  end
end
