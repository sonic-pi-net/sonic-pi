# SPDX-License-Identifier: AGPL-3.0-or-later
# Sonic Pi's rings and ramps (its SPVector, RingVector and RampVector): an
# immutable list whose index wraps (a ring) or clamps (a ramp), with the
# transforms programs use on them. Method for method, what Sonic Pi has and
# nothing more, so a program that fails in Sonic Pi fails here too.
module SonicPi
  class Ring
    attr_reader :vec

    # origin: where its elements were written (written.rb), or nil: [place, from, count]. place is the written
    # list's, [line, column, its elements' places]; from says which of its `count` written elements each element here is (nil: its own, in
    # order). A ring has it from the start or not at all. One made from another by only moving its elements about
    # (rearranged) keeps the place with a from of its own; one made any other way is made without.
    def initialize(a, origin = nil)
      @vec = a.to_a.dup.freeze
      @origin = origin
    end
    def written = @origin && @origin[0]
    # ring(1, 0) or knit(1, 2) as it is written: the reader's wrap gives it its place
    def __written!(place)
      count = @origin ? @origin[2] : @vec.size
      @origin = [place, @origin && @origin[1], count] if !written && count == place[2].size   # an element apiece, as written
    end

    # A ring of these elements moved about: the block is given a list and answers one made only of that list's
    # elements, by their places and never by their values (reverse, a slice, a repeat). So what it does to this
    # ring's places says, for each element of the answer, which element here it is, and so where it was written.
    def rearranged(klass = self.class)
      return klass.new(yield(@vec)) unless written
      order = yield((0...@vec.size).to_a)
      from = @origin[1]
      klass.new(order.map { |i| @vec[i] }, [@origin[0], order.map { |i| from ? from[i] : i }, @origin[2]])
    end

    def ___sp_vector_name = "ring"
    def map_index(idx) = @vec.empty? ? idx : idx % @vec.size

    def to_a = @vec.dup
    alias_method :to_ary, :to_a

    def [](*idx)
      if idx.size == 1
        i = idx[0]
        if i.is_a?(Range)
          @vec[i] ? rearranged { |a| a[i] } : nil
        else
          @vec[map_index(i)]
        end
      else
        @vec[*idx] ? rearranged { |a| a[*idx] } : nil
      end
    end

    def *(i) = i.is_a?(Integer) ? rearranged { |a| a * i } : self.class.new(@vec * i)
    def &(v) = self.class.new(@vec & v.to_a)

    def +(other)
      case other
      when Ring then self.class.new(@vec + other.vec)
      when Array then self.class.new(@vec + other)
      else
        o = other.to_f
        self.class.new(vec_map { |el| el + o })
      end
    end

    def -(other)
      case other
      when Ring then self.class.new(@vec - other.vec)
      when Array then self.class.new(@vec - other)
      else
        o = other.to_f
        self.class.new(vec_map { |el| el - o })
      end
    end

    def <=>(other) = @vec <=> other
    def ==(other) = other.class == self.class && other.vec == @vec
    def eql?(other) = other.class == self.class && @vec.eql?(other.vec)

    def all?(&b) = @vec.all?(&b)
    def any?(&b) = @vec.any?(&b)
    def compact = self.class.new(@vec.compact)
    def drop(n) = rearranged { |a| a.drop(n) }
    def drop_last(n = 1) = rearranged { |a| a[0...(a.size - n)] }
    # a ring with a place says each element as it hands it over, as a tick does (__looked)
    def each(&b)
      return @vec.each(&b) unless b && written
      @vec.each_index { |i| b.call(__looked(i)) }
      @vec
    end
    def each_with_index(&b) = @vec.each_with_index(&b)
    def empty? = @vec.empty?
    def filter(&b) = self.class.new(@vec.select(&b))
    def first(n = nil) = n ? rearranged { |a| a.first(n) } : @vec.first
    def flatten(*args) = self.class.new(@vec.flatten(*args))
    def flat_map(&b) = self.class.new(@vec.flat_map(&b))
    def index(*args, &b) = @vec.index(*args, &b)
    def join(*args) = @vec.join(*args)
    def last(n = nil) = n ? rearranged { |a| a.last(n) } : @vec.last
    def length = @vec.length
    def size = @vec.size
    def map(&b) = self.class.new(@vec.map(&b))
    def max(n = nil, &b) = n ? self.class.new(@vec.max(n, &b)) : @vec.max(&b)
    def min(n = nil, &b) = n ? self.class.new(@vec.min(n, &b)) : @vec.min(&b)
    def reverse = rearranged { |a| a.reverse }
    def rotate(*args) = rearranged { |a| a.rotate(*args) }
    def choose = __looked(SonicPi::Rand.current.rand_i!(@vec.size))
    def sample = choose
    def shuffle = rearranged { |a| a.shuffle }   # by places alone (Rand#shuffle): the same order with a place or without
    # Ruby's other name for index, and membership: native's ring has both (note_range's pitches: asks include?)
    def find_index(*args, &block) = @vec.index(*args, &block)
    def include?(x) = @vec.include?(x)
    def sort(&b) = self.class.new(@vec.sort(&b))
    def uniq(&b) = self.class.new(@vec.uniq(&b))
    def values_at(*args) = self.class.new(@vec.values_at(*args))
    def list_diff(other) = self.class.new(@vec - other.to_a)
    def list_concat(other) = self.class.new(@vec + other.to_a)

    def scale(val)
      val = val.to_f
      self.class.new(vec_map { |el| el * val })
    end

    # An Array of the block's result for each element of @vec. mruby's map calls two blocks for each element; this
    # calls one.
    def vec_map
      out = []
      v = @vec
      i = 0
      n = v.size
      while i < n
        out << yield(v[i])
        i += 1
      end
      out
    end

    def ring = is_a?(Ramp) ? Ring.new(@vec, @origin) : self
    def ramp = is_a?(Ramp) ? self : Ramp.new(@vec, @origin)

    def reflect(n = 1)
      rearranged do |a|
        res = a + a.reverse.drop(1)
        res += res.drop(1) * (n - 1) if n > 1
        res
      end
    end

    def mirror(n = 1) = rearranged { |a| (a + a.reverse) * n }

    def repeat(n = 2)
      n = 1 if n < 1
      self * n
    end

    def take_last(n = 1)
      return self if n >= size
      self[(size - n)..size - 1]
    end
    def butlast = drop_last(1)

    def take(n)
      return self.class.new([]) if n == 0
      return reverse.take(-n) if n < 0
      return self.class.new([]) if @vec.size < 1
      rearranged { |a| Array.new(n) { |i| a[i % a.size] } }
    end

    def pick(n = nil, *opts) = rearranged(Ring) { |a| a.pick(n, *opts) }

    def stretch(num_its)
      rearranged { |a| a.flat_map { |v| [v] * [num_its, 0].max } }
    end

    # tick and look count per thread; a ring picks with its counter
    def tick(*args) = __looked(SonicPi.current_lang.tick(*args))
    def look(*args) = __looked(SonicPi.current_lang.look(*args))
    # the element at a counter, said to the page as it is given (scheduler.rb record_look)
    def __looked(i)
      if written && i.is_a?(Numeric) && !@vec.empty?
        at = map_index(i.to_i)
        SonicPi.current_lang&.__looked(@origin[0], @origin[1] ? @origin[1][at] : at)
      end
      self[i]
    end

    def inspect = @vec.empty? ? "(#{___sp_vector_name})" : "(#{___sp_vector_name} #{@vec.map { |v| SonicPi.log_inspect(v) }.join(', ')})"
    def to_s = inspect
    def sp_log_inspect = inspect

    # native's western_theory.rb: each element as a note (a rest nil), and a melody turned upside down around a note
    # (ring :c4, :e4, :g4).invert_around(:c4) is (ring 60, 56, 53); rests pass through
    def notes(*args) = SonicPi::Ring.new(to_a.map { |n| SonicPi.current_lang.note(n, *args) })
    def invert_around(n)
      axis = SonicPi::Ring.new([n]).notes.first
      raise "Can only invert_around a note, not a rest" unless axis
      SonicPi::Ring.new(notes.to_a.map { |e| e && (2 * axis - e) })
    end
  end

  class Ramp < Ring
    def ___sp_vector_name = "ramp"

    def map_index(idx)
      idx = idx.to_i
      idx = [idx, size - 1].min
      [idx, 0].max
    end
  end

  # A string as Ruby prints it, with its UTF-8 kept as characters: mruby's
  # own inspect escapes every byte past ASCII.
  def self.str_inspect(s)
    out = "\""
    s.each_char do |c|
      out += case c
             when "\"" then "\\\""
             when "\\" then "\\\\"
             when "\n" then "\\n"
             when "\t" then "\\t"
             when "\r" then "\\r"
             when "\e" then "\\e"
             when "#" then "#"
             else c
             end
    end
    out + "\""
  end

  # What puts shows for a value.
  # a Hash as the Ruby Sonic Pi ships with (4.0) prints one, its values as Sonic Pi prints them: {a: 1, "k" => 2}
  def self.hash_key(k)
    return "#{k}: " if k.is_a?(Symbol) && k.to_s =~ /\A[A-Za-z_][A-Za-z0-9_]*[?!]?\z/
    return "#{str_inspect(k.to_s)}: " if k.is_a?(Symbol)
    "#{log_inspect(k)} => "
  end

  def self.log_inspect(v)
    case v
    when Float then FloatFormat.to_s(v)
    when String then str_inspect(v)
    when Array then "[#{v.map { |x| log_inspect(x) }.join(', ')}]"
    when Hash then v.empty? ? "{}" : "{#{v.map { |k, x| "#{hash_key(k)}#{log_inspect(x)}" }.join(', ')}}"
    when Ring then v.inspect
    else v.respond_to?(:sp_log_inspect) ? v.sp_log_inspect : v.inspect
    end
  end
end

# Sonic Pi's String: a ring of its characters (how patterns like "x--x" tick), and a shuffle.
class String
  # with its origin, when it was written out and is as it was (written.rb): a ring of its characters, each where
  # it is written. Its characters as a list keep the origin too, as a written list shuffled does.
  def ring = SonicPi::Ring.new(__plain_chars, SonicPi::Written.of(self))
  alias_method :__plain_chars, :chars
  def chars
    return __plain_chars unless SonicPi::Written.of(self)
    list = __plain_chars
    SonicPi::Written.moved(self, list, (0...list.size).to_a)
  end
  def shuffle = __plain_chars.shuffle.join
end

# And its Symbol, as native's core.rb has it: shuffled as its name is (Sonic
# Dreams shuffles its cue names), and a ring of its characters.
class Symbol
  def shuffle = to_s.shuffle.to_sym
  def ring = to_s.ring
end

class Array
  # with its origin, when it was written out, or is a written list shuffled, and is as it was (written.rb)
  def ring = SonicPi::Ring.new(self, SonicPi::Written.of(self))
  def ramp = SonicPi::Ramp.new(self, SonicPi::Written.of(self))
  def choose
    i = SonicPi::Rand.current.rand_i!(size)
    o = empty? ? nil : SonicPi::Written.of(self)
    SonicPi.current_lang&.__looked(o[0], o[1] ? o[1][i] : i) if o
    self[i]
  end
  def pick(n = nil, *opts)
    if !n.is_a?(Numeric) && opts.empty?
      opts = n
      n = nil
    else
      opts = opts[0]
    end
    s = opts.is_a?(Hash) ? opts[:skip] : nil
    n = 1 unless n
    raise "pick requires n to be a number, got: #{n.inspect}" unless n.is_a?(Numeric)
    if s
      raise "skip: opt needs to be a number, got: #{s.inspect}" unless s.is_a?(Numeric)
      s.times { choose }
    end
    res = []
    n.times { res << choose }
    res
  end
  alias_method :__plain_shuffle, :shuffle
  # A written list shuffled is still made of what was written: it is remembered with which written element each of
  # its own is (written.rb moved). Shuffled by places alone, so the order is the same with an origin or without.
  def shuffle
    return __plain_shuffle unless SonicPi::Rand.current
    return SonicPi::Rand.current.shuffle(self) unless SonicPi::Written.of(self)
    order = SonicPi::Rand.current.shuffle((0...size).to_a)
    SonicPi::Written.moved(self, order.map { |i| self[i] }, order)
  end
  # sample and shuffle! from Sonic Pi's random stream too, as native's core.rb has them: use_random_seed repeats them
  alias_method :__plain_sample, :sample if method_defined?(:sample)
  def sample(*args) = SonicPi::Rand.current ? self[SonicPi::Rand.current.rand!(size).to_i] : __plain_sample(*args)
  def shuffle! = replace(shuffle)
  # Sonic Pi's TLMixin: an array ticks like a ring
  def tick(*args) = ring.tick(*args)
  def look(*args) = ring.look(*args)
end

# What native's core.rb gives every object: a ring of it (its to_a), ticked and looked at as a ring is; and why's
# meta-glasses, which a program may reach for
class Object
  def ring = to_a.ring
  def tick(*args) = ring.tick(*args)
  def look(*args) = ring.look(*args)
  def metaclass = singleton_class
  def meta_eval(&blk) = metaclass.instance_eval(&blk)
  def meta_def(name, &blk) = meta_eval { define_method(name, &blk) }
  def class_def(name, &blk) = class_eval { define_method(name, &blk) }
end

# native's one-argument bounds: 5.max(3) is 3, 5.min(8) is 8, and clamp(n) keeps a value within -n and n (Ruby's
# two-argument clamp still works here)
class Numeric
  def max(other) = self <= other ? self : other
  def min(other) = self >= other ? self : other
  def clamp(lo, hi = nil) = hi.nil? ? max(lo).min(lo * -1) : (self < lo ? lo : self > hi ? hi : self)
end
