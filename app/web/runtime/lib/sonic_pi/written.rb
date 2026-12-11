# SPDX-License-Identifier: AGPL-3.0-or-later
# Where a list was written. A list written out in a program, [1, 0, 0], ring(1, 0, 0) or knit(1, 2, 0, 6), has a
# place in the program's text; a list that was worked out (scale, range) has none. The page lights the element a
# ring gives where it was written (scheduler.rb record_look), so a ring has to know its place, or that it has none.
#
# Three rules keep that true without guessing:
#   - a place belongs to a written list. The reader finds every one with the compiler's own parser
#     (Native.written_sites) and wraps it, [1, 0] as __w(7, [1, 0]): site 7 is at a line and a column, and so
#     is each of its elements. A list that turns out not to be an element apiece as written ([1, *more]) has
#     no place.
#   - only what cannot change keeps a place: a ring. A ring is given its place as it is made and has it for good
#     (ring.rb). A ring made from another by only moving its elements about (reverse, shuffle, stretch) keeps the
#     place, and knows which written element each of its own is; one made any other way (map, sort, +) is made
#     without.
#   - a plain list cannot carry a note, and can change. So each site remembers the one list made there last, and
#     a copy of it as it was written. A list that becomes a ring (Array#ring, as tick, look and choose all do)
#     is given the site's place when it is that very list, and still as it was written. The same for the one list
#     made last by shuffling a site's list (Array#shuffle is Sonic Pi's own; Ruby's other ways of making a list
#     from a list are left as they are, and their lists have no place).
#
# A written string is a list of its characters ("x--x", as a pattern is often written): a plain string cannot carry
# a note either, and can change, so it has its site as a plain list has. A ring of it (String#ring) is given the
# place when it is that very string, still as it was written, and so is the list of its characters (String#chars).
# Only a string that holds what is written in it, a character apiece (core.c written_sites says which).
#
# Sites are kept for the last KEPT runs (their live loops may play on); an older run's lists light nothing.
# Live runs only (adapter.rb): a trace runs the program as it was written, and so does a run_code.
module SonicPi
  module Written
    KEPT = 16

    class << self
      def reset
        # site -> [line, column, elements]: where its list opens, lines from 1 and columns in bytes from 0, and
        # where each written element is, [line, column, the line and column of its end]
        @sites = {}
        @latest = {}    # site -> the list made there last
        @copies = {}    # site -> that list as it was made
        @moved = {}     # site -> [the list made last by shuffling one of the site's, as it was made, its origin]
        @owner = {}     # a list's object_id -> its site, for the lists in @latest and @moved
        @runs = {}      # a run's file -> its sites
        @next = 0
      end

      # A program with each written list wrapped in __w(site, ...), for the run `file`. The wraps add no line,
      # so every line number stands. The program as it was when the parser cannot say (it will say why itself).
      def stamp(file, code)
        reset unless @sites
        flat = SonicPi::Native.written_sites(code)
        return code if flat.empty?
        forget(@runs.keys.first) while @runs.size >= KEPT
        ids = @runs[file] = []
        starts = [0]   # where each line starts, in bytes
        seen = 0
        code.each_byte { |b| seen += 1; starts << seen if b == 10 }
        at = lambda do |byte|   # a byte's [line, column]
          lo, hi = 0, starts.size - 1
          while lo < hi
            mid = (lo + hi + 1) / 2
            starts[mid] <= byte ? lo = mid : hi = mid - 1
          end
          [lo + 1, byte - starts[lo]]
        end
        marks = []   # [where, closes first (0) or opens (1), order among its kind, text]
        i = 0
        while i < flat.size
          start, len, n = flat[i], flat[i + 1], flat[i + 2]
          elements = Array.new(n) { |k| at.(flat[i + 3 + 2 * k]) + at.(flat[i + 3 + 2 * k] + flat[i + 4 + 2 * k]) }
          i += 3 + 2 * n
          id = (@next += 1)
          ids << id
          @sites[id] = at.(start) << elements
          # a string can be written hard against the word before it (puts"x"): the wrap is kept a word of its own
          before = start > 0 ? code.getbyte(start - 1) : 32
          word = before >= 128 || before.chr =~ /[A-Za-z0-9_?!]/
          marks << [start, 1, -len, "#{' ' if word}__w(#{id},"]   # where two open together, the outer first
          marks << [start + len, 0, -start, ")"]           # where two close together, the inner first
        end
        out = +""
        at = 0
        marks.sort.each do |where, _, _, text|
          out << code.byteslice(at, where - at) << text
          at = where
        end
        out << code.byteslice(at, code.bytesize - at)
      end

      # A written list, as it is made: a ring is given its place; a plain list is remembered as its site's latest.
      def made(id, v)
        place = @sites && @sites[id]
        return v unless place
        if v.is_a?(SonicPi::Ring)
          v.__written!(place)
        elsif (v.is_a?(Array) || v.is_a?(String)) && v.size == place[2].size   # an element apiece, as it is written
          disown(@latest[id])
          @latest[id] = v
          @copies[id] = v.dup
          @owner[v.object_id] = id
        end
        v
      end

      # This list's origin, [place, from, count] as a ring keeps it (ring.rb): for a written list that is its
      # site's latest, or the list made last by shuffling one, and is as it was made. nil for any other.
      def of(list)
        id = @owner && @owner[list.object_id]
        return nil unless id
        return [@sites[id], nil, list.size] if @latest[id].equal?(list) && @copies[id] == list
        m = @moved[id]
        m && m[0].equal?(list) && m[1] == list ? m[2] : nil
      end

      # `to`, made of `list`'s elements in `order` (the place in `list` of each): remembered with its origin when
      # `list` has one. Answers `to`.
      def moved(list, to, order)
        o = of(list)
        return to unless o
        id = @owner[list.object_id]
        disown(@moved[id] && @moved[id][0])
        @moved[id] = [to, to.dup, [o[0], order.map { |i| o[1] ? o[1][i] : i }, o[2]]]
        @owner[to.object_id] = id
        to
      end

      private

      def disown(list) = (@owner.delete(list.object_id) if list)

      def forget(file)
        (@runs.delete(file) || []).each do |id|
          disown(@latest.delete(id))
          was = @moved.delete(id)
          disown(was[0]) if was
          @copies.delete(id)
          @sites.delete(id)
        end
      end
    end
  end
end

module Kernel
  # A written list, at its site (SonicPi::Written): what the reader wraps each one in.
  def __w(id, v) = SonicPi::Written.made(id, v)
end
