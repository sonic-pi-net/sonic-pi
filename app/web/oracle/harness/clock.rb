# The oracle's own clock.
#
# Sonic Pi runs a program on real threads against the wall clock, so run as it is, a trace would depend on the
# machine: how soon a thread woke, how busy the machine was, how late an fx's free came. Here the time is the
# oracle's. It moves on only when every thread is waiting, and then straight to the next thread due to wake, so a
# program's times are exactly the ones it asked for and the work in between takes no time. A slow or busy machine
# makes a spec slower to check, never a different trace.
#
# Every way Sonic Pi waits goes through a hook here (Kernel.sleep, Thread#join, ConditionVariable#wait, which Promise
# and Monitor use, and Queue#pop), which counts the thread as waiting until it is woken. Whatever wakes a thread
# counts it as running again before it runs (a signal, a push, the end of the thread it joins, the clock), so the
# clock can't move on in between. Threads due at the same instant are woken one at a time, in the order they began
# to wait. A thread blocked on a Mutex counts as running: it waits only on another thread's running.
#
# A thread waiting any other way would stop the clock. The watchdog reports that with every thread's backtrace
# rather than let a run hang.
#
# One process runs one spec (oracle.rb), so the clock lives as long as its process does.
require "set"

module Oracle
  module Clock
    START = Rational(10)   # near zero, where a double still holds a microsecond (Sonic Pi keeps time as a float)
    STUCK_AFTER = 30       # seconds of real time without a thread woken before the watchdog gives up
    MU = Thread::Mutex.new
    RawQueue = Class.new(Thread::Queue)   # what a waiting thread parks on; the hooks pass it straight through
    REAL_SLEEP = Kernel.method(:sleep)

    Waiter = Struct.new(:thread, :at, :seq, :woken, :queue)
    Spawn = Struct.new(:thread)   # a thread being started: running from before it exists until it starts

    @now = START
    @running = Set.new.compare_by_identity << Thread.main   # by identity: a Spawn's hash changes when its thread is set
    @timers = []                          # waiters with a time to wake, soonest first, then first come
    @seq = 0
    @waiting_on = {}.compare_by_identity  # a condition variable or queue → its waiters, first come first
    @joiners = {}.compare_by_identity     # a thread → the threads joining it
    @on_exit = []
    @progress = 0                         # counts wakes, starts and ends, for the watchdog
    @frozen = false

    class << self
      # read without the lock: one reference, and a thread reads it only while it runs, when the clock can't move
      def now = @now

      # For a slow machine in a check: real time passes and the clock doesn't, as the thread is running throughout.
      def real_sleep(seconds) = REAL_SLEEP.call(seconds)

      # Every thread due now runs first, and no time passes.
      def yield_now
        w = MU.synchronize { park!(@now) }
        wait(w)
        nil
      end

      # Called, outside the lock and before the thread counts as ended, when a thread's block ends.
      def on_exit(&blk) = @on_exit << blk

      def exited?(t) = !!t.thread_variable_get(:oracle_exited) || !t.alive?

      # After the trace is taken: threads still waiting (a studio's background loop) stay waiting.
      def freeze! = MU.synchronize { @frozen = true }

      def sleep(seconds = nil)
        raise ArgumentError, "oracle: a sleep with no end would stop the clock" if seconds.nil?
        d = seconds.to_r
        raise ArgumentError, "time interval must not be negative" if d.negative?
        return 0 if d.zero?
        w = MU.synchronize { park!(@now + d) }
        wait(w)
        seconds.round
      end

      def cv_wait(cv, mutex, timeout)
        return nil if timeout && timeout <= 0
        w = MU.synchronize { park!(timeout && @now + timeout.to_r) { |x| (@waiting_on[cv] ||= []) << x } }
        begin
          mutex.unlock
        rescue ThreadError   # not locked by this thread: it never waited
          MU.synchronize { wake(w, :stopped) }
          raise
        end
        begin
          why = wait(w)
        ensure
          mutex.lock
        end
        why == :time ? nil : cv
      end

      def cv_signal(cv, all)
        MU.synchronize do
          list = @waiting_on[cv] or return
          list.reject!(&:woken)
          all ? list.each { |w| wake(w, :signal) } : (list.first && wake(list.first, :signal))
          list.reject!(&:woken)
          @waiting_on.delete(cv) if list.empty?
        end
      end

      def queue_pop(q, timeout)
        deadline = nil
        loop do
          w = MU.synchronize do
            return q.pop(true) unless q.empty?
            return nil if q.closed?
            deadline ||= timeout && @now + timeout.to_r
            return nil if deadline && deadline <= @now
            park!(deadline) { |x| (@waiting_on[q] ||= []) << x }
          end
          return nil if wait(w) == :time
        end
      end

      # MU held, an item just pushed: the first thread waiting for one runs. Another may take it first, and then
      # this one waits again.
      def queued(q, all = false)
        list = @waiting_on[q] or return
        list.reject!(&:woken)
        all ? list.each { |w| wake(w, :push) } : (list.first && wake(list.first, :push))
        list.reject!(&:woken)
        @waiting_on.delete(q) if list.empty?
      end

      def join_wait(t, limit)
        return :exited if t.equal?(Thread.current)   # Thread#join raises for this
        w = MU.synchronize do
          return :exited if exited?(t)
          deadline = limit && @now + limit.to_r
          return :time if deadline && deadline <= @now
          park!(deadline) { |x| (@joiners[t] ||= []) << x }
        end
        wait(w)
      end

      def spawning = MU.synchronize { Spawn.new.tap { |s| @running << s } }
      def spawned(s, t) = MU.synchronize { s.thread = t }

      def started(s)
        MU.synchronize do
          @running.delete(s)
          @running << Thread.current
          @progress += 1
        end
      end

      def exited(t)
        t.thread_variable_set(:oracle_exited, true)
        @on_exit.each(&:call)
        MU.synchronize do
          @running.delete(t)
          @progress += 1
          (@joiners.delete(t) || []).each { |w| wake(w, :exit) }
          advance
        end
      end

      # The watchdog: a real thread outside the clock, started once the hooks are in.
      def watch
        Thread.new do
          last, stuck = -1, 0
          loop do
            REAL_SLEEP.call(0.5)
            MU.synchronize do
              # a thread stopped before its block began never ran its ensure, so never said it ended
              gone = @running.select { |r| (r.is_a?(Spawn) ? r.thread : r)&.alive? == false }
              unless gone.empty?
                @running.subtract(gone)
                @progress += 1
                advance
              end
              stuck = (@progress == last && !@running.empty? && !@frozen) ? stuck + 1 : 0
              last = @progress
            end
            stuck!(stuck) if stuck * 0.5 >= STUCK_AFTER
          end
        end
      end

      private

      # MU held. Counts this thread as waiting, on what the block registers and until `at` if given, and lets the
      # clock move on if it was the last thread running.
      def park!(at = nil)
        w = Waiter.new(Thread.current, nil, nil, nil, RawQueue.new)
        if at
          w.at = at
          w.seq = (@seq += 1)
          @timers.insert(@timers.bsearch_index { |x| x.at > at } || @timers.size, w)
        end
        yield w if block_given?
        @running.delete(Thread.current)
        advance
        w
      end

      # Waits for whatever wakes w and returns why. A thread stopped while it waits (Thread#kill, #raise) runs its
      # ensure blocks, so it counts as running again.
      def wait(w)
        w.queue.pop
      ensure
        MU.synchronize { wake(w, :stopped) }
      end

      # MU held
      def wake(w, why)
        return if w.woken
        w.woken = why
        @running << w.thread
        @progress += 1
        w.queue.push(why)
      end

      # MU held. While nothing runs, the next thread due wakes, and time moves to when it was due.
      def advance
        while @running.empty? && !@frozen
          w = @timers.shift or break
          next if w.woken
          @now = w.at if w.at > @now
          wake(w, :time)
        end
      end

      def stuck!(stuck)
        STDERR.puts "oracle: the clock is stuck: no thread has woken for #{STUCK_AFTER}s, and a thread runs or waits " \
                    "in a way the clock can't see (oracle/harness/clock.rb). Its threads:"
        Thread.list.each do |t|
          next if t.equal?(Thread.current)
          STDERR.puts "  #{t.status.inspect}#{@running.include?(t) ? ' (counted running)' : ''}"
          (t.backtrace || []).first(8).each { |l| STDERR.puts "      #{l}" }
        end
        exit!(3)
      end
    end

    module SleepHook
      private def sleep(*args) = Oracle::Clock.sleep(*args)
    end

    module KernelSleepHook   # Kernel.sleep, called with its receiver
      def sleep(*args) = Oracle::Clock.sleep(*args)
    end

    module ConditionVariableHook
      def wait(mutex, timeout = nil) = Oracle::Clock.cv_wait(self, mutex, timeout)
      def signal = (Oracle::Clock.cv_signal(self, false); self)
      def broadcast = (Oracle::Clock.cv_signal(self, true); self)
    end

    module QueueHook
      def pop(non_block = false, timeout: nil)
        return super if non_block || Oracle::Clock::RawQueue === self
        Oracle::Clock.queue_pop(self, timeout)
      end
      def shift(...) = pop(...)
      def deq(...) = pop(...)

      def push(obj)
        return super if Oracle::Clock::RawQueue === self
        Oracle::Clock::MU.synchronize { super(obj); Oracle::Clock.queued(self) }
        self
      end
      def <<(obj) = push(obj)
      def enq(obj) = push(obj)

      def close
        Oracle::Clock::MU.synchronize { super(); Oracle::Clock.queued(self, true) }
        self
      end
    end

    # SizedQueue has its own pop, push and close, which a hook on Queue never reaches.
    module SizedQueueHook
      def pop(non_block = false, timeout: nil)
        return super if non_block
        Oracle::Clock.queue_pop(self, timeout)
      end
      def shift(...) = pop(...)
      def deq(...) = pop(...)

      # a push that waits for room would wait on the queue's own lock, which the clock can't see
      def push(obj, non_block = false, timeout: nil)
        Oracle::Clock::MU.synchronize do
          super(obj, true)
        rescue ThreadError
          raise ThreadError, "oracle: a SizedQueue is full, and waiting for room would stop the clock" unless non_block
          raise
        else
          Oracle::Clock.queued(self)
        end
        self
      end
      def <<(obj) = push(obj)
      def enq(obj, *args, **kw) = push(obj, *args, **kw)

      def close
        Oracle::Clock::MU.synchronize { super(); Oracle::Clock.queued(self, true) }
        self
      end
    end

    module JoinHook
      def join(limit = nil)
        return nil if Oracle::Clock.join_wait(self, limit) == :time
        super()   # its block has ended: what is left is the thread's own last steps
      end

      def value
        join
        super
      end
    end

    module SpawnHook
      def new(*args, &block)
        raise ThreadError, "must be called with a block" unless block
        s = Oracle::Clock.spawning
        t = super(*args) do |*a|
          Oracle::Clock.started(s)
          begin
            block.call(*a)
          ensure
            Oracle::Clock.exited(Thread.current)
          end
        end
        Oracle::Clock.spawned(s, t)
        t
      end
      def start(*args, &block) = new(*args, &block)
      def fork(*args, &block) = new(*args, &block)
    end

    module NowHook
      def now(*) = Time.at(Oracle::Clock.now)
    end

    watch
    Kernel.prepend(SleepHook)
    Kernel.singleton_class.prepend(KernelSleepHook)
    Thread::ConditionVariable.prepend(ConditionVariableHook)
    Thread::Queue.prepend(QueueHook)
    Thread::SizedQueue.prepend(SizedQueueHook)
    Thread.prepend(JoinHook)
    Thread.singleton_class.prepend(SpawnHook)
    Time.singleton_class.prepend(NowHook)
    at_exit { freeze! }
  end
end
