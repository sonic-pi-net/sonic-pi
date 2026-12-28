-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Lang
import TimeState.Fail
import TimeState.Clock
import TimeState.Params
import TimeState.Thin

/-
# The cases that started this

Each example is a small case that Lean computes, showing a theorem failing
under a rule the old scheduler had and holding under the one here. They are the bugs we
found by running programs through it, cut down to a few entries.
-/

namespace Before

/-- An entry from an outside source (path `[9]`), which sorts before
threads at the same time, as `external_cue`'s priority -100 does. -/
def input (addr : Addr) (t : Time) (i : Nat) (v : Nat) : Entry Nat :=
  ⟨addr, ⟨t, 0, ⟨-100, [9], i⟩⟩, v⟩

/-- A plain thread key: priority 0, path `p`, counter `n`. -/
def tkey (t : Time) (p : List Nat) (n : Nat) : Key := ⟨t, 0, ⟨0, p, n⟩⟩

/-! ## The web runtime's trim ignores the window

`/set/x` is set every tick from 1 to 10 by an outside source. A thread at
time 10 looks back 4 ticks, inside a window of 4, and gets the entry from
time 6 (an outside entry sorts before a thread at the same time). The old horizon was the earliest thread time, 10,
so the entry it wants has gone. With the window in the horizon, 10 - 4 = 6,
the read is untouched (`Store.trim_get`). -/

def xs : Store Nat := (List.range 10).map fun (i : Nat) => input "/set/x" ((i : Int) + 1) i (i + 1)
def lookBack : Key := tkey 6 [0] 0

example : Store.get xs ["/set/x"] lookBack = some (input "/set/x" 6 5 6) := by decide +kernel
example : Store.get (xs.trim 10) ["/set/x"] lookBack = none := by decide +kernel
example : Store.get (xs.trim (10 - 4)) ["/set/x"] lookBack = Store.get xs ["/set/x"] lookBack := by decide +kernel

/-! ## A thread woken by a `sync` can act before its cue

Thread `[1]` sets `x` to 1, then cues `go`, at time 1. Thread `[0]` is
waiting on `go`, wakes, and reads `x`. In the old scheduler its key after waking was its
own: time 1, path `[0]`, which sorts before everything thread `[1]` did at
time 1, so its `get` misses the `set` that came before the cue it woke on.
Acting in the round after the cue's, it acts just after the cue and sees
`x = 1`. -/

def setX : Entry Nat := ⟨"/set/x", tkey 1 [1] 0, 1⟩
def cueGo : Entry Nat := ⟨"/cue/go", tkey 1 [1] 1, 0⟩
def store₁ : Store Nat := [input "/set/x" 0 0 0, setX, cueGo]

/-- As it was: the woken thread reads at its own key and gets the old `x`. -/
example : (Store.get store₁ ["/set/x"] (tkey 1 [0] 3)).map (·.val) = some 0 := by decide +kernel
/-- Proposed: it reads just after the cue and gets the new one. -/
example : (Store.get store₁ ["/set/x"] ⟨1, cueGo.key.round + 1, ⟨0, [0], 3⟩⟩).map (·.val) = some 1 := by decide +kernel
/-- The old key is before the cue the thread woke on. -/
example : tkey 1 [0] 3 < cueGo.key := by decide +kernel

/-! ## Threads through the proposed scheduler

The rest of the thread examples run programs in the small language of
`Lang.lean`. -/

open Lang

/-- An outside entry holding a number. -/
def inputV (addr : Addr) (t : Time) (i : Nat) (v : Nat) : Entry Val :=
  ⟨addr, ⟨t, 0, ⟨-100, [9], i⟩⟩, .num v⟩

/-- A thread at time 1 running `prog`. -/
def thread (path : List Nat) (prog : List Instr) : Thread Val (List Instr) :=
  { path, prio := 0, prog, seen := [], time := 1, round := 0, n := 0, kids := 0, status := .running }

def sysOf (threads : List (Thread Val (List Instr))) : Sys Val (List Instr) :=
  { lang := fun _ => eval, store := [inputV "/set/x" 0 0 0], threads, window := 4, reads := [] }

def numOf : Option (Entry Val) → Option Nat
  | some ⟨_, _, .num n⟩ => some n
  | _ => none

/-- What a thread saw, by path: numbers only. -/
def seenBy (p : List Nat) (s : Sys Val (List Instr)) : List (Option Nat) :=
  ((s.threads.find? (·.path == p)).map fun th => th.seen.map numOf).getD []

/-- The sync case through the scheduler. The waiter (path `[0]`) syncs on
`go`, then reads `x`. The cuer (path `[1]`) sets `x` to 1, then cues `go`. The
waiter wakes in round 1 of time 1, after everything the cuer did in round 0,
and reads `x = 1`. -/
def sysWC : Sys Val (List Instr) :=
  sysOf [thread [0] [.sync ["/cue/go"], .get ["/set/x"] 0],
         thread [1] [.set "/set/x" 1 0, .set "/cue/go" 0 0]]

/-- It saw the cue (value 0), then `x = 1`. -/
example : seenBy [0] (sysWC.runFor 2 10) = [some 0, some 1] := by decide +kernel

/-! ## A chord

Three notes share time 5, as the notes of a chord from a DAW clip do. A
thread that syncs three times hears all three: each `sync` first looks for
what it hasn't heard of this moment. If it only waited from its own key, in the
round after the first note, it would find nothing more, and play one note of
the chord. -/

def chord : Store Val := [inputV "/midi" 5 0 60, inputV "/midi" 5 1 64, inputV "/midi" 5 2 67]
def chordThread := thread [0] [.sync ["/midi"], .sync ["/midi"], .sync ["/midi"]]

example : seenBy [0] (({ sysOf [chordThread] with store := chord } : Sys _ _).runFor 6 20)
    = [some 60, some 64, some 67] := by decide +kernel
/-- The second `sync`, looked for from the thread's own key. -/
example : (Store.sync chord ["/midi"] ⟨5, 1, ⟨0, [0], 2⟩⟩).isNone = true := by decide +kernel

/-- The same for Run: two at one moment both start. -/
def twoRuns := session 4 [run 1 0 [.set "/a" 1 0], run 1 1 [.set "/a" 2 0]]
example : (twoRuns.runFor 2 50).threads.map (·.path) = [[0], [0, 0], [0, 1]] := by decide +kernel

/-! ## Threads at the same moment run in queue order

Thread A (path `[0]`) sets `x` to 1 at time 1. Thread B (path `[1]`) reads `x`
at time 1. The old scheduler ran threads due at the same time in the order they were queued,
so if B was queued first it reads before A writes and sees `x = 0`. -/

def threadA := thread [0] [.set "/set/x" 1 0]
def threadB := thread [1] [.get ["/set/x"] 0]
def sysAB := sysOf [threadA, threadB]
def sysBA := sysOf [threadB, threadA]

/-- The old pick: the least time, then the first in the queue. The rest of
the key is never looked at. -/
def nextBySeq {V P : Type} (s : Sys V P) : Option (Thread V P × Key) :=
  s.cands.foldl (fun b c => match b with
    | none => some c
    | some b => if c.2.time < b.2.time then some c else some b) none

def runBySeq {V P : Type} (upTo : Time) : Nat → Sys V P → Sys V P
  | 0, s => s
  | f + 1, s => match nextBySeq s with
    | some (th, k) => if k.time < upTo then runBySeq upTo f (s.act th) else s
    | none => s

/-- What B saw. -/
def seenB (s : Sys Val (List Instr)) : List (Option Nat) := seenBy [1] s

/-- With the old `get`, which sees whatever is there. -/
def seesAll (s : Sys Val (List Instr)) : Sys Val (List Instr) :=
  { s with lang := fun p pr sn => match s.lang p pr sn with
      | .get a back => .get { addr := a.addr } back
      | act => act }

/-- B sees the `x` from before this moment (decision D25), whichever thread was
queued first, and whichever comes first by key. -/
example : seenB (sysAB.runFor 2 10) = [some 0] := by decide +kernel
example : seenB (sysBA.runFor 2 10) = [some 0] := by decide +kernel
/-- With the old `get`, in key order, it is at least always the same. -/
example : seenB ((seesAll sysAB).runFor 2 10) = [some 1] := by decide +kernel
example : seenB ((seesAll sysBA).runFor 2 10) = [some 1] := by decide +kernel
/-- As it was, B sees 1 or 0 depending on the queue. -/
example : seenB (runBySeq 2 10 (seesAll sysAB)) = [some 1] := by decide +kernel
example : seenB (runBySeq 2 10 (seesAll sysBA)) = [some 0] := by decide +kernel

/-! ## A started thread acts once its parent is done with that moment

A Run at time 1 sets `x` to 0, starts a thread that reads `x`, then sets `x`
to 1. The child starts in the round after its parent, so it reads 1 (decision
D8). The old scheduler ran
the child first, before the parent's second `set`, so it reads 0, though by
key the `set` came before the read. -/

def startOrder : Sys Val (List Instr) :=
  session 4 [run 1 0 [.set "/x" 0 0, .inThread [.get ["/x"] 0], .set "/x" 1 0]]

example : seenBy [0, 0, 0] (startOrder.runFor 2 50) = [some 1] := by decide +kernel

/-! ## A `get` as a brand new thread does a `set`

One thread sleeps 4 and starts a thread that sets `x`. Another sleeps 4 and
reads `x`. The new thread doesn't exist until that very moment.

At the same moment the `get` doesn't see the `set`, whichever of them comes
first and however they are queued (decision D25). A moment later it does. (The first `none` in each list is the
sleep.) -/

def starter : Instr := .inThread [.sleep 4, .inThread [.set "/x" 1 0]]
def reader (d : Nat) : Instr := .inThread [.sleep d, .get ["/x"] 0]
def newWriter (is : List Instr) : Sys Val (List Instr) := session 9 [run 1 0 is]
/-- Run to time 1, turn the queue round, and carry on. -/
def turned (is : List Instr) : Sys Val (List Instr) :=
  let s := (newWriter is).runFor 2 50
  ({ s with threads := s.threads.reverse } : Sys Val (List Instr)).runFor 20 50

example : seenBy [0, 0, 1] ((newWriter [starter, reader 4]).runFor 20 50) = [none, none] ∧
    seenBy [0, 0, 0] ((newWriter [reader 4, starter]).runFor 20 50) = [none, none] := by decide +kernel
example : seenBy [0, 0, 1] (turned [starter, reader 4]) = [none, none] ∧
    seenBy [0, 0, 0] (turned [reader 4, starter]) = [none, none] := by decide +kernel
example : seenBy [0, 0, 1] ((newWriter [starter, reader 5]).runFor 20 50) = [none, some 1] ∧
    seenBy [0, 0, 0] ((newWriter [reader 5, starter]).runFor 20 50) = [none, some 1] := by decide +kernel

/-! ## Redefining a `live_loop`

Run 1 at time 1 starts `live_loop :foo` setting `/out` to 1 each beat. Run 2
at time 4 redefines it to set 2. The loop's thread picks up the new body on
its first time round after the definition: at time 4 it goes round in round
0, before Run 2's definition in round 1, so it still sets 1; from time 5 it
sets 2. Run 2 does not start a second loop thread. -/

def loop1 := liveLoop "foo" [.set "/out" 1 0, .sleep 1]
def loop2 := liveLoop "foo" [.set "/out" 2 0, .sleep 1]
def run1 := run 1 0 loop1
def run2 := run 4 1 loop2

/-- The values set at `/out`, with their times. -/
def outs (s : Sys Val (List Instr)) : List (Time × Nat) :=
  s.store.filterMap fun e =>
    if e.addr = "/out" then (match e.val with | .num n => some (e.key.time, n) | _ => none) else none

def redef : Sys Val (List Instr) := (session 4 [run1, run2]).runFor 7 200

example : outs redef = [(1, 1), (2, 1), (3, 1), (4, 1), (5, 2), (6, 2)] := by decide +kernel
/-- The runner, Run 1, the loop it started, and Run 2: one loop thread. -/
example : redef.threads.map (·.path) = [[0], [0, 0], [0, 0, 0], [0, 1]] := by decide +kernel

/-! ## The same session live

`live_eq_reference` says a live session that keeps the rules sees what the
reference sees. Here it is computed for the session above: Run 1 delivered
just before time 1, Run 2 just before time 4, run in three batches and
trimmed twice. A Run delivered after the scheduler has passed its time
breaks rule C6: the loop has already gone round at time 5 with the old body. -/

/-- A live session, run with fuel. -/
def liveRun {V P : Type} (s : Sys V P) : List (Op V) → Sys V P
  | [] => s
  | .deliver es :: ops => liveRun { s with store := s.store ++ es } ops
  | .run upTo :: ops => liveRun (s.runFor upTo 4000) ops
  | .trim h :: ops => liveRun { s with store := s.store.trim h } ops

/-- What every thread saw, as keys. -/
def seenKeys (s : Sys Val (List Instr)) : List (List Nat × List (Option Key)) :=
  s.threads.map fun th => (th.path, th.seen.map (·.map (·.key)))

def onTime : List (Op Val) :=
  [.run 1, .deliver [run1], .run 3, .trim (-1), .deliver [run2], .run 5, .trim 1, .run 7]

example : seenKeys (liveRun (session 4 []) onTime) = seenKeys redef := by decide +kernel

def late : List (Op Val) := [.run 1, .deliver [run1], .run 6, .deliver [run2], .run 7]

example : outs (liveRun (session 4 []) late) = [(1, 1), (2, 1), (3, 1), (4, 1), (5, 1), (6, 2)] := by
  decide +kernel

/-! ## A thread fails

Two `live_loop`s set `/a` and `/b` each beat. Partway through beat 3 the
machine stops loop `a`, after its 10th action. Loop `b` carries on as if
nothing had happened. Being told of the failure when it happens gives the
same session as knowing it from the start, which `failures_eq_reference`
proves for every program. -/

def setsAt (addr : Addr) (s : Sys Val (List Instr)) : List Time :=
  s.store.filterMap fun e => if e.addr = addr then some e.key.time else none

def twoLoops := liveLoop "a" [.set "/a" 1 0, .sleep 1] ++ liveLoop "b" [.set "/b" 1 0, .sleep 1]
def loopA : List Nat := [0, 0, 0]
def aFails : Failure := ⟨loopA, 10⟩

/-- No failure for 31 steps, then `aFails`. -/
def aFailsLate : Sys Val (List Instr) :=
  (((session 4 [run 1 0 twoLoops]).runFor 7 31).failing (fun _ => eval) [aFails]).runFor 7 200
def aFailsKnown : Sys Val (List Instr) :=
  ((session 4 [run 1 0 twoLoops]).failing (fun _ => eval) [aFails]).runFor 7 200

example : setsAt "/a" aFailsLate = [1, 2] := by decide +kernel
example : setsAt "/b" aFailsLate = [1, 2, 3, 4, 5, 6] := by decide +kernel
example : seenKeys aFailsLate = seenKeys aFailsKnown := by decide +kernel

/-- Run again at time 5. The dead loop still holds its name, so it does not
come back. -/
def rerun (inputs : Store Val) : Sys Val (List Instr) :=
  ((session 4 inputs).failing (fun _ => eval) [aFails]).runFor 8 300
example : setsAt "/a" (rerun [run 1 0 twoLoops, run 5 1 twoLoops]) = [1, 2] := by decide +kernel
/-- With the failure also reported as an input, the name is free and Run
brings the loop back. `b` still has one thread. -/
example : setsAt "/a" (rerun [run 1 0 twoLoops, failedInput "a" 4 1, run 5 2 twoLoops]) = [1, 2, 5, 6, 7] := by
  decide +kernel
example : setsAt "/b" (rerun [run 1 0 twoLoops, failedInput "a" 4 1, run 5 2 twoLoops]) = [1, 2, 3, 4, 5, 6, 7] := by
  decide +kernel

/-! ## A loop with no `sleep`

Function `f` calls itself and never sleeps, so time never reaches 2 and loop
`b`, which comes after a thread with no name, gets no beat. Stopping the thread after 50 actions lets `b` carry on. -/

def spin := liveLoop "b" [.set "/b" 1 0, .sleep 1] ++ [.inThread [.define "f" [.call "f"], .call "f"]]

example : setsAt "/b" ((session 4 [run 1 0 spin]).runFor 5 300) = [] := by decide +kernel
example : setsAt "/b" (((session 4 [run 1 0 spin]).failing (fun _ => eval) [⟨[0, 0, 1], 50⟩]).runFor 5 300)
    = [1, 2, 3, 4] := by decide +kernel

/-! ## The thread that notices is not the one to blame

Two steps are due at time 0. The first takes 30 and the second takes 1, with
a schedule-ahead of 10. Both end late, so a check at the second step finds
its thread 31 behind, though that thread used only 1. -/

def slowFirst : List Clock.Job := [⟨0, 30⟩, ⟨0, 1⟩]
example : Clock.ends 0 [] ⟨0, 30⟩ = 30 := by decide +kernel
example : Clock.ends 0 [⟨0, 30⟩] ⟨0, 1⟩ = 31 := by decide +kernel

/-! ## Running early, with inputs stamped as they arrive

The scheduler runs up to 4 ahead of the clock. A `set` arrives at clock 2. The
thread reads `/x` at time 3, which has already run. Stamped 2, the input is
late: the live session read 0 and the reference reads 7. Stamped 6, both read
0. This is what the desktop's `sleep` can do: it lets a thread run up to 0.4 s
early. -/

def early : Sys Val (List Instr) := sysOf [thread [0] [.sleep 2, .get ["/set/x"] 0, .sleep 5, .get ["/set/x"] 0]]
def earlyLive (stamp : Time) := liveRun early [.run 5, .deliver [inputV "/set/x" stamp 1 7], .run 10]
def earlyRef (stamp : Time) := liveRun early [.deliver [inputV "/set/x" stamp 1 7], .run 10]

example : seenBy [0] (earlyLive 2) = [none, some 0, none, some 7] := by decide +kernel
example : seenBy [0] (earlyRef 2) = [none, some 7, none, some 7] := by decide +kernel
example : seenBy [0] (earlyLive 6) = seenBy [0] (earlyRef 6) := by decide +kernel

/-! ## A param slot where the last write to land wins

Code sets the cutoff at time 100, a timed write that lands at 126. A knob
turned at 110 lands straight away. Time State says the knob is the newer
value from 110 on. A slot that keeps the last write to land plays the code's
value from 126 on, until something else writes, so the synth and `get`
disagree with no end. A slot that keeps the newest key plays the knob. -/

def code : PWrite := ⟨tkey 100 [0] 0, 0, 1, .timed⟩
def knob : PWrite := ⟨⟨110, 0, ⟨-100, [9], 0⟩⟩, 0, 2, .live⟩

example : (Params.tsAt [code, knob] 0 (200 - 26)).map (·.val) = some 2 := by decide +kernel
example : (Params.tableByLanding 26 [code, knob] 0 200).map (·.val) = some 1 := by decide +kernel
example : (Params.tableByKey 26 [code, knob] 0 200).map (·.val) = some 2 := by decide +kernel

/-! ## Thinning to the host's block size

The same four automation points, thinned to a grid of 4 ticks and to a grid
of 8, as two buffer sizes would. A read at time 6 differs, so a bounce at one
buffer size would not match a live take at the other. -/

def points : Store Nat := [input "/param/cutoff" 1 0 1, input "/param/cutoff" 3 1 2,
                           input "/param/cutoff" 5 2 3, input "/param/cutoff" 7 3 4]

theorem block_size_changes_reads :
    ((points.thin 4).get ["/param/cutoff"] (tkey 6 [0] 0)).map (·.val) = some 2 ∧
    ((points.thin 8).get ["/param/cutoff"] (tkey 6 [0] 0)).map (·.val) = none := by decide +kernel

end Before
