-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Window

/-
# The scheduler

Threads act in key order, one action at a time: the thread whose next key is
least acts next. That is the reference: a pure function of the threads' code
and the inputs, with no wall clock in it.

Soundness, proved in `Sound.lean` for every run of the reference:

* `run_keys_increase`: each step happens at a later key than the one before;
* `reads_final`: every answer a thread ever got from `get` or `sync` is still
  the answer that read gives against the store at the end: no write ever lands
  where it would change a read already made;
* `seen_before_key`: no thread acts before something it has seen;
* `keys_unique`: no two entries share a key.

Determinism of live sessions is in `Live.lean`.

Threads start threads (`spawn`). Function definitions, `live_loop` and Run
are built from these actions in `Lang.lean`.

Beats, tempo changes and the global time warp are built from these too, in
`Beat.lean` and `Tempo.lean`.

Not modelled yet: stopping a run.
-/

set_option linter.unusedSectionVars false
set_option linter.deprecated false
set_option linter.unusedVariables false

variable {V P : Type}

/-- What a `get` asks for. `settled` is the `get` of the language: what other
threads do in this same round isn't there yet, whoever comes first (decision
D25). The machinery's own reads, such as of the tempo, see everything before
the thread's key. `guard` is a test on the value. The scheduler runs it, not
the thread, and only looks back as far as the window for it (decision D27). -/
structure Ask (V : Type) where
  addr    : Addr → Bool
  settled : Bool := false
  guard   : Option (Addr → V → Bool) := none
instance : Coe (List Addr) (Ask V) := ⟨fun as => { addr := fun a => decide (a ∈ as) }⟩
/-- The `get` of the language, for these addresses. -/
def Ask.of (as : List Addr) : Ask V := { addr := fun a => decide (a ∈ as), settled := true }

/-- A thread to start: its program, its `live_loop`'s name if it is one, and its
priority if it isn't its parent's. The least goes first. It is never less than
0, so what comes from outside is before anything a thread does. -/
structure Start (P : Type) where
  prog : P
  name : Option (List Nat) := none
  level : Option Nat := none
instance : Coe P (Start P) := ⟨fun p => { prog := p }⟩

/-- What a thread asks the scheduler to do next. `P` is the type of programs:
the language is fixed, and a thread runs one program. -/
inductive Act (V P : Type) where
  /-- `set` or `cue`. `ahead` is a positive `time_warp`. A negative one counts
  as none: a write into the past could change a read another thread has
  already made (decision D3). -/
  | set   (addr : Addr) (v : V) (ahead : Rat)
  /-- `get`. `back` is a negative `time_warp`, and more than the window is an
  error. So is less than none: Sonic Pi already refuses a `get` in the
  future. -/
  | get   (ask : Ask V) (back : Rat)
  /-- `sync`: the next event at or after now that this thread hasn't heard and
  didn't send. A `live_loop`'s automatic cue at this very time counts only if
  the thread was already waiting for that loop from an earlier time. -/
  | sync  (pat : Pat V)
  /-- A `sync` that gives up at time `till`: whichever comes first, an entry
  before `till` or `till` itself. Sleeping on Link is this: wait for the time
  the beat is due, or for the tempo to change. -/
  | syncTill (pat : Pat V) (till : Time)
  | sleep (d : Rat)
  /-- Start a thread running `prog`: `in_thread`, and the thread a `live_loop`
  starts. It starts at the parent's time, in the round after, so it sees all
  that its parent did at that moment (decision D8). -/
  | spawn (new : Start P)
  | stop

/-- What a thread has seen, one item per action: a `get` or `sync` gives what
it found, the other actions give `none`. -/
abbrev Seen (V : Type) := List (Option (Entry V))

inductive Status (V : Type) where
  | running
  | waiting (want : Want V) (since : Key)
  | waitingTill (want : Want V) (since : Key) (till : Time)
  | stopped
  /-- A read further back than the window. -/
  | failed

instance (x : Status V) : Decidable (x = .running) := by cases x <;> first | exact isTrue rfl | exact isFalse (by simp)
instance (x : Status V) : Decidable (x = .stopped) := by cases x <;> first | exact isTrue rfl | exact isFalse (by simp)
instance (x : Status V) : Decidable (x = .failed) := by cases x <;> first | exact isTrue rfl | exact isFalse (by simp)

structure Thread (V P : Type) where
  path   : List Nat
  prio   : Rank
  /-- The thread's program. The language (`Sys.lang`) gives its next action
  from the program and everything the thread has seen, because what a thread
  does next depends only on what its own reads returned. `rand` is seeded per
  thread, so it is part of the program, not an input. -/
  prog   : P
  seen   : Seen V
  time   : Time
  round  : Nat
  n      : Nat
  /-- How many threads it has started: its next child's path is `path ++ [kids]`. -/
  kids   : Nat
  status : Status V
  /-- The key of the last entry that woke it, until it sleeps. A `syncTill`
  looks from there, not from the thread's own key: a thread acts in the round
  after its cue, so looking from its own key would miss a change of tempo in
  between. -/
  last   : Option Key := none
  /-- What its `sync`s have heard at this moment. -/
  heard  : List Key := []
  /-- What it was waiting for when it was woken into this moment. -/
  awaited : Pat V := .nothing

/-- Where a `live_loop` cues its own name each time round. -/
def loopCues : String := "/live_loop/"
def IsLoopCue (a : Addr) : Prop := loopCues.toList <+: a.toList
instance (a : Addr) : Decidable (IsLoopCue a) := inferInstanceAs (Decidable (loopCues.toList <+: a.toList))

/-- A read a thread made, and what it got. -/
inductive Read (V : Type) where
  | get  (look : Look V) (k : Key) (ans : Option (Entry V))
  /-- What a `sync` at `k` found of its own moment, having heard `heard`. -/
  | missed (want : Want V) (heard : List Key) (k : Key) (ans : Option (Entry V))
  | sync (want : Want V) (since : Key) (ans : Entry V)
  /-- It waited from `since` until key `k`, and nothing came before `k`'s time. -/
  | quiet (want : Want V) (since : Key) (k : Key)

namespace Read
/-- The read gives the same answer against store `s`. -/
def Holds (s : Store V) : Read V → Prop
  | .get addrs k ans => s.get addrs k = ans
  | .missed want heard k ans => s.missed want heard k = ans
  | .sync addrs since ans => s.sync addrs since = some ans
  | .quiet addrs since k => ∀ a, s.sync addrs since = some a → k.time ≤ a.key.time
/-- Entries at or past this key cannot change the answer. -/
def dep : Read V → Key
  | .get _ k _ => k
  | .missed _ _ k _ => k
  | .sync _ _ ans => ans.key
  | .quiet _ _ k => k
end Read

/-- What a `sync` from `since` finds, if it comes before `till`. -/
def Store.cueBy (s : Store V) (addrs : Want V) (since : Key) (till : Time) : Option (Entry V) :=
  match s.sync addrs since with
  | some a => if a.key.time < till then some a else none
  | none => none

namespace Thread

def step (th : Thread V P) : Step := ⟨th.prio, th.path, th.n⟩
def key (th : Thread V P) : Key := ⟨th.time, th.round, th.step⟩

/-- When the thread acts next, against store `s`. A running thread acts at
its key. A waiting thread acts in the round after the entry its `sync` found
(decision D2), and not at all while there is none. With a time to give up at,
it acts then, as if it had slept until then. -/
def nextKey (th : Thread V P) (s : Store V) : Option Key :=
  match th.status with
  | .running => some th.key
  | .waiting addrs since => (s.sync addrs since).map fun a => ⟨a.key.time, a.key.round + 1, th.step⟩
  | .waitingTill addrs since till =>
    match s.cueBy addrs since till with
    | some a => some ⟨a.key.time, a.key.round + 1, th.step⟩
    | none => some ⟨till, 0, th.step⟩
  | _ => none

/-- Where a `syncTill` looks from: the last entry that woke the thread, if it has
not slept since, and otherwise the thread's own key. -/
def syncFrom (th : Thread V P) : Key := th.last.getD th.key

/-- What a `sync` on `pat` counts, at the thread's own time. -/
def want (th : Thread V P) (pat : Pat V) : Want V :=
  { pat, late := fun a => decide (IsLoopCue a ∧ ¬ th.awaited.At a), own := some th.path }

/-- What a `get` that asks for `a` sees. -/
def look (th : Thread V P) (W : Rat) (a : Ask V) : Look V :=
  { addr := a.addr, own := if a.settled then some th.path else none, guard := a.guard.map fun g => { val := g, floor := th.time - W } }

theorem look_floor {th : Thread V P} {W : Rat} {a : Ask V} {g : Guard V} (h : (th.look W a).guard = some g) : g.floor = th.time - W := by
  simp only [look, Option.map_eq_some_iff] at h
  obtain ⟨_, _, rfl⟩ := h; rfl

@[simp] theorem look_any (th : Thread V P) (W : Rat) (p : Addr → Bool) : th.look W { addr := p } = { addr := p } := rfl

/-- The round a thread is in once a `sync` has heard something from round `r`:
the one after, unless it is past that already. -/
def roundAfter (th : Thread V P) (r : Nat) : Nat := if th.round ≤ r then r + 1 else th.round

/-- The key a `set` is stamped with. -/
def setKey (th : Thread V P) (ahead : Rat) : Key :=
  if ahead ≤ 0 then th.key else ⟨th.time + ahead, 0, th.step⟩

/-- Where a `get` reads: `back` before the thread's key. -/
def getKey (th : Thread V P) (back : Rat) : Key := ⟨th.time - back, th.round, th.step⟩

/-- The thread a `spawn` starts: below its parent, in the round after. It
belongs to the same `live_loop`, unless it is one itself. -/
def child (th : Thread V P) (new : Start P) : Thread V P :=
  { path := th.path ++ [th.kids], prio := ⟨new.level.elim th.prio.level fun l => (l : Int), new.name.getD th.prio.name⟩, prog := new.prog, seen := [], time := th.time,
    round := th.round + 1, n := 0, kids := 0, status := .running, last := none, heard := [], awaited := .nothing }

/-- What the thread does when it acts, under language `lang`, against store
`s` with window `W`: its new self, the entry it writes, the read it makes, and
the thread it starts. `none` when it cannot act. -/
def effect (lang : List Nat → P → Seen V → Act V P) (th : Thread V P) (s : Store V) (W : Rat) :
    Option (Thread V P × Option (Entry V) × Option (Read V) × Option (Thread V P)) :=
  match th.status with
  | .waiting addrs since =>
    (s.sync addrs since).map fun a =>
      ({ th with seen := th.seen ++ [some a], time := a.key.time, round := a.key.round + 1,
                 n := th.n + 1, status := .running, last := some a.key,
                 heard := (if a.key.time = th.time then th.heard else []) ++ [a.key],
                 awaited := if a.key.time = th.time then th.awaited else addrs.pat },
        none, some (.sync addrs since a), none)
  | .waitingTill addrs since till =>
    match s.cueBy addrs since till with
    | some a =>
      some ({ th with seen := th.seen ++ [some a], time := a.key.time, round := a.key.round + 1,
                      n := th.n + 1, status := .running, last := some a.key,
                      heard := if a.key.time = th.time then th.heard else [],
                      awaited := if a.key.time = th.time then th.awaited else .nothing },
            none, some (.sync addrs since a), none)
    | none =>
      some ({ th with seen := th.seen ++ [none], time := till, round := 0,
                      n := th.n + 1, status := .running, last := none, heard := [], awaited := .nothing }, none,
            some (.quiet addrs since ⟨till, 0, th.step⟩), none)
  | .running =>
    match lang th.path th.prog th.seen with
    | .set addr v ahead =>
      some ({ th with seen := th.seen ++ [none], n := th.n + 1 }, some ⟨addr, th.setKey ahead, v⟩, none, none)
    | .get addrs back =>
      if 0 ≤ back ∧ back ≤ W then
        some ({ th with seen := th.seen ++ [s.get (th.look W addrs) (th.getKey back)], n := th.n + 1 },
              none, some (.get (th.look W addrs) (th.getKey back) (s.get (th.look W addrs) (th.getKey back))), none)
      else some ({ th with status := .failed }, none, none, none)
    | .sync addrs =>
      -- something of this moment that it hasn't heard, wherever that came in the order, or else it waits
      match s.missed (th.want addrs) th.heard th.key with
      | some a =>
        some ({ th with seen := th.seen ++ [some a], round := th.roundAfter a.key.round, n := th.n + 1,
                        last := if th.round ≤ a.key.round then some a.key else th.last,
                        heard := th.heard ++ [a.key] }, none,
              some (.missed (th.want addrs) th.heard th.key (some a)), none)
      | none =>
        some ({ th with n := th.n + 1, status := .waiting (th.want addrs) th.key }, none,
              some (.missed (th.want addrs) th.heard th.key none), none)
    | .syncTill addrs till =>
      -- a time already reached: carry on, as `sleep 0` does
      if till ≤ th.time then some ({ th with seen := th.seen ++ [none], n := th.n + 1 }, none, none, none)
      else some ({ th with n := th.n + 1, status := .waitingTill { pat := addrs } th.syncFrom till }, none, none, none)
    | .sleep d =>
      -- `sleep 0` keeps the round: going back to round 0 could put the thread before its cue.
      some ({ th with seen := th.seen ++ [none], time := if d ≤ 0 then th.time else th.time + d,
                      round := if d ≤ 0 then th.round else 0, n := th.n + 1,
                      last := if d ≤ 0 then th.last else none, heard := if d ≤ 0 then th.heard else [],
                      awaited := if d ≤ 0 then th.awaited else .nothing }, none, none, none)
    | .spawn prog =>
      some ({ th with seen := th.seen ++ [none], n := th.n + 1, kids := th.kids + 1 }, none, none,
            some (th.child prog))
    | .stop => some ({ th with status := .stopped }, none, none, none)
  | _ => none

end Thread

/-- Where a thread looks for cues from is at its own moment: the entry that
last woke it is in the round before its own, and a waiting thread waits from
its own round or the one before. -/
structure Thread.Placed (th : Thread V P) : Prop where
  last : ∀ k, th.last = some k → k.time = th.time ∧ k.round + 1 = th.round
  wait : ∀ addrs since, th.status = .waiting addrs since →
           since.time = th.time ∧ th.round ≤ since.round + 1
  waitTill : ∀ addrs since till, th.status = .waitingTill addrs since till →
           since.time = th.time ∧ th.round ≤ since.round + 1 ∧ th.time < till

structure Sys (V P : Type) where
  /-- The language: a program's next action, from its thread's path and what it has seen. -/
  lang    : List Nat → P → Seen V → Act V P
  store   : Store V
  threads : List (Thread V P)
  /-- How far back a `get` may look. -/
  window  : Rat
  /-- Every read made so far and its answer: kept only to state soundness. -/
  reads   : List (Read V)

namespace Sys

/-- Every thread that can act, with its key. -/
def cands (s : Sys V P) : List (Thread V P × Key) :=
  s.threads.filterMap fun th => (th.nextKey s.store).map (th, ·)

/-- The thread that acts next: the one whose next key is least. -/
def next (s : Sys V P) : Option (Thread V P × Key) :=
  best (earlierBy (·.2)) (fun _ => True) s.cands

/-- Thread `th` takes one action. A thread it starts goes on the end. -/
def act (s : Sys V P) (th : Thread V P) : Sys V P :=
  match th.effect s.lang s.store s.window with
  | none => s
  | some (th', w, r, c) =>
    { s with store := s.store ++ w.toList, reads := s.reads ++ r.toList,
             threads := (s.threads.map fun x => if x.path = th.path then th' else x) ++ c.toList }

/-- One step: the thread with the least next key acts, if that key is
before `upTo`. -/
def step? (upTo : Time) (s : Sys V P) : Option (Sys V P) :=
  match s.next with
  | some (th, k) => if k.time < upTo then some (s.act th) else none
  | none => none

/-- Run until nothing is left before `upTo`. Fuel only so it can be computed. -/
def runFor (upTo : Time) : Nat → Sys V P → Sys V P
  | 0, s => s
  | f + 1, s => match s.step? upTo with
    | some s' => runFor upTo f s'
    | none => s

end Sys

/-- `s` takes one step, at key `κ`, and becomes `s'`. -/
inductive Taken : Sys V P → Key → Sys V P → Prop
  | mk {s : Sys V P} {th κ} : s.next = some (th, κ) → Taken s κ (s.act th)

/-- A run of the reference, with the keys of its steps. -/
inductive Run : Sys V P → List Key → Sys V P → Prop
  | nil {s : Sys V P} : Run s [] s
  | cons {s s₁ s₂ : Sys V P} {κ ks} : Taken s κ s₁ → Run s₁ ks s₂ → Run s (κ :: ks) s₂

/-- `s` runs until nothing is left before `upTo` and ends as `s'`. -/
inductive RunsTo (upTo : Time) : Sys V P → Sys V P → Prop
  | done {s : Sys V P} : s.step? upTo = none → RunsTo upTo s s
  | step {s s₁ s₂ : Sys V P} : s.step? upTo = some s₁ → RunsTo upTo s₁ s₂ → RunsTo upTo s s₂

/-! ## Well-formed starting points -/

/-- What the theorems assume about where a run starts: threads have
different paths, stored entries have different keys, no stored entry was
stamped as if one of these threads wrote it at its current counter or later,
no thread or entry sits where a thread's next child would go, no reads yet, every thread's past is before it, every thread looks for
cues from its own moment, and the window is not negative. -/
structure Sys.WellFormed (s : Sys V P) : Prop where
  paths : (s.threads.map (·.path)).Nodup
  keys  : Store.KeysUnique s.store
  fresh : ∀ e ∈ s.store, ∀ th ∈ s.threads, e.key.step.thread = th.path → e.key.step.n < th.n
  underT : ∀ x ∈ s.threads, ∀ th ∈ s.threads, ∀ j rest, x.path = th.path ++ j :: rest → j < th.kids
  underS : ∀ e ∈ s.store, ∀ th ∈ s.threads, ∀ j rest, e.key.step.thread = th.path ++ j :: rest → j < th.kids
  noReads : s.reads = []
  seen  : ∀ th ∈ s.threads, ∀ e, some e ∈ th.seen → e.key < th.key
  placed : ∀ th ∈ s.threads, th.Placed
  window : 0 ≤ s.window

/-! ## The invariant every step keeps -/

/-- `c` is the key of the last step taken (`none` before the first). -/
structure Kept (s : Sys V P) (c : Option Key) : Prop where
  paths : (s.threads.map (·.path)).Nodup
  keys  : Store.KeysUnique s.store
  fresh : ∀ e ∈ s.store, ∀ th ∈ s.threads, e.key.step.thread = th.path → e.key.step.n < th.n
  underT : ∀ x ∈ s.threads, ∀ th ∈ s.threads, ∀ j rest, x.path = th.path ++ j :: rest → j < th.kids
  underS : ∀ e ∈ s.store, ∀ th ∈ s.threads, ∀ j rest, e.key.step.thread = th.path ++ j :: rest → j < th.kids
  reads : ∀ r ∈ s.reads, r.Holds s.store
  dep   : ∀ r ∈ s.reads, ∃ cc, c = some cc ∧ r.dep ≤ cc
  later : ∀ th ∈ s.threads, ∀ k, th.nextKey s.store = some k → ∀ cc, c = some cc → cc < k
  seen  : ∀ th ∈ s.threads, ∀ e, some e ∈ th.seen → e.key < th.key
  placed : ∀ th ∈ s.threads, th.Placed

theorem Sys.WellFormed.inv {s : Sys V P} (h : s.WellFormed) : Kept s none where
  paths := h.paths
  keys := h.keys
  fresh := h.fresh
  underT := h.underT
  underS := h.underS
  reads := by simp [h.noReads]
  dep := by simp [h.noReads]
  later := by intro _ _ _ _ _ hc; cases hc
  seen := h.seen
  placed := h.placed

/-- Running to a time is a run of the reference. -/
theorem RunsTo.run {upTo : Time} {s s' : Sys V P} (h : RunsTo upTo s s') : ∃ ks, Run s ks s' := by
  induction h with
  | done _ => exact ⟨[], .nil⟩
  | step hs _ ih =>
    obtain ⟨ks, hks⟩ := ih
    rename_i s s₁ s₂
    unfold Sys.step? at hs
    split at hs
    · rename_i th k hn
      split at hs
      · cases hs; exact ⟨k :: ks, .cons (.mk hn) hks⟩
      · cases hs
    · cases hs

/-- Only one run to a time: the reference is a function. -/
theorem runsTo_unique {upTo : Time} {s r r' : Sys V P} (h : RunsTo upTo s r) (h' : RunsTo upTo s r') :
    r = r' := by
  induction h with
  | done hn =>
    cases h' with
    | done _ => rfl
    | step hs _ => rw [hn] at hs; cases hs
  | step hs _ ih =>
    cases h' with
    | done hn => rename_i hs'; rw [hn] at hs; cases hs
    | step hs' h₂ => rw [hs] at hs'; cases hs'; exact ih h₂
