-- SPDX-License-Identifier: AGPL-3.0-or-later
import Checks.Common

/-
Guards on values, run and not only proved. Random threads set, `get` and `sync`
with tests on the value as well as the address, while old values are dropped.
The threads have priorities. Each must see what it does in a session that keeps everything.
-/

open Store

namespace Guards

/-- One instruction, one action. A guard here is "at least `lo`". -/
inductive GI where
  | set (a : Addr) (v : Nat)
  | get (as : List Addr) (lo : Option Nat) (back : Rat)
  | sync (as : List Addr) (lo : Nat)
  | sleep (d : Rat)
instance : Inhabited GI := ⟨.sleep 1⟩

def eval : List Nat → List GI → Seen Nat → Act Nat (List GI) := fun _ p sn =>
  match p[sn.length]? with
  | none => .stop
  | some (.set a v) => .set a v 0
  | some (.get as lo back) => .get { (Ask.of as : Ask Nat) with guard := lo.map fun lo _ v => decide (lo ≤ v) } back
  | some (.sync as lo) => .sync { addr := fun a => decide (a ∈ as), val := fun _ v => decide (lo ≤ v) }
  | some (.sleep d) => .sleep d

def rAs : R (List Addr) := choose [["/a"], ["/b"], ["/a", "/b"]]
def rGI : R GI := do
  match ← rnd 8 with
  | 0 | 1 => return .set (← choose ["/a", "/b"]) (← rnd 10)
  | 2 | 3 => return .get (← rAs) (some ((← rnd 6) + 4)) (← choose [0, 0, 1, 5])
  | 4 => return .get (← rAs) none (← choose [0, 3])
  | 5 => return .sync (← rAs) ((← rnd 5) + 3)
  | _ => return .sleep (← choose [1, 2, 1 / 2, 4])

/-- Its changes from outside come before `span`. -/
def rSys (W : Rat) (span := 40) : R (Sys Nat (List GI)) := do
  let mut ths := []
  for i in [0:(← rnd 3) + 2] do
    let mut p := []
    for _ in [0:(← rnd 12) + 4] do p := p ++ [← rGI]
    ths := ths ++ [({ path := [i], prio := { level := (← choose [1, 4, 4, 7]), name := [] }, prog := p, seen := [], time := 0, round := 0, n := 0, kids := 0, status := .running } : Thread Nat (List GI))]
  let mut ins : Store Nat := []
  for i in [0:(← rnd 14)] do
    ins := ins ++ [⟨← choose ["/a", "/b"], ⟨(← rnd span), 0, ⟨{ level := -100, name := [] }, [9], i⟩⟩, ← rnd 10⟩]
  return { lang := eval, store := ins, threads := ths, window := W, reads := [] }

/-- Run to 60 in short stretches, and drop what is more than `keep` old after each. -/
def dropping (keep : Rat) (s : Sys Nat (List GI)) : Sys Nat (List GI) × Nat := Id.run do
  let mut s := s
  let mut gone := 0
  for i in [1:61] do
    s := s.runFor i 400
    let kept := s.store.trim ((i : Rat) - keep)
    gone := gone + (s.store.length - kept.length)
    s := { s with store := kept }
  return (s, gone)

def seenOf (s : Sys Nat (List GI)) := s.threads.map fun th => (th.path, th.seen.map (·.map fun e => (e.key, e.val)), th.time)

/-- `W` is how far a guard looks back, and `keep` how much is kept. -/
def same (W keep : Rat) : R (Bool × String) := do
  let s ← rSys W
  let (live, gone) := dropping keep s
  return (seenOf live == seenOf (s.runFor 60 4000), s!"{gone} dropped")

/-- How often a guard passed over the newest value for an older one, how often it
found nothing though something older than the window would do, and how often a
`sync` slept through a value it didn't want. -/
def hard : R (Nat × Nat × Nat) := do
  let s ← rSys 6
  let e := s.runFor 60 4000
  let mut older := 0
  let mut lost := 0
  let mut past := 0
  for r in e.reads do
    match r with
    | .get l k ans =>
      if l.guard.isSome then
        let plain := e.store.get { l with guard := none } k
        let ever := e.store.get { l with guard := l.guard.map ({ · with floor := 0 }) } k
        if ans.isSome && ans.map (·.key) != plain.map (·.key) then older := older + 1
        if ans.isNone && ever.isSome then lost := lost + 1
    | .sync w since ans => if (e.store.sync { w with pat := { w.pat with val := fun _ _ => true } } since).map (·.key) != some ans.key then past := past + 1
    | _ => pure ()
  return (older, lost, past)

def total (n : Nat) : Nat × Nat × Nat := Id.run do
  let mut s := 5
  let mut t := (0, 0, 0)
  for _ in [0:n] do
    let ((a, b, c), s') := hard.run s
    s := s'
    t := (t.1 + a, t.2.1 + b, t.2.2 + c)
  return t

end Guards

open Guards in
#eval do
  report ((check "guards: dropping old values can't be seen" 1500 3 (same 6 6)))
  report ((check "RULE BROKEN: a guard looks back further than what is kept (expect failures)" 1500 3 (same 40 6)))
  let (a, b, c) := total 1500
  IO.println s!"guards: {a} times an older value was the one, {b} times the only one was too old, {c} times a sync let one go by"
