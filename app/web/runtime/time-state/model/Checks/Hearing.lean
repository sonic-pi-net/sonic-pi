-- SPDX-License-Identifier: AGPL-3.0-or-later
import Checks.Common

open Store Lang Before

/-! ## A listener hears every cue

A thread that syncs on `/a` over and over, doing things in between that don't
sleep, against every entry at `/a` from its start on. And every Run starts a
thread. Two broken rules: `later` never looks at what is already there, as if a
`sync` heard only what comes after it in the order. `forgets` doesn't remember
what it has heard. -/

inductive Broken | no | later | forgets
deriving DecidableEq

/-- All but the runner: it would never start what is run at time 0, or start the same Run for ever. -/
def Broken.breaks (b : Broken) (s : S) : S := match b with
  | .no => s
  | .later => listeners fun th => { th with heard := (s.store.filter (·.key.time == th.time)).map (·.key) }
  | .forgets => listeners fun th => { th with heard := [] }
where listeners f := { s with threads := s.threads.map fun th => if th.path == [0] then th else f th }

def runMaybeBroken (b : Broken) (upTo : Time) : Nat → S → S
  | 0, s => s
  | f + 1, s => match (b.breaks s).step? upTo with
    | none => s
    | some s' => runMaybeBroken b upTo f s'

def syncs : Nat := 12

def rListener : R (Thread Val (List Instr)) := do
  let mut b := []
  for _ in [0:syncs] do
    b := b ++ [Instr.sync ["/a"]]
    for _ in [0:(← rnd 3)] do
      b := b ++ [← choose [Instr.set "/c" 1 0, .get ["/b"] 1, .sleep 0, .inThread [.set "/c" 2 0]]]
  return { path := [7], prio := 0, prog := b, seen := [], time := (← rnd 3), round := 0,
           n := 0, kids := 0, status := .running }

/-- Whether the listener and the runner heard everything (the listener until
its `syncs` syncs are used up), and whether two of
the entries the listener should hear share a moment. -/
def hearRun (b : Broken) : R (Bool × Bool × Bool × Bool) := do
  let (s, ins) ← rSys
  let th ← rListener
  let e := runMaybeBroken b T F { s with store := ins, threads := s.threads ++ [th] }
  let want := ((e.store.filter fun x => x.addr == "/a" && decide (th.time ≤ x.key.time) && decide (x.key.time < T)).map (·.key)).mergeSort
    (fun a b => decide (a ≤ b))
  let all := ((e.threads.find? (·.path == [7])).map fun x => x.seen.filterMap fun o => match o with
    | some y => if y.addr == "/a" then some y.key else none
    | none => none).getD []
  let got := all
  let runs := (ins.filter fun x => x.addr == "/run" && decide (0 ≤ x.key.time) && decide (x.key.time < T)).length
  let started := (e.threads.filter fun x => x.path.length == 2 && x.path.headD 1 == 0).length
  let shared := (want.zip (want.drop 1)).any fun (a, b) => a.time == b.time
  return (finished e, got == want.take got.length && (all.length == syncs || got.length == want.length), started == runs, shared)

#eval do
  for (name, b) in [("a listener and the runner hear everything once", Broken.no),
                    ("RULE BROKEN: only what comes later in the order (expect failures)", .later),
                    ("RULE BROKEN: it forgets what it has heard (expect failures)", .forgets)] do
    report ((check name 3000 15 do
      let (f, h, r, _) ← hearRun b
      return (f && h && r, s!"finished {f}, listener {h}, runner {r}")))
  let mut s := 15
  let mut n := 0
  for _ in [0:3000] do
    let ((_, _, _, shared), s') := (hearRun .no).run s
    s := s'
    if shared then n := n + 1
  IO.println s!"{n} of 3000 sessions: two entries for the listener share a moment"
