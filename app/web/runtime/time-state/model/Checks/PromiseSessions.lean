-- SPDX-License-Identifier: AGPL-3.0-or-later
import Checks.Bars
import TimeState.Promise
import TimeState.Fail

open Store Before

namespace Tempo

/-- What happens in a session with several outside sources, each promising at its own pace. -/
inductive Do where
  | change (src : Nat) (es : Store Val)
  | promise (src : Nat) (t : Time)
  | run (u : Time)
  | trim (h : Time)
  /-- This thread is stopped from outside, wherever it is: asleep, or waiting. -/
  | kill (path : List Nat)

/-- Who writes where: a tempo, the time warp slider, a knob, something that writes to the knob's address too, and a
DAW's bars and whether it plays. -/
def writes : List (List Addr) := [[tempoAddr], [warpAddr], ["/a"], ["/a", "/b"], barAddr :: playAddrs]

/-- With two at one address, the least of what they promise. -/
def promises (ps : List Time) : Promises := fun a =>
  ((writes.zip ps).filter (·.1.contains a)).map (·.2) |>.min?

/-- Everyone writes at one of these, so it is enough to look there
(`Promises.past_iff`). -/
def pastB (pr : Promises) (t : Time) (at_ : Addr → Bool) : Bool :=
  writes.flatten.all fun a => !at_ a || (match pr a with | none => true | some p => decide (t < p))

/-- The addresses that a thread waits for or is about to look at. -/
def waitsB (th : Thread Val Cfg) : Addr → Bool := match th.status with
  | .waiting w _ | .waitingTill w _ _ => w.pat.addr
  | _ => fun _ => false
def looksB (lang : List Nat → Cfg → Seen Val → Act Val Cfg) (W : Rat) (th : Thread Val Cfg) : (Addr → Bool) × Time :=
  if th.status = .running then match lang th.path th.prog th.seen with
    | .get ask back => if 0 ≤ back ∧ back ≤ W then (ask.addr, th.time - back) else (fun _ => false, 0)
    | .sync p => (p.addr, th.time)
    | _ => (fun _ => false, 0)
  else (fun _ => false, 0)
def onlyWaitsB (pr : Promises) (s : Sys Val Cfg) (κ : Key) : Bool := s.threads.all fun x => pastB pr κ.time (waitsB x)
def onlyGetsB (pr : Promises) (s : Sys Val Cfg) (th : Thread Val Cfg) : Bool :=
  let l := looksB s.lang s.window th; pastB pr l.2 l.1

/-- How far a run to `u` got: `Sys.Reached` holds of it. -/
def reach (pr : Promises) (u : Time) (s : Sys Val Cfg) : Time :=
  ((s.next.map (·.2.time)).toList ++ s.threads.flatMap fun th =>
    (writes.flatten.filter (waitsB th)).filterMap pr).foldl min u

/-- Which steps may be taken: the rule, or a broken one. -/
abbrev Rule := (pr : Promises) → (s : Sys Val Cfg) → Thread Val Cfg → Key → Bool
def rule : Rule := fun pr s th κ => onlyWaitsB pr s κ && onlyGetsB pr s th

def go (r : Rule) (pr : Promises) (u : Time) : Nat → Sys Val Cfg → Sys Val Cfg
  | 0, s => s
  | f + 1, s => match s.next with
    | some (th, κ) => if κ.time < u && r pr s th κ then go r pr u f (s.act th) else s
    | none => s

structure Going where
  sys     : Sys Val Cfg
  ps      : List Time := [0, 0, 0, 0, 0]
  /-- Everything before this has been run. -/
  reached : Time := 0
  /-- When the next thread is due, after each run. -/
  due     : List (Option Time) := []
  /-- Who was killed, and how much each had seen. -/
  killed  : List Failure := []

def Going.one (r : Rule) (g : Going) : Do → Going
  | .change _ es => { g with sys := { g.sys with store := g.sys.store ++ es } }
  | .promise j t => { g with ps := g.ps.set j t }
  | .trim h => { g with sys := { g.sys with store := g.sys.store.trim h } }
  | .kill p => { g with
      sys := { g.sys with threads := g.sys.threads.map fun th => if th.path = p then { th with status := .stopped } else th }
      killed := (g.sys.threads.filter (·.path = p)).map (fun th => ⟨p, th.seen.length⟩) ++ g.killed }
  | .run u =>
    let pr := promises g.ps
    let s := go r pr u 4000 g.sys
    { g with sys := s, due := g.due ++ [s.next.map (·.2.time)], reached := max g.reached (reach pr u s) }

/-- Each source's changes, in its own order, with keys of its own. -/
def pInputs (threads : Nat) : R (List (Store Val)) := do
  let mut ins ← tInputs
  let mut t : Time := 0
  for _ in [0:(← rnd 7)] do
    t := t + (← rnd 50)
    match ← rnd 5 with
    | 3 | 4 => ins := ins ++ [← tPlay t 0 (((← rnd 90) : Rat) / 8)]
    | 0 => ins := ins ++ [input t 0 barAddr (.bar (((← rnd 90) : Rat) / 8) ((← rnd 4) == 0))]
    | 1 => ins := ins ++ [input t 0 "/a" (.num (← rnd 100))]
    | _ => ins := ins ++ [input t 0 "/b" (.num (← rnd 100))]
  let mut by_ : List (Store Val) := [[], [], [], [], []]
  for e in ins do
    let either ← rnd 2
    let j := if e.addr == warpAddr then 1 else if e.addr == "/b" then 3 else if e.addr == "/a" then 2 + either else if (barAddr :: playAddrs).contains e.addr then 4 else 0
    by_ := by_.set j (by_[j]! ++ [e])
  return by_.zipIdx.map fun (es, j) =>
    (es.mergeSort fun a b => decide (a.key.time ≤ b.key.time)).zipIdx.map fun (e, n) =>
      { e with key := ⟨e.key.time, 0, ⟨-100, [threads + j], n⟩⟩ }

/-- Sources send and promise in any order, at any pace, and the scheduler tries
to run on at any moment. Often a promise stops just at the next change. -/
def pGo (r : Rule) (ins : List (Store Val)) (s : Sys Val Cfg) (kills : Bool := false) : R (List Do × Going) := do
  let mut left := ins
  let mut g : Going := { sys := s }
  let mut os := []
  for _ in [0:36] do
    let mut now := []
    let j ← rnd 5
    let p := g.ps[j]!
    let mine := left[j]!
    let next := (mine.map (·.key.time)).filter fun t => decide (p < t)
    let to ← if (← rnd 3) == 0 then pure (next.headD (p + 20)) else pure (p + (← rnd 90))
    -- all it has for before then, and maybe some more
    let n := (mine.takeWhile fun e => decide (e.key.time < to)).length + (if (← rnd 3) == 0 then 1 else 0)
    if !(mine.take n).isEmpty then now := now ++ [Do.change j (mine.take n)]
    left := left.set j (mine.drop n)
    if (← rnd 3) == 0 then now := now ++ [Do.run (g.reached + (← rnd 100))]
    now := now ++ [Do.promise j to]
    if (← rnd 4) != 0 then now := now ++ [Do.run (g.reached + (← rnd 200))]
    for o in now do g := g.one r o
    if kills && (← rnd 8) == 0 then
      let living := g.sys.threads.filter fun th => match th.status with | .stopped | .failed => false | _ => true
      if let some th := living[(← rnd (living.length + 1))]? then
        let o := Do.kill th.path
        g := g.one r o
        now := now ++ [o]
    if (← rnd 3) == 0 then
      let o := Do.trim (g.reached - s.window)
      g := g.one r o
      now := now ++ [o]
    os := os ++ now
  let last := left.zipIdx.flatMap (fun (es, j) => (if es.isEmpty then [] else [Do.change j es]) ++ [Do.promise j 5000]) ++ [Do.run 4000]
  for o in last do g := g.one r o
  return (os ++ last, g)

def pSys : R (Sys Val Cfg) := do
  let mut ths := []
  for i in [0:(← rnd 4) + 2] do
    let mut b ← tLinkProg
    if (← rnd 3) == 0 then b := b ++ [.inThread (← tLinkProg)] ++ (← tLinkProg)
    ths := ths ++ [thread i b]
  return { session ths [] with window := (← choose [1000, 60, 7]) }

/-- The session is the reference, which had every change from the start. -/
def pSame (r : Rule) : R (Bool × String) := do
  let s ← pSys
  let ins ← pInputs s.threads.length
  let (_, g) ← pGo r ins s
  let ref := { s with store := ins.flatten }.runFor 4000 4000
  return (seenK g.sys == seenK ref && heard g.sys == heard ref, s!"{(ins.map (·.length))} changes")

/-- And with threads killed along the way: the reference is the session where each
of those stops by itself at that very place, and is never heard of again. `slip`
is how far out that place is, to see that it matters. -/
def pKilled (slip : Nat) : R (Bool × String) := do
  let s ← pSys
  let ins ← pInputs s.threads.length
  let (_, g) ← pGo rule ins s true
  let fs := g.killed.map fun f => { f with after := f.after + slip }
  let ref := ({ s with store := ins.flatten, lang := failing s.lang fs } : Sys Val Cfg).runFor 4000 4000
  return (seenK g.sys == seenK ref && heard g.sys == heard ref, s!"{g.killed.length} killed")

/-- How many were killed, and how many of those were waiting for something. -/
def pKilledCount (n : Nat) : R (Nat × Nat) := do
  let mut all := 0
  let mut waiting := 0
  for _ in [0:n] do
    let s ← pSys
    let ins ← pInputs s.threads.length
    let (os, _) ← pGo rule ins s true
    let mut g : Going := { sys := s }
    for o in os do
      if let .kill p := o then
        all := all + 1
        waiting := waiting + g.sys.threads.countP fun th => th.path == p && (match th.status with | .waiting .. | .waitingTill .. => true | _ => false)
      g := g.one rule o
  return (all, waiting)

/-- The parts of the rule on their own, and one that is a hair too keen. -/
def onlyGets : Rule := fun pr s th _ => onlyGetsB pr s th
def onlyWaits : Rule := fun pr s _ κ => onlyWaitsB pr s κ
def keen : Rule := fun pr s th κ => rule (fun a => (pr a).map (· + 1 / 1000000)) s th κ

/-- How often a run stopped for want of a promise, how often a change turned up
for a time the scheduler had already gone past, and how many changes. -/
def pHard : R (Nat × Nat × Nat) := do
  let s ← pSys
  let ins ← pInputs s.threads.length
  let (os, _) ← pGo rule ins s
  let mut g : Going := { sys := s }
  let mut stopped := 0
  let mut late := 0
  for o in os do
    if let .change _ es := o then late := late + es.countP fun e => decide (e.key.time < g.reached)
    g := g.one rule o
    if let .run u := o then if let some (some t) := g.due.getLast? then if t < u then stopped := stopped + 1
  return (stopped, late, ins.flatten.length)

end Tempo
