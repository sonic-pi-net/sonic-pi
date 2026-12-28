-- SPDX-License-Identifier: AGPL-3.0-or-later
import Checks.Common

open Store Before

namespace Tempo

instance : Inhabited Instr := ⟨.useLink⟩
instance : Inhabited Per := ⟨1⟩
instance : Inhabited Len := ⟨1⟩

/-- Tempos at which a beat is not a whole number of anything. -/
def uneven : List Per := [⟨31 / 3, by decide +kernel⟩, ⟨173 / 7, by decide +kernel⟩, ⟨100 / 9, by decide +kernel⟩, 25, ⟨4001 / 100, by decide +kernel⟩]

/-- Lengths of sleep, some a fraction of a beat. -/
def lens : List Len := [1, 2, 3, len 1 3, len 12332 10000, len 1 2]

def tInstr : R Instr := do
  match ← rnd 14 with
  | 0 | 1 | 2 => return .play 60
  | 3 | 4 | 5 | 6 => return .sleep (← choose lens)
  | 7 => return .useBpm (← choose uneven)
  | 8 => return .useLink
  | 9 => return .useRealTime
  | 10 => return .set (← choose ["/a", "/b"]) (← rnd 100)
  | 11 => return .get [← choose ["/a", "/b"]]
  | 12 => return .sync ["/a", "/b"]
  | _ => return .setTempo (← choose uneven)

def tBody (n : Nat) : R (List Instr) := do
  let mut b := []
  for _ in [0:(← rnd n) + 3] do b := b ++ [← tInstr]
  return b

def tProg : R (List Instr) := do
  let b ← tBody 9
  if (← rnd 3) == 0 then return b ++ [.inThread (← tBody 5)] ++ (← tBody 4) else return b

/-- Tempo changes from outside, one after another, each adding a line, and
now and then a slider move or a value at `/a`. -/
def tInputs : R (Store Val) := do
  let mut ins := []
  let mut ls : List Line := []
  let mut t : Time := 0
  for i in [0:(← rnd 6)] do
    t := t + 7 + (← rnd 90) + ((← rnd 7) : Rat) / 7
    match ← rnd 4 with
    | 0 => ins := ins ++ [input t i "/a" (.num i)]
    | 1 => ins := ins ++ [input t i warpAddr (.warp (((← rnd 40) : Rat) - 20))]
    | _ =>
      let b := beatAt 20 ls (t + ahead)
      ls := ⟨timeAt 20 ls b, b, ← choose uneven⟩ :: ls
      ins := ins ++ [input t i tempoAddr (.tempo ls)]
  return ins

def tSys : R (Sys Val Cfg × Store Val) := do
  let mut ths := []
  for i in [0:(← rnd 3) + 2] do ths := ths ++ [thread i (← tProg)]
  return (session ths [], ← tInputs)

/-- Batches of any size. Inputs come before their time is run, or `late`. -/
def tOps (ins : Store Val) (late : Rat) : R (List (Op Val)) := do
  let mut ops := []
  let mut left := ins
  let mut f : Time := 0
  for _ in [0:14] do
    let c := f + (← rnd 60)
    let (now, keep) := left.partition fun e => decide (e.key.time + late < c)
    left := keep
    ops := ops ++ [Op.deliver now, .run c]
    f := c
  return ops ++ [.deliver left, .run 4000]

def seenK (s : Sys Val Cfg) := s.threads.map fun th => (th.path, th.seen.map (·.map (·.key)), th.time)

/-- Live is the reference, every thread is right about the time, and the thread
list is the same. -/
def tLive (late : Rat) : R (Bool × String) := do
  let (s, ins) ← tSys
  let live := liveRun s (← tOps ins late)
  let ref := ({ s with store := ins } : Sys Val Cfg).runFor 4000 4000
  let clock := ref.threads.all fun th => decide ((th.prog.walk exact th.seen).st.now = th.time)
  return (seenK live == seenK ref && heard live == heard ref && clock, s!"{ins.length} inputs")

/-- When each beat is reached by a thread on Link that had to sleep for it,
as heard. -/
def reached (c : Cfg) (upTo : Time) : Seen Val → List (Rat × Time)
  | [] => []
  | o :: seen =>
    let c' := c.step exact o
    (match c.todo, o with
      | .aim b _ :: _, none => if c.st.now < c'.st.now then [(b, c'.st.now + c.st.lead)] else []
      | _, _ => []) ++ reached c' upTo seen

/-- Threads on Link, real-time or not, reach a beat at the same time. Only
the DAW changes the tempo here. -/
def tTogether (oneLine : Bool) : R (Bool × String) := do
  let mut ths := []
  for i in [0:3] do
    let mut b := if i == 1 then [Instr.useRealTime] else []
    for _ in [0:12] do b := b ++ [Instr.sleep (← choose [1, 1, 2, 3])]
    ths := ths ++ [thread i b]
  let mut ins ← tInputs
  if oneLine then
    ins := ins.map fun e => match e.val with
      -- one line, the newest, run back as far as anyone asks
      | .tempo (l :: _) => { e with val := .tempo [⟨l.timeOf (-400), -400, l.per⟩] }
      | _ => e
  let ref := (session ths ins).runFor 4000 4000
  let all := ref.threads.flatMap fun th => reached th.prog 4000 th.seen
  let ok := all.all fun (b, t) => all.all fun (b', t') => b != b' || t == t'
  return (ok, "")

/-- How many sessions have a Link sleep cut short by a tempo change. -/
def tWoken : R (Bool × String) := do
  let (s, ins) ← tSys
  let ref := ({ s with store := ins } : Sys Val Cfg).runFor 4000 4000
  let woke := ref.threads.any fun th =>
    (List.range th.seen.length).any fun i =>
      match (th.prog.walk exact (th.seen.take i)).todo, th.seen[i]? with
      | .aim .. :: _, some (some _) => true
      | _, _ => false
  return (!woke, "")

/-- What a thread reads, and the beat each note is on: nothing about time. -/
def onBeats (c : Cfg) : Seen Val → List (Option Nat ⊕ Rat)
  | [] => []
  | o :: seen =>
    (match c.todo with
      | .get _ :: _ | .sync _ :: _ => [.inl (o.bind fun e => match e.val with | .num n => some n | _ => none)]
      | .play _ :: _ => [.inr c.st.beat]
      | _ => []) ++ onBeats (c.step exact o) seen

/-- Threads on Link with no `use_real_time`, at one tempo and at one that
changes as it goes. Not proved: `slower_same` is about one factor throughout. -/
def tCurve : R (Bool × String) := do
  let mut ths := []
  for i in [0:(← rnd 3) + 2] do
    let b ← tProg
    ths := ths ++ [thread i (b.filter fun
      | .useBpm _ | .useRealTime | .setTempo _ | .inThread _ => false
      | _ => true)]
  let ins := (← tInputs).filter fun e => e.addr == tempoAddr
  let see (s : Sys Val Cfg) := s.threads.map fun th => onBeats th.prog th.seen
  let a := (session ths []).runFor 8000 4000
  let b := (session ths ins).runFor 8000 4000
  return (see a == see b, s!"{ins.length} tempo changes")

/-- Sleeps that take `t` in all, split up anyhow, each at any BPM. -/
def split (t : Rat) : R (List Instr) := do
  let n := (← rnd 6) + 1
  let mut out := []
  let mut left := t
  for i in [0:n] do
    let r ← rnd 9
    let part := if i + 1 == n then left else left * ((r : Rat) + 1) / 13
    left := left - part
    let p ← choose uneven
    let b := part / p.q
    if h : 0 ≤ b then out := out ++ [.useBpm p, .sleep ⟨b, h⟩]
  return out

/-- Threads that go through different BPMs and sleep as long as each other. One
waits for another's cue partway. `h` is how numbers are held. -/
def tMeet (h : Rat → Rat) : R (Bool × String) := do
  let k := ((← rnd 900) : Rat) / 7
  let n := ((← rnd 900) : Rat) / 11
  let ths := [thread 0 ((← split k) ++ (← split n)),
    thread 1 (.sync ["/a"] :: .useBpm 1 :: (← split n)),
    thread 2 ((← split k) ++ [.set "/a" 1] ++ (← split n))]
  let ref := ({ session ths [] with lang := eval h } : Sys Val Cfg).runFor 8000 4000
  return ((ref.threads.map (·.time)).eraseDups.length == 1, s!"{repr (ref.threads.map (·.time))}")

/-- Round up to a whole tick. -/
def whole (x : Rat) : Rat := (x.ceil : Rat)

end Tempo
