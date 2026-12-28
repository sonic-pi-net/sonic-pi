-- SPDX-License-Identifier: AGPL-3.0-or-later
import Checks.TempoSessions
import Checks.Bars
import TimeState.Ahead

open Store
open Before (liveRun)

namespace Ahead
open Tempo (Val Per Len uneven tInputs beatAt linesOf warpAddr heardAt exact ahead)

instance : Inhabited Instr := ⟨.useLink⟩

def leads : List Len := [0, 5, 10, 20, 35, 60, 200]

def aInstr (tempo : Bool) : R Instr := do
  match ← rnd 23 with
  | 0 | 1 | 2 => return .play 60
  | 3 | 4 | 5 => return .sleep (← choose [1, 2, 3, 1 / 3, 1 / 2, 12332 / 10000])
  | 6 | 7 | 8 => return .sleep (← choose [-1, -2, -1 / 3, -1 / 10, 0])
  | 9 => return .useBpm (← choose uneven)
  | 10 | 11 => return .useLink
  | 12 => return .useLead (some (← choose leads))
  | 13 => return .useLead none
  | 14 => return .setLead (← choose leads)
  | 15 => return .set (← choose ["/a", "/b", "/live_loop/a"]) (← rnd 100)
  | 16 => if (← rnd 2) == 0 then return .sync ["/a", "/b"] else return .syncBpm ["/a", "/b"]
  | 17 | 18 | 19 => return .get [← choose ["/a", "/b"]]
  | 20 => return .meet (← choose [0, 0, 1, 2]) (← choose Tempo.tBars) (← choose [0, 0, 1, 1 / 2])
  | 21 => return .meetSync (← choose [0, 0, 1, 2]) (← choose Tempo.tBars) (← choose [0, 0, 1, 1 / 2]) true
  | _ => if tempo then return .setTempo (← choose uneven) else return .get [← choose ["/a", "/b"]]

def aBody (tempo : Bool) (n : Nat) : Nat → R (List Instr)
  | 0 => return [.play 60]
  | deep + 1 => do
    let mut b := []
    for _ in [0:(← rnd n) + 3] do
      let r ← rnd 11
      if r == 0 then
        let by_ ← choose [-2, -1 / 2, -1 / 10, 0, 1 / 3, 1, 3]
        b := b ++ [Instr.timeWarp by_ (← aBody tempo 4 deep)]
      else if r == 10 then b := b ++ [Instr.density (← choose [2, 3, ⟨1 / 2, by decide +kernel⟩, ⟨7 / 5, by decide +kernel⟩]) (← aBody tempo 4 deep)]
      else if r == 1 && deep != 0 then b := b ++ [Instr.inThread (← aBody tempo 4 deep)]
      else b := b ++ [← aInstr tempo]
    return b

def aProg (tempo : Bool) : R (List Instr) := do
  aBody tempo 12 3

def thread (i : Nat) (is : List Instr) : Thread Val Cfg :=
  { path := [i], prio := 0, prog := ⟨{ now := 0 }, is⟩, seen := [], time := 0, round := 0, n := 0, kids := 0, status := .running }
def session (ths : List (Thread Val Cfg)) (ins : Store Val) : Sys Val Cfg :=
  { lang := eval exact, store := ins, threads := ths, window := 1000, reads := [] }

/-- A DAW that starts, stops, and jumps by anything at any moment. -/
def aDaw : R (Store Val) := do
  let mut ins := []
  let mut t : Time := 0
  for i in [0:(← rnd 5)] do
    t := t + (← rnd 90) + ((← rnd 11) : Rat) / 11
    ins := ins ++ [Tempo.input t (100 + i) Tempo.barAddr (.bar (((← rnd 900) : Rat) / (← choose [1, 8, 7, 1000]) - 40) ((← rnd 4) == 0))]
  t := 0
  for i in [0:(← rnd 6)] do
    t := t + (← rnd 90) + ((← rnd 11) : Rat) / 11
    ins := ins ++ [← Tempo.tPlay t (200 + i) (((← rnd 900) : Rat) / (← choose [8, 7, 1000]))]
  return ins

/-- What comes from MIDI clock `n`: its tempo, where its bar line is, and when it
starts and stops. All of it at times of its own. -/
def aMidi (n : Nat) : R (Store Val) := do
  let moved := (← tInputs).filterMap fun e => if e.addr = Tempo.tempoAddr then some { e with addr := tempoOf n } else none
  let rest := (← aDaw).map fun e => { e with addr := if e.addr = Tempo.barAddr then barOf n else if e.addr = "/link/start" then s!"/clock/{n}/start" else s!"/clock/{n}/stop" }
  return (moved ++ rest).map fun e => { e with key := { e.key with step := { e.key.step with n := e.key.step.n + 1000 * n } } }

/-- `tempo`: the code can change it, and not only what is outside. -/
def aSys (tempo : Bool) : R (Sys Val Cfg × Store Val) := do
  let mut ths := []
  for i in [0:(← rnd 3) + 2] do ths := ths ++ [thread i (← aProg tempo)]
  let rejoins := (← rnd 2) == 0
  ths := ths.map fun th => { th with prog := { th.prog with st := { th.prog.st with rejoins } } }
  -- in half of them most threads are on a MIDI clock from the start, and sleep more
  if (← rnd 2) == 0 then
    let mut more := []
    for th in ths do
      let mut b := [Instr.meet (← choose [0, 1, 1, 2]) (← choose Tempo.tBars) (← choose [0, 0, 1])]
      for _ in [0:4] do b := b ++ [.play 60, .sleep (← choose [1, 1, 1 / 2, 3])]
      more := more ++ [{ th with prog := { th.prog with todo := b ++ th.prog.todo } }]
    ths := more
  let ins ← tInputs
  let daw ← if (← rnd 2) == 0 then pure [] else aDaw
  let mut midi := []
  for n in [1, 2] do midi := midi ++ (← aMidi n)
  return (session ths [], (ins ++ daw ++ midi).mergeSort fun a b => decide (a.key ≤ b.key))

/-- Each beat a thread on Link got to: which, how far ahead its sounds then go
out, how far behind it is, and when they are heard. The session's lead is the one
there is as it wakes, from `S`, and not what it read before. -/
def reached (S : Store Val) (step : Cfg → Option (Entry Val) → Cfg) (c : Cfg) : Seen Val → List (Rat × Rat × Rat × Time × Clock)
  | [] => []
  | o :: seen =>
    let c' := step c o
    (match c.todo, o with
      | .aim b g l :: _, none =>
        let l := if c.st.now < c'.st.now then Store.get S [leadAddr] ⟨c'.st.now, 0, ⟨-100, [], 0⟩⟩ else l
        [(b, c.st.leads l, c'.st.behind, c'.st.now + c.st.leads l - c'.st.behind, c'.st.on)]
      | .land _ _ _ b _ l :: _, none =>
        let l := if c.st.now < c'.st.now then Store.get S [leadAddr] ⟨c'.st.now, 0, ⟨-100, [], 0⟩⟩ else l
        [(b, c.st.leads l, c'.st.behind, c'.st.now + c.st.leads l - c'.st.behind, c'.st.on)]
      | _, _ => []) ++ reached S step c' seen

/-- The language, and versions of it with a rule missing. -/
inductive Rule where
  | whole
  /-- A thread asleep on Link doesn't hear the session's schedule-ahead change. -/
  | deaf
  /-- When it is late, what it plays goes out a whole lead from now. -/
  | anew
  /-- A new tempo is from the lead the session began with, whatever has been sent. -/
  | early
deriving DecidableEq

def Rule.step (r : Rule) (c : Cfg) (o : Option (Entry Val)) : Cfg :=
  let c' := Cfg.step exact c o
  match c.todo with
  | .aim .. :: _ | .land .. :: _ => if r = .anew && c.st.behind == 0 then { c' with st := { c'.st with behind := 0 } } else c'
  | .newTempo per :: rest => if r = .early then ⟨c.st, .tempoFrom per (c.st.now + ahead) :: rest⟩ else c'
  | _ => c'
def Rule.lang (r : Rule) : List Nat → Cfg → Seen Val → Act Val Cfg := fun _ c seen =>
  match (seen.foldl r.step c).act exact with
  | .syncTill as t => .syncTill (if r = .deaf then { as with addr := fun a => as.addr a && a != leadAddr } else as) t
  | a => a

def run (r : Rule) : R (List (Rat × Rat × Rat × Time × Clock) × Store Val) := do
  let (s, ins) ← aSys false
  let b := ({ s with store := ins, lang := r.lang } : Sys Val Cfg).runFor 4000 4000
  return (b.threads.flatMap fun th => reached b.store r.step th.prog th.seen, b.store)

/-- Every beat a thread on Link gets to is heard when it is by the last tempo of
all, unless its sounds are further ahead than the session's began. -/
def aOnBeat (r : Rule) : R (Bool × String) := do
  let (all, S) ← run r
  let G n := Store.get S [tempoOf n] ⟨100000, 0, ⟨0, [], 0⟩⟩
  let bad := all.filter fun (b, l, behind, t, n) => decide (l - behind ≤ ahead) && t != heardAt exact 20 b (G n)
  return (bad.isEmpty, s!"{bad.length} of {all.length}")

/-- The same as code changes both the tempo and the session's schedule-ahead, with
no tempo from outside: of every sound no further ahead than the session's are, or
began. And how many of those are further ahead than it began. -/
def aInOrder (r : Rule) : R (Bool × Nat) := do
  let (s, ins) ← aSys true
  let ins := ins.filter fun e => e.addr != Tempo.tempoAddr && e.addr != Tempo.barAddr
  let b := ({ s with store := ins, lang := r.lang } : Sys Val Cfg).runFor 4000 4000
  let last := Store.get b.store [Tempo.tempoAddr] ⟨100000, 0, ⟨0, [], 0⟩⟩
  let all := (b.threads.flatMap fun th => reached b.store r.step th.prog th.seen).filter fun (_, l, behind, t, n) =>
    n == 0 && (decide (l - behind ≤ ahead) ||
      -- the session's lead as it wakes
      decide (l ≤ leadOf (Store.get b.store [leadAddr] ⟨t - l + behind, 0, ⟨-100, [], 0⟩⟩)))
  return (all.all fun (b, _, _, t, _) => decide (t = heardAt exact 20 b last), all.countP fun (_, l, behind, _, _) => decide (ahead < l - behind))

def inOrderCount (n : Nat) : R Nat := do
  let mut k := 0
  for _ in [0:n] do k := k + (← aInOrder .whole).2
  return k

/-- Every note a thread plays on Link, not in a `time_warp` and not in real time, is
heard when the beat it is at is, by the last tempo of all, if no further ahead than
the session's schedule-ahead began. And how many have a new lead since they got to
the beat. `out`: with a whole lead from now, as it was. -/
def onItsBeat (S : Store Val) (out : Bool) (c : Cfg) : Seen Val → List (Bool × Bool)
  | [] => []
  | o :: seen =>
    let at_ l := if out then c.st.out l else c.st.plays l
    (match c.todo with
      | .sound _ l :: _ =>
        if c.st.own.isNone && c.st.warp.isNone && c.st.leads l != 0 && decide (c.st.got - c.st.behind ≤ ahead)
        then [(decide (at_ l = heardAt exact 20 c.st.beat (Store.get S [tempoOf c.st.on] ⟨100000, 0, ⟨0, [], 0⟩⟩)), c.st.got != c.st.leads l)] else []
      | _ => []) ++ onItsBeat S out (c.step exact o) seen

def aNote (out : Bool) : R (Bool × Nat) := do
  let (s, ins) ← aSys false
  let b := ({ s with store := ins } : Sys Val Cfg).runFor 4000 4000
  let all := b.threads.flatMap fun th => onItsBeat b.store out th.prog th.seen
  return (all.all (·.1), all.countP (·.2))

def noteCount (n : Nat) : R Nat := do
  let mut k := 0
  for _ in [0:n] do k := k + (← aNote false).2
  return k

/-- A sound in a `time_warp` on Link is heard when the beat it is at is, by the last
tempo of all, if it was on the beat outside and nothing in the warp is further
ahead than the session's schedule-ahead. -/
def warped (S : Store Val) (c : Cfg) (outside : Option Rat) : Seen Val → List (Bool × Nat)
  | [] => []
  | o :: seen =>
    let c' := c.step exact o
    let last := Store.get S [tempoOf c.st.on] ⟨100000, 0, ⟨0, [], 0⟩⟩
    -- the beat it was at on Link as the warp began
    let outside := match c.todo with
      | .timeWarp .. :: _ => if c.st.warp.isSome then outside else if c.st.own.isNone then some c.st.beat else none
      | .useBpm _ :: _ | .follow _ :: _ | .meet .. :: _ => none
      | _ => outside
    (match c.todo, outside with
      | .sound _ l :: _, some b =>
        if c.st.warp.isSome && decide (c.st.plays l ≤ c.st.now + ahead) && decide ({ c.st with warp := none }.plays l = heardAt exact 20 b last)
        then [(decide (c.st.plays l = heardAt exact 20 c.st.beat last), if c.st.beat = b then 0 else 1)] else []
      | _, _ => []) ++ warped S c' outside seen

/-- With `rejoins`, what a thread does about a MIDI clock that starts again. When a
sleep ends, the clock has not started since the thread last lined up. When it has
lined up, it is on a bar line, by where that is as it wakes. The second number
counts those that were asleep on the clock as it started. -/
def rejoined (deaf : Bool) (S : Store Val) (c : Cfg) (hears : Bool) : Seen Val → List (Bool × Nat)
  | [] => []
  | o :: seen =>
    let c' := c.step exact o
    let at_ (as : List Addr) := Store.get S as ⟨c'.st.now, 0, ⟨-100, [100], 0⟩⟩
    let hears' := match c.todo with
      | .heed .. :: _ | .woken :: _ => c.st.restarted o
      | .land .. :: _ => hears && o.isSome
      | _ => hears
    (match c.todo, o with
      | .aim .. :: _, none => if deaf && c.st.on != 0 && c.st.warp.isNone then [(!c'.st.restarted (at_ [startOf c.st.on]), 0)] else []
      -- it looked as it woke, so no more is needed
      | .woken :: _, _ => [(c.st.restarted (at_ [startOf c.st.on]) == c.st.restarted o, 0)]
      | .land q ph _ b _ _ :: _, none => [(decide (((b + Tempo.shiftOf (at_ [barOf c.st.on]) - ph) / q.q).den = 1), if hears then 1 else 0)]
      | _, _ => []) ++ rejoined deaf S c' hears' seen

def aRejoined (deaf : Bool) : R (Bool × Nat) := do
  let (s, ins) ← aSys false
  let b := ({ s with store := ins } : Sys Val Cfg).runFor 4000 4000
  let all := b.threads.flatMap fun th => rejoined deaf b.store th.prog false th.seen
  return (all.all (·.1), (all.map (·.2)).sum)

def rejoinedCount (n : Nat) : R Nat := do
  let mut k := 0
  for _ in [0:n] do k := k + (← aRejoined false).2
  return k

def aWarped : R (Bool × String) := do
  let (s, ins) ← aSys false
  let b := ({ s with store := ins } : Sys Val Cfg).runFor 4000 4000
  let all := b.threads.flatMap fun th => warped b.store th.prog none th.seen
  return (all.all (·.1), s!"{(all.map (·.2)).sum}")

def warpedCount (n : Nat) : R Nat := do
  let mut k := 0
  for _ in [0:n] do
    let (_, m) ← aWarped
    k := k + m.toNat!
  return k

/-- How many beats that looks at, and how many of them had something to make up. -/
def counts (n : Nat) : R (Nat × Nat) := do
  let mut a := 0
  let mut b := 0
  for _ in [0:n] do
    let near := (← run .whole).1.filter fun (_, l, behind, _, _) => decide (l - behind ≤ ahead)
    a := a + near.length
    b := b + near.countP fun (_, _, behind, _, _) => decide (0 < behind)
  return (a, b)

/-- Live is the reference, and every thread is right about the time. -/
def aLive : R (Bool × String) := do
  let (s, ins) ← aSys true
  let live := liveRun s (← Tempo.tOps ins 0)
  let ref := ({ s with store := ins } : Sys Val Cfg).runFor 4000 4000
  let seen (s : Sys Val Cfg) := s.threads.map fun th => (th.path, th.seen.map (·.map (·.key)), th.time, th.prog.sounds exact th.seen)
  return (seen live == seen ref && ref.threads.all fun th => decide ((th.prog.walk exact th.seen).st.now = th.time), "")

end Ahead

#eval report ((check "ahead: live = reference, and every thread right about the time" 1000 41 Ahead.aLive))
#eval report ((check "ahead: every beat is heard on the beat, any sleep and any schedule-ahead" 1000 42 (Ahead.aOnBeat .whole)))
#eval IO.println s!"    beats looked at, and those with something to make up: {((Ahead.counts 1000).run 42).1}"
#eval report ((check "ahead: and as code changes the tempo and the schedule-ahead" 1000 46 (do return ((← Ahead.aInOrder .whole).1, ""))))
#eval IO.println s!"    beats looked at that were further ahead than the session began: {((Ahead.inOrderCount 1000).run 46).1}"
#eval report ((check "RULE BROKEN: a new tempo doesn't wait for what was sent (expect failures)" 1000 46 (do return ((← Ahead.aInOrder .early).1, ""))))
#eval report ((check "ahead: every note on Link is on the beat it is at" 1000 47 (do return ((← Ahead.aNote false).1, ""))))
#eval IO.println s!"    of them, those with a new schedule-ahead since they got there: {((Ahead.noteCount 1000).run 47).1}"
#eval report ((check "RULE BROKEN: a new schedule-ahead moves the note (expect failures)" 1000 47 (do return ((← Ahead.aNote true).1, ""))))
#eval report ((check "ahead: and in a time_warp" 1000 44 Ahead.aWarped))
#eval IO.println s!"    sounds looked at that a warp had moved: {((Ahead.warpedCount 1000).run 44).1}"
#eval report ((check "ahead: a MIDI clock starts again, and they go on from its bar line" 1000 45 (do return ((← Ahead.aRejoined false).1, ""))))
#eval IO.println s!"    threads asleep on a clock as it started: {((Ahead.rejoinedCount 1000).run 45).1}"
#eval report ((check "RULE BROKEN: some don't, and stay on the beat (expect failures)" 1000 45 (do return ((← Ahead.aRejoined true).1, ""))))
#eval report ((check "RULE BROKEN: asleep, it doesn't hear of a new schedule-ahead (expect failures)" 1000 42 (Ahead.aOnBeat .deaf)))
#eval report ((check "RULE BROKEN: late, it plays a whole schedule-ahead from now (expect failures)" 1000 42 (Ahead.aOnBeat .anew)))

/-- Threads stopped by a `set` in the past, `get`s that read back in time and found
something older than they would have now, and `set`s by a thread that had slept
back and made it up, or whose sounds alone were behind. -/
def Ahead.sets (n : Nat) : R (Nat × Nat × Nat × Nat) := do
  let mut early := 0
  let mut old := 0
  let mut level := 0
  let mut lead := 0
  for _ in [0:n] do
    let (s, ins) ← Ahead.aSys true
    let b := ({ s with store := ins } : Sys Tempo.Val Ahead.Cfg).runFor 4000 4000
    for th in b.threads do
      if (match (th.prog.walk Tempo.exact th.seen).todo with | .set .. :: _ => true | _ => false) && th.status matches .stopped then early := early + 1
      let mut c := th.prog
      let mut slept := false
      for o in th.seen do
        match c.todo with
        | .set .. :: _ =>
          if slept && c.st.back == 0 then level := level + 1
          if c.st.behind != 0 && c.st.back == 0 then lead := lead + 1
        | .get as :: _ =>
          let now := b.store.filter fun e => e.addr ∈ as && decide (e.key.time < c.st.now)
          if c.st.back != 0 && now.any fun e => (o.map fun o => decide (o.key < e.key)).getD true then old := old + 1
        | _ => pure ()
        c := c.step Tempo.exact o
        if c.st.back != 0 then slept := true
  return (early, old, level, lead)

#eval IO.println s!"ahead: sets that were errors, gets that found something older, sets after making it up, and with only the sounds behind: {((Ahead.sets 1000).run 43).1}"
