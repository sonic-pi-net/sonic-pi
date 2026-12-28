-- SPDX-License-Identifier: AGPL-3.0-or-later
import Checks.TempoJoin
import TimeState.Bar

open Store Before

namespace Tempo

/-- A DAW that changes tempo, jumps, or both: what it says and when, and the
entries that makes. `jumps` lets the playhead move, and `slips` puts each new
tempo's place a little out, as a block of audio does. -/
def tDaw (jumps slips : Bool) : R (List (Time × Line × List Line) × Store Val) := do
  let mut ins := []
  let mut told : List (Time × Line × List Line) := []
  let mut ls : List Line := []
  let mut sh : Option Rat := none
  let mut d : Line := ⟨0, ((← rnd 160) : Rat) / 8, 20⟩
  let mut t : Time := 0
  for i in [0:(← rnd 7) + 1] do
    if i > 0 then
      t := t + 7 + (← rnd 90) + ((← rnd 7) : Rat) / 7
      let kind ← rnd 3
      let per ← if kind == 0 then pure d.per else choose uneven
      let to ← if jumps && kind != 1 then pure (((← rnd 400) : Rat) / 8) else pure (d.beatOf t)
      let out ← if slips then pure ((((← rnd 100) : Rat) - 50) / 2000) else pure 0
      d := ⟨t, to + out, per⟩
    let (ls', sh') := heed 20 ls sh t d (1 / 5) (by decide +kernel)
    told := (t, d, ls') :: told
    if ls' != ls then ins := ins ++ [input t (2 * i) tempoAddr (.tempo ls')]
    if some sh' != sh then ins := ins ++ [input t (2 * i + 1) barAddr (.bar sh' true)]
    ls := ls'
    sh := some sh'
  return (told, ins)

def tBars : List Per := [4, 4, 3, 1, 8, ⟨5 / 2, by decide +kernel⟩]

def tLinkInstr : R Instr := do
  match ← rnd 7 with
  | 0 | 1 => return .link (← choose tBars) (← choose [0, 0, 1, 1 / 2])
  | 2 => return .setLinkBpm (← choose uneven)
  | 3 => return .linkSync (← choose tBars) (← choose [0, 0, 1, 1 / 2]) true
  | _ => match ← tInstr with
    | .setTempo p => return .setLinkBpm p
    | i => return i

/-- What a DAW may say of starting, on beat `b` of ours, or stopping. -/
def tPlay (t : Time) (n : Nat) (b : Rat) : R (Entry Val) := do
  return if (← rnd 5) < 3 then input t n "/link/start" (.play (some b)) else input t n "/link/stop" (.play none)

def tLinkProg : R (List Instr) := do
  let mut b := []
  for _ in [0:(← rnd 9) + 4] do b := b ++ [← tLinkInstr]
  return b

/-- Each `link` that had to wait: when its bar line is heard, its beat, and its bars. -/
def landings (c : Cfg) : Seen Val → List (Time × Rat × Rat × Rat)
  | [] => []
  | o :: seen =>
    let c' := c.step exact o
    (match c.todo, o with
      | .land q ph _ _ :: _, none | .landPlaying q ph _ _ :: _, none => if c.st.now < c'.st.now then [(c'.st.now, c.st.lead, q.q, ph)] else []
      | _, _ => []) ++ landings c' seen

/-- As it was: a `link` that is waiting doesn't hear of a jump. -/
def deaf : List Nat → Cfg → Seen Val → Act Val Cfg := fun p c seen =>
  match eval exact p c seen with
  | .syncTill as t => .syncTill { as with addr := fun a => as.addr a && a != barAddr } t
  | a => a

/-- Every bar line a `link` lands on is one of the DAW's own, by where the DAW
last said it was. Left out: those heard while we are still catching up with a
change of its tempo. -/
def tLands (lang : List Nat → Cfg → Seen Val → Act Val Cfg) : R (Bool × String) := do
  let mut ths := []
  for i in [0:(← rnd 3) + 1] do ths := ths ++ [thread i (← tLinkProg)]
  let (told, ins) ← tDaw true ((← rnd 2) == 0)
  let b := ({ session ths ins with lang := lang } : Sys Val Cfg).runFor 4000 4000
  let all := b.threads.flatMap fun th => landings th.prog th.seen
  let ok := all.all fun (now, lead, q, ph) => match told.find? fun (t, _) => decide (t < now) with
    | none => true
    | some (_, d, ls) =>
      if !ls.isEmpty && decide (now + lead < (newest 20 ls).at_) then true else
      let bars := (d.beatOf (now + lead) - ph) / q
      decide (Within (bars - (bars + 1 / 2).floor) (2 * near / q))
  return (ok, s!"{all.length} landings")

/-- How many of those are looked at. -/
def tLandings : R Nat := do
  let mut ths := []
  for i in [0:(← rnd 3) + 1] do ths := ths ++ [thread i (← tLinkProg)]
  let (told, ins) ← tDaw true ((← rnd 2) == 0)
  let b := (session ths ins).runFor 4000 4000
  return (b.threads.flatMap fun th => landings th.prog th.seen).countP fun (now, lead, _) =>
    match told.find? fun (t, _) => decide (t < now) with
    | none => false
    | some (_, _, ls) => ls.isEmpty || decide ((newest 20 ls).at_ ≤ now + lead)

/-- Our beat and the shift are the DAW's own beat, whatever it did. -/
def tDaws (always : Bool) : R (Bool × String) := do
  let (told, ins) ← tDaw true true
  let some (t, d, _) := told.head? | return (true, "")
  let last (a : Addr) := Store.get ins [a] ⟨100000, 0, ⟨0, [], 0⟩⟩
  let shift := if always then shiftOf (last barAddr) else 0
  let all := [300, 1000, 5000].all fun (τ : Rat) =>
    decide (Within (d.beatOf (t + τ) - (beatAt 20 (linesOf (last tempoAddr)) (t + τ) + shift)) near)
  return (all, "")

/-- A DAW's tempo moves and its playhead doesn't: with `link` in them too,
threads do the same things on the same beats as at a steady tempo. Theorem 16
leaves `link` out. -/
def tSame : R (Bool × String) := do
  let mut ths := []
  for i in [0:(← rnd 3) + 1] do
    ths := ths ++ [thread i ((← tLinkProg).filter fun | .useBpm _ | .useRealTime | .inThread _ => false | _ => true)]
  let (_, ins) ← tDaw false false
  let start := ins.filter fun e => e.addr == barAddr
  let did (s : Sys Val Cfg) := s.threads.map fun th => (th.prog.did th.seen).map (·.2)
  let b := (session ths ins).runFor 9000 4000
  let steady := (session ths start).runFor 9000 4000
  return (did b == did steady, s!"{ins.length}")

end Tempo

#eval report ((check "bars: every link lands on one of the DAW's own bar lines" 2000 41 (Tempo.tLands (Tempo.eval Tempo.exact))))
#eval report ((check "RULE BROKEN: a waiting link doesn't hear of a jump (expect failures)" 2000 41 (Tempo.tLands Tempo.deaf)))
#eval report ((check "bars: our beat and the shift are the DAW's beat" 2000 43 (Tempo.tDaws true)))
#eval report ((check "RULE BROKEN: with no shift (expect failures)" 2000 43 (Tempo.tDaws false)))
#eval report ((check "bars: link does the same under a DAW's moving tempo as at a steady one" 1000 45 Tempo.tSame))
#eval do
  let mut s := 41
  let mut n := 0
  for _ in [0:2000] do
    let (k, s') := Tempo.tLandings.run s
    s := s'
    n := n + k
  IO.println s!"{n} landings looked at"
