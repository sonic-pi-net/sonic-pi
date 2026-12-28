-- SPDX-License-Identifier: AGPL-3.0-or-later
import Checks.TempoSessions
import TimeState.Daw

open Store Before

namespace Tempo

inductive Way where
  | joined | followed | straight
deriving DecidableEq

/-- A DAW's changes: `joined` on, `followed` on to the DAW's own line, or put on
it straight away, as the plugin did up to 6.2. `keep` says which changes to make, by
the length of a beat before and after. Also the DAW's own lines, and when we are
last put on one. -/
def tChanges (way : Way) (keep : Rat → Rat → Bool) : R (Store Val × List Line × Time) := do
  let mut ins := []
  let mut ls : List Line := []
  let mut daw : List Line := []
  let mut old : Rat := 20
  let mut t : Time := 0
  let mut met : Time := 0
  for i in [0:(← rnd 6) + 1] do
    t := t + 7 + (← rnd 90) + ((← rnd 7) : Rat) / 7
    let per ← choose uneven
    if keep old per.q then
      let d : Line := ⟨t, beatAt 20 daw t, per⟩
      daw := d :: daw
      old := per.q
      let n := beatAt 20 ls (t + ahead)
      let m := max (t + ahead) (d.timeOf n) + 1 / 5
      ls := match way with
        | .joined => change 20 ls t per
        | .straight => ⟨t + ahead, d.beatOf (t + ahead), per⟩ :: ls
        | .followed => if h : CanMeet 20 ls t d m then follow 20 ls t d m h else ls
      met := m
      ins := ins ++ [input t i tempoAddr (.tempo ls)]
  return (ins, daw, met)

/-- What each thread did, leaving out when. Followed, the beat is the DAW's at the end as well. -/
def tJoin (way : Way) (keep : Rat → Rat → Bool := fun _ _ => true) : R (Bool × String) := do
  let mut ths := []
  for i in [0:(← rnd 3) + 2] do
    let b ← tProg
    ths := ths ++ [thread i (b.filter fun
      | .useBpm _ | .useRealTime | .setTempo _ | .inThread _ => false
      | _ => true)]
  let (ins, daw, met) ← tChanges way keep
  let did (s : Sys Val Cfg) := s.threads.map fun th => (th.prog.did th.seen).map (·.2)
  let b := (session ths ins).runFor 8000 4000
  let on := way != .followed || beatAt 20 (linesOf (lastTempo b.store)) (met + 50) == beatAt 20 daw (met + 50)
  return (on && did b == did ((session ths []).runFor 8000 4000), s!"{ins.length} tempo changes, on the DAW's beat {on}")

end Tempo

#eval report ((check "tempo: threads read the same under a DAW's changes, joined on" 1000 31 (Tempo.tJoin .joined)))
#eval report ((check "tempo: threads read the same, followed on to the DAW's beat" 1000 31 (Tempo.tJoin .followed)))
#eval report ((check "RULE BROKEN: put straight on the DAW's line (expect failures)" 1000 31 (Tempo.tJoin .straight)))
#eval report ((check "straight there, the DAW only ever speeding up (expect failures)" 1000 31 (Tempo.tJoin .straight fun old new => decide (new < old))))
#eval report ((check "straight there, the DAW only ever slowing down" 1000 31 (Tempo.tJoin .straight fun old new => decide (old < new))))
