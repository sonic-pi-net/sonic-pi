-- SPDX-License-Identifier: AGPL-3.0-or-later
import Checks.TempoSessions
import TimeState.Curve

open Store Before

namespace Tempo

/-- Threads on Link, with outside notes and slider moves, and a tempo changed
by a DAW or by the threads. `spoil` leaves the times alone. -/
def tSteady (spoil : Bool) : R (Bool × String) := do
  let mut ths := []
  for i in [0:(← rnd 3) + 2] do
    let b ← tProg
    ths := ths ++ [thread i (b.filter fun
      | .useBpm _ | .useRealTime => false
      | .inThread body => body.all fun | .useBpm _ | .useRealTime => false | _ => true
      | _ => true)]
  -- a DAW's changes can't know about the code's, so one or the other
  let code := (← rnd 2) == 0
  let strip (is : List Instr) := is.filter fun | .setTempo _ => false | _ => true
  if !code then
    ths := ths.map fun th => { th with prog := { th.prog with todo := (strip th.prog.todo).map fun
      | .inThread body => .inThread (strip body) | i => i } }
  let ins := (← tInputs).filter fun e => !code || e.addr != tempoAddr
  let b := (session ths ins).runFor 4000 6000
  let L := linesOf (lastTempo b.store)
  let q ← choose uneven
  let a := (steady 20 q L (session ths ins)).runFor (level 20 q L 4000) 6000
  let did (s : Sys Val Cfg) := s.threads.map fun th => (th.path, th.prog.did th.seen)
  let moved := (did b).map fun (p, l) => (p, l.map fun (t, d) => ((if spoil then t else level 20 q L t), d))
  return (moved == did a, s!"{L.length} tempo changes, code {code}")

end Tempo

#eval report ((check "tempo: each thread does the same on the same beats, however the tempo moves" 1000 26 (Tempo.tSteady false)))
#eval report ((check "(times left alone, expect failures)" 200 26 (Tempo.tSteady true)))
