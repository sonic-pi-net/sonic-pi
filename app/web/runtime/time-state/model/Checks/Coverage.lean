-- SPDX-License-Identifier: AGPL-3.0-or-later
import Checks.Common

open Store Lang Before

/-! ## Do the checks look at the hard cases? -/

def liveRunNoTrim (s : S) : List (Op Val) → S
  | [] => s
  | .deliver es :: ops => liveRunNoTrim { s with store := s.store ++ es } ops
  | .run upTo :: ops => liveRunNoTrim (s.runFor upTo F) ops
  | .trim _ :: ops => liveRunNoTrim s ops

def isBody : Option (Entry Val) → Bool
  | some ⟨_, _, .body _⟩ => true
  | _ => false

def coverage : R (List Bool) := do
  let (s, ins) ← rSys
  let ops ← rOps ins s.window
  let live := liveRun s (ops ++ [.run T])
  let full := liveRunNoTrim s (ops ++ [.run T])
  let sawInput := live.threads.any fun th => th.seen.any fun o => (numOf o).any (· ≥ 1000)
  let sawThread := live.threads.any fun th => th.seen.any fun o => (numOf o).any (· < 1000)
  let woke := full.reads.any fun r => match r with | .sync .. => true | _ => false
  let failed := live.threads.any fun th => decide (th.status = .failed)
  let stillWaiting := live.threads.any fun th => th.path != [0] && match th.status with | .waiting .. => true | _ => false
  let trimmed := live.store.length < full.store.length
  let chunks := (ops.filter fun o => match o with | .deliver _ => true | _ => false).length ≥ 2
  let started := live.threads.any (·.path.length ≥ 2)
  let grandchild := live.threads.any (·.path.length ≥ 3)
  let called := live.threads.any fun th => (th.path.length ≥ 2 || th.path != [0]) && th.seen.any isBody
  let ran := live.threads.any fun th => th.path.length == 2 && th.path.headD 1 == 0
  let loops := live.threads.any fun th => th.prog.any fun i => match i with | .loopCue _ => true | _ => false
  return [sawInput, sawThread, woke, failed, stillWaiting, trimmed, chunks, started, grandchild, called, ran, loops]

/-- Break the rules on purpose: trim at the scheduler's time instead of a
window behind it, and deliver every input after the scheduler ran past it.
The live check should now fail. -/
def mutantTrim : R (Bool × String) := do
  let (s, ins) ← rSys
  let ops ← rOps ins s.window
  let ops := ops.map fun o => match o with | .trim h => Op.trim (h + s.window) | o => o
  return (seenKeys (liveRun s (ops ++ [.run T])) == seenKeys (({ s with store := ins } : S).runFor T F), "")

def mutantLate : R (Bool × String) := do
  let (s, ins) ← rSys
  let live := liveRun s [.run 6, .deliver ins, .run T]
  return (seenKeys live == seenKeys (({ s with store := ins } : S).runFor T F), "")

#eval do
  let mut s := 10
  let mut counts := List.replicate 12 0
  for _ in [0:3000] do
    let (c, s') := coverage.run s
    s := s'
    counts := (counts.zip c).map fun (n, (b : Bool)) => if b = true then n + 1 else n
  let names := ["a thread saw an input", "a thread saw another thread's write", "a sync woke",
                "a read past the window failed", "a thread was left waiting", "a trim dropped entries",
                "inputs came in 2+ chunks", "a thread started a thread", "a started thread started one",
                "a call found a definition", "a Run started its program", "a live_loop thread went round"]
  for (n, c) in names.zip counts do IO.println s!"{c} of 3000 sessions: {n}"
  report ((check "MUTANT trim at the scheduler's time (expect failures)" 3000 12 mutantTrim))
  report ((check "MUTANT inputs delivered late (expect failures)" 3000 13 mutantLate))
