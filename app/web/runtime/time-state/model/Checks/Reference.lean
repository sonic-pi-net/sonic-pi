-- SPDX-License-Identifier: AGPL-3.0-or-later
import Checks.Common

open Store Lang Before

def schedChecks : R (Bool × String) := do
  let (s, ins) ← rSys
  return refChecks T { s with store := ins } none F

def liveChecks : R (Bool × String) := do
  let (s, ins) ← rSys
  let ops ← rOps ins s.window
  let live := liveRun s (ops ++ [.run T])
  let ref := ({ s with store := ins } : S).runFor T F
  let ops₂ ← rOps ins s.window
  let live₂ := liveRun s (ops₂ ++ [.run T])
  return (finished ref && finished live && finished live₂ && seenKeys live == seenKeys ref && seenKeys live₂ == seenKeys ref,
          s!"{ops.length} ops; {ins.length} inputs")

/-- The old same-moment rule fails `live_eq_live`: the same session with
the threads queued in another order. Expect failures here. -/
def queueSeq : R (Bool × String) := do
  let (s, ins) ← rSys
  let a := runBySeq T F ({ s with store := ins } : S)
  let b := runBySeq T F ({ s with store := ins, threads := s.threads.reverse } : S)
  let obs (x : S) := (seenKeys x).mergeSort (fun p q => decide (p.1.headD 0 ≤ q.1.headD 0))
  return (obs a == obs b, "")

#eval do
  for t in [check "reference run: keys up, seen before key, unique keys and paths" 3000 9 schedChecks,
            check "live = reference, two random sessions" 3000 10 liveChecks,
            check "RULE BROKEN: the order they were queued: same result when threads are queued differently (expect failures)" 3000 11 queueSeq] do
    report (t)
