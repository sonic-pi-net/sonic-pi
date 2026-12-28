-- SPDX-License-Identifier: AGPL-3.0-or-later
import Checks.Common

open Store Lang Before

/-! ## Threads that fail

A live session as above, but before each batch ends the machine may stop a
random thread. The reference is told of those failures from the start.
`off` is taken off the recorded count: 0 is right, and 1 records it wrongly. -/

def base : List Nat → List Instr → Seen Val → Act Val (List Instr) := fun _ => eval

def liveFail (off : Nat) : List Failure → S → List (Op Val) → R (List Failure × S)
  | fs, s, [] => return (fs, s)
  | fs, s, .deliver es :: ops => liveFail off fs { s with store := s.store ++ es } ops
  | fs, s, .trim h :: ops => liveFail off fs { s with store := s.store.trim h } ops
  | fs, s, .run u :: ops => do
    let mut fs := fs
    let mut s := s
    if (← rnd 2) == 0 then
      s := (s.failing base fs).runFor u (← rnd 40)
      -- not the runner: a dead runner ends the session
      let ths := s.threads.filter fun th => th.path != [0] && !stopsAt fs th.path th.seen.length
      if !ths.isEmpty then
        let i ← rnd ths.length
        if let some th := ths[i]? then
          match th.status with
          | .running => fs := ⟨th.path, th.seen.length - off⟩ :: fs
          | .waiting .. => fs := ⟨th.path, th.seen.length + 1 - off⟩ :: fs
          | _ => pure ()
    liveFail off fs ((s.failing base fs).runFor u F) ops

def failChecks (off : Nat) : R (Bool × String) := do
  let (s, ins) ← rSys
  let ops ← rOps ins s.window
  let (fs, live) ← liveFail off [] s (ops ++ [.run T])
  let ref := (({ s with store := ins } : S).failing base fs).runFor T F
  return (finished ref && finished live && seenKeys live == seenKeys ref, s!"{repr fs}")

def failCount : R Nat := do
  let (s, ins) ← rSys
  let ops ← rOps ins s.window
  return (← liveFail 0 [] s (ops ++ [.run T])).1.length

#eval do
  report ((check "live with failures = reference told of them" 3000 14 (failChecks 0)))
  report ((check "MUTANT failures recorded one action early (expect failures)" 3000 14 (failChecks 1)))
  let mut s := 14
  let mut some1 := 0
  let mut more := 0
  for _ in [0:3000] do
    let (n, s') := failCount.run s
    s := s'
    if n ≥ 1 then some1 := some1 + 1
    if n ≥ 2 then more := more + 1
  IO.println s!"{some1} of 3000 sessions: a thread failed; {more}: two or more did"
