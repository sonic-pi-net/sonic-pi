-- SPDX-License-Identifier: AGPL-3.0-or-later
import Checks.Common

/-! `defonce`: the call on the next line always finds it, no block runs again
unless the last one had an error, and what happens when the rules are broken. -/

open Store Lang Before

/-- What each call right after a `defonce` of the same name found. -/
partial def nextLines : Option (String × Val) → List Instr → Seen Val → List Bool
  | some _, todo, _ :: seen => nextLines none todo seen
  | none, i :: rest, o :: seen =>
    let more := nextLines (i.claims o) (i.next o rest) seen
    match i, o, rest, seen with
    | .defonce nm _ _, some _, .call nm' :: _, c :: _ | .onceSay nm, _, .call nm' :: _, c :: _ =>
      if nm = nm' then (match c with | some ⟨_, _, .body _⟩ => true | _ => false) :: more else more
    | _, _, _, _ => more
  | _, _, _ => []

/-- Every beginning after the first comes after an error. -/
def onceOnly (s : Store Val) (nm : String) : Bool :=
  let l := (s.filter (·.addr == onceAddr nm)).mergeSort fun a b => decide (a.key ≤ b.key)
  (l.zip (l.drop 1)).all fun (a, b) => match a.val, b.val with
    | .free, .running => true
    | _, .running => false
    -- an override can come after one that is done too
    | .free, .rerunning | .done, .rerunning => true
    | _, .rerunning => false
    | _, _ => true

def onceRun (lang : List Instr → Seen Val → Act Val (List Instr)) : R (S × S) := do
  let (s, ins) ← rSys
  -- two threads that come to the same one together
  let both := { s with threads := s.threads ++ [{ runner with path := [7], prog := ← rOnce 1 }, { runner with path := [8], prog := ← rOnce 1 }] }
  return (both, ({ both with lang := fun _ => lang, store := ins } : S).runFor T F)

def onceChecks (lang : List Instr → Seen Val → Act Val (List Instr)) : R (Bool × String) := do
  let (_, r) ← onceRun lang
  let calls := r.threads.flatMap fun th => nextLines none th.prog th.seen
  return (finished r && calls.all id && onceOnly r.store "f" && onceOnly r.store "g", s!"{calls.length} calls, {finished r}")

/-- Broken: the look is a plain `get`, which doesn't see what others do at this very moment. -/
def plainLook (p : List Instr) (seen : Seen Val) : Act Val (List Instr) :=
  match eval p seen with
  | .get a b => if a.settled then .get a b else .get { a with settled := true } b
  | a => a

/-- Calls on the next line, blocks begun, waits for another thread, names let go. -/
def onceCount (n : Nat) : R (Nat × Nat × Nat × Nat) := do
  let mut c := (0, 0, 0, 0)
  for _ in [0:n] do
    let (_, r) ← onceRun eval
    let calls := r.threads.flatMap fun th => nextLines none th.prog th.seen
    let is (v : Val → Bool) := (r.store.filter fun e => v e.val).length
    let waits := (r.threads.map fun th => (th.seen.filter fun o => match o with
      | some ⟨a, _, .done⟩ => a.startsWith "/once/" | _ => false).length).sum
    c := (c.1 + calls.length, c.2.1 + is (fun | .running => true | _ => false), c.2.2.1 + waits, c.2.2.2 + is (fun | .free => true | _ => false))
  return c

#eval report ((check "defonce: runs once, and is there on the next line" 2000 61 (onceChecks eval)))
#eval IO.println s!"    calls on the next line, blocks begun, waits for another thread's, names let go: {((onceCount 1000).run 61).1}"
#eval report ((check "RULE BROKEN: a defonce looks as a get does (expect failures)" 1000 61 (onceChecks plainLook)))
