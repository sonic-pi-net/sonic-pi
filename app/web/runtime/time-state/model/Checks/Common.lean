-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState

/-
Random sessions for the checks beside this file. Every theorem in `TimeState`
is proved, so the checks do not test the theorems. They show two other
things:

* the hard cases come up (inputs seen, syncs woken, cues that share a moment,
  reads past the window, trims dropping entries), so the theorems are not
  true only because nothing interesting happens;
* breaking a rule on purpose does change what threads see, so the rules are
  needed, not just enough.

Run them all, side by side: lake build Checks
-/

open Store

abbrev R := StateM Nat

def rnd (n : Nat) : R Nat := modifyGet fun s =>
  let s' := (s * 1103515245 + 12345) % 2147483648
  ((s' / 65536) % n, s')

def choose {α} [Inhabited α] (xs : List α) : R α := do return xs[(← rnd xs.length)]!

def keysUnique {V : Type} (s : Store V) : Bool :=
  (s.map (·.key)).all fun k => (s.filter (·.key == k)).length == 1

structure Tally where
  name : String
  ok : Nat := 0
  bad : Nat := 0
  first : Option String := none

def check (name : String) (runs : Nat) (seed : Nat) (t : R (Bool × String)) : Tally := Id.run do
  let mut tl : Tally := { name }
  let mut s := seed
  for _ in [0:runs] do
    let ((b, msg), s') := t.run s
    s := s'
    if b then tl := { tl with ok := tl.ok + 1 }
    else tl := { tl with bad := tl.bad + 1, first := tl.first <|> some msg }
  return tl

def describe (tl : Tally) : String :=
  s!"{tl.name}: {tl.ok} ok, {tl.bad} failed" ++ (tl.first.map (fun m => s!"\n    first failure: {m}")).getD ""

/-- Prints the counts, and is an error, so that the build fails, if they aren't as they should be. A check whose name
says "expect failures" breaks a rule on purpose, and has to fail somewhere. One that says "counts" only counts. -/
def report (tl : Tally) : IO Unit := do
  let has (t : String) : Bool := (tl.name.splitOn t).length > 1
  if tl.ok + tl.bad == 0 then throw (IO.userError s!"nothing was run: {describe tl}")
  if has "counts" then return ← IO.println (describe tl)
  if has "expect failures" then
    if tl.bad == 0 then throw (IO.userError s!"broken on purpose, and nothing noticed: {describe tl}")
  else if tl.bad > 0 then throw (IO.userError (describe tl))
  IO.println (describe tl)

/-! ## Scheduler: random programs in the small language -/

open Lang Before

abbrev S := Sys Val (List Instr)

instance : Inhabited Instr := ⟨.serve⟩

def rAddrs : R (List Addr) := choose [["/a"], ["/b"], ["/a", "/b"]]

/-- An instruction that holds no body. -/
def rLeaf : R Instr := do
  match ← rnd 8 with
  | 0 | 1 => return .set (← choose ["/a", "/b"]) (← rnd 100) (← choose [0, 0, 0, 1, 2])
  | 2 | 3 => return .get (← rAddrs) (← choose [0, 0, 1, 2, 3])
  | 4 => return .sync (← rAddrs)
  | 5 | 6 => return .sleep (← choose [0, 1, 1, 2])
  | _ => return .call (← choose ["f", "g"])

/-- A body for a thread, a function or a loop. It starts with `sleep 1`, so a
function that calls itself, or a loop, moves time on each time round. -/
def rBody : R (List Instr) := do
  let mut b := [.sleep 1]
  for _ in [0:(← rnd 4) + 1] do b := b ++ [← rLeaf]
  return b

/-- A loop's `delay:` and `sync:`, on another loop or on anything. -/
def rFirst (nm : String) : R (Option Nat × Option Addr) := do
  return (← choose [none, none, some 0, some 1, some 2], ← choose [none, none, some "/a", some (if nm = "l" then "/live_loop/m" else "/live_loop/l")])

def rInstr : R Instr := do
  match ← rnd 13 with
  | 8 | 9 => return .inThread (← rBody)
  | 10 => return .define (← choose ["f", "g"]) (← rBody)
  | 11 | 12 => let nm ← choose ["l", "m"]; let (d, y) ← rFirst nm; return .startNamed nm (loopBody nm d y)
  | _ => rLeaf

/-- A `defonce`, and a call on the next line. Its block may sleep, wait, have an
error, or come to a `defonce` itself. -/
def rOnce : Nat → R (List Instr)
  | deep => do
    let nm ← choose ["f", "g"]
    let mut b := []
    for _ in [0:(← rnd 3)] do b := b ++ [← rLeaf]
    if deep > 0 && (← rnd 4) == 0 then
      b := b ++ [.defonce (← choose ["f", "g"]) [← rLeaf] [.set "/c" (← rnd 100) 0]]
    let r := [.set "/c" (← rnd 100) 0]
    return [if (← rnd 3) == 0 then .redo nm b r else .defonce nm b r, .call nm]

def rProg : R (List Instr) := do
  let mut b := []
  for _ in [0:(← rnd 8) + 1] do
    if (← rnd 7) == 0 then b := b ++ (← rOnce 1) else b := b ++ [← rInstr]
  -- sometimes a live_loop
  if (← rnd 3) == 0 then
    let nm ← choose ["l", "m"]
    let (d, y) ← rFirst nm
    b := b ++ liveLoop nm (← rBody) d y
  return b

def rThread (p : Nat) : R (Thread Val (List Instr)) := do
  return { path := [p], prio := 0, prog := ← rProg, seen := [], time := (← rnd 3), round := 0,
           n := 0, kids := 0, status := .running }

/-- A runner at `[0]`, random threads after it, and random inputs: numbers at
`/a` and `/b`, and Runs of random programs. -/
def rSys : R (S × Store Val) := do
  let mut ths := [runner]
  for p in [1:(← rnd 3) + 2] do ths := ths ++ [← rThread p]
  let mut ins := []
  for i in [0:(← rnd 6)] do
    if (← rnd 3) == 0 then ins := ins ++ [run ((← rnd 10) + 1) i (← rProg)]
    else ins := ins ++ [⟨← choose ["/a", "/b"], ⟨(← rnd 10), 0, ⟨-100, [9], i⟩⟩, .num (1000 + i)⟩]
  return ({ lang := fun _ => eval, store := [], threads := ths, window := 2, reads := [] }, ins)

def T : Time := 12
def F : Nat := 4000

/-- Whether a run got to `T` before its fuel ran out. -/
def finished (s : S) : Bool := match s.next with
  | none => true
  | some (_, k) => decide (k.time ≥ T)

/-- Step the reference by hand, checking at each step that keys go up,
that each running thread's key is after everything it saw, and that the
store's keys stay unique. -/
partial def refChecks (upTo : Time) (s : S) (last : Option Key) (fuel : Nat) : Bool × String :=
  if fuel = 0 then (false, "out of fuel") else
  match s.next with
  | none => (true, "")
  | some (th, k) =>
    if k.time ≥ upTo then (true, "") else
    let up := match last with | none => true | some l => decide (l < k)
    let s' := s.act th
    let seenOk := s'.threads.all fun th =>
      !decide (th.status = .running) || th.seen.all fun o => match o with
        | none => true
        | some e => decide (e.key < th.key)
    let pathsOk := (s'.threads.map (·.path)).Nodup
    if !up then (false, s!"keys went down at {repr k}")
    else if !seenOk then (false, s!"a thread holds an entry not before its key, after {repr k}")
    else if !keysUnique s'.store then (false, s!"two entries share a key after {repr k}")
    else if !pathsOk then (false, s!"two threads share a path after {repr k}")
    else refChecks upTo s' (some k) (fuel - 1)

def keysUniqueV (s : Store Val) : Bool :=
  (s.map (·.key)).all fun k => (s.filter (·.key == k)).length == 1

/-- Random live sessions that keep the rules: random batch ends, inputs
delivered at random moments but never late, trims a window behind. -/
def rOps {V : Type} (ins : Store V) (W : Rat) : R (List (Op V)) := do
  let mut ops := []
  let mut left := ins
  let mut f : Time := 0
  for _ in [0:(← rnd 4) + 1] do
    let c : Time := min T (f + (← rnd 5))
    let mut now := []
    let mut keep := []
    for e in left do
      if e.key.time < c || (← rnd 2) == 0 then now := now ++ [e] else keep := keep ++ [e]
    left := keep
    if !now.isEmpty then ops := ops ++ [Op.deliver now]
    if (← rnd 2) == 0 then ops := ops ++ [Op.trim (f - W)]
    ops := ops ++ [Op.run c]
    f := max f c
  if !left.isEmpty then ops := ops ++ [Op.deliver left]
  return ops
