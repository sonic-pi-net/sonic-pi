-- SPDX-License-Identifier: AGPL-3.0-or-later
import Checks.Hearing
import TimeState.Order

open Store Lang Before

/-! ## The order of the loops

Random `live_loop`s that sync on each other and on cues, `set` and `get` the
same things, start threads, and sometimes go round without time moving, with the
loops written in every order. Whatever each thread sees and sets, and when, must
come out the same. `loops_in_any_order` proves this for loops there from the
start; here a Run starts them, one after another.

Then what the loops are called, which decides who comes first at one moment. That
does matter if two loops set the same thing, or if a `sync` waits for either of
two cues. Without those, putting the names the other way round must change
nothing. -/

namespace Order

def names : List String := ["a", "b", "c", "d"]

/-- `sync :a`: a cue of that name, or the loop's own cue each time round. -/
def syncOn (nm : String) : List Addr := ["/cue/" ++ nm, "/live_loop/" ++ nm]

/-- Loop `i` of `n`. With `apart`, each has things of its own to set, and a `sync` waits for one thing. -/
def rLoop (apart : Bool) (n i : Nat) : R (String × List Instr) := do
  let mine := s!"/v{i}"
  let anyones := (List.range n).map fun j => [s!"/v{j}"]
  let mut b := []
  let mut waits := false
  for j in [0:(← rnd 5) + 1] do
    let some_ := ((names.take n).filter (· != names[i]!)) ++ ["x", "y"]
    let k ← rnd 12
    if k < 3 then
      -- on one name, or on either of two
      let one ← choose some_
      let two ← choose some_
      b := b ++ [.sync (if (← rnd 3) == 0 && !apart then syncOn one ++ syncOn two else syncOn one)]
      waits := true
    else if k == 3 then b := b ++ [.set ("/cue/" ++ (← choose ["x", "y"])) (if apart then 0 else j) 0]
    else if k < 6 then
      let d ← choose [0, 1, 1, 2]
      b := b ++ [.sleep d]
      if d != 0 then waits := true
    else if k < 8 then b := b ++ [.set (← choose (if apart then [mine] else ["/v", "/w"])) (10 * i + j) (← choose [0, 0, 1])]
    else if k < 11 then b := b ++ [.get (← choose (if apart then ["/cue/x"] :: anyones else [["/v"], ["/w"], ["/v", "/w"], ["/cue/x"]])) (← choose [0, 0, 1])]
    else b := b ++ [.inThread [.get [if apart then mine else "/v"] 0, .set (if apart then mine else "/v") (100 + 10 * i + j) 0]]
  -- most loops wait for something, or nearly every session would spin
  if !waits && (← rnd 8) != 0 then b := b ++ [.sleep 1]
  return (names[i]!, b)

/-- Ways to break the two rules, and the loops' names the other way round. -/
inductive Rule | right | seesAll | byPath | flipped | flippedSeesAll
  /-- Each loop at a priority of its own, which `of` gives for its name. -/
  | levels (of : List Nat → Nat) | levelsFlipped (of : List Nat → Nat)
def level (of : List Nat → Nat) (act : Act Val (List Instr)) : Act Val (List Instr) := match act with
  | .spawn ⟨b, some nm, _⟩ => .spawn ⟨b, some nm, some (of nm)⟩
  | act => act
def flip (act : Act Val (List Instr)) : Act Val (List Instr) := match act with
  | .spawn ⟨b, some nm, l⟩ => .spawn ⟨b, some (nm.map (1000 - ·)), l⟩
  | act => act
def seeAll (act : Act Val (List Instr)) : Act Val (List Instr) := match act with
  | .get a back => .get { addr := a.addr } back
  | act => act
def Rule.lang : Rule → List Nat → List Instr → Seen Val → Act Val (List Instr)
  | .right, _, pr, sn => eval pr sn
  | .seesAll, _, pr, sn => seeAll (eval pr sn)
  | .flipped, _, pr, sn => flip (eval pr sn)
  | .flippedSeesAll, _, pr, sn => flip (seeAll (eval pr sn))
  | .levels of, _, pr, sn => level of (eval pr sn)
  | .levelsFlipped of, _, pr, sn => flip (level of (eval pr sn))
  | .byPath, _, pr, sn => match eval pr sn with | .spawn new => .spawn new.prog | act => act

/-- What each thread saw and everything there is at the end, each thing without
its path. `none` if some loop goes round for ever without time moving. The loops
are told apart by where in `loops` each name is, as `byPath` has no names. -/
def session_ (br : Broken) (rule : Rule) (loops : List (String × List Instr)) : Option (List String) :=
  let code := loops.flatMap fun (nm, b) => liveLoop nm b
  let e := runMaybeBroken br 3 250 { session 2 [run 0 0 code] with lang := rule.lang }
  let done := match e.next with | none => true | some (_, k) => decide (k.time ≥ 3)
  if !done then none else
  let whose (p : List Nat) : String := match p with
    | _ :: _ :: i :: rest => ((loops[i]?).map (·.1)).getD "?" ++ toString rest
    | _ => "main"
  let val : Val → String | .num n => toString n | .body _ => "body" | .running => "running" | .rerunning => "rerunning" | .done => "done" | .free => "free"
  let what (x : Entry Val) := s!"{x.addr} {x.key.time.num}/{x.key.time.den} {x.key.round} {val x.val}"
  let ths := (e.threads.filter (·.path.length > 2)).map fun th => s!"{whose th.path}: {th.seen.map (·.map what)}"
  let sets := (e.store.filter fun x => x.key.step.thread.length > 2).map fun x => what x ++ whose x.key.step.thread
  some ((ths ++ sets).mergeSort fun a b => decide (a ≤ b))

def orders {α : Type} : List α → List (List α)
  | [] => [[]]
  | x :: xs => (orders xs).flatMap fun l => (List.range (l.length + 1)).map fun i => l.take i ++ [x] ++ l.drop i

/-- The same in every order, whether any thread saw another loop's `set`, and whether it spins. -/
def anyOrder (br : Broken) (rule : Rule) : R (Bool × Bool × Bool) := do
  let n := (← rnd 2) + 2
  let mut loops := []
  for i in [0:n] do loops := loops ++ [← rLoop false n i]
  let all := (orders loops).map (session_ br rule)
  let first := all.headD none
  return (all.all (· == first), (first.map fun l => l.any fun s => (s.splitOn "/v").length > 1 || (s.splitOn "/w").length > 1).getD false, first.isNone)

/-- The same with the loops' names the other way round. -/
def anyName (br : Broken) (all : Bool) : R (Bool × Bool × Bool) := do
  let n := (← rnd 2) + 2
  let mut loops := []
  for i in [0:n] do loops := loops ++ [← rLoop true n i]
  let a := session_ br (if all then .seesAll else .right) loops
  let b := session_ br (if all then .flippedSeesAll else .flipped) loops
  return (a == b, (a.map fun l => l.any fun s => (s.splitOn "/v").length > 1).getD false, a.isNone)

/-- Three priorities, any of them for any loop. -/
def rLevels : R (List Nat → Nat) := do
  let l := [← rnd 3, ← rnd 3, ← rnd 3, ← rnd 3]
  return fun nm => match nm with | c :: _ => l[c % 4]! | [] => 1

/-- Loops with priorities: the same in every order, and with the names the other way round. -/
def anyOrderLevels : R (Bool × Bool × Bool) := do anyOrder .no (.levels (← rLevels))
def anyNameLevels (br : Broken) : R (Bool × Bool × Bool) := do
  let of ← rLevels
  let n := (← rnd 2) + 2
  let mut loops := []
  for i in [0:n] do loops := loops ++ [← rLoop true n i]
  let a := session_ br (.levels of) loops
  let b := session_ br (.levelsFlipped of) loops
  return (a == b, (a.map fun l => l.any fun s => (s.splitOn "/v").length > 1).getD false, a.isNone)

def report : IO Unit := do
  let all : List (String × R (Bool × Bool × Bool) × Nat) := [
      ("every order of the loops is the same session", anyOrder .no .right, 300),
      ("with priorities, every order of the loops is the same session", anyOrderLevels, 300),
      ("with priorities, names the other way round are the same session", anyNameLevels .no, 1000),
      ("RULE BROKEN: ties go by the order they were started in (expect failures)", anyOrder .no .byPath, 300),
      ("names the other way round are the same session", anyName .no false, 2000),
      ("RULE BROKEN: a sync hears only what comes later in the order (expect failures)", anyName .later false, 2000),
      ("RULE BROKEN: a get sees what others do in its own round (expect failures)", anyName .no true, 2000)]
  for (name, one, runs) in all do
    let mut s := 21
    let mut same := 0
    let mut differ := 0
    let mut played := 0
    let mut spun := 0
    for _ in [0:runs] do
      let ((ok, p, sp), s') := one.run s
      s := s'
      if ok then same := same + 1 else differ := differ + 1
      if p then played := played + 1
      if sp then spun := spun + 1
    IO.println s!"{name}: {same} ok, {differ} failed ({played} set something, {spun} go round for ever)"

end Order

#eval Order.report

/-! ### Programs worked through by hand -/

namespace Order

/-- What is played at `/out`, and when. -/
def plays (loops : List (String × List Instr)) : Option (List (Time × Nat)) :=
  let e := (session 2 [run 0 0 (loops.flatMap fun (nm, b) => liveLoop nm b)]).runFor 3 250
  match e.next with
  | some (_, k) => if k.time ≥ 3 then some (outs_ e) else none
  | none => some (outs_ e)
where
  outs_ (e : S) : List (Time × Nat) :=
    let all := e.store.filterMap fun x => if x.addr == "/out" then (match x.val with | .num v => some (x.key.time, v) | _ => none) else none
    all.mergeSort fun a b => decide (a.1 < b.1) || (a.1 == b.1 && decide (a.2 ≤ b.2))

def outs (loops : List (String × List Instr)) : Option (List (Time × Nat)) := plays loops

/-- `:a` syncs on `:met`, which goes round every beat. It is not already
waiting at 0, so it first plays at 1. -/
def met : List (String × List Instr) := [("met", [.sleep 1]), ("a", [.sync (syncOn "met"), .set "/out" 1 0])]
#eval IO.println s!"a loop on :met: {((orders met).map outs).map fun o => o.map (·.map fun (t, _) => t.floor)}"

/-- A chord: three cues at one moment, all heard. -/
def chord : List (String × List Instr) :=
  [("keys", [.sleep 1, .set "/cue/n" 0 0, .set "/cue/n" 0 0, .set "/cue/n" 0 0]), ("a", [.sync (syncOn "n"), .set "/out" 1 0])]
#eval IO.println s!"a chord of three: {((orders chord).map outs).map fun o => o.map (·.map fun (t, _) => t.floor)}"

/-- `sync :x` then `sync :y`, both cued at the same moment by another loop. -/
def two : List (String × List Instr) :=
  [("keys", [.sleep 1, .set "/cue/y" 0 0, .set "/cue/x" 0 0]), ("a", [.sync (syncOn "x"), .sync (syncOn "y"), .set "/out" 1 0])]
#eval IO.println s!":x then :y at one moment: {((orders two).map outs).map fun o => o.map (·.map fun (t, _) => t.floor)}"
/-- What `:getter` reads each beat, where `:setter` sets 0, 1, 2 on each. The
pair are the priorities of the setter and the getter. -/
def tutorial (of : Nat × Nat) (loops : List (String × List Instr)) : List (Option Nat) :=
  let code := loops.flatMap fun (nm, b) => [.loopThread nm b]
  let lvl : List Nat → Nat := fun nm => if nm == letters "setter" then of.1 else of.2
  let e := ({ session 2 [run 0 0 code] with lang := (Rule.levels lvl).lang }).runFor 9 250
  ((e.threads.filter fun th => th.prio.name == letters "getter").flatMap (·.seen)).zipIdx.filterMap fun (o, i) =>
    if i % 2 == 0 then some (o.bind fun x => match x.val with | .num v => some v | _ => none) else none
def setGet : List (String × List Instr) :=
  [("setter", (List.range 3).flatMap fun i => [.set "/foo" i 0, .sleep 1]), ("getter", (List.range 3).flatMap fun _ => [.get ["/foo"] 0, .sleep 1])]
#eval IO.println s!"set and get on each beat, both the same: {(orders setGet).map (tutorial (1, 1))}"
#eval IO.println s!"the setter higher: {(orders setGet).map (tutorial (0, 1))}"

end Order
