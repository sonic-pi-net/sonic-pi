-- SPDX-License-Identifier: AGPL-3.0-or-later
import Checks.TempoSessions
import TimeState.Limit
import TimeState.Bar
import Checks.Bars
import Checks.PromiseSessions
import Checks.Guards
import Checks.Ahead
import TimeState.Reach
import TimeState.Fail

/-
Random sessions and their right answers, for the Rust in `..` to
match. One case to a line.

    lake exe export lang 4000 1 > ../tests/from-lean/lang.txt

`../scripts/from-lean.sh` makes them all.

A key is (time round prio name path n), the name as numbers, one for each letter.
-/

open Store

namespace Out

def many (xs : List String) : String := " ".intercalate xs
def sx (xs : List String) : String := "(" ++ many xs ++ ")"
def rat (x : Rat) : String := if x.den = 1 then toString x.num else s!"{x.num}/{x.den}"
def path (p : List Nat) : String := sx (p.map toString)
def key (k : Key) : String := sx [rat k.time, toString k.round, toString k.step.prio.level, path k.step.prio.name, path k.step.thread, toString k.step.n]
def okey : Option Key → String | none => "-" | some k => key k
def addrs (as : List Addr) : String := sx as
def status : Status Val → String
  | .running => "running" | .stopped => "stopped" | .failed => "failed"
  | .waiting .. => "waiting" | .waitingTill .. => "waiting"
def sorted {V : Type} (s : Store V) : Store V := s.mergeSort fun a b => decide (a.key ≤ b.key)
def ops {V : Type} (entry : Entry V → String) (os : List (Op V)) : String := sx <| os.map fun
  | .deliver es => sx ("deliver" :: es.map entry)
  | .run t => sx ["run", rat t]
  | .trim t => sx ["trim", rat t]

/-- A source numbers what it sends as it goes. It is at `[src]`, made after the
threads. -/
def sent {V : Type} (src : Nat) (os : List (Op V)) : List (Op V) := Id.run do
  let mut n := 0
  let mut out := []
  for o in os do
    match o with
    | .deliver es =>
      out := out ++ [.deliver (es.zipIdx.map fun (e, i) => { e with key := { e.key with step := ⟨-100, [src], n + i⟩ } })]
      n := n + es.length
    | o => out := out ++ [o]
  return out

/-! ## The small language with functions and live loops -/

partial def instr : Lang.Instr → String
  | .set a n d => sx ["set", a, toString n, toString d]
  | .get as b => sx ["get", addrs as, toString b]
  | .sync as => sx ["sync", addrs as]
  | .sleep d => sx ["sleep", toString d]
  | .inThread b => sx ("thread" :: b.map instr)
  | .define nm b => sx ("define" :: nm :: b.map instr)
  | .call nm => sx ["call", nm]
  | .loopCue nm => sx ["loop-cue", nm]
  | .loopCall nm => sx ["loop-call", nm]
  | .loopThread nm b => sx ("loop-thread" :: nm :: b.map instr)
  | .startNamed nm b => sx ("start-named" :: nm :: b.map instr)
  | .release nm => sx ["release", nm]
  | .defonce nm b r => sx ["defonce", nm, sx (b.map instr), sx (r.map instr)]
  | .redo nm b r => sx ["redo", nm, sx (b.map instr), sx (r.map instr)]
  -- parts of others, which no program has in it
  | .onceLook .. | .onceWait .. | .onceDone .. | .onceSay .. | .onceFree .. => "?"
  | .serve => sx ["serve"]

def langVal : Lang.Val → String
  | .num n => toString n
  | .body b => sx ("body" :: b.map instr)
  | .running | .rerunning => "running"
  | .done => "done"
  | .free => "free"
def langEntry (e : Entry Lang.Val) : String := sx [e.addr, key e.key, langVal e.val]

def langCase : R (Option String) := do
  let (s, ins) ← rSys
  let os := sent s.threads.length ((← rOps ins s.window) ++ [.run T])
  let b := Before.liveRun s os
  if !finished b then return none
  return some <| sx ["lang", rat s.window,
    sx (s.threads.map fun th => sx (rat th.time :: th.prog.map instr)), ops langEntry os,
    sx (b.threads.map fun th => sx [path th.path, status th.status, rat th.time, toString th.round, toString th.n,
      sx (th.seen.map fun o => okey (o.map (·.key)))]),
    sx ((sorted b.store).map langEntry)]

/-! ## Guards on values -/

def gInstr : Guards.GI → String
  | .set a v => sx ["set", a, toString v]
  | .get as lo b => sx ["get", addrs as, (lo.map toString).getD "-", rat b]
  | .sync as lo => sx ["sync", addrs as, toString lo]
  | .sleep d => sx ["sleep", rat d]
def gEntry (e : Entry Nat) : String := sx [e.addr, key e.key, toString e.val]

def guardCase : R (Option String) := do
  let s ← Guards.rSys (← choose [5, 6, 8]) 12
  let os := sent s.threads.length ((← rOps s.store s.window) ++ [.run T])
  let b := Before.liveRun { s with store := [] } os
  if (match b.next with | none => false | some (_, k) => decide (k.time < T)) then return none
  let status : Status Nat → String := fun
    | .running => "running" | .stopped => "stopped" | .failed => "failed"
    | .waiting .. => "waiting" | .waitingTill .. => "waiting"
  return some <| sx ["guards", rat s.window,
    sx (s.threads.map fun th => sx (toString th.prio.level :: th.prog.map gInstr)), ops gEntry os,
    sx (b.threads.map fun th => sx [path th.path, status th.status, rat th.time, toString th.round, toString th.n,
      sx (th.seen.map fun o => okey (o.map (·.key)))]),
    sx ((sorted b.store).map gEntry)]

/-! ## Beats and tempos -/

open Tempo

/-- `set_link_bpm!` as the code has it: it looks first for a DAW that sets the tempo. -/
partial def asked : Tempo.Instr → Tempo.Instr
  | .setTempo p => .setLinkBpm p
  | .inThread b => .inThread (b.map asked)
  | i => i
def askedAll (ths : List (Thread Tempo.Val Cfg)) : List (Thread Tempo.Val Cfg) :=
  ths.map fun th => { th with prog := { th.prog with todo := th.prog.todo.map asked } }

partial def tInstr : Tempo.Instr → String
  | .set a n => sx ["set", a, toString n]
  | .get as => sx ["get", addrs as]
  | .sync as => sx ["sync", addrs as]
  | .play n => sx ["play", toString n]
  | .sleep b => sx ["sleep", rat b.q]
  | .useBpm p => sx ["use-bpm", rat p.q]
  | .useLink => sx ["use-link"]
  | .useRealTime => sx ["use-real-time"]
  | .setLinkBpm p => sx ["set-tempo", rat p.q]
  | .link q ph => sx ["link", rat q.q, rat ph]
  | .linkSync q ph _ => sx ["link-sync", rat q.q, rat ph]
  | .inThread b => sx ("thread" :: b.map tInstr)
  | _ => sx ["?"]

def line (l : Line) : String := sx [rat l.at_, rat l.beat, rat l.per.q]
/-- What a thread goes by if it has no BPM of its own. -/
def clock (n : Nat) : String := if n = 0 then "link" else s!"clock-{n}"

def tVal : Tempo.Val → String
  | .num n => toString n
  | .cued n p on => sx ["cued", toString n, (p.map fun p => rat p.q).getD (clock on)]
  | .warp w => sx ["warp", rat w]
  | .tempo ls => sx ("tempo" :: ls.map line)
  | .bar s led => sx ["bar", rat s, toString led]
  | .play none => "stopped"
  | .play (some b) => sx ["playing", rat b]
  | .lead l heard => sx ["ahead", rat l, rat heard]
def tEntry (e : Entry Tempo.Val) : String := sx [e.addr, key e.key, tVal e.val]

/-- What the code did, and when: not the steps inside a `sleep` on Link. -/
def log (h : Rat → Rat) (c : Cfg) : Seen Tempo.Val → List String
  | [] => []
  | o :: seen =>
    let c' := c.step h o
    let k := okey (o.map (·.key))
    (match c.todo with
      | .set a n :: _ => [sx ["set", rat c'.st.now, a, toString n]]
      | .get _ :: _ => [sx ["got", rat c'.st.now, k]]
      | .sync _ :: _ => [sx ["cued", rat c'.st.now, k]]
      | .play n :: _ => [sx ["played", rat (c.st.now + c.st.lead + warpOf o), toString n]]
      | _ => []) ++ log h c' seen

/-- It got to a beat that was due already: a DAW has just started, or a tempo change
from outside knew nothing of one the code made. What it plays is then for when the
beat was, and this small language doesn't keep that. `ahead` has those sessions. -/
def late (h : Rat → Rat) (c : Cfg) : Seen Tempo.Val → Bool
  | [] => false
  | o :: seen => (match c.todo with
      | .aim b g :: _ | .land _ _ b g :: _ | .landPlaying _ _ b g :: _ => decide (due h c.st.first c.st.lead b g < c.st.now)
      | _ => false) || late h (c.step h o) seen
def anyLate (h : Rat → Rat) (ths : List (Thread Tempo.Val Cfg)) : Bool := ths.any fun th => late h th.prog th.seen

def tThread (h : Rat → Rat) (th : Thread Tempo.Val Cfg) : String :=
  let c := th.prog.walk h th.seen
  sx [path th.path, status th.status, rat th.time, toString th.round, toString th.n,
    (match c.st.own with | none => "link" | some p => rat p.q), rat c.st.beat, rat c.st.lead, sx (log h th.prog th.seen)]

def tDone {P : Type} (s : Sys Tempo.Val P) (upTo : Time) : Bool := match s.next with
  | none => true
  | some (_, k) => decide (k.time ≥ upTo)

/-- Batches of any size, inputs in time, and trims a window behind. -/
def trimmedOps (ins : Store Tempo.Val) (W : Rat) : R (List (Op Tempo.Val)) := do
  let mut os := []
  let mut left := ins
  let mut f : Time := 0
  for _ in [0:14] do
    let c := f + (← rnd 60)
    let (now, keep) := left.partition fun e => decide (e.key.time < c)
    left := keep
    if (← rnd 3) == 0 then os := os ++ [Op.trim (f - W)]
    os := os ++ [Op.deliver now, .run c]
    f := c
  return os ++ [.deliver left, .run 4000, .trim (4000 - W)]

/-- `bars`: with `link` and `link_sync` in the programs, and a DAW starting and
stopping and its shift changing at any moment, by anything. -/
def tempoCase (m : Limit) (bars : Bool := false) : R (Option String) := do
  let (s, ins) ← tSys
  let mut ths := askedAll s.threads
  let mut ins := ins
  if bars then
    for _ in [0:2] do ths := ths ++ [Tempo.thread ths.length (← tLinkProg)]
    let mut t : Time := 0
    for i in [0:(← rnd 5)] do
      t := t + (← rnd 90) + ((← rnd 11) : Rat) / 11
      ins := ins ++ [Tempo.input t (100 + i) barAddr (.bar (((← rnd 900) : Rat) / (← choose [1, 8, 7, 1000]) - 40) ((← rnd 4) == 0))]
    t := 0
    for i in [0:(← rnd 6)] do
      t := t + (← rnd 90) + ((← rnd 11) : Rat) / 11
      ins := ins ++ [← tPlay t (200 + i) (((← rnd 900) : Rat) / (← choose [8, 7, 1000]))]
    ins := sorted ins
  let W : Rat := (← choose [1000, 60, 7])
  let s := { s with threads := ths, lang := Tempo.eval m.hold, window := W }
  let os := sent s.threads.length (← trimmedOps ins W)
  let b := Before.liveRun s os
  if !tDone b 4000 || anyLate m.hold b.threads then return none
  return some <| sx ["tempo", toString m.top, toString m.tick, rat W,
    sx (s.threads.map fun th => sx (th.prog.todo.map tInstr)), ops tEntry os,
    sx (b.threads.map (tThread m.hold)), sx ((sorted b.store).map tEntry)]

/-- As the Rust keeps them. -/
def machine : Limit := ⟨2 ^ 80, 10 ^ 12, by decide, by decide⟩
/-- So small that most numbers are rounded. -/
def tight : R Limit := do
  let tick := (← rnd 60) + 1
  let more ← rnd 400
  return if h : 0 < tick then ⟨tick + more, tick, h, Nat.le_add_right _ _⟩ else machine

/-! ## Sleeps of less than nothing, and any schedule-ahead

The Rust doesn't count a look at the session's schedule-ahead as something done,
so how many things a thread has done is left out, here and in keys. -/

partial def aInstr : Ahead.Instr → String
  | .set a n => sx ["set", a, toString n]
  | .get as => sx ["get", addrs as]
  | .sync as => sx ["sync", addrs as]
  | .play n => sx ["play", toString n]
  | .sleep b => sx ["sleep", rat b]
  | .useBpm p => sx ["use-bpm", rat p.q]
  | .follow n => sx ["follow", clock n]
  | .useLead l => sx ["use-lead", (l.map fun l => rat l.q).getD "-"]
  | .setLead l => sx ["set-lead", rat l.q]
  | .setTempo p => sx ["set-tempo", rat p.q]
  | .inThread b => sx ("thread" :: b.map aInstr)
  | .timeWarp b body => sx ("warp" :: rat b :: body.map aInstr)
  | .syncBpm as => sx ["sync-bpm", addrs as]
  | .meet n q ph => sx ["meet", clock n, rat q.q, rat ph]
  | .meetSync n q ph _ => sx ["meet-sync", clock n, rat q.q, rat ph]
  | .density d body => sx ("density" :: rat d.q :: body.map aInstr)
  | _ => sx ["?"]

def uncounted (k : Key) : Key := { k with step := { k.step with n := 0 } }

def aLog (h : Rat → Rat) (c : Ahead.Cfg) : Seen Tempo.Val → List String
  | [] => []
  | o :: seen =>
    let c' := c.step h o
    let k := okey (o.map (uncounted ·.key))
    (match c.todo with
      | .set a n :: _ => [sx ["set", rat c'.st.now, a, toString n]]
      | .get _ :: _ => if c.st.own.isNone ∧ 0 < c.st.looksBack then [] else [sx ["got", rat c'.st.now, k]]
      | .lookBack _ _ _ :: _ => [sx ["got", rat c'.st.now, k]]
      | .sync _ :: _ | .syncBpm _ :: _ => [sx ["cued", rat c'.st.now, k]]
      | .sound n l :: _ => [sx ["played", rat (c.st.plays l + warpOf o), toString n]]
      | _ => []) ++ aLog h c' seen

def aThread (h : Rat → Rat) (th : Thread Tempo.Val Ahead.Cfg) : String :=
  let c := th.prog.walk h th.seen
  sx [path th.path, status th.status, rat th.time, toString th.round,
    (match c.st.own with | none => clock c.st.on | some p => rat p.q),
    -- at its own BPM it has no use for a beat
    (match c.st.own with | none => rat c.st.beat | some _ => "-"), (c.st.lead.map rat).getD "-", rat c.st.behind,
    sx (aLog h th.prog th.seen)]

def aEntry (e : Entry Tempo.Val) : String := sx [e.addr, key (uncounted e.key), tVal e.val]

def aheadCase (m : Limit) : R (Option String) := do
  let (s, ins) ← Ahead.aSys true
  let W : Rat := (← choose [1000, 60, 7])
  let reach : Rat := (← choose [32, 2, 1, 1 / 3])
  let s := { s with lang := Ahead.speaks m.hold reach, window := W }
  let os := sent s.threads.length (← trimmedOps ins W)
  let b := Before.liveRun s os
  if !tDone b 4000 then return none
  return some <| sx ["ahead", toString m.top, toString m.tick, sx [rat W, rat reach, if s.threads.any (·.prog.st.rejoins) then "rejoins" else "stays"],
    sx (s.threads.map fun th => sx (th.prog.todo.map aInstr)), ops tEntry os,
    sx (b.threads.map (aThread m.hold)), sx ((sorted b.store).map aEntry)]

/-! ## A DAW's word -/

/-- What the DAW says and when. The entries that makes are for the Rust to work out. -/
def dawCase : R (Option String) := do
  let mut ths := []
  for i in [0:(← rnd 3) + 1] do ths := ths ++ [Tempo.thread i (← tLinkProg)]
  let (told, ins) ← tDaw ((← rnd 4) != 0) ((← rnd 2) == 0)
  -- after some of its words, that it started there, or stopped
  let mut says : List (Time × Line × String) := []
  let mut plays := []
  for ((t, d, _), i) in told.reverse.zipIdx do
    let shift := shiftOf (Store.get ins [barAddr] ⟨t, 1, ⟨0, [], 0⟩⟩)
    match ← rnd 3 with
    | 0 => says := says ++ [(t, d, "start")]; plays := plays ++ [Tempo.input t (1000 + i) "/link/start" (.play (some (d.beatOf t - shift)))]
    | 1 => says := says ++ [(t, d, "stop")]; plays := plays ++ [Tempo.input t (1000 + i) "/link/stop" (.play none)]
    | _ => says := says ++ [(t, d, "-")]
  let ins := (sorted (ins ++ plays)).zipIdx.map fun (e, n) => { e with key := { e.key with step := ⟨-100, [ths.length], n⟩ } }
  let s := Tempo.session ths ins
  let b := ({ s with lang := Tempo.eval machine.hold } : Sys Tempo.Val Cfg).runFor 4000 4000
  let small (x : Rat) := decide (x.den ≤ 2 ^ 80)
  let fits := (linesOf (lastTempo b.store)).all fun l => small l.at_ && small l.beat && small l.per.q
  if !tDone b 4000 || !fits || anyLate machine.hold b.threads then return none
  return some <| sx ["daw", rat (1 / 5),
    sx (ths.map fun th => sx (th.prog.todo.map tInstr)), sx (says.map fun (t, d, w) => sx [rat t, line d, w]),
    sx (b.threads.map (tThread machine.hold)), sx ((sorted b.store).map tEntry)]

/-! ## Promises -/

/-- Five sources, each sending and promising at its own pace. After each run,
when the next thread is due: later if it went too far, sooner if it waited for
something it needn't. -/
def promisesCase (kills : Bool) : R (Option String) := do
  let s ← pSys
  let s := { s with threads := askedAll s.threads, lang := Tempo.eval machine.hold }
  let (os, g) ← pGo rule (← pInputs s.threads.length) s kills
  if !tDone g.sys 4000 || anyLate machine.hold g.sys.threads then return none
  let op : Do → String
    | .change j es => sx ("deliver" :: toString j :: es.map tEntry)
    | .promise j t => sx ["promise", toString j, rat t]
    | .run u => sx ["run", rat u]
    | .trim h => sx ["trim", rat h]
    | .kill p => sx ["kill", path p]
  return some <| sx ["promises", rat s.window, sx (s.threads.map fun th => sx (th.prog.todo.map tInstr)),
    sx (writes.map addrs), sx (os.map op), sx (g.due.map fun | none => "-" | some t => rat t),
    sx (g.sys.threads.map fun th => if g.killed.any (·.path == th.path) then sx [path th.path, "killed", sx (log machine.hold th.prog th.seen)]
      else tThread machine.hold th), sx ((sorted g.sys.store).map tEntry)]

/-! ## Threads that die

`kill` is between batches: the thread may be asleep or in a `sync`. `dies` is in
its own turn, once it has done so many things. Each is a `Failure`, which the
model takes as given (`failures_eq_reference`). The runner is left alone. -/

structure Dying (V P : Type) where
  sys    : Sys V P
  fails  : List Failure := []
  killed : List (List Nat × Nat) := []
  told   : List String := []

/-- Runs `os`, and after some batches a thread dies. `inTurn` allows `dies`. -/
def dying {V P : Type} (entry : Entry V → String) (lang : List Nat → P → Seen V → Act V P) (inTurn : Bool) (spare : List Nat) :
    List (Op V) → Dying V P → R (Dying V P)
  | [], d => return d
  | .deliver es :: os, d => dying entry lang inTurn spare os
      { d with sys := { d.sys with store := d.sys.store ++ es }, told := d.told ++ [sx ("deliver" :: es.map entry)] }
  | .trim h :: os, d => dying entry lang inTurn spare os
      { d with sys := { d.sys with store := d.sys.store.trim h }, told := d.told ++ [sx ["trim", rat h]] }
  | .run u :: os, d => do
    let s := (d.sys.failing lang d.fails).runFor u 4000
    let mut d := { d with sys := s, told := d.told ++ [sx ["run", rat u]] }
    let living := s.threads.filter fun th => th.path != spare && !stopsAt d.fails th.path th.seen.length &&
      !d.killed.any (·.1 == th.path) && (match th.status with | .stopped | .failed => false | _ => true)
    if (← rnd 3) != 0 && !living.isEmpty then
      let i ← rnd living.length
      if let some th := living[i]? then
        let more := match th.status with | .running => 0 | _ => 1
        if inTurn && (← rnd 2) == 0 then
          let after := th.seen.length + more + (← rnd 4)
          if !d.fails.any (·.path == th.path) then
            d := { d with fails := ⟨th.path, after⟩ :: d.fails, told := d.told ++ [sx ["dies", path th.path, toString after]] }
        else
          d := { d with fails := ⟨th.path, th.seen.length + more⟩ :: d.fails, killed := (th.path, th.seen.length) :: d.killed,
                        told := d.told ++ [sx ["kill", path th.path]] }
    dying entry lang inTurn spare os d

def langDying : R (Option String) := do
  let (s, ins) ← rSys
  let mut os := []
  for o in (← rOps ins s.window) ++ [.run 8, .run 10, .run T] do os := os ++ [o]
  let d ← dying langEntry (fun _ => Lang.eval) true [0] (sent s.threads.length os) { sys := s }
  let b := d.sys
  if !finished b then return none
  let seen (l : Seen Lang.Val) := sx (l.map fun o => okey (o.map (·.key)))
  return some <| sx ["lang", rat s.window,
    sx (s.threads.map fun th => sx (rat th.time :: th.prog.map instr)), sx d.told,
    sx (b.threads.map fun th => match d.killed.find? (·.1 == th.path) with
      | some (_, k) => sx [path th.path, "killed", seen (th.seen.take k)]
      | none => sx [path th.path, status th.status, rat th.time, toString th.round, toString th.n, seen th.seen]),
    sx ((sorted b.store).map langEntry)]

def tempoDying : R (Option String) := do
  let (s, ins) ← tSys
  let W : Rat := (← choose [1000, 60, 7])
  let s := { s with window := W, threads := askedAll s.threads }
  let os ← trimmedOps ins W
  let d ← dying tEntry (Tempo.eval machine.hold) false [] (sent s.threads.length os) { sys := s }
  let b := d.sys
  if !tDone b 4000 || anyLate machine.hold b.threads then return none
  return some <| sx ["tempo", toString machine.top, toString machine.tick, rat W,
    sx (s.threads.map fun th => sx (th.prog.todo.map tInstr)), sx d.told,
    sx (b.threads.map fun th => match d.killed.find? (·.1 == th.path) with
      | some (_, k) => sx [path th.path, "killed", sx (log machine.hold th.prog (th.seen.take k))]
      | none => tThread machine.hold th),
    sx ((sorted b.store).map tEntry)]

/-! ## Numbers -/

def big (bits : Nat) : R Nat := do
  let mut x := 1
  for _ in [0:(← rnd bits) / 8 + 1] do x := x * 256 + (← rnd 256)
  return x
/-- A number the Rust can hold. -/
def anyRat : R Rat := do
  let d ← big 76
  let whole ← rnd 100000
  let x := (whole : Rat) + (((← big 76) % d : Nat) : Rat) / d
  return if (← rnd 4) == 0 then -x else x

def numCase : R (Option String) := do
  let small ← tight
  let m := if (← rnd 2) == 0 then machine else small
  let a ← anyRat; let b ← anyRat; let c ← anyRat
  let p := ((← big 40 : Nat) : Rat) / (← big 40)
  let near := a + 1 / ((← big 20 : Nat) : Rat)
  let cmp (x y : Rat) := if x < y then "<" else if x = y then "=" else ">"
  -- the time of a beat, the beat at a time, and a number in the code
  let man ← big 45
  let sh ← rnd 60
  let grid : Nat := 36036000000
  let v : Rat := (man : Rat) / (2 ^ sh : Nat)
  let nearest : Rat := ((v * grid + 1 / 2).floor : Rat) / grid
  return some <| sx ["num", toString m.top, toString m.tick, rat a, rat b, rat c, rat p,
    rat (m.hold (a + (b - c) * p)), rat (m.hold (a + (b - c) / p)), cmp a b, rat near, cmp a near,
    toString man, toString sh, rat nearest]

def write (n seed : Nat) (one : R (Option String)) : IO Unit := do
  let mut s := seed
  let mut left := 0
  for _ in [0:n] do
    let (c, s') := one.run s
    s := s'
    match c with
    | some c => IO.println c
    | none => left := left + 1
  IO.eprintln s!"{n - left} cases, {left} left out"

end Out

def main (args : List String) : IO UInt32 := do
  let [kind, n, seed] := args | do IO.eprintln "Export.lean kind count seed"; return 1
  let n := n.toNat!; let seed := seed.toNat!
  match kind with
  | "lang" => Out.write n seed Out.langCase
  | "guards" => Out.write n seed Out.guardCase
  | "tempo" => Out.write n seed (Out.tempoCase Out.machine)
  | "ahead" => Out.write n seed (do Out.aheadCase (← if (← rnd 3) == 0 then Out.tight else pure Out.machine))
  | "rounding" => Out.write n seed (do Out.tempoCase (← Out.tight))
  | "link" => Out.write n seed (do Out.tempoCase (← if (← rnd 2) == 0 then pure Out.machine else Out.tight) true)
  | "daw" => Out.write n seed Out.dawCase
  | "promises" => Out.write n seed (Out.promisesCase false)
  | "promises-killed" => Out.write n seed (Out.promisesCase true)
  | "dying" => Out.write n seed Out.langDying
  | "dying-tempo" => Out.write n seed Out.tempoDying
  | "numbers" => Out.write n seed Out.numCase
  | _ => IO.eprintln s!"no kind {kind}"; return 1
  return 0
