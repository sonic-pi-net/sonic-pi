-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Bar

/-
# Sleeps of less than nothing, and any schedule-ahead

The language of `Tempo.lean` has sleeps that go forwards, and sounds that go out
the session's schedule-ahead after their thread, or none after `use_real_time`.
This one has the rest: `sleep -0.5`, `use_sched_ahead_time` and
`set_sched_ahead_time!`.

* A thread's time never goes back. Others may have read what it did, or run past
  it. So after a sleep of less than nothing it stays where it is and is `behind`:
  its sounds go out that much sooner, and the next sleep makes it up first. Until
  then a `set` or `cue` would be in the past, so it is an error (decision D29). So
  are `set_link_bpm!` and `set_sched_ahead_time!`.
  But a `live_loop`'s cue of its own name is at the thread's time. A `get` reads
  back in time, as in a negative `time_warp`.
* A thread's sounds go out `lead` after its time, if it has one of its own, and
  otherwise what the session's is: an entry at `/sched-ahead`. A thread asleep
  on Link looks again when that changes, as it does when the tempo changes.
* With more of a lead than it had, or than the session began with, a beat can be
  due before now. Then it is behind too.

* In a `time_warp` a `sleep` only moves where the thread is, for its sounds, its
  `set`s and its `get`s, and never waits. At the end of it the thread is where it
  was. A thread started in one begins at that moment. `at` needs nothing: it is
  threads that start with a `sleep`.
* `with_density` shares out each sleep in it, by however many times. A thread
  started in one takes it along.
* A cue carries its thread's BPM, for `sync_bpm`.

Theorems 30 to 33, 35 and 37. Until the end of the file nothing is said about when anything
is delivered: that the rest holds for this language as well is because
soundness, determinism and the others are for any language.
-/

set_option linter.unusedVariables false
set_option linter.unusedSimpArgs false
set_option linter.deprecated false

open Store

namespace Ahead
open Tempo (Per Len Line Val exact ahead tempoAddr warpAddr barAddr playAddrs linesOf warpOf shiftOf ledOf stoppedOf startedOf barFrom beatAt heardAt
  slept after)

/-- The session's schedule-ahead. -/
def leadAddr : Addr := "/sched-ahead"
def leadOf : Option (Entry Val) → Rat
  | some ⟨_, _, .lead l _⟩ => l
  | _ => ahead
/-- When everything sent before it was set has been heard. -/
def setAt : Option (Entry Val) → Time
  | some ⟨_, _, .lead _ t⟩ => t
  | _ => 0
def later (a b : Time) : Time := if a ≤ b then b else a
/-- When everything sent by `now` has been heard, at any schedule-ahead the session
has had. -/
def allHeard (now : Time) (l : Option (Entry Val)) : Time := later (later (now + ahead) (now + leadOf l)) (setAt l)

/-- What a thread without a BPM of its own goes by: 0 is Link, and any other is a
MIDI clock. Each has its own tempo and bar line, and says when it starts and stops. -/
abbrev Clock := Nat
def tempoOf : Clock → Addr
  | 0 => tempoAddr
  | n + 1 => s!"/clock/{n + 1}/tempo"
def barOf : Clock → Addr
  | 0 => barAddr
  | n + 1 => s!"/clock/{n + 1}/bar"
def startOf : Clock → Addr
  | 0 => "/link/start"
  | n + 1 => s!"/clock/{n + 1}/start"
def playsOf : Clock → List Addr
  | 0 => playAddrs
  | n + 1 => [s!"/clock/{n + 1}/start", s!"/clock/{n + 1}/stop"]

inductive Instr where
  | set (addr : Addr) (n : Nat)
  | get (addrs : List Addr)
  | sync (addrs : List Addr)
  | syncBpm (addrs : List Addr)
  | play (note : Nat)
  /-- In beats, and less than none is fine. -/
  | sleep (b : Rat)
  | useBpm (per : Per)
  /-- `use_bpm :link`, and after a cue. -/
  | follow (n : Clock)
  /-- `use_sched_ahead_time`. `none` goes by the session again. -/
  | useLead (l : Option Len)
  /-- `set_sched_ahead_time!`. -/
  | setLead (l : Len)
  /-- `set_link_bpm!`. -/
  | setTempo (per : Per)
  | inThread (body : List Instr)
  /-- `link`, for the bar line `ph` past a multiple of `q`. And `use_bpm :midi`. -/
  | meet (n : Clock) (q : Per) (ph : Rat)
  /-- A sleep to beat `b`, unless the clock has started again. -/
  | heed (b : Rat)
  /-- It has slept. The clock can have started again at that very moment. -/
  | woken
  /-- `link_sync`, and `midi_sync`. `first`: it has only now been called. -/
  | meetSync (n : Clock) (q : Per) (ph : Rat) (first : Bool)
  /-- `with_density d do body end`. -/
  | density (d : Per) (body : List Instr)
  /-- The density is this from here on. -/
  | dens (d : Rat)
  /-- `time_warp b do body end`. -/
  | timeWarp (b : Rat) (body : List Instr)
  -- the end of one, with how it was before: how far it was warped already, and its
  -- beat and the lead that goes with it if it was on Link. And the start of a thread that was started in one
  | unwarp (was : Option Rat) (beat : Option (Rat × Rat)) (on : Clock)
  | begins (w : Rat)
  -- the steps inside a `play`, a `sleep` on Link, a `use_bpm :link` and a
  -- `set_link_bpm!`
  | sound (note : Nat) (l : Option (Entry Val))
  | toBeat (b : Rat)
  | seek (b : Rat) (g : Option (Entry Val))
  | aim (b : Rat) (g l : Option (Entry Val))
  | join (g : Option (Entry Val))
  | putLead (l : Len) (heard : Time)
  | newTempo (per : Per)
  | tempoFrom (per : Per) (from_ : Time)
  | putTempo (ls : List Line)
  -- the steps inside a `get` on Link that looks back
  | lookFrom (addrs : List Addr) (g : Option (Entry Val))
  | lookBack (addrs : List Addr) (g l : Option (Entry Val))
  -- the steps inside a `link` and a `link_sync`, which is `sync`. `measure` finds
  -- the beat to look from, unless it has one, and `line` the bar line
  | again (q : Per) (ph : Rat)
  | awaitPlay (q : Per) (ph : Rat)
  | reckon (q : Per) (ph : Rat) (b : Option Rat)
  | measure (q : Per) (ph : Rat) (sync : Bool) (b : Option Rat) (g : Option (Entry Val))
  | line (q : Per) (ph : Rat) (sync : Bool) (b : Rat) (g l : Option (Entry Val))
  | land (q : Per) (ph : Rat) (sync : Bool) (b : Rat) (g l : Option (Entry Val))

/-- Where a thread is. -/
structure St where
  now    : Time
  beat   : Rat := 0
  own    : Option Per := none
  lead   : Option Rat := none
  /-- How far its sounds are behind its time. -/
  behind : Rat := 0
  /-- How much of that is from sleeping back, and not from having more of a lead. -/
  back   : Rat := 0
  /-- In a `time_warp`: how much later it is there than where the thread is. -/
  warp   : Option Rat := none
  first  : Per := 20
  dens   : Rat := 1
  /-- How many beats back a `get` may look. The same for every thread. -/
  reach  : Rat := 32
  /-- What it goes by with no BPM of its own. -/
  on     : Clock := 0
  /-- What a MIDI clock starting again does to a thread that sleeps on it. False,
  and nothing: it stays on the beat. True, and it goes on from the new bar line, as
  `midi_sync` would. Set for the whole session. -/
  rejoins : Bool := false
  /-- The bar line it last lined up with, as `quantum:` and `phase:`. -/
  grid   : Per × Rat := (4, 0)
  /-- When it last got its beat from the clock. -/
  since  : Time := 0
  /-- On Link: the lead it got to its beat with. Its sounds go by that until it gets
  to another, so a new one moves no note off its beat. -/
  got    : Rat := ahead

structure Cfg where
  st   : St
  todo : List Instr

@[match_pattern] abbrev Instr.useLink : Instr := .follow 0
@[match_pattern] abbrev Instr.link (q : Per) (ph : Rat) : Instr := .meet 0 q ph
@[match_pattern] abbrev Instr.linkSync (q : Per) (ph : Rat) (first : Bool) : Instr := .meetSync 0 q ph first

/-- It looks out for its clock starting again. -/
def St.heeds (s : St) : Bool := s.rejoins && s.on != 0 && s.warp.isNone
/-- What it does when something has changed on the way to beat `b`. -/
def St.goes (s : St) (b : Rat) : Instr := if s.heeds then .heed b else .toBeat b
/-- And when it is there. -/
def St.wakes (s : St) : List Instr := if s.heeds then [.woken] else []
/-- Off to the new bar line. -/
def St.rejoin (s : St) : Instr := .meetSync s.on s.grid.1 s.grid.2 false
/-- What a sleep to a beat listens for. -/
def St.minds (s : St) : List Addr := [tempoOf s.on, leadAddr] ++ if s.heeds then [startOf s.on] else []
/-- It has started since. -/
def St.restarted (s : St) : Option (Entry Val) → Bool
  | some e => decide (s.since < e.key.time)
  | none => false

/-- On its way to clock `n`. If it wasn't on it, its beat means nothing there, so
until it arrives it is as one at a BPM of its own. -/
def St.onto (s : St) (n : Clock) : St := { s with on := n, own := if s.on = n then s.own else some (s.own.getD s.first) }

/-- How far ahead its sounds go, having read the session's. -/
def St.leads (s : St) (l : Option (Entry Val)) : Rat := s.lead.getD (leadOf l)

/-- How far a `time_warp` has it from where it is. -/
def St.shift (s : St) : Rat := s.warp.getD 0

/-- When its next beat is counted from, and at a BPM of its own when a sound goes
out: a whole lead on from its time. -/
def St.out (s : St) (l : Option (Entry Val)) : Time := s.now + s.leads l - s.behind + s.shift

/-- When a sound goes out, but for the global time warp. On Link that is when its
beat is, whatever its lead is by now. With no lead at all, in real time, it is now. -/
def St.plays (s : St) (l : Option (Entry Val)) : Time :=
  if s.own.isNone ∧ s.leads l ≠ 0 then s.now + s.got - s.behind + s.shift else s.out l

/-- Where it is, leaving out its lead. -/
def St.place (s : St) : Time := s.now - s.behind + s.shift

/-- What there is still to make up from sleeping back, `back` before, after going
`on` by so much. Never more than its sounds are behind. -/
def stillBack (behind back on : Rat) : Rat :=
  if back - on ≤ 0 then 0 else if behind ≤ back - on then behind else back - on

def lateness (now wake : Time) : Rat := if wake ≤ now then now - wake else 0

/-- When a thread at its own BPM wakes after `b` beats, from where it is. It can
be before now. -/
def ownWake (h : Rat → Rat) (p : Per) (s : St) (b : Rat) : Time :=
  if b = 0 then s.place else h (s.place + b / s.dens * p.q)

def dueAt (h : Rat → Rat) (s : St) (b : Rat) (g l : Option (Entry Val)) : Time := heardAt h s.first b g - s.leads l

/-! Nothing else about it is any different on the way to another clock. -/
section
variable (s : St) (n : Clock)
@[simp] theorem St.onto_now : (s.onto n).now = s.now := rfl
@[simp] theorem St.onto_behind : (s.onto n).behind = s.behind := rfl
@[simp] theorem St.onto_back : (s.onto n).back = s.back := rfl
@[simp] theorem St.onto_warp : (s.onto n).warp = s.warp := rfl
@[simp] theorem St.onto_first : (s.onto n).first = s.first := rfl
@[simp] theorem St.onto_on : (s.onto n).on = n := rfl
@[simp] theorem St.onto_leads (l) : (s.onto n).leads l = s.leads l := rfl
@[simp] theorem St.onto_due (h b g l) : dueAt h (s.onto n) b g l = dueAt h s b g l := rfl
end

/-- Something for everyone would be in the past. -/
def St.early (s : St) : Prop := s.shift < s.back
instance (s : St) : Decidable s.early := inferInstanceAs (Decidable (_ < _))

/-- It is ahead, in a `time_warp`. -/
def St.isAhead (s : St) : Prop := s.back < s.shift
instance (s : St) : Decidable s.isAhead := inferInstanceAs (Decidable (_ < _))

/-- How far back from its own time it is. Less than nothing if it is ahead. -/
def St.looksBack (s : St) : Rat := s.back - s.shift

/-- The most beats back a `get` may look, and a hair for what was rounded on the way. -/
def St.most (s : St) : Rat := s.reach + 1 / 1000

/-- How many beats back it is on Link. -/
def St.beatsBack (h : Rat → Rat) (s : St) (g l : Option (Entry Val)) : Rat :=
  h (beatAt s.first (linesOf g) (s.now + s.leads l)) - h (beatAt s.first (linesOf g) (s.now + s.leads l - s.looksBack))

/-- A `get` that is an error, as any less than none back is. -/
def refused : Act Val Cfg := .get (Ask.of []) (-1)

/-- The BPM a cue came with. One from outside has none, and that is the session's. -/
def bpmOf : Option (Entry Val) → Option Per
  | some ⟨_, _, .cued _ p _⟩ => p
  | _ => none
/-- And the clock, if it had none. From outside it is Link. -/
def clockOf : Option (Entry Val) → Clock
  | some ⟨_, _, .cued _ _ n⟩ => n
  | _ => 0

/-- `x`, or nothing if it is less. A thread can be a hair past the bar line it is
on, and going to that is no step back. -/
def noLess (x : Rat) : Rat := if x ≤ 0 then 0 else x

/-- What a `link` waits on, and a `link_sync`. -/
def meetAddrs (n : Clock) (sync : Bool) : List Addr := [tempoOf n, leadAddr, barOf n] ++ if sync then playsOf n else []

/-- When its next sound would be heard, by the beat it is at if it is on Link. -/
def St.hears (h : Rat → Rat) (s : St) (g l : Option (Entry Val)) : Time :=
  match s.own with
  | none => heardAt h s.first s.beat g
  | some _ => s.out l

/-- A thread started by this one, at the moment it is at in a `time_warp`. -/
@[simp] def Cfg.starts (c : Cfg) (body : List Instr) : Act Val Cfg :=
  .spawn { prog := ⟨{ c.st with warp := none }, (c.st.warp.map Instr.begins).toList ++ body⟩ }

def Cfg.act (h : Rat → Rat) (c : Cfg) : Act Val Cfg :=
  match c.todo with
  | [] => .stop
  -- an error, and that is the end of the thread
  | .set a n :: _ => if c.st.early ∧ ¬ IsLoopCue a then .stop else .set a (.cued n c.st.own c.st.on) (c.st.shift - c.st.back)
  -- further back than the window, or ahead of now, is an error too
  | .get as :: _ =>
    match c.st.own with
    | some p => if c.st.looksBack * c.st.dens ≤ c.st.most * p.q then .get (Ask.of as) c.st.looksBack else refused
    -- how far back that is in beats is for the tempo to say
    | none => if c.st.looksBack ≤ 0 then .get (Ask.of as) c.st.looksBack else .get [tempoOf c.st.on] 0
  | .lookFrom _ _ :: _ => .get [leadAddr] 0
  | .lookBack as g l :: _ => if c.st.beatsBack h g l * c.st.dens ≤ c.st.most then .get (Ask.of as) c.st.looksBack else refused
  | .sync as :: _ | .syncBpm as :: _ => if c.st.warp.isSome then .stop else .sync as
  | .play _ :: _ => .get [leadAddr] 0
  | .sound _ _ :: _ => .get [warpAddr] 0
  | .sleep b :: _ =>
    match c.st.own, c.st.warp with
    | some p, none => .sleep (ownWake h p c.st b - c.st.now)
    | _, _ => .sleep 0
  | .useBpm _ :: _ => .sleep 0
  | .follow n :: _ => .get [tempoOf n] 0
  | .join _ :: _ => .get [leadAddr] 0
  | .useLead _ :: _ => .sleep 0
  -- for everyone, so ahead in a `time_warp` a thread is started there to do it
  | .setLead l :: _ => if c.st.early then .stop else if c.st.isAhead then c.starts [.setLead l] else .get [leadAddr] 0
  | .putLead l t :: _ => .set leadAddr (.lead l.q t) 0
  | .setTempo p :: _ => if c.st.early then .stop else if c.st.isAhead then c.starts [.setTempo p] else .get [barAddr] 0
  | .newTempo _ :: _ => .get [leadAddr] 0
  | .tempoFrom _ _ :: _ => .get [tempoAddr] 0
  | .density _ _ :: _ => .sleep 0
  | .dens _ :: _ => .sleep 0
  | .putTempo ls :: _ => .set tempoAddr (.tempo ls) 0
  | .inThread body :: _ => c.starts body
  | .timeWarp _ _ :: _ => .sleep 0
  | .unwarp _ _ _ :: _ => .sleep 0
  | .begins w :: _ =>
    match c.st.own with
    | some _ => .sleep (c.st.place + w - c.st.now)
    | none => .sleep 0
  | .heed _ :: _ => .get [startOf c.st.on] 0
  | .woken :: _ => .get [startOf c.st.on] 0
  | .toBeat _ :: _ => .get [tempoOf c.st.on] 0
  | .seek _ _ :: _ => .get [leadAddr] 0
  | .aim b g l :: _ => .syncTill c.st.minds (dueAt h c.st b g l)
  | .meet n _ _ :: _ => .get [tempoOf n] 0
  | .again _ _ :: _ => .get [tempoOf c.st.on] 0
  | .meetSync n _ _ _ :: _ => if c.st.warp.isSome then .stop else .get (playsOf n) 0
  | .awaitPlay _ _ :: _ => .sync (playsOf c.st.on)
  | .reckon _ _ _ :: _ => .get [tempoOf c.st.on] 0
  | .measure _ _ _ _ _ :: _ => .get [leadAddr] 0
  | .line _ _ _ _ _ _ :: _ => .get [barOf c.st.on] 0
  | .land _ _ sync b g l :: _ => .syncTill (meetAddrs c.st.on sync) (dueAt h c.st b g l)

def Cfg.step (h : Rat → Rat) (c : Cfg) (o : Option (Entry Val)) : Cfg :=
  match c.todo with
  | [] => c
  | .sync _ :: rest =>
    -- a cue is heard at its own time, so nothing is owed any more
    let st := { c.st with now := (o.map (·.key.time)).getD c.st.now, behind := 0, back := 0 }
    match c.st.own, c.st.warp with
    | _, some _ => ⟨c.st, rest⟩
    | none, none => ⟨st, .follow c.st.on :: rest⟩
    | some _, none => ⟨st, rest⟩
  | .syncBpm _ :: rest =>
    let st := { c.st with now := (o.map (·.key.time)).getD c.st.now, behind := 0, back := 0 }
    match bpmOf o, c.st.warp with
    | _, some _ => ⟨c.st, rest⟩
    | some p, none => ⟨{ st with own := some p }, rest⟩
    | none, none => ⟨st, .follow (clockOf o) :: rest⟩
  | .get as :: rest => ⟨c.st, if c.st.own.isNone ∧ 0 < c.st.looksBack then .lookFrom as o :: rest else rest⟩
  | .lookFrom as g :: rest => ⟨c.st, .lookBack as g o :: rest⟩
  | .density d body :: rest => ⟨{ c.st with dens := c.st.dens * d.q }, body ++ .dens c.st.dens :: rest⟩
  | .dens d :: rest => ⟨{ c.st with dens := d }, rest⟩
  | .play n :: rest => ⟨c.st, .sound n o :: rest⟩
  | .sleep b :: rest =>
    match c.st.own, c.st.warp with
    | some p, some w => ⟨{ c.st with warp := some (w + (ownWake h p c.st b - c.st.place)) }, rest⟩
    | some p, none =>
      let wake := ownWake h p c.st b
      ⟨{ c.st with now := slept c.st.now (wake - c.st.now), behind := lateness c.st.now wake,
                    back := stillBack (lateness c.st.now wake) c.st.back (wake - c.st.place) }, rest⟩
    | none, _ => ⟨c.st, .toBeat (h (c.st.beat + b / c.st.dens)) :: rest⟩
  | .timeWarp b body :: rest =>
    ⟨{ c.st with warp := some c.st.shift }, .sleep b :: body ++ .unwarp c.st.warp (if c.st.own.isNone then some (c.st.beat, c.st.got) else none) c.st.on :: rest⟩
  | .unwarp was beat on :: rest =>
    match c.st.own, beat with
    | some _, _ => ⟨{ c.st with warp := was }, rest⟩
    | none, some (b, got) => if c.st.on = on then ⟨{ c.st with warp := was, beat := b, got }, rest⟩ else ⟨{ c.st with warp := was }, .follow c.st.on :: rest⟩
    -- it went on Link, or another clock, in there
    | none, none => ⟨{ c.st with warp := was }, .follow c.st.on :: rest⟩
  | .begins w :: rest =>
    match c.st.own with
    | some _ =>
      let wake := c.st.place + w
      ⟨{ c.st with now := slept c.st.now (wake - c.st.now), behind := lateness c.st.now wake,
                    back := stillBack (lateness c.st.now wake) c.st.back w }, rest⟩
    | none => ⟨{ c.st with back := if c.st.back - w ≤ 0 then 0 else c.st.back - w }, .toBeat c.st.beat :: rest⟩
  | .useBpm per :: rest => ⟨{ c.st with own := some per }, rest⟩
  | .follow n :: rest => ⟨{ c.st with on := n }, .join o :: rest⟩
  | .join g :: rest =>
    ⟨{ c.st with own := none, beat := h (beatAt c.st.first (linesOf g) (c.st.out o)), since := c.st.now, got := c.st.leads o }, rest⟩
  | .useLead l :: rest => ⟨{ c.st with lead := l.map (·.q) }, rest⟩
  | .setLead l :: rest => ⟨c.st, if c.st.isAhead then rest else .putLead l (allHeard c.st.now o) :: rest⟩
  -- while a DAW sets the tempo it does nothing
  | .setTempo per :: rest => ⟨c.st, if ledOf o ∨ c.st.isAhead then rest else .newTempo per :: rest⟩
  -- from when all that has been sent has been heard
  | .newTempo per :: rest => ⟨c.st, .tempoFrom per (allHeard c.st.now o) :: rest⟩
  | .tempoFrom per from_ :: rest =>
    let b := h (beatAt c.st.first (linesOf o) from_)
    ⟨c.st, .putTempo (⟨heardAt h c.st.first b o, b, per⟩ :: linesOf o) :: rest⟩
  | .heed b :: rest => ⟨c.st, (if c.st.restarted o then c.st.rejoin else .toBeat b) :: rest⟩
  | .woken :: rest => ⟨c.st, if c.st.restarted o then c.st.rejoin :: rest else rest⟩
  | .toBeat b :: rest =>
    match c.st.warp with
    | some w => ⟨{ c.st with beat := b, warp := some (w + (heardAt h c.st.first b o - heardAt h c.st.first c.st.beat o)) }, rest⟩
    | none => ⟨c.st, .seek b o :: rest⟩
  | .seek b g :: rest => ⟨c.st, .aim b g o :: rest⟩
  | .aim b g l :: rest =>
    let till := dueAt h c.st b g l
    let behind := lateness c.st.now till
    match o with
    -- the tempo or the session's lead changed: look again
    | some e => ⟨{ c.st with now := after c.st.now till o, behind := 0, back := 0 }, c.st.goes b :: rest⟩
    | none => ⟨{ c.st with now := after c.st.now till o, beat := b, got := c.st.leads l,
                           behind, back := stillBack behind c.st.back
                             (heardAt h c.st.first b g - heardAt h c.st.first c.st.beat g) }, c.st.wakes ++ rest⟩
  | .meet n q ph :: rest => ⟨c.st.onto n, .measure q ph false (if (c.st.onto n).own.isNone then some c.st.beat else none) o :: rest⟩
  | .again q ph :: rest => ⟨c.st, .measure q ph false none o :: rest⟩
  | .meetSync n q ph first :: rest =>
    if c.st.warp.isSome then ⟨c.st, rest⟩ else
    if stoppedOf o then ⟨c.st.onto n, .awaitPlay q ph :: rest⟩ else
    -- as in `Tempo.lean`: the bar line the DAW started on still counts
    match startedOf c.st.now o, first, (c.st.onto n).own with
    | some b, _, _ => ⟨c.st.onto n, .reckon q ph (some b) :: rest⟩
    | none, true, none => ⟨c.st.onto n, .reckon q ph (some c.st.beat) :: rest⟩
    | none, _, _ => ⟨c.st.onto n, .reckon q ph none :: rest⟩
  | .awaitPlay q ph :: rest =>
    ⟨{ c.st with now := (o.map (·.key.time)).getD c.st.now, behind := 0, back := 0 }, .meetSync c.st.on q ph false :: rest⟩
  | .reckon q ph b :: rest => ⟨c.st, .measure q ph true b o :: rest⟩
  | .measure q ph sync b g :: rest => ⟨c.st, .line q ph sync (b.getD (h (beatAt c.st.first (linesOf g) (c.st.out o)))) g o :: rest⟩
  | .line q ph sync b g l :: rest =>
    let bar := barFrom h q.q ph (shiftOf o) b
    match c.st.warp with
    | some w => ⟨{ c.st with own := none, beat := bar, grid := (q, ph),
                             warp := some (w + noLess (heardAt h c.st.first bar g - heardAt h c.st.first b g)) }, rest⟩
    | none => ⟨c.st, .land q ph sync bar g l :: rest⟩
  | .land q ph sync b g l :: rest =>
    let till := dueAt h c.st b g l
    let behind := lateness c.st.now till
    match o with
    -- the tempo or the lead changed, or the playhead jumped, or the DAW stopped
    | some e => ⟨{ c.st with now := after c.st.now till o, behind := 0, back := 0 },
                 (if sync then .meetSync c.st.on q ph false else .again q ph) :: rest⟩
    | none => ⟨{ c.st with now := after c.st.now till o, own := none, beat := b,
                           grid := (q, ph), since := after c.st.now till o, got := c.st.leads l,
                           behind, back := stillBack behind c.st.back (noLess (heardAt h c.st.first b g - c.st.hears h g l)) }, rest⟩
  | _ :: rest => ⟨c.st, rest⟩

def Cfg.walk (h : Rat → Rat) (c : Cfg) (seen : Seen Val) : Cfg := seen.foldl (Cfg.step h) c

/-- The language. -/
def eval (h : Rat → Rat) : List Nat → Cfg → Seen Val → Act Val Cfg := fun _ c seen => (c.walk h seen).act h

/-- Each note and when it is heard. -/
def Cfg.sounds (h : Rat → Rat) (c : Cfg) : Seen Val → List (Time × Nat)
  | [] => []
  | o :: seen =>
    (match c.todo with
      | .sound n l :: _ => [(c.st.plays l + warpOf o, n)]
      | _ => []) ++ (c.step h o).sounds h seen

variable {h : Rat → Rat}

theorem walk_snoc (c : Cfg) (seen : Seen Val) (o : Option (Entry Val)) : c.walk h (seen ++ [o]) = (c.walk h seen).step h o := by
  simp [Cfg.walk]

/-! ## A thread is never wrong about the time -/

theorem steps (h : Rat → Rat) : Tempo.Steps (Cfg.act h) (Cfg.step h) (Cfg.walk h) (·.st.now) where
  nil _ := rfl
  snoc := walk_snoc
  time c o := by
    obtain ⟨⟨now, beat, own, lead, behind, back, warp, first, dens, reach, on, rejoins, grid, since, got⟩, todo⟩ := c
    cases todo with
    | nil => rfl
    | cons i rest =>
      cases i
      case set a n =>
        simp only [Cfg.step, Cfg.act]
        split <;> rfl
      case get as =>
        cases own <;> simp only [Cfg.step, Cfg.act, refused] <;> split <;> rfl
      case lookBack as g l => simp only [Cfg.step, Cfg.act, refused]; split <;> rfl
      case setLead l => simp only [Cfg.step, Cfg.act]; repeat' split
                        all_goals rfl
      case setTempo l => simp only [Cfg.step, Cfg.act]; repeat' split
                         all_goals rfl
      case syncBpm as =>
        cases warp <;> cases o with
        | none => simp [Cfg.step, Cfg.act, Tempo.told, after, slept, bpmOf]
        | some e => obtain ⟨a, k, v⟩ := e; rcases v with n | ⟨n, _ | p⟩ | _ | _ | _ | _ | _ <;> simp [Cfg.step, Cfg.act, Tempo.told, after, slept, bpmOf]
      case meetSync n q ph first =>
        cases warp with
        | some w => rfl
        | none =>
          simp only [Cfg.step, Cfg.act, Option.isSome_none, Bool.false_eq_true, if_false]
          split
          · simp [Tempo.told, slept]
          · split <;> simp [Tempo.told, slept]
      case unwarp was beat n => cases beat <;> cases own <;> simp [Cfg.step, Cfg.act, Tempo.told, slept] <;> split <;> rfl
      all_goals (cases own <;> cases warp <;> cases o <;> simp [Cfg.step, Cfg.act, Tempo.told, after, slept])
  child c s hact := by
    have : s.prog.st.now = c.st.now := by
      unfold Cfg.act Cfg.starts at hact
      repeat' split at hact
      all_goals first | (cases hact; rfl) | cases hact
    simp only [this]

abbrev InStep (h : Rat → Rat) : Thread Val Cfg → Prop := Tempo.Clocked (Cfg.act h) (Cfg.walk h) (·.st.now)

theorem clock_right {s s' : Sys Val Cfg} {ks : List Key} (hr : Run s ks s') (hl : s.lang = eval h)
    (H : ∀ th ∈ s.threads, InStep h th) : ∀ th ∈ s'.threads, InStep h th := Tempo.Clocked.run (steps h) hr hl H

/-- **`set_link_bpm!` and `set_sched_ahead_time!` ahead in a `time_warp` are for
then.** Each is just what a thread started there to do it is, and everything
proved of one of those holds of it. -/
theorem ahead_is_for_then {st : St} (ha : st.isAhead) (i : Instr) (hi : (∃ p, i = .setTempo p) ∨ ∃ l, i = .setLead l)
    (rest : List Instr) :
    let c : Cfg := ⟨st, i :: rest⟩
    let c' : Cfg := ⟨st, .inThread [i] :: rest⟩
    c.act h = c'.act h ∧ c.step h none = c'.step h none := by
  have he : ¬ st.early := by
    show ¬ st.shift < st.back
    have : st.back < st.shift := ha
    grind
  rcases hi with ⟨p, rfl⟩ | ⟨l, rfl⟩ <;> simp [Cfg.act, Cfg.step, he, ha]

/-! ## Theorem 30: at its own BPMs, every sleep counts, whichever way it goes -/

/-- What a thread at its own BPMs may do between two moments. Not wait, and not
go on Link. -/
def Own : Instr → Prop
  | .sleep _ | .set .. | .get _ | .play _ | .sound .. | .inThread _ | .useBpm _ | .useLead _ | .dens _ => True
  | _ => False

/-- How long that takes at a density of `d`: less than nothing if it goes back
further than on. -/
def takes : Per → Rat → List Instr → Rat
  | _, _, [] => 0
  | p, d, .sleep b :: is => b / d * p.q + takes p d is
  | _, d, .useBpm p :: is => takes p d is
  | p, _, .dens d :: is => takes p d is
  | p, d, _ :: is => takes p d is

/-- How many things it sees on the way. -/
def looks : List Instr → Nat
  | [] => 0
  | .play _ :: is => 2 + looks is
  | _ :: is => 1 + looks is

/-- **No sleep is lost, and no thread goes back.** After any mix of these, a
thread's place is exactly the sum of its sleeps on. Its own time never went back,
and it has no more than that time to make up. A note then is heard at its place,
and its schedule-ahead. -/
theorem every_sleep_counts (rest : List Instr) (is : List Instr) : ∀ (p : Per) (c : Cfg) (obs : Seen Val),
    c.todo = is ++ rest → (∀ i ∈ is, Own i) → c.st.own = some p → 0 ≤ c.st.behind → obs.length = looks is →
    (c.walk exact obs).st.place = c.st.place + takes p c.st.dens is ∧ c.st.now ≤ (c.walk exact obs).st.now ∧
      0 ≤ (c.walk exact obs).st.behind ∧ (c.walk exact obs).todo = rest ∧
      (c.st.warp.isSome → (c.walk exact obs).st.now = c.st.now ∧ (c.walk exact obs).st.behind = c.st.behind) := by
  induction is with
  | nil =>
    intro p c obs h1 _ h3 h5 h4
    rw [List.length_eq_zero_iff.mp h4]
    exact ⟨by simp only [Cfg.walk, List.foldl_nil, takes]; time_arith, Time.le_refl _, h5, h1, fun _ => ⟨rfl, rfl⟩⟩
  | cons i is ih =>
    intro p c obs h1 h2 h3 h5 h4
    have hi := h2 i List.mem_cons_self
    have his : ∀ j ∈ is, Own j := fun j hj => h2 j (List.mem_cons_of_mem _ hj)
    obtain ⟨⟨now, beat, own, lead, behind, back, warp, first, dens, reach, on, rejoins, grid, since, got⟩, todo⟩ := c
    simp only at h1 h3 h5
    subst h1; subst h3
    cases obs with
    | nil => cases i <;> simp [looks] at h4 <;> omega
    | cons o obs =>
      cases i <;> simp only [Own] at hi
      case sleep b =>
        have h6 : obs.length = looks is := by simp only [looks, List.length_cons] at h4; omega
        have wake : ownWake exact p ⟨now, beat, some p, lead, behind, back, warp, first, dens, reach, on, rejoins, grid, since, got⟩ b = now - behind + warp.getD 0 + b / dens * p.q := by
          simp only [ownWake, exact, St.place, St.shift]
          split
          · rename_i h0; rw [h0, show (0 : Rat) / dens = 0 by grind]; time_arith
          · rfl
        have := ih p (Cfg.step exact ⟨⟨now, beat, some p, lead, behind, back, warp, first, dens, reach, on, rejoins, grid, since, got⟩, .sleep b :: (is ++ rest)⟩ o) obs
          (by cases warp <;> rfl) his (by cases warp <;> rfl)
          (by
            cases warp with
            | some w => exact h5
            | none => simp only [Cfg.step, lateness]; split <;> time_arith) h6
        obtain ⟨a1, a2, a3, a4, a5⟩ := this
        cases warp with
        | some w =>
          obtain ⟨b1, b2⟩ := a5 rfl
          refine ⟨a1.trans ?_, a2, a3, a4, fun _ => ⟨b1, b2⟩⟩
          simp only [Cfg.step, takes, wake, St.place, St.shift, Option.getD_some]
          time_arith
        | none =>
          refine ⟨a1.trans ?_, Time.le_trans ?_ a2, a3, a4, fun h => by simp at h⟩
          · simp only [Cfg.step, takes, wake, St.place, St.shift, slept, lateness, Option.getD_none]
            generalize b / dens * p.q = x
            split <;> split <;> time_arith
          · simp only [Cfg.step, wake, slept, Option.getD_none]
            generalize b / dens * p.q = x
            split <;> time_arith
      case useBpm q =>
        exact ih q (Cfg.step exact ⟨⟨now, beat, some p, lead, behind, back, warp, first, dens, reach, on, rejoins, grid, since, got⟩, .useBpm q :: (is ++ rest)⟩ o) obs rfl his rfl h5
          (by simp only [looks, List.length_cons] at h4; omega)
      case dens d =>
        exact ih p (Cfg.step exact ⟨⟨now, beat, some p, lead, behind, back, warp, first, dens, reach, on, rejoins, grid, since, got⟩, .dens d :: (is ++ rest)⟩ o) obs rfl his rfl h5
          (by simp only [looks, List.length_cons] at h4; omega)
      case play n =>
        cases obs with
        | nil => simp only [looks, List.length_cons, List.length_nil] at h4; omega
        | cons o' obs =>
          exact ih p ⟨⟨now, beat, some p, lead, behind, back, warp, first, dens, reach, on, rejoins, grid, since, got⟩, is ++ rest⟩ obs rfl his rfl h5
            (by simp only [looks, List.length_cons] at h4; omega)
      all_goals
        have h6 : obs.length = looks is := by simp only [looks, List.length_cons] at h4; omega
        exact ih p ⟨⟨now, beat, some p, _, behind, back, warp, first, dens, reach, on, rejoins, grid, since, got⟩, is ++ rest⟩ obs rfl his rfl h5 h6

/-- **It can `set` exactly when it is as far on as it has ever been.** `top` is the
furthest it had got, and no sleep loses track of it: a `set` is an error just
when the thread is short of that. -/
theorem back_is_how_far (p : Per) (st : St) (b : Rat) (rest : List Instr) (o : Option (Entry Val)) (hp : st.own = some p) (hn : st.warp = none)
    (h0 : 0 ≤ st.back) (h1 : st.back ≤ st.behind) :
    let st' := (Cfg.step h ⟨st, .sleep b :: rest⟩ o).st
    let top := st.place + st.back
    st'.place + st'.back = (if top ≤ st'.place then st'.place else top) ∧ 0 ≤ st'.back ∧ st'.back ≤ st'.behind := by
  simp only [Cfg.step, hp, hn, St.place, St.shift, Option.getD_none, slept, lateness, stillBack]
  generalize ownWake h p st b = wake
  refine ⟨?_, ?_, ?_⟩ <;> grind

/-- **And on Link**, going by when each beat is heard. Take a thread that is on
its beat, with the lead it has now, as it gets to beat `b`. `top` is the furthest
it had got. -/
theorem back_is_how_far_on_link (st : St) (b : Rat) (g l : Option (Entry Val)) (rest : List Instr)
    (hn : st.warp = none) (h0 : 0 ≤ st.back) (h1 : st.back ≤ st.behind)
    (hon : st.out l = heardAt h st.first st.beat g) :
    let st' := (Cfg.step h ⟨st, .aim b g l :: rest⟩ none).st
    let top := heardAt h st.first st.beat g + st.back
    let there := heardAt h st.first b g
    there + st'.back = (if top ≤ there then there else top) ∧ 0 ≤ st'.back ∧ st'.back ≤ st'.behind := by
  simp only [St.out, St.shift, hn, Option.getD_none] at hon
  simp only [Cfg.step, dueAt, lateness, stillBack]
  refine ⟨?_, ?_, ?_⟩ <;> grind

/-! ## Theorem 31: on Link, every note is on its beat -/

/-- What is so once a thread on Link has got to beat `b`, at `D`. It went to
sleep in the state `st`, and the tempo and the lead it last read are `g` and `l`. -/
structure OnBeat (h : Rat → Rat) (S : Store Val) (k : Key) (st : St) (b : Rat) (g l : Option (Entry Val)) (st' : St) : Prop where
  beat  : st'.beat = b
  later : k.time ≤ st'.now
  owed  : 0 ≤ st'.behind
  /-- Its sounds are heard when beat `b` is, by the tempo it read. -/
  heard : st'.now + st.leads l - st'.behind = heardAt h st.first b g
  /-- That is the tempo as it is when it wakes, out of every one in the finished
  Time State, and so is the lead. -/
  waited : k.time < st'.now → Into S [tempoOf st.on] st'.now g ∧ Into S [leadAddr] st'.now l
  not   : k.time = st'.now → g = S.get [tempoOf st.on] k
  got   : st'.got = st.leads l

theorem on_its_beat {s₀ s₁ s₂ s₃ : Sys Val Cfg} {k₀ k₁ k₂ : List Key} (hw : s₀.WellFormed)
    (hr₀ : Run s₀ k₀ s₁) (hr₁ : Run s₁ k₁ s₂) (hr₂ : Run s₂ k₂ s₃) (hl : s₁.lang = eval h)
    (hc : ∀ th ∈ s₁.threads, InStep h th)
    {th th' : Thread Val Cfg} {b : Rat} {rest : List Instr} (hth : th ∈ s₁.threads) (hrun : th.status = .running)
    (htodo : (th.prog.walk h th.seen).todo = .toBeat b :: rest) (hn : (th.prog.walk h th.seen).st.warp = none)
    (hth' : th' ∈ s₂.threads) (hp : th'.path = th.path) (hrun' : th'.status = .running)
    {g l : Option (Entry Val)} (hseen : th'.seen = th.seen ++ [g] ++ [l] ++ [none]) :
    (th'.prog.walk h th'.seen).todo = (th.prog.walk h th.seen).st.wakes ++ rest ∧ (th'.prog.walk h th'.seen).st.now = th'.time ∧
    OnBeat h s₃.store th.key (th.prog.walk h th.seen).st b g l (th'.prog.walk h th'.seen).st := by
  obtain ⟨⟨c₁, K₁⟩, _⟩ := hw.inv.run hr₀
  obtain ⟨⟨c₂, K₂⟩, _⟩ := K₁.run hr₁
  obtain ⟨⟨c₃, K₃⟩, _⟩ := K₂.run hr₂
  obtain ⟨hal, hwr⟩ := hr₁.alone K₁ (fun x hx => K₃.reads x (hr₂.reads_grow x hx)) th hth th' hth' hp
  have hW : 0 ≤ s₁.window := by rw [hr₀.store_grows.2.2]; exact hw.window
  have hprog : th'.prog = th.prog := hal.seen.2.1
  have hnow := (hc th hth).now
  have hnow' := (clock_right hr₁ hl hc th' hth').now
  change (th.prog.walk h th.seen).st.now = th.time at hnow
  change (th'.prog.walk h th'.seen).st.now = th'.time at hnow'
  generalize hcd : th.prog.walk h th.seen = c at *
  have e1 : ∀ o, th.prog.walk h (th.seen ++ [o]) = ⟨c.st, .seek b o :: rest⟩ := fun o => by
    rw [walk_snoc, hcd]; simp only [Cfg.step, htodo, hn]
  have e2 : ∀ o o', th.prog.walk h (th.seen ++ [o] ++ [o']) = ⟨c.st, .aim b o o' :: rest⟩ := fun o o' => by
    rw [walk_snoc, e1]; rfl
  have e3 : th'.prog.walk h th'.seen = Cfg.step h ⟨c.st, .aim b g l :: rest⟩ none := by
    rw [hprog, hseen, walk_snoc, e2]
  have l1 : eval h th.path th.prog th.seen = .get [tempoOf c.st.on] 0 := by
    show (th.prog.walk h th.seen).act h = _; rw [hcd]; simp only [Cfg.act, htodo]
  have l2 : ∀ o, eval h th.path th.prog (th.seen ++ [o]) = .get [leadAddr] 0 := fun o => by
    show (th.prog.walk h (th.seen ++ [o])).act h = _; rw [e1]; rfl
  have l3 : ∀ o o', eval h th.path th.prog (th.seen ++ [o] ++ [o']) =
      .syncTill c.st.minds (dueAt h c.st b o o') := fun o o' => by
    show (th.prog.walk h (th.seen ++ [o] ++ [o'])).act h = _; rw [e2]; rfl
  -- it wrote nothing on the way
  have hown : ∀ e ∈ s₃.store, e.addr ∈ c.st.minds → e.key.step.thread = th.path → e.key.step.n < th.n ∨ th'.n ≤ e.key.step.n := by
    intro e he hea hpath
    obtain ⟨x', hx', hxp'⟩ := hr₂.still_there K₂ th' hth'
    rcases (hr₂.alone K₂ K₃.reads th' hth' x' hx' hxp').2 e he (hpath.trans hp.symm) with h | ⟨X, h1, _, _, _, h2⟩
    · rcases hwr e h hpath with h | ⟨X, hX1, hX2, hX3, ⟨a, v, d, hX4⟩, hX5⟩
      · exact Or.inl (K₁.fresh e h th hth hpath)
      · right
        obtain ⟨p1, p2, ⟨r, hr⟩⟩ := hX1.seen
        have p3 := hX2.seen.2.2
        rw [p1, p2, hl, ← hr] at hX4
        rw [← hr, hseen] at p3
        simp only [List.append_assoc, List.prefix_append_right_inj, List.cons_append, List.nil_append] at p3
        match r, p3 with
        | [], _ => rw [List.append_nil, l1] at hX4; cases hX4
        | [x], _ => rw [l2] at hX4; cases hX4
        | [x, y], _ =>
          rw [show th.seen ++ [x, y] = th.seen ++ [x] ++ [y] by simp, l3] at hX4; cases hX4
        | x :: y :: z :: r, p3 =>
          rw [hX2.same hX3 hrun' (by rw [← hr, hseen]; simp), hX5]; exact Nat.le_refl _
    · right; rw [h2]; exact h1.n_le
  rw [hl] at hal
  obtain ⟨htime, hinto⟩ := looks_land (m := 2) (asks := fun | 0 => [tempoOf c.st.on] | _ => [leadAddr])
    (due := dueAt h c.st b g l) (sn := [g, l]) K₃.keys hW hal hrun hrun'
    (fun i hi x hx => match i, hi with
      | 0, _ => by simp only [List.mem_singleton] at hx; subst hx; simp [St.minds]
      | 1, _ => by simp only [List.mem_singleton] at hx; subst hx; simp [St.minds])
    (fun i hi => match i, hi with
      | 0, _ => by simpa using l1
      | 1, _ => by simpa using l2 g)
    (by have := l3 g l; simpa using this)
    rfl (by rw [hseen]; simp) (fun k hk => ⟨((K₁.placed th hth).last k hk).1, (K₁.placed th hth).last_lt hk⟩) hown
  -- what it read first
  have hg : g = s₃.store.get [tempoOf c.st.on] th.key := by
    rcases hal.inv with h' | ⟨_, _, _, _, he, hal⟩
    · have := congrArg (fun x => x.seen.length) h'; simp [hseen] at this
    simp only [Thread.effect, Thread.look_any, hrun, l1, Rat.le_refl, hW, and_self, if_true, Option.some.injEq, Prod.mk.injEq] at he
    obtain ⟨rfl, _⟩ := he
    have hgk : th.getKey 0 = th.key := by simp only [Thread.getKey, Thread.key]; congr 1; time_arith
    obtain ⟨q, hq⟩ := hal.seen.2.2
    simp only [hseen, List.append_assoc, List.append_cancel_left_eq, List.cons_append, List.nil_append, List.cons.injEq] at hq
    rw [← hq.1, hgk]
  have hk : th.key.time = th.time := rfl
  refine ⟨by rw [e3]; rfl, hnow', ?_⟩
  rw [e3] at hnow' ⊢
  simp only [Cfg.step] at hnow' ⊢
  refine ⟨rfl, ?_, ?_, ?_, ?_, fun _ => hg, rfl⟩
  · rw [hk, hnow', htime]; split <;> time_arith
  · simp only [lateness]; split <;> time_arith
  · have hd : dueAt h c.st b g l = heardAt h c.st.first b g - c.st.leads l := rfl
    simp only [after, lateness, hnow]
    rw [hd]
    split <;> time_arith
  · simp only [hk, hnow']
    intro hlt
    exact ⟨hinto _ hlt (Time.le_refl _) 0 (by simp), hinto _ hlt (Time.le_refl _) 1 (by simp)⟩

/-- **A new schedule-ahead leaves the beat where it is.** Once a thread on Link has
got to beat `b`, what it plays there is heard when `b` is, whatever its lead or the
session's is changed to before it plays. Unless that is nothing, which is real time,
and now. -/
theorem new_lead_same_beat {S : Store Val} {k : Key} {st st' : St} {b : Rat} {g l : Option (Entry Val)}
    (H : OnBeat h S k st b g l st') (hown : st'.own = none) (hw : st'.warp = none)
    (lead : Option Rat) (l' : Option (Entry Val)) (hl : ({ st' with lead } : St).leads l' ≠ 0) :
    ({ st' with lead } : St).plays l' = heardAt h st.first b g := by
  rw [← H.heard, St.plays, if_pos ⟨by simp [hown], hl⟩]
  simp only [St.shift, hw, H.got, Option.getD_none]
  time_arith

/-! ## Theorem 32: and no later change moves it -/

/-- The rule for a tempo change: it may move only the beats heard after `A` of its
key, by when everything sent before it has been heard. `Tempo.Spares` is this for
one schedule-ahead throughout. -/
def SparesTill {V : Type} (S : Store V) (tempo : List Addr) (beatTime : Option (Entry V) → Time) (A : Key → Time) : Prop :=
  ∀ e ∈ S, e.addr ∈ tempo →
    beatTime (some e) = beatTime (S.get tempo e.key) ∨
    (A e.key < beatTime (some e) ∧ A e.key < beatTime (S.get tempo e.key))

/-- When everything sent before `k` has been heard. -/
def heardBy (S : Store Val) (k : Key) : Time := allHeard k.time (S.get [leadAddr] k)

/-- The rule for a schedule-ahead: it says no less than when all that was sent
before it has been heard. -/
def LeadsKept (S : Store Val) : Prop :=
  ∀ e ∈ S, e.addr = leadAddr → heardBy S e.key ≤ setAt (some e)

/-- A tempo or a schedule-ahead a look at `k` finds is still there later, or one
set since is. -/
theorem get_later {V : Type} {S : Store V} {as : List Addr} (hu : KeysUnique S) {k k' : Key} (hk : k ≤ k') :
    S.get as k' = S.get as k ∨ ∃ p ∈ S, p.addr ∈ as ∧ ¬ p.key < k ∧ p.key < k' ∧ S.get as k' = some p := by
  cases hp : S.get as k' with
  | none =>
    left
    exact (get_any_none_iff.mpr fun x hx hxa hlt => get_any_none_iff.mp hp x hx hxa (Key.lt_of_lt_of_le hlt hk)).symm
  | some p =>
    obtain ⟨h1, h2, h3, h4⟩ := get_any_mem hp
    by_cases h : p.key < k
    · left
      exact ((get_any_eq_some_iff hu).mpr ⟨h1, h2, h, fun x hx hxa hlt => h4 x hx hxa (Key.lt_of_lt_of_le hlt hk)⟩).symm
    · exact Or.inr ⟨p, h1, h2, h, h3, rfl⟩

theorem allHeard_mono {t t' : Time} (h : t ≤ t') (l : Option (Entry Val)) : allHeard t l ≤ allHeard t' l := by
  simp only [allHeard, later]; grind

theorem le_allHeard (t : Time) (l : Option (Entry Val)) : t + ahead ≤ allHeard t l ∧ t + leadOf l ≤ allHeard t l ∧ setAt l ≤ allHeard t l := by
  simp only [allHeard, later]; grind

/-- **When everything sent has been heard never goes back**, however the
schedule-ahead is changed. -/
theorem reach_mono {S : Store Val} (hu : KeysUnique S) (hL : LeadsKept S) {k : Key} :
    ∀ n, ∀ k', k ≤ k' → (S.filter (fun x => decide (x.key < k'))).length = n → heardBy S k ≤ heardBy S k' := by
  intro n
  induction n using Nat.strongRecOn with
  | ind n ih =>
    intro k' hk hn
    rcases get_later (as := [leadAddr]) hu hk with h | ⟨p, h1, h2, h3, h4, h5⟩
    · simp only [heardBy, h]; exact allHeard_mono (Key.time_le_of_le hk) _
    · have a := ih _ (hn ▸ count_lt h1 h4) p.key (Key.not_lt.mp h3) rfl
      have b := hL p h1 (List.mem_singleton.mp h2)
      have c := (le_allHeard k'.time (some p)).2.2
      simp only [heardBy, h5] at a b ⊢
      exact Time.le_trans a (Time.le_trans b c)

/-- A beat heard by `A` of every tempo change from `k` on isn't moved by one. -/
theorem settled_from {V : Type} {S : Store V} {tempo : List Addr} {beatTime : Option (Entry V) → Time} {A : Key → Time} (hu : KeysUnique S)
    (hS : SparesTill S tempo beatTime A) {k : Key} (hX : ∀ k', k ≤ k' → beatTime (S.get tempo k) ≤ A k') :
    ∀ n, ∀ e ∈ S, e.addr ∈ tempo → ¬ e.key < k → (S.filter (fun x => decide (x.key < e.key))).length = n →
      beatTime (some e) = beatTime (S.get tempo k) := by
  intro n
  induction n using Nat.strongRecOn with
  | ind n ih =>
    intro e heS hea hk hn
    have hle := Key.not_lt.mp hk
    have hprev : beatTime (S.get tempo e.key) = beatTime (S.get tempo k) := by
      rcases get_later (as := tempo) hu hle with h | ⟨p, h1, h2, h3, h4, h5⟩
      · rw [h]
      · rw [h5]; exact ih _ (hn ▸ count_lt h1 h4) p h1 h2 h3 rfl
    rcases hS e heS hea with h | ⟨_, h⟩
    · exact h.trans hprev
    · rw [hprev] at h
      have := hX _ hle
      time_arith

/-- And so none that a later look finds. -/
theorem settled_get {V : Type} {S : Store V} {tempo : List Addr} {beatTime : Option (Entry V) → Time} {A : Key → Time} (hu : KeysUnique S)
    (hS : SparesTill S tempo beatTime A) {k k' : Key} (hX : ∀ k', k ≤ k' → beatTime (S.get tempo k) ≤ A k') (hk : k ≤ k') :
    beatTime (S.get tempo k') = beatTime (S.get tempo k) := by
  rcases get_later (as := tempo) hu hk with h | ⟨p, h1, h2, h3, _, h5⟩
  · rw [h]
  · rw [h5]; exact settled_from hu hS hX _ p h1 h2 h3 rfl

/-- The least key at a time, before everything there. -/
theorem into_get {S : Store Val} {as : List Addr} {T : Time} {g : Option (Entry Val)} (hu : KeysUnique S) (hg : Into S as T g) {k : Key}
    (hk : k.time = T) (first : ∀ e ∈ S, e.key.time = T → ¬ e.key < k) : S.get as k = g := by
  have lt : ∀ e ∈ S, e.key < k ↔ e.key.time < T := fun e he => by
    refine ⟨fun h => ?_, fun h => Key.lt_of_time_lt (hk ▸ h)⟩
    rcases Time.lt_or_eq_of_le (Key.time_le_of_lt h) with h' | h'
    · exact hk ▸ h'
    · exact absurd h (first e he (h'.trans hk))
  cases g with
  | none => exact get_any_none_iff.mpr fun x hx hxa h => Time.not_lt.mpr (hg x hx hxa) ((lt x hx).mp h)
  | some g =>
    obtain ⟨h1, h2, h3, h4⟩ := hg
    exact (get_any_eq_some_iff hu).mpr ⟨h1, h2, (lt g h1).mpr h3, fun x hx hxa h => h4 x hx hxa ((lt x hx).mp h)⟩

/-- `set_sched_ahead_time!` moves no thread, and it is over in two steps. So
theorem 30 goes for what is on either side of one. -/
theorem setLead_moves_nothing (h : Rat → Rat) (st : St) (l : Len) (rest : List Instr) (o o' : Option (Entry Val)) :
    let c := (⟨st, .setLead l :: rest⟩ : Cfg).step h o
    c.st = st ∧ (c.todo = rest ∨ c.step h o' = ⟨st, rest⟩) := by
  simp only [Cfg.step]
  split
  · exact ⟨trivial, .inl rfl⟩
  · exact ⟨trivial, .inr rfl⟩

/-- `set_sched_ahead_time!` keeps the rule for one. -/
theorem setLead_keeps (h : Rat → Rat) (st : St) (l : Len) (rest : List Instr) (o : Option (Entry Val)) (ha : ¬ st.isAhead) :
    ((⟨st, .setLead l :: rest⟩ : Cfg).step h o).todo = .putLead l (allHeard st.now o) :: rest := by
  simp only [Cfg.step, if_neg ha]

/-- And `set_link_bpm!` keeps the one for a tempo. A beat is heard when it was
before the change, unless both are after everything sent by then has been heard. -/
theorem tempoFrom_spares {h : Rat → Rat} (hh : Tempo.Holds h) (c : Cfg) (o : Option (Entry Val)) (per : Per) (from_ : Time) (rest : List Instr)
    (H : c.todo = .tempoFrom per from_ :: rest) (hj : Tempo.Joined c.st.first (linesOf o)) :
    ∃ ls, (c.step h o).todo = .putTempo ls :: rest ∧ Tempo.Joined c.st.first ls ∧
      ∀ b, h (Tempo.timeAt c.st.first ls b) = h (Tempo.timeAt c.st.first (linesOf o) b) ∨
        (from_ < h (Tempo.timeAt c.st.first ls b) ∧ from_ < h (Tempo.timeAt c.st.first (linesOf o) b)) := by
  have := Tempo.setTempo_spares (h := h) hh ⟨{ now := from_ - ahead, first := c.st.first }, .setTempo per :: rest'⟩ o per rest' rfl hj
  obtain ⟨ls, h1, h2, h3⟩ := this
  have e : from_ - ahead + ahead = from_ := by time_arith
  simp only [e] at h3
  refine ⟨ls, ?_, h2, h3⟩
  simp only [Tempo.Cfg.step, e, List.cons.injEq, Tempo.Instr.putTempo.injEq, and_true] at h1
  simp only [Cfg.step, H, h1]
where rest' : List Tempo.Instr := []

/-- **Everyone plays a beat at the same time, whatever their schedule-ahead and
however they slept to it.** Take a thread that has got to beat `b`, as in
`on_its_beat`, and whose sounds are no further ahead than the session's
schedule-ahead then, or than it began with. They are heard when beat `b` is by the
tempo as it stands at any later key. That is so however `set_link_bpm!` and
`set_sched_ahead_time!` are mixed.

A sound of a thread with a longer schedule-ahead of its own has gone out before a
change that could move it is known. It is where the tempo was then. -/
theorem same_beat_for_all {S : Store Val} {k : Key} {st st' : St} {b : Rat} {g l : Option (Entry Val)} (hu : KeysUnique S)
    (H : OnBeat h S k st b g l st') (hS : SparesTill S [tempoOf st.on] (heardAt h st.first b) (heardBy S)) (hL : LeadsKept S)
    -- `d` is its key as it wakes
    {d : Key} (hd : d.time = st'.now) (woke : k.time < st'.now → ∀ e ∈ S, e.key.time = st'.now → ¬ e.key < d) (slept_ : k.time = st'.now → d = k)
    (near : st.leads l - st'.behind ≤ ahead ∨ st.leads l - st'.behind ≤ leadOf (S.get [leadAddr] d))
    {k' : Key} (hk : d ≤ k') :
    st'.now + st.leads l - st'.behind = heardAt h st.first b (S.get [tempoOf st.on] k') := by
  have hg : S.get [tempoOf st.on] d = g := by
    rcases Time.lt_or_eq_of_le H.later with hlt | heq
    · exact into_get hu (H.waited hlt).1 hd (woke hlt)
    · rw [slept_ heq]; exact (H.not heq).symm
  have hX : heardAt h st.first b g ≤ heardBy S d := by
    rw [← H.heard]
    obtain ⟨h1, h2, _⟩ := le_allHeard d.time (S.get [leadAddr] d)
    simp only [heardBy]
    rw [hd] at h1 h2 ⊢
    rcases near with n | n <;> time_arith
  rw [H.heard, settled_get hu hS (fun k₁ h₁ => by rw [hg]; exact Time.le_trans hX (reach_mono hu hL _ k₁ h₁ rfl)) hk, hg]

/-- **And it is seldom late.** Take a thread that was on beat `b₀` with the lead it
has now, no more than the session's then or than it began with, and sleeps on from
there. While changes keep the rules and the lines of the tempo join up, it wakes in
time to play. -/
theorem never_late {S : Store Val} {k k' : Key} {p : Per} {b₀ b L : Rat} (hu : KeysUnique S)
    (hS : SparesTill S [tempoAddr] (heardAt exact p b₀) (heardBy S)) (hK : LeadsKept S) (hj : Tempo.Joined p (linesOf (S.get [tempoAddr] k')))
    (hL : L ≤ ahead ∨ L ≤ leadOf (S.get [leadAddr] k)) (at₀ : k.time + L = heardAt exact p b₀ (S.get [tempoAddr] k)) (hk : k ≤ k') (hb : b₀ ≤ b) :
    k.time + L ≤ heardAt exact p b (S.get [tempoAddr] k') := by
  have hX : heardAt exact p b₀ (S.get [tempoAddr] k) ≤ heardBy S k := by
    rw [← at₀]
    obtain ⟨h1, h2, _⟩ := le_allHeard k.time (S.get [leadAddr] k)
    simp only [heardBy]
    rcases hL with n | n <;> time_arith
  have := settled_get (k' := k') hu hS (fun k₁ h₁ => Time.le_trans hX (reach_mono hu hK _ k₁ h₁ rfl)) hk
  rw [at₀, ← this]
  exact Tempo.timeAt_mono hj hb

/-! ## Theorem 33: `time_warp` -/

/-- **A `time_warp` moves what is in it, and not the thread.** At its own BPMs: as
the block ends, its place is on by the warp and every sleep in the block, exactly.
The thread's own time hasn't moved, and once the block is over its place is just
what it was. -/
theorem warp_gives_back {p : Per} {c : Cfg} {b : Rat} {body rest : List Instr} {o last : Option (Entry Val)} {obs : Seen Val}
    (htodo : c.todo = .timeWarp b body :: rest) (hown : c.st.own = some p) (hb : 0 ≤ c.st.behind)
    (hbody : ∀ i ∈ body, Own i) (hlen : obs.length = looks (.sleep b :: body)) :
    let c' := (c.step exact o).walk exact obs
    let c'' := c'.step exact last
    c'.st.place = c.st.place + b / c.st.dens * p.q + takes p c.st.dens body ∧ c'.st.now = c.st.now ∧
      c''.st.place = c.st.place ∧ c''.st.now = c.st.now ∧ c''.st.warp = c.st.warp := by
  obtain ⟨⟨now, beat, own, lead, behind, back, warp, first, dens, reach, on, rejoins, grid, since, got⟩, todo⟩ := c
  simp only at htodo hown hb
  subst htodo; subst hown
  obtain ⟨a1, -, -, a4, a5⟩ := every_sleep_counts (.unwarp warp none on :: rest) (.sleep b :: body) p
    ⟨⟨now, beat, some p, lead, behind, back, some (warp.getD 0), first, dens, reach, on, rejoins, grid, since, got⟩, .sleep b :: body ++ .unwarp warp none on :: rest⟩ obs rfl
    (by intro i hi; rcases List.mem_cons.mp hi with rfl | hi
        · trivial
        · exact hbody i hi) rfl hb hlen
  obtain ⟨b1, b2⟩ := a5 rfl
  simp only at b1 b2 a4
  have e : Cfg.step exact ⟨⟨now, beat, some p, lead, behind, back, warp, first, dens, reach, on, rejoins, grid, since, got⟩, .timeWarp b body :: rest⟩ o =
    ⟨⟨now, beat, some p, lead, behind, back, some (warp.getD 0), first, dens, reach, on, rejoins, grid, since, got⟩, .sleep b :: body ++ .unwarp warp none on :: rest⟩ := rfl
  simp only [e]
  generalize Cfg.walk exact _ obs = c' at a1 b1 b2 a4 ⊢
  have u : (c'.step exact last).st.now = c'.st.now ∧ (c'.step exact last).st.behind = c'.st.behind ∧ (c'.step exact last).st.warp = warp := by
    simp only [Cfg.step, a4]; cases c'.st.own <;> exact ⟨rfl, rfl, rfl⟩
  refine ⟨?_, b1, ?_, u.1.trans b1, u.2.2⟩
  · rw [a1]; simp only [St.place, St.shift, takes, Option.getD_some]; time_arith
  · simp only [St.place, St.shift, u.1, u.2.1, u.2.2, b1, b2]

/-- On Link: if its sounds were on the beat it was at, they are on the one it
sleeps to in the warp, by the tempo as it reads it then. -/
theorem warp_on_the_beat {st : St} {w b : Rat} {rest : List Instr} {g l : Option (Entry Val)} (hw : st.warp = some w)
    (hon : st.out l = heardAt h st.first st.beat g) :
    let st' := (Cfg.step h ⟨st, .toBeat b :: rest⟩ g).st
    st'.beat = b ∧ st'.now = st.now ∧ st'.out l = heardAt h st.first b g := by
  simp only [Cfg.step, hw, true_and]
  simp only [St.out, St.shift, hw, St.leads, Option.getD_some] at hon ⊢
  time_arith

/-! ## Theorem 35: `with_density` -/

/-- With no density of its own in it, a block at `d` times the density takes one
`d`th of the time. -/
theorem takes_shared (d : Rat) (body : List Instr) (hd : ∀ i ∈ body, ∀ x, i ≠ .dens x) : ∀ (p : Per) (x : Rat), takes p (x * d) body = takes p x body / d := by
  induction body with
  | nil => intro p x; simp only [takes]; grind
  | cons i is ih =>
    intro p x
    have ih := ih fun j hj => hd j (List.mem_cons_of_mem _ hj)
    cases i with
    | sleep b => simp only [takes, ih]; grind
    | dens y => exact absurd rfl (hd _ List.mem_cons_self y)
    | _ => simp only [takes, ih]

/-- **`with_density d` makes its block take one `d`th of the time, and then it is
over.** Exactly, at the thread's own BPMs, whatever density it is in already. -/
theorem density_shares {p : Per} {c : Cfg} {d : Per} {body rest : List Instr} {o last : Option (Entry Val)} {obs : Seen Val}
    (htodo : c.todo = .density d body :: rest) (hown : c.st.own = some p) (hb : 0 ≤ c.st.behind)
    (hbody : ∀ i ∈ body, Own i) (hd : ∀ i ∈ body, ∀ x, i ≠ .dens x) (hlen : obs.length = looks body) :
    let c' := ((c.step exact o).walk exact obs).step exact last
    c'.st.place = c.st.place + takes p c.st.dens body / d.q ∧ c'.st.dens = c.st.dens ∧ c'.todo = rest := by
  obtain ⟨st, todo⟩ := c
  simp only at htodo hown hb
  subst htodo
  obtain ⟨a1, -, -, a4, -⟩ := every_sleep_counts (.dens st.dens :: rest) body p (Cfg.step exact ⟨st, .density d body :: rest⟩ o) obs rfl hbody hown hb hlen
  generalize Cfg.walk exact _ obs = c' at a1 a4 ⊢
  simp only [Cfg.step, a4]
  refine ⟨?_, trivial, trivial⟩
  show c'.st.place = _
  rw [a1, ← takes_shared d.q body hd]
  rfl

/-! ## Theorem 37: `link` lands on the DAW's bar, whatever the thread owes -/

/-- The beat a `link` looks from: the thread's own on Link, and otherwise the
session's as its next sound is heard. -/
def Cfg.lookFrom (c : Cfg) (n : Clock) (g l : Option (Entry Val)) : Rat :=
  match c.todo, (c.st.onto n).own with
  | .meet _ _ _ :: _, none => c.st.beat
  | _, _ => beatAt c.st.first (linesOf g) (c.st.out l)

/-- It begins to `link` to clock `n`, or it is on its way there and looks again. -/
def Cfg.Meets (c : Cfg) (n : Clock) (q : Per) (ph : Rat) (rest : List Instr) : Prop :=
  c.todo = .meet n q ph :: rest ∨ c.todo = .again q ph :: rest ∧ c.st.on = n

theorem St.onto_self {s : St} {n : Clock} (h : s.on = n) : s.onto n = s := by
  obtain ⟨now, beat, own, lead, behind, back, warp, first, dens, reach, on, rejoins, grid, since, got⟩ := s
  simp only at h; subst h; simp [St.onto]

theorem Cfg.Meets.first {c : Cfg} {n : Clock} {q : Per} {ph : Rat} {rest : List Instr} (h : c.Meets n q ph rest) (g : Option (Entry Val)) :
    ∃ b, c.step exact g = ⟨c.st.onto n, .measure q ph false b g :: rest⟩ := by
  obtain ⟨st, todo⟩ := c
  rcases h with h | ⟨h, hn⟩ <;> simp only at h <;> subst h
  · exact ⟨_, rfl⟩
  · simp only at hn; rw [St.onto_self hn]; exact ⟨_, rfl⟩

theorem link_steps {c : Cfg} {n : Clock} {q : Per} {ph : Rat} {rest : List Instr} (h : c.Meets n q ph rest)
    (g l : Option (Entry Val)) : (c.step exact g).step exact l = ⟨c.st.onto n, .line q ph false (c.lookFrom n g l) g l :: rest⟩ := by
  obtain ⟨st, todo⟩ := c
  rcases h with h | ⟨h, hn⟩ <;> simp only at h <;> subst h
  · cases ho : (st.onto n).own <;> simp only [Cfg.step, Cfg.lookFrom, exact, ho] <;> rfl
  · simp only at hn; simp only [Cfg.step, Cfg.lookFrom, St.onto_self hn]; cases st.own <;> rfl

/-- **`link` lands on the DAW's bar, and is heard on it**, for a thread that has
slept back, has any schedule-ahead, or both. In any run, take a thread as it
starts a `link` outside a `time_warp`, or as it looks again after a change, and
take it once it has gone on. It is on Link, on a bar line of the DAW's: the first
since it looked. Its sounds are heard as that bar
line is. If it waited, that is by the DAW's position, the tempo and
the lead as they are when it wakes. And it never counts as having slept back
further. -/
theorem link_lands {s₀ s₁ s₂ s₃ : Sys Val Cfg} {k₀ k₁ k₂ : List Key} (hw : s₀.WellFormed)
    (hr₀ : Run s₀ k₀ s₁) (hr₁ : Run s₁ k₁ s₂) (hr₂ : Run s₂ k₂ s₃) (hl : s₁.lang = eval exact)
    (hc : ∀ th ∈ s₁.threads, InStep exact th)
    {th th' : Thread Val Cfg} {n : Clock} {q : Per} {ph : Rat} {rest : List Instr} (hth : th ∈ s₁.threads) (hrun : th.status = .running)
    (htodo : (th.prog.walk exact th.seen).Meets n q ph rest)
    (hn : (th.prog.walk exact th.seen).st.warp = none) (hb : 0 ≤ (th.prog.walk exact th.seen).st.back)
    (hth' : th' ∈ s₂.threads) (hp : th'.path = th.path) (hrun' : th'.status = .running)
    {g l s : Option (Entry Val)} (hseen : th'.seen = th.seen ++ [g] ++ [l] ++ [s] ++ [none]) :
    let c := th.prog.walk exact th.seen
    let c' := th'.prog.walk exact th'.seen
    c'.todo = rest ∧ c'.st.own = none ∧ c'.st.on = n ∧
    (∃ m : Int, c'.st.beat + shiftOf s = ph + m * q.q) ∧
    (∀ m : Int, c.lookFrom n g l - Tempo.near ≤ ph + m * q.q - shiftOf s → c'.st.beat ≤ ph + m * q.q - shiftOf s) ∧
    c'.st.out l = heardAt exact c.st.first c'.st.beat g ∧
    (th.time < th'.time → Into s₃.store [tempoOf n] th'.time g ∧ Into s₃.store [leadAddr] th'.time l ∧ Into s₃.store [barOf n] th'.time s) ∧
    c'.st.back ≤ c.st.back := by
  obtain ⟨⟨c₁, K₁⟩, _⟩ := hw.inv.run hr₀
  obtain ⟨⟨c₂, K₂⟩, _⟩ := K₁.run hr₁
  obtain ⟨⟨c₃, K₃⟩, _⟩ := K₂.run hr₂
  obtain ⟨hal, hwr⟩ := hr₁.alone K₁ (fun x hx => K₃.reads x (hr₂.reads_grow x hx)) th hth th' hth' hp
  have hW : 0 ≤ s₁.window := by rw [hr₀.store_grows.2.2]; exact hw.window
  have hprog : th'.prog = th.prog := hal.seen.2.1
  have hnow := (hc th hth).now
  have hnow' := (clock_right hr₁ hl hc th' hth').now
  change (th.prog.walk exact th.seen).st.now = th.time at hnow
  change (th'.prog.walk exact th'.seen).st.now = th'.time at hnow'
  generalize hcd : th.prog.walk exact th.seen = c at *
  have w1 : ∀ o, th.prog.walk exact (th.seen ++ [o]) = c.step exact o := fun o => by rw [walk_snoc, hcd]
  have e1 : ∀ o, ∃ b, th.prog.walk exact (th.seen ++ [o]) = ⟨c.st.onto n, .measure q ph false b o :: rest⟩ := fun o => by
    rw [w1]; exact htodo.first o
  have e2 : ∀ o o', th.prog.walk exact (th.seen ++ [o] ++ [o']) = ⟨c.st.onto n, .line q ph false (c.lookFrom n o o') o o' :: rest⟩ := fun o o' => by
    rw [walk_snoc, w1, link_steps htodo]
  have e3 : ∀ o o' o'', th.prog.walk exact (th.seen ++ [o] ++ [o'] ++ [o'']) =
      ⟨c.st.onto n, .land q ph false (barFrom exact q.q ph (shiftOf o'') (c.lookFrom n o o')) o o' :: rest⟩ := fun o o' o'' => by
    rw [walk_snoc, e2]; simp only [Cfg.step, St.onto_warp, hn]
  have e4 : th'.prog.walk exact th'.seen =
      Cfg.step exact ⟨c.st.onto n, .land q ph false (barFrom exact q.q ph (shiftOf s) (c.lookFrom n g l)) g l :: rest⟩ none := by
    rw [hprog, hseen, walk_snoc, e3]
  have l1 : eval exact th.path th.prog th.seen = .get [tempoOf n] 0 := by
    show (th.prog.walk exact th.seen).act exact = _
    rw [hcd]; rcases htodo with h | ⟨h, h'⟩ <;> simp only [Cfg.act, h] <;> simp only [h']
  have l2 : ∀ o, eval exact th.path th.prog (th.seen ++ [o]) = .get [leadAddr] 0 := fun o => by
    obtain ⟨b, h⟩ := e1 o
    show (th.prog.walk exact (th.seen ++ [o])).act exact = _; rw [h]; rfl
  have l3 : ∀ o o', eval exact th.path th.prog (th.seen ++ [o] ++ [o']) = .get [barOf n] 0 := fun o o' => by
    show (th.prog.walk exact (th.seen ++ [o] ++ [o'])).act exact = _; rw [e2]; rfl
  have l4 : ∀ o o' o'', eval exact th.path th.prog (th.seen ++ [o] ++ [o'] ++ [o'']) =
      .syncTill (meetAddrs n false) (dueAt exact c.st (barFrom exact q.q ph (shiftOf o'') (c.lookFrom n o o')) o o') := fun o o' o'' => by
    show (th.prog.walk exact (th.seen ++ [o] ++ [o'] ++ [o''])).act exact = _; rw [e3]; rfl
  -- it wrote nothing on the way
  have hown : ∀ e ∈ s₃.store, e.addr ∈ meetAddrs n false → e.key.step.thread = th.path → e.key.step.n < th.n ∨ th'.n ≤ e.key.step.n := by
    intro e he hea hpath
    obtain ⟨x', hx', hxp'⟩ := hr₂.still_there K₂ th' hth'
    rcases (hr₂.alone K₂ K₃.reads th' hth' x' hx' hxp').2 e he (hpath.trans hp.symm) with h | ⟨X, h1, _, _, _, h2⟩
    · rcases hwr e h hpath with h | ⟨X, hX1, hX2, hX3, ⟨a, v, d, hX4⟩, hX5⟩
      · exact Or.inl (K₁.fresh e h th hth hpath)
      · right
        obtain ⟨p1, p2, ⟨r, hr⟩⟩ := hX1.seen
        have p3 := hX2.seen.2.2
        rw [p1, p2, hl, ← hr] at hX4
        rw [← hr, hseen] at p3
        simp only [List.append_assoc, List.prefix_append_right_inj, List.cons_append, List.nil_append] at p3
        match r, p3 with
        | [], _ => rw [List.append_nil, l1] at hX4; cases hX4
        | [x], _ => rw [l2] at hX4; cases hX4
        | [x, y], _ => rw [show th.seen ++ [x, y] = th.seen ++ [x] ++ [y] by simp, l3] at hX4; cases hX4
        | [x, y, z], _ => rw [show th.seen ++ [x, y, z] = th.seen ++ [x] ++ [y] ++ [z] by simp, l4] at hX4; cases hX4
        | x :: y :: z :: w :: r, p3 =>
          rw [hX2.same hX3 hrun' (by rw [← hr, hseen]; simp), hX5]; exact Nat.le_refl _
    · right; rw [h2]; exact h1.n_le
  rw [hl] at hal
  obtain ⟨htime, hinto⟩ := looks_land (m := 3) (asks := fun | 0 => [tempoOf n] | 1 => [leadAddr] | _ => [barOf n])
    (due := dueAt exact c.st (barFrom exact q.q ph (shiftOf s) (c.lookFrom n g l)) g l) (sn := [g, l, s])
    K₃.keys hW hal hrun hrun'
    (fun i hi x hx => match i, hi with
      | 0, _ => by simp only [List.mem_singleton] at hx; subst hx; simp [meetAddrs]
      | 1, _ => by simp only [List.mem_singleton] at hx; subst hx; simp [meetAddrs]
      | 2, _ => by simp only [List.mem_singleton] at hx; subst hx; simp [meetAddrs])
    (fun i hi => match i, hi with
      | 0, _ => by simpa using l1
      | 1, _ => by simpa using l2 g
      | 2, _ => by simpa using l3 g l)
    (by have := l4 g l s; simpa using this)
    rfl (by rw [hseen]; simp) (fun k hk => ⟨((K₁.placed th hth).last k hk).1, (K₁.placed th hth).last_lt hk⟩) hown
  have hon : (c.st.onto n).on = n := rfl
  have hq := q.pos
  generalize hbar : barFrom exact q.q ph (shiftOf s) (c.lookFrom n g l) = bar at *
  have hd : dueAt exact c.st bar g l = heardAt exact c.st.first bar g - c.st.leads l := rfl
  rw [e4] at hnow' ⊢
  simp only [Cfg.step, St.onto_now, St.onto_behind, St.onto_back, St.onto_leads, St.onto_due] at hnow' ⊢
  refine ⟨trivial, trivial, rfl, hbar ▸ Tempo.barFrom_on, fun n hn => hbar ▸ Tempo.barFrom_first hq n hn, ?_, fun hlt => ?_, ?_⟩
  · simp only [St.out, St.shift, St.onto_warp, hn, Option.getD_none]
    show (after c.st.now (dueAt exact c.st bar g l) none) + c.st.leads l - _ + 0 = _
    simp only [St.leads]
    simp only [after, lateness, hnow, hd, St.leads] at htime ⊢
    clear hinto hown hal hwr; grind
  · exact ⟨hinto _ hlt (Time.le_refl _) 0 (by simp), hinto _ hlt (Time.le_refl _) 1 (by simp), hinto _ hlt (Time.le_refl _) 2 (by simp)⟩
  · simp only [stillBack, noLess]; clear hinto hown hal hwr; grind

/-! ## Theorem 46: `link_sync` starts with the DAW, and so does what it plays -/

/-- The beat a `link_sync` looks from. If the DAW started at this very moment, that
is the beat it started on. -/
def Cfg.syncFrom (c : Cfg) (n : Clock) (first : Bool) (o g l : Option (Entry Val)) : Rat :=
  match startedOf c.st.now o, first, (c.st.onto n).own with
  | some b, _, _ => b
  | none, true, none => c.st.beat
  | none, _, _ => beatAt c.st.first (linesOf g) (c.st.out l)

theorem sync_step {c : Cfg} {n : Clock} {q : Per} {ph : Rat} {first : Bool} {rest : List Instr} (h : c.todo = .meetSync n q ph first :: rest)
    (hn : c.st.warp = none) {o : Option (Entry Val)} (ho : stoppedOf o = false) :
    ∃ b, c.step exact o = ⟨c.st.onto n, .reckon q ph b :: rest⟩ ∧
      ∀ g l, b.getD (exact (beatAt c.st.first (linesOf g) ((c.st.onto n).out l))) = c.syncFrom n first o g l := by
  simp only [Cfg.step, h, hn, ho, Cfg.syncFrom, Option.isSome_none, Bool.false_eq_true, if_false]
  cases startedOf c.st.now o <;> cases first <;> cases (c.st.onto n).own <;> exact ⟨_, rfl, fun _ _ => rfl⟩

/-- **`link_sync` lands on the DAW's bar, and is heard on it**, as `link_lands` has
it for `link`, and with the DAW playing. That is so even if the thread has only now
heard that the DAW started: its sounds are for when that bar line was. -/
theorem link_sync_lands {s₀ s₁ s₂ s₃ : Sys Val Cfg} {k₀ k₁ k₂ : List Key} (hw : s₀.WellFormed)
    (hr₀ : Run s₀ k₀ s₁) (hr₁ : Run s₁ k₁ s₂) (hr₂ : Run s₂ k₂ s₃) (hl : s₁.lang = eval exact)
    (hc : ∀ th ∈ s₁.threads, InStep exact th)
    {th th' : Thread Val Cfg} {n : Clock} {q : Per} {ph : Rat} {first : Bool} {rest : List Instr} (hth : th ∈ s₁.threads) (hrun : th.status = .running)
    (htodo : (th.prog.walk exact th.seen).todo = .meetSync n q ph first :: rest)
    (hn : (th.prog.walk exact th.seen).st.warp = none) (hb : 0 ≤ (th.prog.walk exact th.seen).st.back)
    (hth' : th' ∈ s₂.threads) (hp : th'.path = th.path) (hrun' : th'.status = .running)
    {o g l s : Option (Entry Val)} (hplays : stoppedOf o = false) (hseen : th'.seen = th.seen ++ [o] ++ [g] ++ [l] ++ [s] ++ [none]) :
    let c := th.prog.walk exact th.seen
    let c' := th'.prog.walk exact th'.seen
    c'.todo = rest ∧ c'.st.own = none ∧ c'.st.on = n ∧
    (∃ m : Int, c'.st.beat + shiftOf s = ph + m * q.q) ∧
    (∀ m : Int, c.syncFrom n first o g l - Tempo.near ≤ ph + m * q.q - shiftOf s → c'.st.beat ≤ ph + m * q.q - shiftOf s) ∧
    c'.st.out l = heardAt exact c.st.first c'.st.beat g ∧
    (th.time < th'.time → Into s₃.store (playsOf n) th'.time o ∧ Into s₃.store [tempoOf n] th'.time g ∧ Into s₃.store [leadAddr] th'.time l ∧ Into s₃.store [barOf n] th'.time s) ∧
    c'.st.back ≤ c.st.back := by
  obtain ⟨⟨c₁, K₁⟩, _⟩ := hw.inv.run hr₀
  obtain ⟨⟨c₂, K₂⟩, _⟩ := K₁.run hr₁
  obtain ⟨⟨c₃, K₃⟩, _⟩ := K₂.run hr₂
  obtain ⟨hal, hwr⟩ := hr₁.alone K₁ (fun x hx => K₃.reads x (hr₂.reads_grow x hx)) th hth th' hth' hp
  have hW : 0 ≤ s₁.window := by rw [hr₀.store_grows.2.2]; exact hw.window
  have hprog : th'.prog = th.prog := hal.seen.2.1
  have hnow := (hc th hth).now
  have hnow' := (clock_right hr₁ hl hc th' hth').now
  change (th.prog.walk exact th.seen).st.now = th.time at hnow
  change (th'.prog.walk exact th'.seen).st.now = th'.time at hnow'
  generalize hcd : th.prog.walk exact th.seen = c at *
  obtain ⟨b, hb', hfrom⟩ := sync_step htodo hn hplays
  have e1 : th.prog.walk exact (th.seen ++ [o]) = ⟨c.st.onto n, .reckon q ph b :: rest⟩ := by rw [walk_snoc, hcd, hb']
  have e2 : ∀ g, th.prog.walk exact (th.seen ++ [o] ++ [g]) = ⟨c.st.onto n, .measure q ph true b g :: rest⟩ := fun g => by
    rw [walk_snoc, e1]; rfl
  have e3 : ∀ g l, th.prog.walk exact (th.seen ++ [o] ++ [g] ++ [l]) =
      ⟨c.st.onto n, .line q ph true (c.syncFrom n first o g l) g l :: rest⟩ := fun g l => by
    rw [walk_snoc, e2, ← hfrom g l]; rfl
  have e4 : ∀ g l s, th.prog.walk exact (th.seen ++ [o] ++ [g] ++ [l] ++ [s]) =
      ⟨c.st.onto n, .land q ph true (barFrom exact q.q ph (shiftOf s) (c.syncFrom n first o g l)) g l :: rest⟩ := fun g l s => by
    rw [walk_snoc, e3]; simp only [Cfg.step, St.onto_warp, hn]
  have e5 : th'.prog.walk exact th'.seen =
      Cfg.step exact ⟨c.st.onto n, .land q ph true (barFrom exact q.q ph (shiftOf s) (c.syncFrom n first o g l)) g l :: rest⟩ none := by
    rw [hprog, hseen, walk_snoc, e4]
  have l0 : eval exact th.path th.prog th.seen = .get (playsOf n) 0 := by
    show (th.prog.walk exact th.seen).act exact = _
    rw [hcd]; simp only [Cfg.act, htodo, hn, Option.isSome_none, Bool.false_eq_true, if_false]
  have l1 : eval exact th.path th.prog (th.seen ++ [o]) = .get [tempoOf n] 0 := by
    show (th.prog.walk exact (th.seen ++ [o])).act exact = _; rw [e1]; rfl
  have l2 : ∀ g, eval exact th.path th.prog (th.seen ++ [o] ++ [g]) = .get [leadAddr] 0 := fun g => by
    show (th.prog.walk exact (th.seen ++ [o] ++ [g])).act exact = _; rw [e2]; rfl
  have l3 : ∀ g l, eval exact th.path th.prog (th.seen ++ [o] ++ [g] ++ [l]) = .get [barOf n] 0 := fun g l => by
    show (th.prog.walk exact (th.seen ++ [o] ++ [g] ++ [l])).act exact = _; rw [e3]; rfl
  have l4 : ∀ g l s, eval exact th.path th.prog (th.seen ++ [o] ++ [g] ++ [l] ++ [s]) =
      .syncTill (meetAddrs n true) (dueAt exact c.st (barFrom exact q.q ph (shiftOf s) (c.syncFrom n first o g l)) g l) := fun g l s => by
    show (th.prog.walk exact (th.seen ++ [o] ++ [g] ++ [l] ++ [s])).act exact = _; rw [e4]; rfl
  -- it wrote nothing on the way
  have hown : ∀ e ∈ s₃.store, e.addr ∈ meetAddrs n true → e.key.step.thread = th.path → e.key.step.n < th.n ∨ th'.n ≤ e.key.step.n := by
    intro e he hea hpath
    obtain ⟨x', hx', hxp'⟩ := hr₂.still_there K₂ th' hth'
    rcases (hr₂.alone K₂ K₃.reads th' hth' x' hx' hxp').2 e he (hpath.trans hp.symm) with h | ⟨X, h1, _, _, _, h2⟩
    · rcases hwr e h hpath with h | ⟨X, hX1, hX2, hX3, ⟨a, v, d, hX4⟩, hX5⟩
      · exact Or.inl (K₁.fresh e h th hth hpath)
      · right
        obtain ⟨p1, p2, ⟨r, hr⟩⟩ := hX1.seen
        have p3 := hX2.seen.2.2
        rw [p1, p2, hl, ← hr] at hX4
        rw [← hr, hseen] at p3
        simp only [List.append_assoc, List.prefix_append_right_inj, List.cons_append, List.nil_append] at p3
        match r, p3 with
        | [], _ => rw [List.append_nil, l0] at hX4; cases hX4
        | [x], p => obtain ⟨rfl, -⟩ : x = o ∧ True := by simpa using p
                    rw [l1] at hX4; cases hX4
        | [x, y], p => obtain ⟨rfl, rfl⟩ : x = o ∧ y = g := by simpa using p
                       rw [show th.seen ++ [x, y] = th.seen ++ [x] ++ [y] by simp, l2] at hX4; cases hX4
        | [x, y, z], p => obtain ⟨rfl, rfl, rfl⟩ : x = o ∧ y = g ∧ z = l := by simpa using p
                          rw [show th.seen ++ [x, y, z] = th.seen ++ [x] ++ [y] ++ [z] by simp, l3] at hX4; cases hX4
        | [x, y, z, w], p => obtain ⟨rfl, rfl, rfl, rfl⟩ : x = o ∧ y = g ∧ z = l ∧ w = s := by simpa using p
                             rw [show th.seen ++ [x, y, z, w] = th.seen ++ [x] ++ [y] ++ [z] ++ [w] by simp, l4] at hX4; cases hX4
        | x :: y :: z :: w :: v :: r, p3 =>
          rw [hX2.same hX3 hrun' (by rw [← hr, hseen]; simp), hX5]; exact Nat.le_refl _
    · right; rw [h2]; exact h1.n_le
  rw [hl] at hal
  obtain ⟨htime, hinto⟩ := looks_land (m := 4) (asks := fun | 0 => playsOf n | 1 => [tempoOf n] | 2 => [leadAddr] | _ => [barOf n])
    (due := dueAt exact c.st (barFrom exact q.q ph (shiftOf s) (c.syncFrom n first o g l)) g l) (sn := [o, g, l, s])
    K₃.keys hW hal hrun hrun'
    (fun i hi x hx => match i, hi with
      | 0, _ => by simp only [meetAddrs, if_true]; exact List.mem_append_right _ hx
      | 1, _ => by simp only [List.mem_singleton] at hx; subst hx; simp [meetAddrs]
      | 2, _ => by simp only [List.mem_singleton] at hx; subst hx; simp [meetAddrs]
      | 3, _ => by simp only [List.mem_singleton] at hx; subst hx; simp [meetAddrs])
    (fun i hi => match i, hi with
      | 0, _ => by simpa using l0
      | 1, _ => by simpa using l1
      | 2, _ => by simpa using l2 g
      | 3, _ => by simpa using l3 g l)
    (by have := l4 g l s; simpa using this)
    rfl (by rw [hseen]; simp) (fun k hk => ⟨((K₁.placed th hth).last k hk).1, (K₁.placed th hth).last_lt hk⟩) hown
  have hon : (c.st.onto n).on = n := rfl
  have hq := q.pos
  generalize hbar : barFrom exact q.q ph (shiftOf s) (c.syncFrom n first o g l) = bar at *
  have hd : dueAt exact c.st bar g l = heardAt exact c.st.first bar g - c.st.leads l := rfl
  rw [e5] at hnow' ⊢
  simp only [Cfg.step, St.onto_now, St.onto_behind, St.onto_back, St.onto_leads, St.onto_due] at hnow' ⊢
  refine ⟨trivial, trivial, rfl, hbar ▸ Tempo.barFrom_on, fun n hn => hbar ▸ Tempo.barFrom_first hq n hn, ?_, fun hlt => ?_, ?_⟩
  · simp only [St.out, St.shift, St.onto_warp, hn, Option.getD_none]
    show (after c.st.now (dueAt exact c.st bar g l) none) + c.st.leads l - _ + 0 = _
    simp only [St.leads]
    simp only [after, lateness, hnow, hd, St.leads] at htime ⊢
    clear hinto hown hal hwr; grind
  · exact ⟨hinto _ hlt (Time.le_refl _) 0 (by simp), hinto _ hlt (Time.le_refl _) 1 (by simp), hinto _ hlt (Time.le_refl _) 2 (by simp), hinto _ hlt (Time.le_refl _) 3 (by simp)⟩
  · simp only [stillBack, noLess]; clear hinto hown hal hwr; grind

/-- **A DAW starts on a bar line, and the first note is for that moment.** It
starts on beat `b`, and a thread in a `link_sync` hears of it as it happens. It goes
on at once from that bar line, give or take the hair `link` allows, and not from the
next. By `link_sync_lands` its sounds are heard when that beat is. -/
theorem starts_with_it {c : Cfg} {n : Clock} {q : Per} {ph b : Rat} {first : Bool} {o g l s : Option (Entry Val)}
    (ho : startedOf c.st.now o = some b) {m : Int} (hbar : b + shiftOf s = ph + m * q.q) :
    b - Tempo.near ≤ barFrom exact q.q ph (shiftOf s) (c.syncFrom n first o g l) ∧
    barFrom exact q.q ph (shiftOf s) (c.syncFrom n first o g l) ≤ b := by
  have hb : c.syncFrom n first o g l = b := by simp only [Cfg.syncFrom, ho]
  have e : ph + m * q.q - shiftOf s = b := by rw [← hbar]; grind
  rw [hb]
  refine ⟨Tempo.barFrom_ge q.pos, ?_⟩
  have := Tempo.barFrom_first (ph := ph) (s := shiftOf s) (b := b) q.pos m (by rw [e]; simp only [Tempo.near]; grind)
  rwa [e] at this

section Examples

/-- A DAW is stopped, and starts at 50 on a bar line, our beat 1½. Three notes, two
beats apart, are heard at 50, 90 and 130, though the thread hears of it at 50. -/
def syncer : Thread Val Cfg :=
  { path := [0], prio := 0, prog := ⟨{ now := 0 }, [.linkSync 4 0 true, .play 60, .sleep 2, .play 61, .sleep 2, .play 62]⟩,
    seen := [], time := 0, round := 0, n := 0, kids := 0, status := .running }
def started : Store Val :=
  [Tempo.input 0 0 "/link/stop" (.play none), Tempo.input 50 1 barAddr (.bar (-3 / 2) true), Tempo.input 50 2 "/link/start" (.play (some (3 / 2)))]
def played : Sys Val Cfg := ({ lang := eval exact, store := started, threads := [syncer], window := 1000, reads := [] } : Sys Val Cfg).runFor 2000 2000
example : (played.threads.map fun th => (th.prog.sounds exact th.seen).map (·.1)) = [[50, 90, 130]] := by decide +kernel

end Examples

#print axioms link_sync_lands
#print axioms starts_with_it
#print axioms link_lands
#print axioms density_shares
#print axioms warp_gives_back
#print axioms warp_on_the_beat
#print axioms clock_right
#print axioms ahead_is_for_then
#print axioms every_sleep_counts
#print axioms back_is_how_far
#print axioms back_is_how_far_on_link
#print axioms on_its_beat
#print axioms setLead_moves_nothing
#print axioms setLead_keeps
#print axioms tempoFrom_spares
#print axioms reach_mono
#print axioms new_lead_same_beat
#print axioms same_beat_for_all
#print axioms never_late

end Ahead
