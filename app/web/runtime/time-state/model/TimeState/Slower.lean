-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Scale
import TimeState.Tempo

/-
# The same music at another BPM

Slow every tempo in a session by `c`: the one it began at, every `use_bpm`,
every `set_link_bpm!` and every tempo change from outside. Each outside input
stays on its beat. `slower_same`: every thread does the same things in the same
order and sees the same values, and its own times are `c` times what they were.
`slower_plays`: it plays the same notes.

`c` can be any fraction above zero, and the tempos can be anything: nothing is
rounded. So every session is the same session at any other BPM. Take the
fastest, and only its times need stretching.

The schedule-ahead and the warp slider are in seconds and do not stretch. That
does no harm while every thread has the same schedule-ahead. `use_real_time`
breaks it, as do an outside input that stays at its second, and changing only
Link's tempo when a thread has a BPM of its own. All three are computed at the
end.
-/

set_option linter.unusedVariables false
set_option linter.unusedSimpArgs false
set_option linter.deprecated false

open Store

namespace Tempo

section
variable (c : Rat) (hc : 0 < c)

def slowPer (p : Per) : Per := ⟨c * p.q, Rat.mul_pos hc p.pos⟩
/-- A line of the session's tempo. It says when beats are heard, and the first
is heard `ahead` after time 0 at any tempo. -/
def slowLine (l : Line) : Line := ⟨c * (l.at_ - ahead) + ahead, l.beat, slowPer c hc l.per⟩

def slowVal : Val → Val
  | .tempo ls => .tempo (ls.map (slowLine c hc))
  | v => v

def slowEntry (e : Entry Val) : Entry Val := ⟨e.addr, { e.key with time := c * e.key.time }, slowVal c hc e.val⟩

/-- The same program, with every tempo in it slower. -/
def slowProg : List Instr → List Instr
  | [] => []
  | .useBpm p :: is => .useBpm (slowPer c hc p) :: slowProg is
  | .setTempo p :: is => .setTempo (slowPer c hc p) :: slowProg is
  | .inThread body :: is => .inThread (slowProg body) :: slowProg is
  | .aim b g :: is => .aim b (g.map (slowEntry c hc)) :: slowProg is
  | .putTempo ls :: is => .putTempo (ls.map (slowLine c hc)) :: slowProg is
  | .setLinkBpm p :: is => .setLinkBpm (slowPer c hc p) :: slowProg is
  | .seek q ph b g :: is => .seek q ph b (g.map (slowEntry c hc)) :: slowProg is
  | .land q ph b g :: is => .land q ph b (g.map (slowEntry c hc)) :: slowProg is
  | .seekPlaying q ph b g :: is => .seekPlaying q ph b (g.map (slowEntry c hc)) :: slowProg is
  | .landPlaying q ph b g :: is => .landPlaying q ph b (g.map (slowEntry c hc)) :: slowProg is
  | i :: is => i :: slowProg is

def slowSt (s : St) : St :=
  { now := c * s.now, beat := s.beat, own := s.own.map (slowPer c hc), lead := s.lead, first := slowPer c hc s.first }

def slowCfg (x : Cfg) : Cfg := ⟨slowSt c hc x.st, slowProg c hc x.todo⟩

theorem slowVal_back (v : Val) : slowVal c⁻¹ (Rat.inv_pos.mpr hc) (slowVal c hc v) = v := by
  have h : ∀ x : Rat, c⁻¹ * (c * x) = x := fun x => by
    rw [← Rat.mul_assoc, Rat.inv_mul_cancel _ (Rat.ne_of_gt hc), Rat.one_mul]
  have hl : ∀ l : Line, slowLine c⁻¹ (Rat.inv_pos.mpr hc) (slowLine c hc l) = l := fun l => by
    have h1 : c * (l.at_ - ahead) + ahead - ahead = c * (l.at_ - ahead) := by time_arith
    have h2 : l.at_ - ahead + ahead = l.at_ := by time_arith
    simp only [slowLine, slowPer, h, h1, h2]
  cases v <;> simp [slowVal, List.map_map, Function.comp_def, hl]

def slower : Slow Val Cfg := ⟨c, hc, slowCfg c hc, slowVal c hc, slowVal c⁻¹ (Rat.inv_pos.mpr hc), slowVal_back c hc⟩
end

/-- No `use_real_time` anywhere in the program. -/
def Ordinary : List Instr → Prop
  | [] => True
  | .useRealTime :: _ => False
  | .inThread body :: is => Ordinary body ∧ Ordinary is
  | _ :: is => Ordinary is

/-- The thread's sounds go out the session's schedule-ahead after its time. -/
def Level (x : Cfg) : Prop := x.st.lead = ahead ∧ Ordinary x.todo

section
variable {c : Rat} {hc : 0 < c}

theorem slow_timeOf (l : Line) (b : Rat) :
    (slowLine c hc l).timeOf b - ahead = c * (l.timeOf b - ahead) := by
  simp only [Line.timeOf, slowLine, slowPer]
  time_arith

theorem slow_first (p : Per) : firstLine (slowPer c hc p) = slowLine c hc (firstLine p) := by
  simp only [firstLine, slowLine]
  congr 1; time_arith

theorem slow_timeAt (p : Per) (ls : List Line) (b : Rat) :
    timeAt (slowPer c hc p) (ls.map (slowLine c hc)) b - ahead = c * (timeAt p ls b - ahead) := by
  induction ls with
  | nil => simp only [timeAt, List.map_nil, slow_first]; exact slow_timeOf _ _
  | cons l ls ih =>
    simp only [timeAt, List.map_cons]
    show (if l.beat ≤ b then _ else _) - _ = _
    split
    · exact slow_timeOf _ _
    · exact ih

theorem slow_beatOf (l : Line) (t : Time) : (slowLine c hc l).beatOf (c * t + ahead) = l.beatOf (t + ahead) := by
  have hp := l.per.pos
  simp only [Line.beatOf, slowLine, slowPer]
  congr 1
  rw [show c * t + ahead - (c * (l.at_ - ahead) + ahead) = c * (t + ahead - l.at_) by time_arith]
  generalize t + ahead - l.at_ = x
  have hq : l.per.q ≠ 0 := by time_arith
  have hc' : c ≠ 0 := by time_arith
  grind

theorem slow_beatAt (p : Per) (ls : List Line) (t : Time) :
    beatAt (slowPer c hc p) (ls.map (slowLine c hc)) (c * t + ahead) = beatAt p ls (t + ahead) := by
  induction ls with
  | nil => simp only [beatAt, List.map_nil, slow_first]; exact slow_beatOf _ _
  | cons l ls ih =>
    simp only [beatAt, List.map_cons]
    have h : (slowLine c hc l).at_ ≤ c * t + ahead ↔ l.at_ ≤ t + ahead := by
      have := (slower c hc).mul_le (a := l.at_ - ahead) (b := t)
      simp only [slower] at this
      simp only [slowLine]
      constructor <;> intro h
      · have := this.mp (by time_arith); time_arith
      · have := this.mpr (by time_arith); time_arith
    simp only [h, slow_beatOf, ih]

theorem slow_linesOf (o : Option (Entry Val)) :
    linesOf (o.map (slowEntry c hc)) = (linesOf o).map (slowLine c hc) := by
  rcases o with _ | ⟨a, k, v⟩
  · rfl
  · cases v <;> rfl

theorem slow_shiftOf (o : Option (Entry Val)) : shiftOf (o.map (slowEntry c hc)) = shiftOf o := by
  rcases o with _ | ⟨a, k, v⟩
  · rfl
  · cases v <;> rfl

theorem slow_stoppedOf (o : Option (Entry Val)) : stoppedOf (o.map (slowEntry c hc)) = stoppedOf o := by
  rcases o with _ | ⟨a, k, v⟩
  · rfl
  · cases v with
    | play b => cases b <;> rfl
    | _ => rfl

theorem slow_startedOf (now : Time) (o : Option (Entry Val)) : startedOf (c * now) (o.map (slowEntry c hc)) = startedOf now o := by
  rcases o with _ | ⟨a, k, v⟩
  · rfl
  · cases v with
    | play b =>
      cases b with
      | none => rfl
      | some b =>
        have h : c * k.time = c * now ↔ k.time = now := by
          constructor
          · intro h; exact Time.le_antisymm ((slower c hc).mul_le.mp (Time.le_of_eq h)) ((slower c hc).mul_le.mp (Time.le_of_eq h.symm))
          · intro h; rw [h]
        simp only [startedOf, Option.map_some, slowEntry, slowVal, h]
    | _ => rfl

theorem slow_ledOf (o : Option (Entry Val)) : ledOf (o.map (slowEntry c hc)) = ledOf o := by
  rcases o with _ | ⟨a, k, v⟩
  · rfl
  · cases v <;> rfl

theorem slow_due (p : Per) (b : Rat) (g : Option (Entry Val)) :
    due exact (slowPer c hc p) ahead b (g.map (slowEntry c hc)) = c * due exact p ahead b g := by
  simp only [due, heardAt, exact, slow_linesOf]
  exact slow_timeAt _ _ _

theorem slow_wake (p : Per) (now : Time) (b : Len) :
    ownWake exact (slowPer c hc p) (c * now) b - c * now = c * (ownWake exact p now b - now) := by
  simp only [ownWake, exact, slowPer]
  split <;> time_arith

theorem slow_slept (hc : 0 < c) (now : Time) (d : Rat) : slept (c * now) (c * d) = c * slept now d := by
  have := (slower c hc).mul_le (a := d) (b := 0)
  simp only [slower, Rat.mul_zero] at this
  simp only [slept, this]
  split <;> time_arith

theorem slow_after (now till : Time) (o : Option (Entry Val)) :
    after (c * now) (c * till) (o.map (slowEntry c hc)) = c * after now till o := by
  cases o with
  | some e => rfl
  | none =>
    simp only [after, Option.map_none]
    have h : (c * till ≤ c * now) ↔ till ≤ now := (slower c hc).mul_le
    by_cases ht : till ≤ now
    · rw [if_pos ht, if_pos (h.mpr ht)]
    · rw [if_neg ht, if_neg (fun x => ht (h.mp x))]

theorem slow_act (x : Cfg) (h : Level x) : (slowCfg c hc x).act exact = (slower c hc).act (x.act exact) := by
  obtain ⟨⟨now, beat, own, lead, first⟩, todo⟩ := x
  obtain ⟨hl, ho⟩ := h
  simp only at hl; subst hl
  cases todo with
  | nil => simp [slowCfg, slowProg, Cfg.act, Slow.act]
  | cons i is =>
    cases i <;> simp only [slowCfg, slowProg, Cfg.act, Slow.act, slower, slowSt, Rat.mul_zero, slowVal, slow_due]
    all_goals try rfl
    cases own with
    | none => simp [Slow.act]
    | some g => simp only [Option.map_some, Slow.act, slow_wake]

theorem slow_step (x : Cfg) (h : Level x) (o : Option (Entry Val)) :
    (slowCfg c hc x).step exact (o.map (slowEntry c hc)) = slowCfg c hc (x.step exact o) := by
  obtain ⟨⟨now, beat, own, lead, first⟩, todo⟩ := x
  obtain ⟨hl, ho⟩ := h
  simp only at hl; subst hl
  cases todo with
  | nil => simp [slowCfg, slowProg, Cfg.step]
  | cons i is =>
    cases i with
    | sync as =>
      cases own <;> cases o <;> simp [slowCfg, slowProg, Cfg.step, slowSt, slowEntry]
    | sleep b =>
      cases own with
      | none => simp [slowCfg, slowProg, Cfg.step, slowSt]
      | some g =>
        simp only [slowCfg, slowProg, Cfg.step, slowSt, Option.map_some, slow_wake, slow_slept hc]
    | useBpm p => simp [slowCfg, slowProg, Cfg.step, slowSt]
    | useLink => simp [slowCfg, slowProg, Cfg.step, slowSt, slow_linesOf, slow_beatAt]
    | useRealTime => simp [Ordinary] at ho
    | setTempo p =>
      have h1 := slow_timeAt (c := c) (hc := hc) first (linesOf o) (beatAt first (linesOf o) (now + ahead))
      have h2 : timeAt (slowPer c hc first) ((linesOf o).map (slowLine c hc)) (beatAt first (linesOf o) (now + ahead)) =
          c * (timeAt first (linesOf o) (beatAt first (linesOf o) (now + ahead)) - ahead) + ahead := by
        time_arith
      simp only [slowCfg, slowProg, Cfg.step, slowSt, heardAt, exact, slow_linesOf, slow_beatAt, List.map_cons, h2, slowLine]
    | toBeat b => simp [slowCfg, slowProg, Cfg.step, slowSt]
    | aim b g =>
      cases o <;> simp only [slowCfg, slowProg, Cfg.step, slowSt, slow_due, Option.map_some, Option.map_none]
      · have := slow_after (c := c) (hc := hc) now (due exact first ahead b g) none
        simp only [Option.map_none] at this
        rw [this]
      · rename_i e
        have := slow_after (c := c) (hc := hc) now (due exact first ahead b g) (some e)
        simp only [Option.map_some] at this
        rw [this]
    | link q ph =>
      cases own <;> simp [slowCfg, slowProg, Cfg.step, slowSt, slow_linesOf, slow_beatAt]
    | setLinkBpm p =>
      cases hb : ledOf o <;> simp [slowCfg, slowProg, Cfg.step, slowSt, slow_ledOf, hb]
    | seek q ph b g => simp [slowCfg, slowProg, Cfg.step, slowSt, slow_shiftOf]
    | again q ph => simp [slowCfg, slowProg, Cfg.step, slowSt, slow_linesOf, slow_beatAt]
    | land q ph b g =>
      cases o <;> simp only [slowCfg, slowProg, Cfg.step, slowSt, slow_due, Option.map_some, Option.map_none]
      · have := slow_after (c := c) (hc := hc) now (due exact first ahead b g) none
        simp only [Option.map_none] at this
        rw [this]
      · rename_i e
        have := slow_after (c := c) (hc := hc) now (due exact first ahead b g) (some e)
        simp only [Option.map_some] at this
        rw [this]
    | linkSync q ph fst =>
      have h1 := slow_startedOf (c := c) (hc := hc) now o
      cases hb : stoppedOf o <;> simp only [slowCfg, slowProg, Cfg.step, slowSt, slow_stoppedOf, hb, h1]
      · cases startedOf now o <;> cases fst <;> cases own <;> simp [slowProg]
      · simp [slowProg]
    | awaitPlay q ph => cases o <;> simp [slowCfg, slowProg, Cfg.step, slowSt, slowEntry]
    | reckon q ph b => cases b <;> simp [slowCfg, slowProg, Cfg.step, slowSt, slow_linesOf, slow_beatAt]
    | seekPlaying q ph b g => simp [slowCfg, slowProg, Cfg.step, slowSt, slow_shiftOf]
    | landPlaying q ph b g =>
      cases o <;> simp only [slowCfg, slowProg, Cfg.step, slowSt, slow_due, Option.map_some, Option.map_none]
      · have := slow_after (c := c) (hc := hc) now (due exact first ahead b g) none
        simp only [Option.map_none] at this
        rw [this]
      · rename_i e
        have := slow_after (c := c) (hc := hc) now (due exact first ahead b g) (some e)
        simp only [Option.map_some] at this
        rw [this]
    | _ => simp [slowCfg, slowProg, Cfg.step, slowSt]

theorem Level.step
 {x : Cfg} (h : Level x) (o : Option (Entry Val)) : Level (x.step exact o) := by
  obtain ⟨⟨now, beat, own, lead, first⟩, todo⟩ := x
  obtain ⟨hl, ho⟩ := h
  cases todo with
  | nil => exact ⟨hl, ho⟩
  | cons i is =>
    cases i
    case linkSync q ph fst =>
      simp only [Ordinary] at ho
      simp only [Cfg.step]
      split
      · exact ⟨hl, by simpa only [Ordinary] using ho⟩
      · split <;> exact ⟨hl, by simpa only [Ordinary] using ho⟩
    all_goals cases own <;> cases o <;> simp_all [Cfg.step, Level, Ordinary] <;> split <;> simp_all [Ordinary]

theorem Level.walk {x : Cfg} (h : Level x) (sn : Seen Val) : Level (x.walk exact sn) := by
  induction sn generalizing x with
  | nil => exact h
  | cons o sn ih => exact ih (h.step o)

theorem slow_walk (x : Cfg) (h : Level x) (sn : Seen Val) :
    (slowCfg c hc x).walk exact ((slower c hc).seen sn) = slowCfg c hc (x.walk exact sn) := by
  induction sn generalizing x with
  | nil => rfl
  | cons o sn ih =>
    show ((slowCfg c hc x).step exact (o.map (slowEntry c hc))).walk exact ((slower c hc).seen sn) = _
    rw [slow_step x h]
    exact ih _ (h.step o)

/-- Slower programs ask for the slower actions. -/
theorem slower_stretches : (slower c hc).Stretches (eval exact) (eval exact) Level where
  act path p sn h := by
    show ((slowCfg c hc p).walk exact ((slower c hc).seen sn)).act exact = _
    rw [slow_walk p h]
    exact slow_act _ (h.walk sn)
  child path p sn q h hq := by
    have h' := h.walk sn
    change (p.walk exact sn).act exact = .spawn q at hq
    generalize p.walk exact sn = x at h' hq
    obtain ⟨st, todo⟩ := x
    cases todo with
    | nil => simp [Cfg.act] at hq
    | cons i is =>
      cases i <;> simp only [Cfg.act] at hq <;> try (cases hq; done)
      · split at hq <;> cases hq
      · cases hq
        have h2 := h'.2
        simp only [Ordinary] at h2
        exact ⟨h'.1, h2.1⟩
end

/-! ## Theorem 13: a slower BPM is the same session, stretched -/

/-- The session with every tempo slower and every input on the same beat. -/
def slowSys (c : Rat) (hc : 0 < c) (s : Sys Val Cfg) : Sys Val Cfg := (slower c hc).sys (eval exact) s

/-- Run it `c` times as long, and it is the faster run with every time `c`
times as long: the same threads, the same entries from the same steps, and the
same reads with the same answers. -/
theorem slower_same {c : Rat} (hc : 0 < c) (s : Sys Val Cfg) (hl : s.lang = eval exact)
    (h : ∀ th ∈ s.threads, Level th.prog) (upTo : Time) (fuel : Nat) :
    (slowSys c hc s).runFor (c * upTo) fuel = slowSys c hc (s.runFor upTo fuel) :=
  (slower c hc).scaled_run upTo fuel s (by rw [hl]; exact slower_stretches) h

/-- What a thread plays: its own time, the slider then, and the note. -/
def Cfg.plays (x : Cfg) : Seen Val → List (Time × Rat × Nat)
  | [] => []
  | o :: sn =>
    (match x.todo with
      | .play n :: _ => [(x.st.now, warpOf o, n)]
      | _ => []) ++ (x.step exact o).plays sn

/-- It is what `sounds` hears, a schedule-ahead and the slider later. -/
theorem sounds_plays (x : Cfg) (h : Level x) (sn : Seen Val) :
    x.sounds exact sn = (x.plays sn).map fun (t, w, n) => (t + ahead + w, n) := by
  induction sn generalizing x with
  | nil => rfl
  | cons o sn ih =>
    simp only [Cfg.sounds, Cfg.plays, List.map_append, ih _ (h.step o), h.1]
    congr 1
    obtain ⟨st, todo⟩ := x
    cases todo with
    | nil => rfl
    | cons i is => cases i <;> rfl

/-- The slower thread plays the same notes in the same order, under the same
slider, each at `c` times the time. -/
theorem slower_plays {c : Rat} {hc : 0 < c} (x : Cfg) (h : Level x) (sn : Seen Val) :
    (slowCfg c hc x).plays ((slower c hc).seen sn) = (x.plays sn).map fun (t, w, n) => (c * t, w, n) := by
  induction sn generalizing x with
  | nil => rfl
  | cons o sn ih =>
    have hw : warpOf (o.map (slowEntry c hc)) = warpOf o := by
      rcases o with _ | ⟨a, k, v⟩
      · rfl
      · cases v <;> rfl
    show (match (slowCfg c hc x).todo with
      | .play n :: _ => [((slowCfg c hc x).st.now, warpOf (o.map (slowEntry c hc)), n)]
      | _ => []) ++ ((slowCfg c hc x).step exact (o.map (slowEntry c hc))).plays ((slower c hc).seen sn) = _
    rw [slow_step x h, ih _ (h.step o), hw]
    simp only [Cfg.plays, List.map_append]
    congr 1
    obtain ⟨st, todo⟩ := x
    cases todo with
    | nil => simp [slowCfg, slowProg]
    | cons i is => cases i <;> simp [slowCfg, slowProg, slowSt]

#print axioms slower_same
#print axioms sounds_plays
#print axioms slower_plays

/-! ## Computed sessions -/

section Examples
open Before

/-- A session that begins with a beat lasting `p`. -/
def at_ (p : Per) (ths : List (Thread Val Cfg)) (ins : Store Val) : Sys Val Cfg :=
  session (ths.map fun th => { th with prog := { th.prog with st := { th.prog.st with first := p } } }) ins

/-- The numbers each thread has read. -/
def got (s : Sys Val Cfg) : List (List Nat) := s.threads.map fun th => th.seen.filterMap fun o =>
  o.bind fun e => match e.val with | .num n => some n | _ => none

/-- Two threads that meet on a beat. The second's `get` there doesn't see what the
first sets on that beat. Its `sync` hears it, and so does a `get` after that. -/
def pair : List (Thread Val Cfg) :=
  [thread 0 [.sleep 4, .set "/a" 1, .play 60, .sleep 4, .set "/a" 2],
   thread 1 [.sleep 4, .get ["/a"], .sync ["/a"], .sync ["/a"], .play 72, .get ["/a"]]]

/-- With a beat lasting 1, and 1000. Same numbers, and the notes on the same
beats: 4 and 8, after the schedule-ahead of 20. -/
example : got ((at_ 1 pair []).runFor 100 100) = [[], [1, 2, 2]] ∧
    got ((at_ 1000 pair []).runFor 100000 100) = [[], [1, 2, 2]] := by decide +kernel
example : heard ((at_ 1 pair []).runFor 100 100) = [[24], [28]] ∧
    heard ((at_ 1000 pair []).runFor 100000 100) = [[4020], [8020]] := by decide +kernel

/-! ### Where BPM does change what a thread sees -/

/-- A real-time thread acts `ahead` later than the others do for the same beat.
At a slow tempo that is less than a beat, and at a fast one it is many, so it
sees a `set` from a later beat. -/
def realTime : List (Thread Val Cfg) :=
  [thread 0 [.sleep 5, .set "/a" 1], thread 1 [.useRealTime, .sleep 4, .get ["/a"]]]
example : got ((at_ 25 realTime []).runFor 1000 100) = [[], []] ∧
    got ((at_ 1 realTime []).runFor 1000 100) = [[], [1]] := by decide +kernel

/-- Only Link's tempo changes, and one thread has a BPM of its own. -/
def ownBpm : List (Thread Val Cfg) :=
  [thread 0 [.sleep 4, .set "/a" 1], thread 1 [.useBpm 20, .sleep 5, .get ["/a"]]]
example : got ((at_ 20 ownBpm []).runFor 1000 100) = [[], [1]] ∧
    got ((at_ 40 ownBpm []).runFor 1000 100) = [[], []] := by decide +kernel

/-- A note from outside comes at its second, not on its beat. -/
def noteAt50 : Store Val := [input 50 0 "/a" (.num 1)]
example : got ((at_ 20 [thread 0 [.sleep 4, .get ["/a"]]] noteAt50).runFor 1000 100) = [[1]] ∧
    got ((at_ 10 [thread 0 [.sleep 4, .get ["/a"]]] noteAt50).runFor 1000 100) = [[]] := by decide +kernel

end Examples

end Tempo
