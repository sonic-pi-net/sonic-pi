-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Slower

/-
# A tempo that moves

What a tempo change may do, and what a session on Link looks like with the
tempo taken out of it. `Moving.lean` has the theorem.

`Fits`: a tempo change adds a line that joins the one before it, and moves only
beats heard more than the schedule-ahead after it. `change` makes such a line,
as `set_link_bpm!` does, and `curve` is any number of them from outside: a DAW's
tempo automation.

`steady`: the same session at one tempo throughout. Every tempo change is taken
out, `set_link_bpm!` does nothing, and every other input stays on its beat.

`Cfg.did`: what a thread does, and when: each `set`, what each `get` and
`sync` gave it, and each note with the slider then.
-/

set_option linter.unusedVariables false
set_option linter.unusedSimpArgs false
set_option linter.deprecated false

open Store

namespace Tempo

/-! ## What a tempo change may do -/

/-- Lines that join up: each starts where the one before it had got to. -/
def Smooth (p : Per) : List Line → Prop
  | [] => True
  | l :: ls => l.at_ = timeAt p ls l.beat ∧ Smooth p ls

/-- When beat `b` is heard, by the tempo `g`. -/
def beatTime (p : Per) (b : Rat) (g : Option (Entry Val)) : Time := timeAt p (linesOf g) b

/-- The same, or both more than a schedule-ahead after `T`. -/
def Near (T : Time) (x y : Time) : Prop := x = y ∨ (T + ahead < x ∧ T + ahead < y)

/-- The tempo change `e` joins on, and moves only beats heard more than the
schedule-ahead after it. -/
structure Fits (p : Per) (S : Store Val) (e : Entry Val) : Prop where
  smooth : Smooth p (linesOf (some e))
  spares : ∀ b, Near e.key.time (beatTime p b (some e)) (beatTime p b (S.get [tempoAddr] e.key))

/-- The last tempo change of a session. -/
def lastTempo (S : Store Val) : Option (Entry Val) := best (laterBy (·.key)) (fun e => e.addr ∈ [tempoAddr]) S

/-- A change to `per`, made at time `t` by whoever reads the tempo `ls`. -/
def change (p : Per) (ls : List Line) (t : Time) (per : Per) : List Line :=
  let b := beatAt p ls (t + ahead)
  ⟨timeAt p ls b, b, per⟩ :: ls

/-- Tempo automation: each change in turn, at its time. -/
def curve (p : Per) : Nat → List Line → List (Time × Per) → Store Val
  | _, _, [] => []
  | i, ls, (t, per) :: cs => input t i tempoAddr (.tempo (change p ls t per)) :: curve p (i + 1) (change p ls t per) cs

/-! ## The session with the tempo taken out -/

/-- Time `t` of a session with tempo `L`, in a session at `q` throughout. -/
def level (p q : Per) (L : List Line) (t : Time) : Time := beatAt p L (t + ahead) * q.q

/-- The program with nothing in it that changes the tempo. `set_link_bpm!`
takes two actions, so two that do nothing take their place. -/
def steadyProg : List Instr → List Instr
  | [] => []
  | .setTempo _ :: is => .get [] :: .get [] :: steadyProg is
  | .putTempo _ :: is => .get [] :: steadyProg is
  | .aim b _ :: is => .aim b none :: steadyProg is
  | .inThread body :: is => .inThread (steadyProg body) :: steadyProg is
  | i :: is => i :: steadyProg is

section
variable (p q : Per) (L : List Line)

def steadyCfg (c : Cfg) : Cfg := ⟨{ c.st with now := level p q L c.st.now, own := none, first := q }, steadyProg c.todo⟩

def levelKey (k : Key) : Key := { k with time := level p q L k.time }
def levelEntry (e : Entry Val) : Entry Val := { e with key := levelKey p q L e.key }

/-- The session at `q` throughout, every other input on its beat. -/
def steady (s : Sys Val Cfg) : Sys Val Cfg :=
  { s with
    store := (s.store.filter fun e => decide (e.addr ≠ tempoAddr)).map (levelEntry p q L)
    threads := s.threads.map fun th => { th with prog := steadyCfg p q L th.prog, time := level p q L th.time } }
end

/-- One thing a thread did, and what came of it. -/
inductive Did where
  | set (addr : Addr) (n : Nat)
  | got (v : Option (Addr × Val))
  | cued (v : Option (Addr × Val))
  | played (note : Nat) (slider : Rat)
deriving DecidableEq, Repr

def itemOf (todo : List Instr) (o : Option (Entry Val)) : Option Did :=
  let v := o.map fun e => (e.addr, e.val)
  match todo with
  | .set a n :: _ => some (.set a n)
  | .get [] :: _ => none
  | .get _ :: _ => some (.got v)
  | .sync _ :: _ => some (.cued v)
  | .play n :: _ => some (.played n (warpOf o))
  | _ => none

/-- What a thread did, and when. -/
def Cfg.did (c : Cfg) : Seen Val → List (Time × Did)
  | [] => []
  | o :: seen => ((itemOf c.todo o).map fun d => ((c.step exact o).st.now, d)).toList ++ (c.step exact o).did seen

/-- A program for a thread that stays on Link and at the session's
schedule-ahead, and leaves the tempo entries to `set_link_bpm!`. -/
def Plain : List Instr → Prop
  | [] => True
  | .set a _ :: is => a ≠ tempoAddr ∧ Plain is
  | .get as :: is => tempoAddr ∉ as ∧ Plain is
  | .sync as :: is => tempoAddr ∉ as ∧ Plain is
  | .inThread body :: is => Plain body ∧ Plain is
  | .play _ :: is => Plain is
  | .sleep _ :: is => Plain is
  | .useLink :: is => Plain is
  | .setTempo _ :: is => Plain is
  | _ :: _ => False

/-! ## Beats and times, to and fro -/

theorem Smooth.joined {p : Per} {ls : List Line} (h : Smooth p ls) : Joined p ls := by
  induction ls with
  | nil => trivial
  | cons l ls ih => exact ⟨Time.le_of_eq h.1.symm, ih h.2⟩

/-- With lines that join up every time is some beat's. -/
theorem timeAt_beatAt {p : Per} {ls : List Line} (h : Smooth p ls) (t : Time) : timeAt p ls (beatAt p ls t) = t := by
  induction ls with
  | nil => exact (firstLine p).timeOf_beatOf t
  | cons l ls ih =>
    obtain ⟨ha, hs⟩ := h
    simp only [beatAt, timeAt]
    split
    · rename_i hle
      rw [if_pos (l.beatOf_from hle)]
      exact l.timeOf_beatOf t
    · rename_i hle
      rw [if_neg, ih hs]
      intro hb
      have := timeAt_mono hs.joined hb
      rw [ih hs, ← ha] at this
      exact hle this

theorem change_smooth {p : Per} {ls : List Line} (h : Smooth p ls) (t : Time) (per : Per) : Smooth p (change p ls t per) :=
  ⟨rfl, h⟩

theorem change_spares {p : Per} {ls : List Line} (h : Smooth p ls) (t : Time) (per : Per) (b : Rat) :
    Near t (timeAt p (change p ls t per) b) (timeAt p ls b) := by
  generalize hn : beatAt p ls (t + ahead) = n
  have hT : timeAt p ls n = t + ahead := hn ▸ timeAt_beatAt h _
  simp only [change, hn, timeAt]
  split
  · rename_i hle
    rcases Time.lt_or_eq_of_le hle with hlt | rfl
    · right
      have h1 := Line.timeOf_lt ⟨timeAt p ls n, n, per⟩ hlt
      have h2 := timeAt_lt h.joined hlt
      have h3 : Line.timeOf ⟨timeAt p ls n, n, per⟩ n = timeAt p ls n := Line.timeOf_start _
      constructor <;> time_arith
    · exact Or.inl (Line.timeOf_start _)
  · exact Or.inl rfl

/-! ## A beat that is close enough has its last time -/

theorem Near.refl (T x : Time) : Near T x x := Or.inl rfl
theorem Near.symm {T x y : Time} (h : Near T x y) : Near T y x := by
  rcases h with h | ⟨h1, h2⟩
  · exact Or.inl h.symm
  · exact Or.inr ⟨h2, h1⟩
theorem Near.trans {T x y z : Time} (h : Near T x y) (h' : Near T y z) : Near T x z := by
  rcases h with rfl | ⟨h1, h2⟩
  · exact h'
  · rcases h' with rfl | ⟨h3, h4⟩
    · exact Or.inr ⟨h1, h2⟩
    · exact Or.inr ⟨h1, h4⟩
theorem Near.sooner {T T' x y : Time} (h : Near T x y) (hT : T' ≤ T) : Near T' x y := by
  rcases h with rfl | ⟨h1, h2⟩
  · exact Or.inl rfl
  · exact Or.inr ⟨by time_arith, by time_arith⟩

def IsTempo (e : Entry Val) : Prop := e.addr = tempoAddr

theorem isTempo_iff (e : Entry Val) : e.addr ∈ [tempoAddr] ↔ IsTempo e := by simp [IsTempo]

/-- Read the tempo at `k`. If every change after that is at `T` or later, then
a beat heard by `T` plus the schedule-ahead is already where it will end up. -/
theorem drift {p : Per} {S : Store Val} (hu : KeysUnique S) (hF : ∀ e ∈ S, IsTempo e → Fits p S e) {k : Key} {T : Time}
    (hT : ∀ e ∈ S, IsTempo e → ¬ e.key < k → T ≤ e.key.time) (b : Rat) :
    Near T (beatTime p b (S.get [tempoAddr] k)) (beatTime p b (lastTempo S)) := by
  have chain : ∀ n, ∀ e ∈ S, IsTempo e → ¬ e.key < k → (S.filter (fun x => decide (x.key < e.key))).length = n →
      Near T (beatTime p b (S.get [tempoAddr] k)) (beatTime p b (some e)) := by
    intro n
    induction n using Nat.strongRecOn with
    | ind n ih =>
      intro e he hea hk hn
      have hf := ((hF e he hea).spares b).sooner (hT e he hea hk)
      refine Near.trans ?_ hf.symm
      cases hp : S.get [tempoAddr] e.key with
      | none =>
        have : S.get [tempoAddr] k = none := by
          rw [get_any_none_iff]
          intro x hx hxa hxk
          exact get_any_none_iff.mp hp x hx hxa (Key.lt_of_lt_of_le hxk (Key.not_lt.mp hk))
        rw [this]; exact Near.refl _ _
      | some x =>
        obtain ⟨h1, h2, h3, h4⟩ := get_any_mem hp
        by_cases hxk : x.key < k
        · have : S.get [tempoAddr] k = some x :=
            (get_any_eq_some_iff hu).mpr ⟨h1, h2, hxk, fun y hy hya hyk => h4 y hy hya (Key.lt_of_lt_of_le hyk (Key.not_lt.mp hk))⟩
          rw [this]; exact Near.refl _ _
        · exact ih _ (hn ▸ count_lt h1 h3) x h1 ((isTempo_iff x).mp h2) hxk rfl
  cases hl : lastTempo S with
  | none =>
    have : S.get [tempoAddr] k = none := by
      rw [get_any_none_iff]
      intro x hx hxa _
      exact best_eq_none_iff.mp hl x hx hxa
    rw [this]; exact Near.refl _ _
  | some e =>
    obtain ⟨h1, h2, h3⟩ := best_isBest (laterBy_beats _) hl
    by_cases hk : e.key < k
    · have : S.get [tempoAddr] k = some e :=
        (get_any_eq_some_iff hu).mpr ⟨h1, h2, hk, fun y hy hya _ => Key.not_lt.mp (h3 y hy hya)⟩
      rw [this]; exact Near.refl _ _
    · exact chain _ e h1 ((isTempo_iff e).mp h2) hk rfl

theorem get_smooth {p : Per} {S : Store Val} (hF : ∀ e ∈ S, IsTempo e → Fits p S e) (k : Key) :
    Smooth p (linesOf (S.get [tempoAddr] k)) := by
  cases h : S.get [tempoAddr] k with
  | none => trivial
  | some e =>
    obtain ⟨h1, h2, _⟩ := get_any_mem h
    exact (hF e h1 ((isTempo_iff e).mp h2)).smooth

theorem last_smooth {p : Per} {S : Store Val} (hF : ∀ e ∈ S, IsTempo e → Fits p S e) : Smooth p (linesOf (lastTempo S)) := by
  cases h : lastTempo S with
  | none => trivial
  | some e =>
    obtain ⟨h1, h2, _⟩ := best_isBest (laterBy_beats _) h
    exact (hF e h1 ((isTempo_iff e).mp h2)).smooth

/-! ## Stretching time keeps its order -/

/-- When beat `b` comes round for a thread at the session's schedule-ahead. -/
def wakeAt (p : Per) (L : List Line) (b : Rat) : Time := timeAt p L b - ahead

section
variable {p q : Per} {L : List Line} (hL : Smooth p L)
include hL

theorem level_wakeAt (b : Rat) : level p q L (wakeAt p L b) = b * q.q := by
  simp only [level, wakeAt]
  rw [show timeAt p L b - ahead + ahead = timeAt p L b by time_arith, beatAt_timeAt hL.joined]

theorem wakeAt_beat (t : Time) : wakeAt p L (beatAt p L (t + ahead)) = t := by
  simp only [wakeAt, timeAt_beatAt hL]; time_arith

theorem level_lt_beat {t : Time} {b : Rat} : level p q L t < b * q.q ↔ t < wakeAt p L b := by
  have h1 : level p q L t < b * q.q ↔ beatAt p L (t + ahead) < b := by
    unfold level
    constructor
    · intro h
      apply Time.not_le.mp; intro h'
      have := Rat.mul_le_mul_of_nonneg_right h' (Time.le_of_lt q.pos)
      exact Time.not_lt.mpr this h
    · intro h; exact Rat.mul_lt_mul_of_pos_right h q.pos
  rw [h1]
  have h2 := wakeAt_beat hL t
  constructor
  · intro h
    have := timeAt_lt hL.joined h
    simp only [wakeAt] at h2 ⊢; time_arith
  · intro h
    apply Time.not_le.mp; intro h'
    have := timeAt_mono hL.joined h'
    simp only [wakeAt] at h2 h; time_arith

theorem level_lt {t t' : Time} : level p q L t < level p q L t' ↔ t < t' := by
  have := level_lt_beat (q := q) hL (t := t) (b := beatAt p L (t' + ahead))
  rwa [wakeAt_beat hL] at this

theorem level_le {t t' : Time} : level p q L t ≤ level p q L t' ↔ t ≤ t' := by
  rw [← Time.not_lt, level_lt hL, Time.not_lt]
end

end Tempo
