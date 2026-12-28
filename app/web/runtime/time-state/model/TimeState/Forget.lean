-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Tempo

/-!
# Letting old tempo changes go

A tempo entry holds every change before it, so that a beat before a change still
has its time (D14). With a DAW's tempo on a curve that is a list that never stops
growing. `forget from_ ls` keeps the changes back to the newest one that had come
by `from_`, and that one then goes for everything before it.

Theorem 36: nobody can tell, from `from_` on.
-/

namespace Tempo

def forget (from_ : Time) : List Line → List Line
  | [] => []
  | l :: ls => if l.at_ ≤ from_ then [l] else l :: forget from_ ls

/-- `timeAt`, when the oldest line goes for all before it. -/
def timeKept (p : Per) : List Line → Rat → Time
  | [], b => (firstLine p).timeOf b
  | [l], b => l.timeOf b
  | l :: ls, b => if l.beat ≤ b then l.timeOf b else timeKept p ls b
/-- `beatAt`, the same. -/
def beatKept (p : Per) : List Line → Time → Rat
  | [], t => (firstLine p).beatOf t
  | [l], t => l.beatOf t
  | l :: ls, t => if l.at_ ≤ t then l.beatOf t else beatKept p ls t

/-- Some change had come by `from_`, so there is something to go for the rest. -/
def Reaches (from_ : Time) (ls : List Line) : Prop := ∃ l ∈ ls, l.at_ ≤ from_

theorem forget_ne {from_ : Time} {ls : List Line} (h : ls ≠ []) : forget from_ ls ≠ [] := by
  cases ls with
  | nil => exact absurd rfl h
  | cons l ls => simp only [forget]; split <;> simp

theorem Reaches.tail {from_ : Time} {l : Line} {ls : List Line} (h : Reaches from_ (l :: ls)) (hl : ¬ l.at_ ≤ from_) :
    Reaches from_ ls := by
  obtain ⟨x, hx, hxf⟩ := h
  rcases List.mem_cons.mp hx with rfl | hx
  · exact absurd hxf hl
  · exact ⟨x, hx, hxf⟩

/-- **Any time from `from_` on has the beat it had.** -/
theorem forget_beat {p : Per} {from_ t : Time} (ht : from_ ≤ t) : ∀ {ls : List Line}, Reaches from_ ls →
    beatKept p (forget from_ ls) t = beatAt p ls t := by
  intro ls
  induction ls with
  | nil => rintro ⟨_, h, _⟩; cases h
  | cons l ls ih =>
    intro hr
    simp only [forget, beatAt]
    by_cases hl : l.at_ ≤ from_
    · rw [ite_eq_left hl, ite_eq_left (Time.le_trans hl ht)]; rfl
    · have hr := hr.tail hl
      have hne : forget from_ ls ≠ [] := forget_ne (by rintro rfl; obtain ⟨_, h, _⟩ := hr; cases h)
      rw [ite_eq_right hl, ← ih hr]
      generalize forget from_ ls = ks at hne
      cases ks with
      | nil => exact absurd rfl hne
      | cons k ks => rfl

/-- **Any beat heard from `from_` on is heard when it was**, and one from before
that is still before it. -/
theorem forget_time {p : Per} {from_ : Time} {b : Rat} : ∀ {ls : List Line}, Joined p ls → Reaches from_ ls →
    (from_ ≤ timeAt p ls b → timeKept p (forget from_ ls) b = timeAt p ls b) ∧
    (timeAt p ls b < from_ → timeKept p (forget from_ ls) b < from_) := by
  intro ls
  induction ls with
  | nil => rintro _ ⟨_, h, _⟩; cases h
  | cons l ls ih =>
    intro hj hr
    simp only [forget]
    by_cases hl : l.at_ ≤ from_
    · rw [ite_eq_left hl]
      show (_ → l.timeOf b = _) ∧ (_ → l.timeOf b < _)
      by_cases hb : l.beat ≤ b
      · simp only [timeAt, ite_eq_left hb]; exact ⟨fun _ => trivial, id⟩
      · have hb : b < l.beat := by grind
        have h1 : l.timeOf b < l.timeOf l.beat := l.timeOf_lt hb
        have h2 : l.timeOf l.beat = l.at_ := by simp only [Line.timeOf]; time_arith
        have h3 := timeAt_lt hj hb
        have h4 : timeAt p (l :: ls) l.beat = l.at_ := by simp only [timeAt, ite_eq_left (Rat.le_refl), h2]
        exact ⟨fun h => absurd h (by time_arith), fun _ => by time_arith⟩
    · have hr := hr.tail hl
      have hne : forget from_ ls ≠ [] := forget_ne (by rintro rfl; obtain ⟨_, h, _⟩ := hr; cases h)
      have ih := ih hj.2 hr
      rw [ite_eq_right hl]
      generalize forget from_ ls = ks at hne ih
      cases ks with
      | nil => exact absurd rfl hne
      | cons k ks =>
        simp only [timeAt]
        show (_ → (if l.beat ≤ b then l.timeOf b else timeKept p (k :: ks) b) = _) ∧ (_ → (if l.beat ≤ b then l.timeOf b else timeKept p (k :: ks) b) < _)
        split
        · exact ⟨fun _ => rfl, id⟩
        · exact ih

#print axioms forget_beat
#print axioms forget_time

end Tempo
