-- SPDX-License-Identifier: AGPL-3.0-or-later
/-
# Keys

Every entry in Time State has a key, and keys decide everything: which entry a
`get` returns, which entry a `sync` wakes on, and the order threads act in.
Nothing here mentions a wall clock, a thread's run order or an arrival order.

A key is, compared in this order:
* `time`: session time;
* `round`: 0 for anything done at that time by a thread that slept to it or
  started there, or by an outside source; a thread woken by a cue acts in the
  round after the cue's, at the cue's time (decision D2, like VHDL's delta
  cycles);
* `prio`: outside sources (-100) before threads (0), and then the
  name of the `live_loop` the thread belongs to, or none. So the names in the
  code settle which of two loops comes first, and not when they were started
  (decision D24);
* `thread`: the thread's path, compared left to right, a path before any
  longer path that starts with it;
* `n`: the thread's own counter, one more for every action.

The old scheduler's key was `[time, priority, path, delta]`, which is this without `round`.
-/

/-- Session time, as an exact fraction. A beat at 130 BPM is not a whole number
of any tick a clock would use, so nothing here is rounded. A time is rounded
only when it leaves for the engine. -/
abbrev Time := Rat

/-- Arithmetic and order on times. -/
macro "time_arith" : tactic => `(tactic| grind)

instance : Ord Rat := ⟨fun a b => if a < b then .lt else if b < a then .gt else .eq⟩

namespace Time

theorem compare_def (a b : Rat) : compare a b = if a < b then .lt else if b < a then .gt else .eq := rfl
theorem compare_eq_lt {a b : Rat} : compare a b = .lt ↔ a < b := by rw [compare_def]; grind
theorem compare_eq_gt {a b : Rat} : compare a b = .gt ↔ b < a := by rw [compare_def]; grind
theorem compare_eq_eq {a b : Rat} : compare a b = .eq ↔ a = b := by rw [compare_def]; grind

set_option linter.unusedVariables false
variable {a b c : Rat}
theorem le_refl (a : Rat) : a ≤ a := by grind
theorem lt_irrefl (a : Rat) : ¬ a < a := by grind
theorem le_trans (h : a ≤ b) (h' : b ≤ c) : a ≤ c := by grind
theorem lt_trans (h : a < b) (h' : b < c) : a < c := by grind
theorem lt_of_lt_of_le (h : a < b) (h' : b ≤ c) : a < c := by grind
theorem lt_of_le_of_lt (h : a ≤ b) (h' : b < c) : a < c := by grind
theorem le_of_lt (h : a < b) : a ≤ b := by grind
theorem le_of_eq (h : a = b) : a ≤ b := by grind
theorem le_antisymm (h : a ≤ b) (h' : b ≤ a) : a = b := by grind
theorem not_lt : ¬ a < b ↔ b ≤ a := by grind
theorem not_le : ¬ a ≤ b ↔ b < a := by grind
theorem lt_or_le (a b : Rat) : a < b ∨ b ≤ a := by grind
theorem lt_or_eq_of_le (h : a ≤ b) : a < b ∨ a = b := by grind
theorem lt_trichotomy (a b : Rat) : a < b ∨ a = b ∨ b < a := by grind
theorem max_def (a b : Rat) : max a b = if a ≤ b then b else a := rfl
theorem le_max_left (a b : Rat) : a ≤ max a b := by rw [max_def]; grind
theorem le_max_right (a b : Rat) : b ≤ max a b := by rw [max_def]; grind
theorem max_eq_right (h : a ≤ b) : max a b = b := by rw [max_def]; grind
theorem max_eq_left (h : b ≤ a) : max a b = a := by rw [max_def]; grind

end Time

instance : Std.TransCmp (compare : Rat → Rat → Ordering) where
  eq_swap {a b} := by
    rcases Time.lt_trichotomy a b with h | h | h
    · rw [Time.compare_eq_lt.mpr h, Time.compare_eq_gt.mpr h]; rfl
    · rw [Time.compare_eq_eq.mpr h, Time.compare_eq_eq.mpr h.symm]; rfl
    · rw [Time.compare_eq_gt.mpr h, Time.compare_eq_lt.mpr h]; rfl
  isLE_trans {a b c} h h' := by
    have le : ∀ {x y : Rat}, (compare x y).isLE ↔ x ≤ y := by
      intro x y
      rcases Time.lt_trichotomy x y with h | h | h
      · rw [Time.compare_eq_lt.mpr h]; simp [Time.le_of_lt h]
      · rw [Time.compare_eq_eq.mpr h]; simp [Time.le_of_eq h]
      · rw [Time.compare_eq_gt.mpr h]; simp [Time.not_le.mpr h]
    rw [le] at *
    exact Time.le_trans h h'
instance : Std.LawfulEqCmp (compare : Rat → Rat → Ordering) where
  compare_self {a} := Time.compare_eq_eq.mpr rfl
  eq_of_compare h := Time.compare_eq_eq.mp h
instance : Std.TransOrd Rat := inferInstanceAs (Std.TransCmp (compare : Rat → Rat → Ordering))
instance : Std.LawfulEqOrd Rat := inferInstanceAs (Std.LawfulEqCmp (compare : Rat → Rat → Ordering))

/-- A thread's priority: a level, and the name of its `live_loop`, as its
letters' numbers. A thread in no `live_loop` has no letters. -/
structure Rank where
  level : Int
  name  : List Nat := []
deriving DecidableEq, Repr, Inhabited

/-- No name. -/
instance : Coe Int Rank := ⟨fun l => { level := l }⟩
instance (n : Nat) : OfNat Rank n := ⟨{ level := n }⟩
instance : Neg Rank := ⟨fun r => { r with level := -r.level }⟩

def Rank.cmp : Rank → Rank → Ordering := compareLex (compareOn (·.level)) (compareOn (·.name))
instance : Ord Rank := ⟨Rank.cmp⟩

/-- Who acted, at what priority, and which of their actions it was. -/
structure Step where
  prio   : Rank
  thread : List Nat
  n      : Nat
deriving DecidableEq, Repr, Inhabited

structure Key where
  time  : Time
  round : Nat
  step  : Step
deriving DecidableEq, Repr, Inhabited

/-- Compare by priority, then thread path, then counter. -/
def Step.cmp : Step → Step → Ordering :=
  compareLex (compareOn (·.prio)) (compareLex (compareOn (·.thread)) (compareOn (·.n)))

instance : Ord Step := ⟨Step.cmp⟩

/-- Compare by time, then round, then step. -/
def Key.cmp : Key → Key → Ordering :=
  compareLex (compareOn (·.time)) (compareLex (compareOn (·.round)) (compareOn (·.step)))

namespace Key

instance : LT Key := ⟨fun a b => Key.cmp a b = .lt⟩
instance : LE Key := ⟨fun a b => Key.cmp a b ≠ .gt⟩
instance (a b : Key) : Decidable (a < b) := inferInstanceAs (Decidable (_ = _))
instance (a b : Key) : Decidable (a ≤ b) := inferInstanceAs (Decidable (_ ≠ _))

end Key

/-! ## The comparison laws

Lean's core library proves the laws for `Nat`, lexicographic lists and
`compareLex`; these put them together with the ones for fractions above. -/

instance : Std.TransCmp Rank.cmp := by
  unfold Rank.cmp; infer_instance

instance : Std.LawfulEqCmp Rank.cmp where
  compare_self := Std.ReflCmp.compare_self
  eq_of_compare {a b} h := by
    simp only [Rank.cmp, compareLex_eq_eq, compareOn] at h
    obtain ⟨h1, h2⟩ := h
    cases a; cases b
    simp only at h1 h2
    rw [Std.LawfulEqOrd.eq_of_compare h1, Std.LawfulEqOrd.eq_of_compare h2]

instance : Std.TransOrd Rank := inferInstanceAs (Std.TransCmp Rank.cmp)
instance : Std.LawfulEqOrd Rank := inferInstanceAs (Std.LawfulEqCmp Rank.cmp)

theorem Rank.lt_of_level {a b : Rank} (h : a.level < b.level) : compare a b = .lt := by
  show Rank.cmp a b = .lt
  simp only [Rank.cmp, compareLex, compareOn, Int.compare_eq_lt.mpr h]; rfl

instance : Std.TransCmp Step.cmp := by
  unfold Step.cmp; infer_instance

instance : Std.LawfulEqCmp Step.cmp where
  compare_self := Std.ReflCmp.compare_self
  eq_of_compare {a b} h := by
    simp only [Step.cmp, compareLex_eq_eq, compareOn] at h
    obtain ⟨h1, h2, h3⟩ := h
    cases a; cases b
    simp only at h1 h2 h3
    rw [Std.LawfulEqOrd.eq_of_compare h1, Std.LawfulEqOrd.eq_of_compare h2,
      Std.LawfulEqOrd.eq_of_compare h3]

instance : Std.TransOrd Step := inferInstanceAs (Std.TransCmp Step.cmp)
instance : Std.LawfulEqOrd Step := inferInstanceAs (Std.LawfulEqCmp Step.cmp)

instance : Std.TransCmp Key.cmp := by
  unfold Key.cmp; infer_instance

instance : Std.LawfulEqCmp Key.cmp where
  compare_self := Std.ReflCmp.compare_self
  eq_of_compare {a b} h := by
    simp only [Key.cmp, compareLex_eq_eq, compareOn] at h
    obtain ⟨h1, h2, h3⟩ := h
    cases a; cases b
    simp only at h1 h2 h3
    rw [Std.LawfulEqOrd.eq_of_compare h1, Std.LawfulEqOrd.eq_of_compare h2,
      Std.LawfulEqOrd.eq_of_compare h3]

namespace Key

theorem lt_def {a b : Key} : a < b ↔ Key.cmp a b = .lt := Iff.rfl
theorem le_def {a b : Key} : a ≤ b ↔ Key.cmp a b ≠ .gt := Iff.rfl

theorem lt_irrefl (a : Key) : ¬ a < a := by
  rw [lt_def, Std.ReflCmp.compare_self (cmp := Key.cmp)]; decide

theorem lt_trans {a b c : Key} : a < b → b < c → a < c :=
  Std.TransCmp.lt_trans

theorem lt_trichotomy (a b : Key) : a < b ∨ a = b ∨ b < a := by
  rcases h : Key.cmp a b
  · exact Or.inl h
  · exact Or.inr (Or.inl (Std.LawfulEqCmp.eq_of_compare h))
  · exact Or.inr (Or.inr (Std.OrientedCmp.gt_iff_lt.mp h))

theorem le_iff_lt_or_eq {a b : Key} : a ≤ b ↔ a < b ∨ a = b := by
  rw [le_def, lt_def]
  constructor
  · intro h
    rcases hc : Key.cmp a b
    · exact Or.inl rfl
    · exact Or.inr (Std.LawfulEqCmp.eq_of_compare hc)
    · exact absurd hc h
  · rintro (h | rfl)
    · rw [h]; decide
    · rw [Std.ReflCmp.compare_self (cmp := Key.cmp)]; decide

theorem lt_asymm {a b : Key} (h : a < b) : ¬ b < a :=
  fun h' => lt_irrefl a (lt_trans h h')

theorem not_lt {a b : Key} : ¬ a < b ↔ b ≤ a := by
  rw [le_iff_lt_or_eq]
  constructor
  · intro h
    rcases lt_trichotomy a b with h' | h' | h'
    · exact absurd h' h
    · exact Or.inr h'.symm
    · exact Or.inl h'
  · rintro (h | rfl)
    · exact lt_asymm h
    · exact lt_irrefl _

theorem not_le {a b : Key} : ¬ a ≤ b ↔ b < a := by
  rw [← not_lt, Classical.not_not]

theorem le_refl (a : Key) : a ≤ a := le_iff_lt_or_eq.mpr (Or.inr rfl)

theorem le_of_lt {a b : Key} (h : a < b) : a ≤ b := le_iff_lt_or_eq.mpr (Or.inl h)

theorem lt_of_lt_of_le {a b c : Key} (h₁ : a < b) (h₂ : b ≤ c) : a < c := by
  rcases le_iff_lt_or_eq.mp h₂ with h₂ | rfl
  · exact lt_trans h₁ h₂
  · exact h₁

theorem lt_of_le_of_lt {a b c : Key} (h₁ : a ≤ b) (h₂ : b < c) : a < c := by
  rcases le_iff_lt_or_eq.mp h₁ with h₁ | rfl
  · exact lt_trans h₁ h₂
  · exact h₂

theorem le_trans {a b c : Key} (h₁ : a ≤ b) (h₂ : b ≤ c) : a ≤ c := by
  rcases le_iff_lt_or_eq.mp h₁ with h₁ | rfl
  · exact le_of_lt (lt_of_lt_of_le h₁ h₂)
  · exact h₂

theorem le_antisymm {a b : Key} (h₁ : a ≤ b) (h₂ : b ≤ a) : a = b := by
  rcases le_iff_lt_or_eq.mp h₁ with h₁ | h₁
  · exact absurd h₁ (not_lt.mpr h₂)
  · exact h₁

theorem cmp_unfold (a b : Key) : Key.cmp a b =
    ((compare a.time b.time).then ((compare a.round b.round).then (compare a.step b.step))) := rfl

theorem time_le_of_lt {a b : Key} (h : a < b) : a.time ≤ b.time := by
  rw [lt_def, cmp_unfold, Ordering.then_eq_lt] at h
  rcases h with h | ⟨h, _⟩
  · exact Time.le_of_lt (Time.compare_eq_lt.mp h)
  · exact Time.le_of_eq (Time.compare_eq_eq.mp h)

theorem time_le_of_le {a b : Key} (h : a ≤ b) : a.time ≤ b.time := by
  rcases le_iff_lt_or_eq.mp h with h | rfl
  · exact time_le_of_lt h
  · exact Time.le_refl _

theorem lt_of_time_lt {a b : Key} (h : a.time < b.time) : a < b := by
  rw [lt_def, cmp_unfold, Time.compare_eq_lt.mpr h]; rfl

/-- Same time, later round: later. This is what puts a woken thread after
its cue. -/
theorem lt_of_round_lt {a b : Key} (ht : a.time = b.time) (h : a.round < b.round) : a < b := by
  rw [lt_def, cmp_unfold, Time.compare_eq_eq.mpr ht, Nat.compare_eq_lt.mpr h]; rfl

/-- Same time and round, same thread and priority, later counter: later.
This is what puts a thread's next action after its last. -/
theorem lt_of_n_lt {a b : Key} (ht : a.time = b.time) (hr : a.round = b.round)
    (hp : a.step.prio = b.step.prio) (hth : a.step.thread = b.step.thread)
    (h : a.step.n < b.step.n) : a < b := by
  rw [lt_def, cmp_unfold, Time.compare_eq_eq.mpr ht, Nat.compare_eq_eq.mpr hr]
  show (Ordering.eq.then (Ordering.eq.then (Step.cmp a.step b.step))) = .lt
  simp only [Step.cmp, compareLex, compareOn, hp, hth, Std.ReflOrd.compare_self,
    Nat.compare_eq_lt.mpr h]
  rfl

theorem round_le_of_lt {a b : Key} (h : a < b) (ht : a.time = b.time) : a.round ≤ b.round := by
  rw [lt_def, cmp_unfold, Time.compare_eq_eq.mpr ht] at h
  change (compare a.round b.round).then (compare a.step b.step) = .lt at h
  rw [Ordering.then_eq_lt] at h
  rcases h with h | ⟨h, _⟩
  · exact Nat.le_of_lt (Nat.compare_eq_lt.mp h)
  · exact Nat.le_of_eq (Nat.compare_eq_eq.mp h)

/-- Same round and step, earlier or equal time: earlier or equal. -/
theorem le_of_time_le {a b : Key} (ht : a.time ≤ b.time) (hr : a.round = b.round) (hs : a.step = b.step) :
    a ≤ b := by
  rcases Time.lt_or_eq_of_le ht with h | h
  · exact le_of_lt (lt_of_time_lt h)
  · have : a = b := by cases a; cases b; simp_all
    rw [this]; exact le_refl _

end Key
