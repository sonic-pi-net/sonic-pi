-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Key

/-
# Picking the best item

`get` (the newest entry before a key), `sync` (the oldest after one) and the
param table (the newest write that has landed) all walk a list keeping the
best item so far. This file defines that walk once and proves what it
returns: the item nothing else beats, and the only one when keys are unique.
-/

set_option linter.unusedSectionVars false
set_option linter.deprecated false
set_option linter.unusedVariables false

variable {α : Type}

/-- Keep `x` if it beats the best so far. -/
def pick (beats : α → α → Prop) [DecidableRel beats] : Option α → α → Option α
  | none, x => some x
  | some b, x => if beats x b then some x else some b

/-- The best item of `l` that passes `P`. -/
def best (beats : α → α → Prop) [DecidableRel beats] (P : α → Prop) [DecidablePred P]
    (l : List α) : Option α :=
  l.foldl (fun b x => if P x then pick beats b x else b) none

/-- What `beats` must be for "the best" to make sense: a strict total order
on keys. -/
structure Beats (key : α → Key) (beats : α → α → Prop) : Prop where
  irrefl : ∀ a, ¬ beats a a
  trans  : ∀ {a b c}, beats a b → beats b c → beats a c
  total  : ∀ a b, key a ≠ key b → beats a b ∨ beats b a
  resp   : ∀ {a b} c, key a = key b → (beats a c ↔ beats b c) ∧ (beats c a ↔ beats c b)

/-- A later key beats an earlier one. -/
def laterBy (key : α → Key) : α → α → Prop := fun x y => key y < key x
/-- An earlier key beats a later one. -/
def earlierBy (key : α → Key) : α → α → Prop := fun x y => key x < key y

instance (key : α → Key) : DecidableRel (laterBy key) := fun x y => inferInstanceAs (Decidable (key y < key x))
instance (key : α → Key) : DecidableRel (earlierBy key) := fun x y => inferInstanceAs (Decidable (key x < key y))

theorem laterBy_beats (key : α → Key) : Beats key (laterBy key) where
  irrefl a := Key.lt_irrefl _
  trans h₁ h₂ := Key.lt_trans h₂ h₁
  total a b h := by
    rcases Key.lt_trichotomy (key a) (key b) with h' | h' | h'
    · exact Or.inr h'
    · exact absurd h' h
    · exact Or.inl h'
  resp c h := by simp [laterBy, h]

theorem earlierBy_beats (key : α → Key) : Beats key (earlierBy key) where
  irrefl a := Key.lt_irrefl _
  trans h₁ h₂ := Key.lt_trans h₁ h₂
  total a b h := by
    rcases Key.lt_trichotomy (key a) (key b) with h' | h' | h'
    · exact Or.inl h'
    · exact absurd h' h
    · exact Or.inr h'
  resp c h := by simp [earlierBy, h]

/-- `x` passes `P`, is in `l`, and nothing in `l` that passes `P` beats it. -/
def IsBest (beats : α → α → Prop) (P : α → Prop) (l : List α) (x : α) : Prop :=
  x ∈ l ∧ P x ∧ ∀ y ∈ l, P y → ¬ beats y x

namespace Beats
variable {key : α → Key} {beats : α → α → Prop}

theorem asymm (hb : Beats key beats) {a b : α} (h : beats a b) : ¬ beats b a :=
  fun h' => hb.irrefl a (hb.trans h h')

/-- Not being beaten is transitive. -/
theorem not_trans (hb : Beats key beats) {a b c : α} (h₁ : ¬ beats a b) (h₂ : ¬ beats b c) :
    ¬ beats a c := by
  intro hac
  by_cases hbc : key b = key c
  · exact h₁ ((hb.resp a hbc).2.mpr hac)
  · rcases hb.total b c hbc with h | h
    · exact h₂ h
    · exact h₁ (hb.trans hac h)

end Beats

section
variable {beats : α → α → Prop} [DecidableRel beats] {P : α → Prop} [DecidablePred P]

theorem pick_ne_none (b : Option α) (x : α) : pick beats b x ≠ none := by
  cases b with
  | none => simp [pick]
  | some b => simp only [pick]; split <;> simp

theorem foldl_best_none (l : List α) (init : Option α) :
    l.foldl (fun b x => if P x then pick beats b x else b) init = none ↔
      init = none ∧ ∀ x ∈ l, ¬ P x := by
  induction l generalizing init with
  | nil => simp
  | cons x l ih =>
    rw [List.foldl_cons, ih]
    by_cases hx : P x
    · rw [if_pos hx]
      constructor
      · rintro ⟨h, _⟩; exact absurd h (pick_ne_none _ _)
      · rintro ⟨_, h⟩; exact absurd hx (h x (List.mem_cons_self ..))
    · rw [if_neg hx]
      simp only [List.mem_cons, forall_eq_or_imp]
      exact ⟨fun ⟨a, b⟩ => ⟨a, hx, b⟩, fun ⟨a, _, b⟩ => ⟨a, b⟩⟩

/-- What one look at an item does to the best so far. -/
theorem step_facts {key : α → Key} (hb : Beats key beats) (init : Option α) (e : α) :
    (∀ b, init = some b → ∃ r, (if P e then pick beats init e else init) = some r ∧ ¬ beats b r) ∧
    (P e → ∃ r, (if P e then pick beats init e else init) = some r ∧ ¬ beats e r) ∧
    (∀ r, (if P e then pick beats init e else init) = some r → init = some r ∨ (r = e ∧ P e)) := by
  by_cases he : P e
  · rw [if_pos he]
    cases init with
    | none =>
      refine ⟨by simp, fun _ => ⟨e, rfl, hb.irrefl e⟩, ?_⟩
      intro r hr; simp only [pick, Option.some.injEq] at hr; exact Or.inr ⟨hr.symm, he⟩
    | some b =>
      simp only [pick]
      by_cases hbe : beats e b
      · rw [if_pos hbe]
        refine ⟨fun b' hb' => ?_, fun _ => ⟨e, rfl, hb.irrefl e⟩, fun r hr => ?_⟩
        · cases hb'; exact ⟨e, rfl, hb.asymm hbe⟩
        · cases hr; exact Or.inr ⟨rfl, he⟩
      · rw [if_neg hbe]
        refine ⟨fun b' hb' => ?_, fun _ => ⟨b, rfl, hbe⟩, fun r hr => Or.inl hr⟩
        cases hb'; exact ⟨b, rfl, hb.irrefl b⟩
  · rw [if_neg he]
    exact ⟨fun b hb' => ⟨b, hb', hb.irrefl b⟩, fun h => absurd h he, fun r hr => Or.inl hr⟩

theorem foldl_best_some {key : α → Key} (hb : Beats key beats) (l : List α) (init : Option α) (x : α)
    (h : l.foldl (fun b x => if P x then pick beats b x else b) init = some x) :
    (init = some x ∨ (x ∈ l ∧ P x)) ∧ (∀ b, init = some b → ¬ beats b x) ∧
      ∀ y ∈ l, P y → ¬ beats y x := by
  induction l generalizing init with
  | nil =>
    simp only [List.foldl_nil] at h
    subst h
    refine ⟨Or.inl rfl, ?_, by simp⟩
    intro b hb'; simp only [Option.some.injEq] at hb'; subst hb'; exact hb.irrefl _
  | cons e l ih =>
    rw [List.foldl_cons] at h
    obtain ⟨h1, h2, h3⟩ := ih _ h
    obtain ⟨fA, fB, fC⟩ := step_facts (P := P) hb init e
    refine ⟨?_, ?_, ?_⟩
    · rcases h1 with h1 | h1
      · rcases fC x h1 with h | ⟨rfl, he⟩
        · exact Or.inl h
        · exact Or.inr ⟨List.mem_cons_self .., he⟩
      · exact Or.inr ⟨List.mem_cons_of_mem _ h1.1, h1.2⟩
    · intro b hbi
      obtain ⟨r, hr, hbr⟩ := fA b hbi
      exact hb.not_trans hbr (h2 r hr)
    · intro y hy hPy
      rcases List.mem_cons.mp hy with rfl | hy
      · obtain ⟨r, hr, her⟩ := fB hPy
        exact hb.not_trans her (h2 r hr)
      · exact h3 y hy hPy

theorem best_eq_none_iff {l : List α} : best beats P l = none ↔ ∀ x ∈ l, ¬ P x := by
  unfold best; rw [foldl_best_none]; simp

theorem best_isBest {key : α → Key} (hb : Beats key beats) {l : List α} {x : α}
    (h : best beats P l = some x) : IsBest beats P l x := by
  obtain ⟨h1, _, h3⟩ := foldl_best_some hb l none x h
  rcases h1 with h1 | h1
  · cases h1
  · exact ⟨h1.1, h1.2, h3⟩

/-- In a list whose keys are unique, the key picks out the item. -/
theorem eq_of_key_eq {key : α → Key} {l : List α} (hu : (l.map key).Nodup) {x y : α}
    (hx : x ∈ l) (hy : y ∈ l) (h : key x = key y) : x = y := by
  induction l with
  | nil => cases hx
  | cons a l ih =>
    rw [List.map_cons, List.nodup_cons] at hu
    rcases List.mem_cons.mp hx with hxa | hx' <;> rcases List.mem_cons.mp hy with hya | hy'
    · rw [hxa, hya]
    · exact absurd (List.mem_map.mpr ⟨y, hy', by rw [← hxa]; exact h.symm⟩) hu.1
    · exact absurd (List.mem_map.mpr ⟨x, hx', by rw [← hya]; exact h⟩) hu.1
    · exact ih hu.2 hx' hy'

theorem isBest_unique {key : α → Key} (hb : Beats key beats) {l : List α} (hu : (l.map key).Nodup)
    {x y : α} (hx : IsBest beats P l x) (hy : IsBest beats P l y) : x = y := by
  by_cases h : key x = key y
  · exact eq_of_key_eq hu hx.1 hy.1 h
  · rcases hb.total x y h with h' | h'
    · exact absurd h' (hy.2.2 x hx.1 hx.2.1)
    · exact absurd h' (hx.2.2 y hy.1 hy.2.1)

theorem best_eq_some_iff {key : α → Key} (hb : Beats key beats) {l : List α} (hu : (l.map key).Nodup)
    {x : α} : best beats P l = some x ↔ IsBest beats P l x := by
  constructor
  · exact best_isBest hb
  · intro hx
    cases hbst : best beats P l with
    | none => exact absurd hx.2.1 (best_eq_none_iff.mp hbst x hx.1)
    | some y => rw [isBest_unique hb hu (best_isBest hb hbst) hx]

/-- Two lists that hold the same items passing `P` give the same best. -/
theorem best_congr {key : α → Key} (hb : Beats key beats) {l l' : List α}
    (hu : (l.map key).Nodup) (hu' : (l'.map key).Nodup)
    (h : ∀ x, P x → (x ∈ l ↔ x ∈ l')) : best beats P l = best beats P l' := by
  cases hbst : best beats P l with
  | none =>
    symm; rw [best_eq_none_iff]
    intro x hx hPx
    exact best_eq_none_iff.mp hbst x ((h x hPx).mpr hx) hPx
  | some x =>
    obtain ⟨hx, hPx, hmax⟩ := best_isBest hb hbst
    symm; rw [best_eq_some_iff hb hu']
    exact ⟨(h x hPx).mp hx, hPx, fun y hy hPy => hmax y ((h y hPy).mpr hy) hPy⟩

/-- A smaller list that still holds the best gives the same best. -/
theorem best_sub {key : α → Key} (hb : Beats key beats) {l l' : List α} (hu' : (l'.map key).Nodup)
    (hsub : ∀ x ∈ l', x ∈ l) (hkeep : ∀ x, best beats P l = some x → x ∈ l') :
    best beats P l' = best beats P l := by
  cases hbst : best beats P l with
  | none =>
    rw [best_eq_none_iff]
    intro x hx hPx
    exact best_eq_none_iff.mp hbst x (hsub x hx) hPx
  | some x =>
    obtain ⟨_, hPx, hmax⟩ := best_isBest hb hbst
    rw [best_eq_some_iff hb hu']
    exact ⟨hkeep x hbst, hPx, fun y hy hPy => hmax y (hsub y hy) hPy⟩

/-- Predicates that agree on the list give the same best. -/
theorem best_congr_pred {Q : α → Prop} [DecidablePred Q] {l : List α}
    (h : ∀ x ∈ l, (P x ↔ Q x)) : best beats P l = best beats Q l := by
  unfold best
  suffices ∀ init, l.foldl (fun b x => if P x then pick beats b x else b) init =
      l.foldl (fun b x => if Q x then pick beats b x else b) init from this none
  induction l with
  | nil => intro; rfl
  | cons a l ih =>
    intro init
    simp only [List.foldl_cons]
    have ha := h a (List.mem_cons_self ..)
    have : (if P a then pick beats init a else init) = (if Q a then pick beats init a else init) := by
      by_cases hp : P a
      · simp [hp, ha.mp hp]
      · simp [hp, mt ha.mpr hp]
    rw [this]
    exact ih (fun x hx => h x (List.mem_cons_of_mem _ hx)) _

/-- Two ways of beating that agree on the items of `l` pick the same best. -/
theorem best_congr_beats {b₁ b₂ : α → α → Prop} [DecidableRel b₁] [DecidableRel b₂] {l : List α}
    (h : ∀ x ∈ l, ∀ y ∈ l, (b₁ x y ↔ b₂ x y)) : best b₁ P l = best b₂ P l := by
  unfold best
  suffices ∀ (m : List α), (∀ x ∈ m, x ∈ l) → ∀ init, (∀ b, init = some b → b ∈ l) →
      m.foldl (fun b x => if P x then pick b₁ b x else b) init =
      m.foldl (fun b x => if P x then pick b₂ b x else b) init from
    this l (fun _ h => h) none (by simp)
  intro m
  induction m with
  | nil => intro _ _ _; rfl
  | cons a m ih =>
    intro hm init hinit
    have ha := hm a (List.mem_cons_self ..)
    simp only [List.foldl_cons]
    have heq : (if P a then pick b₁ init a else init) = (if P a then pick b₂ init a else init) := by
      by_cases hp : P a
      · rw [if_pos hp, if_pos hp]
        cases init with
        | none => rfl
        | some b =>
          have hb := hinit b rfl
          simp only [pick]
          by_cases h1 : b₁ a b
          · rw [if_pos h1, if_pos ((h a ha b hb).mp h1)]
          · rw [if_neg h1, if_neg (fun h2 => h1 ((h a ha b hb).mpr h2))]
      · rw [if_neg hp, if_neg hp]
    rw [heq]
    apply ih (fun x hx => hm x (List.mem_cons_of_mem _ hx))
    intro b hb
    by_cases hp : P a
    · rw [if_pos hp] at hb
      cases init with
      | none => simp only [pick, Option.some.injEq] at hb; rw [← hb]; exact ha
      | some c =>
        simp only [pick] at hb
        split at hb
        · simp only [Option.some.injEq] at hb; rw [← hb]; exact ha
        · simp only [Option.some.injEq] at hb; rw [← hb]; exact hinit c rfl
    · rw [if_neg hp] at hb; exact hinit b hb

end
