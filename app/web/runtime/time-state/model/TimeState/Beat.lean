-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Hear

/-
# Sleeping until a beat

A thread on Link sleeps until a beat, not for a length of time, and the tempo
can change while it sleeps. Tempo changes are entries in Time State like any
other, so a sleeping thread does this:

1. read the tempo, and work out when the beat is due;
2. wait until then, or until the tempo changes, whichever is first
   (`syncTill`); if it changed, start again.

Nothing here says what a tempo is or how a beat turns into a time. `due` is any
function from the tempo in force to a time, so the theorem covers any
arithmetic and any rounding, as long as it is always the same function.

`wakes_first_due`: the thread wakes at the first moment its beat is due by the
tempo in force at that moment, looking at every tempo change of the whole
session. `same_beat_same_time`: so two threads asleep until the same beat wake
at the same time, whenever each went to sleep.
-/

set_option linter.unusedSectionVars false
set_option linter.deprecated false
set_option linter.unusedVariables false
set_option linter.unusedSimpArgs false

open Store

variable {V P : Type}

/-! ## A thread does what it would do alone with the finished Time State -/

/-- `th` becomes `th'` by its own actions alone, reading store `S`. -/
inductive Alone (lang : List Nat → P → Seen V → Act V P) (S : Store V) (W : Rat) : Thread V P → Thread V P → Prop
  | refl {th} : Alone lang S W th th
  | step {th th₁ th₂ w r ch} : th.effect lang S W = some (th₁, w, r, ch) → Alone lang S W th₁ th₂ →
      Alone lang S W th th₂

/-- An action whose read still holds in `S` is the same action against `S`. -/
theorem Thread.effect_final {lang : List Nat → P → Seen V → Act V P} {th th' : Thread V P} {s S : Store V}
    {W : Rat} {w r ch} (he : th.effect lang s W = some (th', w, r, ch)) (h : ∀ x, r = some x → x.Holds S) :
    th.effect lang S W = some (th', w, r, ch) := by
  unfold Thread.effect at he ⊢
  split at he
  · rename_i addrs since hst
    simp only [Option.map_eq_some_iff] at he
    obtain ⟨a, _, he⟩ := he
    cases he
    have : S.sync addrs since = some a := h _ rfl
    simp [hst, this]
  · rename_i addrs since till hst
    split at he
    · rename_i a ha
      cases he
      have : S.sync addrs since = some a := h _ rfl
      simp [hst, cueBy_eq_some this (cueBy_some ha).2]
    · cases he
      have : ∀ a, S.sync addrs since = some a → till ≤ a.key.time := h _ rfl
      simp [hst, cueBy_eq_none this]
  · rename_i hst
    split at he
    · rename_i hc; simp only [hst, hc] at he ⊢; exact he
    · rename_i addrs back hc
      split at he
      · rename_i hb
        cases he
        have : S.get (th.look W addrs) (th.getKey back) = s.get (th.look W addrs) (th.getKey back) := h _ rfl
        simp [hst, hc, hb, this]
      · rename_i hb; simp [hst, hc, hb] at he ⊢; exact he
    · rename_i addrs hc
      have hm : S.missed (th.want addrs) th.heard th.key = s.missed (th.want addrs) th.heard th.key := by
        split at he <;> (rename_i hm; cases he; exact (h _ rfl : _ = _).trans hm.symm)
      simp only [hst, hc, hm] at he ⊢; exact he
    all_goals (rename_i hc; simp [hst, hc] at he ⊢; exact he)
  · cases he

theorem Alone.inv {lang : List Nat → P → Seen V → Act V P} {S : Store V} {W : Rat} {a b : Thread V P}
    (h : Alone lang S W a b) : b = a ∨ ∃ a₁ w r ch, a.effect lang S W = some (a₁, w, r, ch) ∧ Alone lang S W a₁ b := by
  cases h with
  | refl => exact Or.inl rfl
  | step he hr => exact Or.inr ⟨_, _, _, _, he, hr⟩

theorem Alone.trans {lang : List Nat → P → Seen V → Act V P} {S : Store V} {W : Rat} {a b c : Thread V P}
    (h : Alone lang S W a b) (h' : Alone lang S W b c) : Alone lang S W a c := by
  induction h with
  | refl => exact h'
  | step he _ ih => exact .step he (ih h')

theorem Thread.effect_n_le {lang : List Nat → P → Seen V → Act V P} {th th' : Thread V P} {s : Store V}
    {W : Rat} {w r ch} (he : th.effect lang s W = some (th', w, r, ch)) : th.n ≤ th'.n := by
  unfold Thread.effect at he
  split at he
  · simp only [Option.map_eq_some_iff] at he
    obtain ⟨_, _, he⟩ := he; cases he; exact Nat.le_succ _
  · split at he <;> cases he <;> exact Nat.le_succ _
  · split at he
    · cases he; exact Nat.le_succ _
    · split at he <;> cases he
      · exact Nat.le_succ _
      · exact Nat.le_refl _
    · split at he <;> cases he <;> exact Nat.le_succ _
    · split at he <;> cases he <;> exact Nat.le_succ _
    · cases he; exact Nat.le_succ _
    · cases he; exact Nat.le_succ _
    · cases he; exact Nat.le_refl _
  · cases he

theorem Alone.n_le {lang : List Nat → P → Seen V → Act V P} {S : Store V} {W : Rat} {a b : Thread V P}
    (h : Alone lang S W a b) : a.n ≤ b.n := by
  induction h with
  | refl => exact Nat.le_refl _
  | step he _ ih => exact Nat.le_trans (Thread.effect_n_le he) ih

theorem Alone.seen {lang : List Nat → P → Seen V → Act V P} {S : Store V} {W : Rat} {a b : Thread V P}
    (h : Alone lang S W a b) : b.path = a.path ∧ b.prog = a.prog ∧ a.seen <+: b.seen := by
  induction h with
  | refl => exact ⟨rfl, rfl, List.prefix_refl _⟩
  | step he _ ih =>
    obtain ⟨h1, h2, h3⟩ := Thread.effect_seen he
    exact ⟨ih.1.trans h1, ih.2.1.trans h2, h3.trans ih.2.2⟩

/-- Getting from waiting to running takes seeing something. -/
theorem Alone.seen_lt {lang : List Nat → P → Seen V → Act V P} {S : Store V} {W : Rat} {a b : Thread V P}
    (h : Alone lang S W a b) (ha : a.status ≠ .running) (hb : b.status = .running) :
    a.seen.length < b.seen.length := by
  cases h with
  | refl => exact absurd hb ha
  | step he hr =>
    have := hr.seen.2.2.length_le
    unfold Thread.effect at he
    split at he
    · simp only [Option.map_eq_some_iff] at he
      obtain ⟨_, _, he⟩ := he
      cases he; simp only [List.length_append, List.length_singleton] at this; omega
    · split at he <;> cases he <;> (simp only [List.length_append, List.length_singleton] at this; omega)
    · rename_i hst; exact absurd hst ha
    · cases he

/-- A running thread that has seen nothing new is where it was. -/
theorem Alone.same {lang : List Nat → P → Seen V → Act V P} {S : Store V} {W : Rat} {a b : Thread V P}
    (h : Alone lang S W a b) (ha : a.status = .running) (hb : b.status = .running)
    (hs : b.seen.length ≤ a.seen.length) : b = a := by
  cases h with
  | refl => rfl
  | step he hr =>
    exfalso
    have hle := hr.seen.2.2.length_le
    unfold Thread.effect at he
    simp only [ha] at he
    split at he
    · cases he; simp only [List.length_append, List.length_singleton] at hle; omega
    · split at he
      · cases he; simp only [List.length_append, List.length_singleton] at hle; omega
      · cases he; have := hr.seen_lt (by simp) hb; simp only at this; omega
    · split at he
      · cases he; simp only [List.length_append, List.length_singleton] at hle; omega
      · cases he; have := hr.seen_lt (by simp) hb; simp only at this; omega
    · split at he
      · cases he; simp only [List.length_append, List.length_singleton] at hle; omega
      · cases he; have := hr.seen_lt (by simp) hb; simp only at this; omega
    · cases he; simp only [List.length_append, List.length_singleton] at hle; omega
    · cases he; simp only [List.length_append, List.length_singleton] at hle; omega
    · cases he; have := hr.seen_lt (by simp) hb; simp only at this; omega

theorem Run.reads_grow {s s' : Sys V P} {ks : List Key} (hr : Run s ks s') : ∀ x ∈ s.reads, x ∈ s'.reads := by
  induction hr with
  | nil => exact fun _ h => h
  | cons ht _ ih =>
    cases ht with
    | mk hn =>
      intro x hx
      refine ih x ?_
      unfold Sys.act
      split
      · exact hx
      · exact List.mem_append_left _ hx

theorem Run.store_grows {s s' : Sys V P} {ks : List Key} (hr : Run s ks s') :
    (∀ e ∈ s.store, e ∈ s'.store) ∧ s'.lang = s.lang ∧ s'.window = s.window := by
  induction hr with
  | nil => exact ⟨fun _ h => h, rfl, rfl⟩
  | @cons s s₁ s₂ κ ks ht hr ih =>
    cases ht with
    | mk hn =>
      rename_i th
      obtain ⟨h1, h2, h3⟩ := ih
      obtain ⟨hl, hw⟩ := Sys.act_lang s th
      refine ⟨fun e he => h1 e ?_, h2.trans hl, h3.trans hw⟩
      unfold Sys.act
      split
      · exact he
      · exact List.mem_append_left _ he

/-- What a thread did in a run is what it does alone, reading any store in
which every read of the run still holds. And everything stored under its path
since was written by one of those actions. -/
theorem Run.alone {S : Store V} {s s' : Sys V P} {ks : List Key} (hr : Run s ks s') :
    ∀ {c : Option Key}, Kept s c → (∀ x ∈ s'.reads, x.Holds S) →
    ∀ th ∈ s.threads, ∀ th' ∈ s'.threads, th'.path = th.path →
      Alone s.lang S s.window th th' ∧
      ∀ e ∈ s'.store, e.key.step.thread = th.path → e ∈ s.store ∨
        ∃ X, Alone s.lang S s.window th X ∧ Alone s.lang S s.window X th' ∧ X.status = .running ∧
          (∃ a v d, s.lang X.path X.prog X.seen = .set a v d) ∧ e.key.step.n = X.n := by
  induction hr with
  | nil =>
    intro c K _ th hth th' hth' hp
    rw [path_inj K.paths hth' hth hp]
    exact ⟨.refl, fun e he _ => Or.inl he⟩
  | @cons s s₁ s₂ κ ks ht hr ih =>
    intro c K hS th hth th' hth' hp
    cases ht with
    | mk hn =>
      rename_i t
      have T : Tree s := ⟨K.paths, K.underT, K.placed⟩
      obtain ⟨ht, hk, _⟩ := Sys.next_spec hn
      obtain ⟨hl, hw⟩ := Sys.act_lang s t
      obtain ⟨t', w, r, ch, he, hstore, hcase⟩ := Sys.act_thread T hn hth
      have hread : ∀ x, r = some x → x.Holds S := by
        intro x hx
        refine hS x (hr.reads_grow x ?_)
        simp only [Sys.act, he, hx]
        exact List.mem_append_right _ (by simp)
      have he' := Thread.effect_final he hread
      have Sp := Thread.effect_spec hk he (K.placed t ht)
      rcases hcase with ⟨rfl, hm⟩ | ⟨hne, hm⟩
      · obtain ⟨h1, h2⟩ := ih (K.step hn) hS t' hm th' hth' (by rw [Sp.path]; exact hp)
        rw [hl, hw] at h1 h2
        refine ⟨.step he' h1, fun e hes hep => ?_⟩
        rcases h2 e hes (by rw [Sp.path]; exact hep) with h | ⟨X, hX1, hX2, hX3⟩
        · rw [hstore] at h
          rcases List.mem_append.mp h with h | h
          · exact Or.inl h
          · right
            cases hwc : w with
            | none => simp [hwc] at h
            | some e₀ =>
              simp [hwc] at h; subst h
              obtain ⟨_, _, hn', _⟩ := Sp.write e hwc
              have hset : th.status = .running ∧ ∃ a v d, s.lang th.path th.prog th.seen = .set a v d := by
                rw [hwc] at he
                unfold Thread.effect at he
                split at he
                · simp at he
                · split at he <;> simp at he
                · rename_i hst
                  refine ⟨hst, ?_⟩
                  split at he
                  · rename_i a v d hc; exact ⟨a, v, d, hc⟩
                  · split at he <;> simp at he
                  · split at he <;> simp at he
                  · split at he <;> simp at he
                  · simp at he
                  · simp at he
                  · simp at he
                · cases he
              exact ⟨th, .refl, .step he' h1, hset.1, hset.2, hn'⟩
        · exact Or.inr ⟨X, .step he' hX1, hX2, hX3⟩
      · obtain ⟨h1, h2⟩ := ih (K.step hn) hS th hm th' hth' hp
        rw [hl, hw] at h1 h2
        refine ⟨h1, fun e hes hep => ?_⟩
        rcases h2 e hes hep with h | h
        · rw [hstore] at h
          rcases List.mem_append.mp h with h | h
          · exact Or.inl h
          · exfalso
            cases hwc : w with
            | none => simp [hwc] at h
            | some e₀ =>
              simp [hwc] at h; subst h
              obtain ⟨_, hth_e, _⟩ := Sp.write e hwc
              exact hne (hep.symm.trans hth_e)
        · exact Or.inr h

/-- A thread is never taken off the list. -/
theorem Run.still_there {s s' : Sys V P} {ks : List Key} (hr : Run s ks s') :
    ∀ {c : Option Key}, Kept s c → ∀ x ∈ s.threads, ∃ x' ∈ s'.threads, x'.path = x.path := by
  induction hr with
  | nil => intro c _ x hx; exact ⟨x, hx, rfl⟩
  | @cons s s₁ s₂ κ ks ht hr ih =>
    intro c K x hx
    cases ht with
    | mk hn =>
      obtain ⟨t', w, r, ch, he', _, ⟨rfl, hm⟩ | ⟨_, hm⟩⟩ := Sys.act_thread ⟨K.paths, K.underT, K.placed⟩ hn hx
      · obtain ⟨h1, _⟩ := Thread.effect_seen he'
        obtain ⟨x', h2, h3⟩ := ih (K.step hn) t' hm
        exact ⟨x', h2, h3.trans h1⟩
      · exact ih (K.step hn) x hm

/-! ## Two keys with nothing between -/

theorem Key.no_gap {a k : Key} (h1 : a < k) (h2 : k < ⟨a.time, a.round, ⟨a.step.prio, a.step.thread, a.step.n + 1⟩⟩) :
    False := by
  have ht : a.time = k.time := Time.le_antisymm (Key.time_le_of_lt h1) (by have := Key.time_le_of_lt h2; exact this)
  have hr : a.round = k.round := Nat.le_antisymm (Key.round_le_of_lt h1 ht) (by have := Key.round_le_of_lt h2 ht.symm; exact this)
  rw [Key.lt_def, Key.cmp_unfold, Time.compare_eq_eq.mpr ht, Nat.compare_eq_eq.mpr hr] at h1
  rw [Key.lt_def, Key.cmp_unfold, Time.compare_eq_eq.mpr ht.symm, Nat.compare_eq_eq.mpr hr.symm] at h2
  change (compare a.step.prio k.step.prio).then ((compare a.step.thread k.step.thread).then (compare a.step.n k.step.n)) = .lt at h1
  change (compare k.step.prio a.step.prio).then ((compare k.step.thread a.step.thread).then (compare k.step.n (a.step.n + 1))) = .lt at h2
  rw [Ordering.then_eq_lt, Ordering.then_eq_lt] at h1 h2
  have e1 : compare a.step.prio k.step.prio = .eq := by
    rcases h1 with h | ⟨h, _⟩
    · rcases h2 with h' | ⟨h', _⟩
      · exact absurd (Std.OrientedCmp.gt_iff_lt.mpr h) (by rw [h']; decide)
      · rw [Std.LawfulEqCmp.eq_of_compare h', Std.ReflCmp.compare_self (cmp := compare)] at h; cases h
    · exact h
  have e1' : compare k.step.prio a.step.prio = .eq := by
    rw [Std.LawfulEqCmp.eq_of_compare e1]; exact Std.ReflCmp.compare_self
  simp only [e1, e1', reduceCtorEq, false_or, true_and] at h1 h2
  have e2 : compare a.step.thread k.step.thread = .eq := by
    rcases h1 with h | ⟨h, _⟩
    · rcases h2 with h' | ⟨h', _⟩
      · exact absurd (Std.OrientedCmp.gt_iff_lt.mpr h) (by rw [h']; decide)
      · rw [Std.LawfulEqCmp.eq_of_compare h', Std.ReflCmp.compare_self (cmp := compare)] at h; cases h
    · exact h
  have e2' : compare k.step.thread a.step.thread = .eq := by
    rw [Std.LawfulEqCmp.eq_of_compare e2]; exact Std.ReflCmp.compare_self
  simp only [e2, e2', reduceCtorEq, false_or, true_and] at h1 h2
  rw [Nat.compare_eq_lt] at h1 h2
  omega

/-! ## When a beat is due -/

/-- `g` is the tempo coming into time `T`: the newest change before `T`, or
none if there was none. -/
def Into (S : Store V) (tempo : List Addr) (T : Time) : Option (Entry V) → Prop
  | none => ∀ e ∈ S, e.addr ∈ tempo → T ≤ e.key.time
  | some g => g ∈ S ∧ g.addr ∈ tempo ∧ g.key.time < T ∧
      ∀ e ∈ S, e.addr ∈ tempo → e.key.time < T → e.key ≤ g.key

theorem Into.unique {S : Store V} {tempo : List Addr} {T : Time} (hu : KeysUnique S) {g g' : Option (Entry V)}
    (h : Into S tempo T g) (h' : Into S tempo T g') : g = g' := by
  cases g with
  | none =>
    cases g' with
    | none => rfl
    | some g' => exact absurd (h g' h'.1 h'.2.1) (Time.not_le.mpr h'.2.2.1)
  | some g =>
    cases g' with
    | none => exact absurd (h' g h.1 h.2.1) (Time.not_le.mpr h.2.2.1)
    | some g' =>
      rw [key_inj hu h.1 h'.1 (Key.le_antisymm (h'.2.2.2 g h.1 h.2.1 h.2.2.1) (h.2.2.2 g' h'.1 h'.2.1 h'.2.2.1))]

/-- `e` is a tempo change at time `T`. -/
def SetAt (S : Store V) (tempo : List Addr) (T : Time) (e : Entry V) : Prop :=
  e ∈ S ∧ e.addr ∈ tempo ∧ e.key.time = T

/-- The beat is due at `T`: by the tempo coming into `T`, or one set at `T`. -/
def DueAt (S : Store V) (tempo : List Addr) (due : Option (Entry V) → Time) (T : Time) : Prop :=
  (∃ g, Into S tempo T g ∧ due g ≤ T) ∨ ∃ e, SetAt S tempo T e ∧ due (some e) ≤ T

/-! ## The sleeping thread -/

/-- Every tempo read so far, and the change that made it out of date. -/
def flat : List (Option (Entry V) × Entry V) → Seen V
  | [] => []
  | (g, e) :: ρ => g :: some e :: flat ρ

/-- From having seen `σ`, the thread sleeps until a beat: it reads the tempo,
then waits until the beat is due or the tempo changes, and starts again if it
changed. -/
structure Sleeps (act : Seen V → Act V P) (tempo : List Addr) (due : Option (Entry V) → Time) (σ : Seen V) : Prop where
  ask : ∀ ρ, act (σ ++ flat ρ) = .get tempo 0
  aim : ∀ ρ g, act (σ ++ flat ρ ++ [g]) = .syncTill tempo (due g)

theorem Sleeps.next {act : Seen V → Act V P} {tempo : List Addr} {due : Option (Entry V) → Time} {σ : Seen V}
    (h : Sleeps act tempo due σ) (g : Option (Entry V)) (e : Entry V) : Sleeps act tempo due (σ ++ [g, some e]) where
  ask := fun ρ => by simpa [flat] using h.ask ((g, e) :: ρ)
  aim := fun ρ g' => by simpa [flat] using h.aim ((g, e) :: ρ) g'

/-- The thread has just got there: the wait ran out. -/
def Arrived (σ : Seen V) (th' : Thread V P) : Prop :=
  th'.status = .running ∧ ∃ ρ g, th'.seen = σ ++ flat ρ ++ [g, none]

/-- Anywhere on the way, what it does next is part of sleeping. -/
theorem Sleeps.onTheWay {act : Seen V → Act V P} {tempo : List Addr} {due : Option (Entry V) → Time} {σ p : Seen V}
    (h : Sleeps act tempo due σ) (h1 : σ <+: p) {ρ g} (h2 : p <+: σ ++ flat ρ ++ [g, none]) :
    p = σ ++ flat ρ ++ [g, none] ∨ ∀ a v d, act p ≠ .set a v d := by
  induction ρ generalizing σ p with
  | nil =>
    obtain ⟨q, rfl⟩ := h1
    simp only [flat, List.append_nil, List.prefix_append_right_inj] at h2 ⊢
    match q, h2 with
    | [], _ => right; intro a v d; have := h.ask []; simp [flat] at this; simp [this]
    | [x], hx => right; intro a v d; have := h.aim [] x; simp [flat] at this; simp [this]
    | [x, y], hx =>
      left
      simp only [List.cons_prefix_cons, List.prefix_nil] at hx
      simp [hx.1, hx.2.1]
    | x :: y :: z :: q, hx => have := hx.length_le; simp at this
  | cons ge ρ ih =>
    obtain ⟨g₀, e₀⟩ := ge
    obtain ⟨q, rfl⟩ := h1
    match q, h2 with
    | [], _ => right; intro a v d; have := h.ask []; simp [flat] at this; simp [this]
    | [x], hx => right; intro a v d; have := h.aim [] x; simp [flat] at this; simp [this]
    | x :: y :: q, hx =>
      have hx' : σ ++ x :: y :: q <+: σ ++ g₀ :: some e₀ :: (flat ρ ++ [g, none]) := by simpa [flat] using hx
      rw [List.prefix_append_right_inj, List.cons_prefix_cons, List.cons_prefix_cons] at hx'
      obtain ⟨rfl, rfl, hq⟩ := hx'
      have := ih (h.next x e₀) (p := σ ++ x :: some e₀ :: q) (by simp [List.prefix_append_right_inj]) (by
        simpa [List.prefix_append_right_inj] using hq)
      simpa [flat] using this

/-- What the wake time is made of. -/
structure Lands (S : Store V) (tempo : List Addr) (due : Option (Entry V) → Time) (t D : Time) : Prop where
  /-- Asleep until now, not before. -/
  le    : t ≤ D
  /-- The beat was already due when it went to sleep; or it wakes exactly when
  the tempo coming in says; or the tempo changed at that moment and made the
  beat overdue. -/
  why   : (D = t ∧ DueAt S tempo due t) ∨ (∃ g, Into S tempo D g ∧ due g = D) ∨ ∃ e, SetAt S tempo D e ∧ due (some e) ≤ D
  /-- And at no moment in between was it due. -/
  first : ∀ T, t < T → T < D → ¬ DueAt S tempo due T

/-- The heart of it. One pass through the loop, then the rest. `fresh` is for
the passes after the first: the thread was woken by the tempo change `e`. -/
theorem sleep_lands {lang : List Nat → P → Seen V → Act V P} {S : Store V} {W : Rat} {tempo : List Addr}
    {due : Option (Entry V) → Time} (hu : KeysUnique S) (hW : 0 ≤ W)
    (one : ∀ e ∈ S, ∀ e' ∈ S, e.addr ∈ tempo → e'.addr ∈ tempo → e.key.time = e'.key.time → e = e')
    (ρ : List (Option (Entry V) × Entry V)) :
    ∀ {th th' : Thread V P} {σ : Seen V} {gl : Option (Entry V)}, Alone lang S W th th' →
      th.status = .running → th.seen = σ → Sleeps (lang th.path th.prog) tempo due σ →
      (∀ k, th.last = some k → k.time = th.time ∧ k < th.key) →
      th'.status = .running → th'.seen = σ ++ flat ρ ++ [gl, none] →
      (∀ e ∈ S, e.addr ∈ tempo → e.key.step.thread = th.path → e.key.step.n < th.n ∨ th'.n ≤ e.key.step.n) →
      Lands S tempo due th.time th'.time ∧
      (∀ e ∈ S, e.addr ∈ tempo → th.last = some e.key →
        (due (some e) ≤ th.time → th'.time = th.time) ∧ (th'.time = th.time → due (some e) ≤ th.time)) := by
  induction ρ with
  | nil => ?_
  | cons ge ρ ih => ?_
  all_goals
    intro th th' σ gl hal hrun hseen hsl hlast hrun' hseen' hown
    -- the first action: read the tempo
    have hask : lang th.path th.prog th.seen = .get tempo 0 := by
      have := hsl.ask []; simpa [flat, hseen] using this
    rcases hal.inv with h | ⟨_, _, _, _, he, hal⟩
    · rw [h, hseen] at hseen'; have := congrArg List.length hseen'; simp at this
    simp only [Thread.effect, Thread.look_any, hrun, hask, Rat.le_refl, hW, and_self, if_true, Option.some.injEq, Prod.mk.injEq] at he
    obtain ⟨rfl, _⟩ := he
    have hgk : th.getKey 0 = th.key := by simp only [Thread.getKey, Thread.key]; congr 1; time_arith
    rw [hgk] at hal
    -- the second: wait for the beat or a change
    have haim : lang th.path th.prog (th.seen ++ [S.get tempo th.key]) = .syncTill tempo (due (S.get tempo th.key)) := by
      have := hsl.aim [] (S.get tempo th.key); simpa [flat, hseen] using this
    have hn2 : th.n + 2 ≤ th'.n := by
      cases hal with
      | refl => rw [hseen] at hseen'; have := congrArg List.length hseen'; simp at this
      | step he hal =>
        have h1 := hal.n_le
        simp only [Thread.effect, hrun, haim] at he
        split at he <;> (simp only [Option.some.injEq, Prod.mk.injEq] at he; obtain ⟨rfl, _⟩ := he; simp only at h1; omega)
    -- a change at this moment that the read did not see is still in front of the wait
    have hfront : ∀ e ∈ S, e.addr ∈ tempo → ¬ e.key < th.key →
        ({ th with seen := th.seen ++ [S.get tempo th.key], n := th.n + 1 } : Thread V P).syncFrom < e.key := by
      intro e heS hea hnlt
      have hle := Key.not_lt.mp hnlt
      cases hl : th.last with
      | some k => simp only [Thread.syncFrom, hl, Option.getD_some]; exact Key.lt_of_lt_of_le (hlast k hl).2 hle
      | none =>
        simp only [Thread.syncFrom, hl, Option.getD_none]
        rcases Key.le_iff_lt_or_eq.mp hle with hlt | heq
        · rcases Key.lt_trichotomy ({ th with seen := th.seen ++ [S.get tempo th.key], n := th.n + 1 } : Thread V P).key e.key with h | h | h
          · exact h
          · exfalso
            have h1 : e.key.step.thread = th.path := by rw [← h]; rfl
            have h2 : e.key.step.n = th.n + 1 := by rw [← h]; rfl
            rcases hown e heS hea h1 with h3 | h3 <;> omega
          · exact absurd h (fun h => Key.no_gap hlt h)
        · exfalso
          have h1 : e.key.step.thread = th.path := by rw [← heq]; rfl
          have h2 : e.key.step.n = th.n := by rw [← heq]; rfl
          rcases hown e heS hea h1 with h3 | h3 <;> omega
    have hsince : ({ th with seen := th.seen ++ [S.get tempo th.key], n := th.n + 1 } : Thread V P).syncFrom.time = th.time := by
      cases hl : th.last with
      | some k => simp only [Thread.syncFrom, hl, Option.getD_some]; exact (hlast k hl).1
      | none => simp only [Thread.syncFrom, hl, Option.getD_none]; rfl
    -- the tempo it read is the one coming into every moment until the next change
    have hinto : ∀ T, th.time < T →
        (∀ e ∈ S, e.addr ∈ tempo → ({ th with seen := th.seen ++ [S.get tempo th.key], n := th.n + 1 } : Thread V P).syncFrom < e.key → T ≤ e.key.time) →
        Into S tempo T (S.get tempo th.key) := by
      intro T hT hno
      cases hg : S.get tempo th.key with
      | none =>
        intro e heS hea
        have hnlt := get_any_none_iff.mp hg e heS hea
        exact hno e heS hea (hfront e heS hea hnlt)
      | some g =>
        obtain ⟨h1, h2, h3, h4⟩ := get_any_mem hg
        refine ⟨h1, h2, Time.lt_of_le_of_lt (Key.time_le_of_lt h3) hT, fun e heS hea het => ?_⟩
        by_cases hlt : e.key < th.key
        · exact h4 e heS hea hlt
        · exact absurd (hno e heS hea (hfront e heS hea hlt)) (Time.not_le.mpr het)
    -- woken by a change: the tempo it reads is that change
    have hfresh : ∀ e ∈ S, e.addr ∈ tempo → th.last = some e.key → S.get tempo th.key = some e := by
      intro e heS hea hl
      obtain ⟨h1, h2⟩ := hlast _ hl
      rw [get_any_eq_some_iff hu]
      refine ⟨heS, hea, h2, fun e' he' hea' hlt => ?_⟩
      rcases Time.lt_or_eq_of_le (Key.time_le_of_lt hlt) with h | h
      · exact Key.le_of_lt (Key.lt_of_time_lt (by rw [h1]; exact h))
      · rw [one e' he' e heS hea' hea (h.trans h1.symm)]; exact Key.le_refl _
    generalize hgdef : S.get tempo th.key = g at hal haim hfront hsince hinto hfresh
    rcases hal.inv with h | ⟨_, _, _, _, he, hal⟩
    · rw [h, hseen] at hseen'; have := congrArg List.length hseen'; simp at this
    simp only [Thread.effect, hrun, haim] at he
  · -- no change on the way: it was due already, or the wait ran out
    split at he
    · rename_i hdue
      simp only [Option.some.injEq, Prod.mk.injEq] at he
      obtain ⟨rfl, _⟩ := he
      have := hal.same rfl hrun' (by rw [hseen', hseen]; simp [flat])
      rw [this]
      have hd : DueAt S tempo due th.time := by
        cases g with
        | none =>
          exact Or.inl ⟨none, fun e heS hea => Time.not_lt.mp fun h => get_any_none_iff.mp hgdef e heS hea (Key.lt_of_time_lt h), hdue⟩
        | some g =>
          obtain ⟨h1, h2, h3, h4⟩ := get_any_mem hgdef
          rcases Time.lt_or_eq_of_le (Key.time_le_of_lt h3) with h | h
          · exact Or.inl ⟨some g, ⟨h1, h2, h, fun e heS hea het => h4 e heS hea (Key.lt_of_time_lt het)⟩, hdue⟩
          · exact Or.inr ⟨g, ⟨h1, h2, h⟩, hdue⟩
      refine ⟨⟨Time.le_refl _, Or.inl ⟨rfl, hd⟩, fun T h1 h2 => absurd (Time.lt_trans h1 h2) (Time.lt_irrefl _)⟩, ?_⟩
      intro e heS hea hl
      have hge := hfresh e heS hea hl
      rw [hge] at hdue
      exact ⟨fun _ => rfl, fun _ => hdue⟩
    · rename_i hdue
      have hdue : th.time < due g := Time.not_le.mp hdue
      simp only [Option.some.injEq, Prod.mk.injEq] at he
      obtain ⟨rfl, _⟩ := he
      cases hal with
      | refl => simp at hrun'
      | step he hal =>
        simp only [Thread.effect] at he
        split at he
        · -- a change: then something else would have been seen
          rename_i a ha
          simp only [Option.some.injEq, Prod.mk.injEq] at he
          obtain ⟨rfl, _⟩ := he
          exfalso
          obtain ⟨q, hq⟩ := hal.seen.2.2
          rw [hseen', hseen] at hq
          simp [flat] at hq
        · rename_i ha
          simp only [Option.some.injEq, Prod.mk.injEq] at he
          obtain ⟨rfl, _⟩ := he
          have := hal.same rfl hrun' (by rw [hseen', hseen]; simp [flat])
          rw [this]
          have hquiet : ∀ T, T ≤ due g → ∀ e ∈ S, e.addr ∈ tempo →
              ({ th with seen := th.seen ++ [g], n := th.n + 1 } : Thread V P).syncFrom < e.key → T ≤ e.key.time := by
            intro T hT e heS hea hlt
            cases hs : S.sync tempo ({ th with seen := th.seen ++ [g], n := th.n + 1 } : Thread V P).syncFrom with
            | none => exact absurd hlt (sync_any_none_iff.mp hs e heS hea)
            | some b =>
              have h1 := cueBy_none ha b hs
              have h2 := Key.time_le_of_le ((sync_any_mem hs).2.2.2 e heS hea hlt)
              time_arith
          refine ⟨⟨Time.le_of_lt hdue, Or.inr (Or.inl ⟨g, hinto _ hdue (hquiet _ (Time.le_refl _)), rfl⟩), ?_⟩, ?_⟩
          · intro T h1 h2 hd
            rcases hd with ⟨g', hg', hd⟩ | ⟨e, ⟨heS, hea, het⟩, _⟩
            · have := Into.unique hu hg' (hinto T h1 (hquiet T (Time.le_of_lt h2)))
              rw [this] at hd; exact absurd h2 (Time.not_lt.mpr hd)
            · have := hquiet (due g) (Time.le_refl _) e heS hea (Key.lt_of_time_lt (by rw [hsince, het]; exact h1))
              rw [het] at this; exact absurd h2 (Time.not_lt.mpr this)
          · intro e heS hea hl
            have hge := hfresh e heS hea hl
            rw [hge] at hdue
            refine ⟨fun h => absurd hdue (Time.not_lt.mpr h), fun h => ?_⟩
            exact Time.le_of_eq (by rw [← hge]; exact h)
  · -- the tempo changed on the way
    obtain ⟨g₀, e₀⟩ := ge
    split at he
    · simp only [Option.some.injEq, Prod.mk.injEq] at he
      obtain ⟨rfl, _⟩ := he
      exfalso
      obtain ⟨q, hq⟩ := hal.seen.2.2
      rw [hseen', hseen] at hq
      simp [flat] at hq
    · rename_i hdue
      have hdue : th.time < due g := Time.not_le.mp hdue
      simp only [Option.some.injEq, Prod.mk.injEq] at he
      obtain ⟨rfl, _⟩ := he
      cases hal with
      | refl => simp at hrun'
      | step he hal =>
        simp only [Thread.effect] at he
        split at he
        · rename_i a ha
          simp only [Option.some.injEq, Prod.mk.injEq] at he
          obtain ⟨rfl, _⟩ := he
          obtain ⟨hsync, halt⟩ := cueBy_some ha
          obtain ⟨haS, haa, hsa, hmin⟩ := sync_any_mem hsync
          have hq := hal.seen.2.2
          have heq : g = g₀ ∧ a = e₀ := by
            obtain ⟨q, hq⟩ := hq
            rw [hseen', hseen] at hq
            simp only [flat, List.append_assoc, List.append_cancel_left_eq, List.cons_append, List.nil_append,
              List.cons.injEq, Option.some.injEq] at hq
            exact ⟨hq.1, hq.2.1⟩
          obtain ⟨rfl, rfl⟩ := heq
          have hta : th.time ≤ a.key.time := by
            have := Key.time_le_of_lt hsa; exact Time.le_trans (Time.le_of_eq hsince.symm) this
          obtain ⟨L, hstay⟩ := ih (gl := gl) hal rfl rfl (by
              have := hsl.next g a
              simpa [hseen] using this)
            (by intro k hk; cases hk; exact ⟨rfl, Key.lt_of_round_lt rfl (Nat.lt_succ_self _)⟩)
            hrun' (by rw [hseen', hseen]; simp [flat])
            (by
              intro e heS hea hp
              rcases hown e heS hea hp with h | h
              · left; show e.key.step.n < th.n + 1 + 1 + 1; omega
              · exact Or.inr h)
          obtain ⟨hstay1, hstay2⟩ := hstay a haS haa rfl
          simp only at L hstay1 hstay2
          have hbefore : ∀ T, T ≤ a.key.time → ∀ e ∈ S, e.addr ∈ tempo →
              ({ th with seen := th.seen ++ [g], n := th.n + 1 } : Thread V P).syncFrom < e.key → T ≤ e.key.time := by
            intro T hT e heS hea hlt
            exact Time.le_trans hT (Key.time_le_of_le (hmin e heS hea hlt))
          -- before the change it was not due by the tempo coming in
          have hnot : ∀ T, th.time < T → T < a.key.time → ¬ DueAt S tempo due T := by
            intro T h1 h2 hd
            rcases hd with ⟨g', hg', hd⟩ | ⟨e, ⟨heS, hea, het⟩, _⟩
            · have := Into.unique hu hg' (hinto T h1 (hbefore T (Time.le_of_lt h2)))
              rw [this] at hd; time_arith
            · have := hbefore a.key.time (Time.le_refl _) e heS hea (Key.lt_of_time_lt (by rw [hsince, het]; exact h1))
              rw [het] at this; time_arith
          -- nor at the change, unless the new tempo says so
          have hat : th.time < a.key.time → a.key.time < th'.time → ¬ DueAt S tempo due a.key.time := by
            intro h1 h2 hd
            rcases hd with ⟨g', hg', hd⟩ | ⟨e, ⟨heS, hea, het⟩, hd⟩
            · have := Into.unique hu hg' (hinto _ h1 (hbefore _ (Time.le_refl _)))
              rw [this] at hd; time_arith
            · rw [one e heS a haS hea haa het] at hd
              have := hstay1 hd
              time_arith
          refine ⟨⟨Time.le_trans hta L.le, ?_, ?_⟩, ?_⟩
          · rcases L.why with ⟨h, hd⟩ | h | h
            · rcases Time.lt_or_eq_of_le hta with hlt | heq
              · exact Or.inr (Or.inr ⟨a, ⟨haS, haa, h.symm⟩, by rw [h]; exact hstay2 h⟩)
              · exact Or.inl ⟨h.trans heq.symm, by rw [heq]; exact hd⟩
            · exact Or.inr (Or.inl h)
            · exact Or.inr (Or.inr h)
          · intro T h1 h2
            rcases Time.lt_trichotomy T a.key.time with h | h | h
            · exact hnot T h1 h
            · subst h; exact hat h1 h2
            · exact L.first T h h2
          · -- the change it woke on is not the one it was woken by before
            intro e heS hea hl
            have hge := hfresh e heS hea hl
            have hne : th.time < a.key.time := by
              rcases Time.lt_or_eq_of_le hta with h | h
              · exact h
              · exfalso
                obtain ⟨h1, _⟩ := hlast _ hl
                have := one a haS e heS haa hea (h.symm.trans h1.symm)
                subst this
                simp only [Thread.syncFrom, hl, Option.getD_some] at hsa
                exact Key.lt_irrefl _ hsa
            rw [hge] at hdue
            have := L.le
            exact ⟨fun h => absurd hdue (Time.not_lt.mpr h), fun h => by time_arith⟩
        · rename_i ha
          simp only [Option.some.injEq, Prod.mk.injEq] at he
          obtain ⟨rfl, _⟩ := he
          exfalso
          obtain ⟨q, hq⟩ := hal.seen.2.2
          rw [hseen', hseen] at hq
          simp [flat] at hq

/-! ## Theorem 11: a thread asleep on Link wakes on its beat -/

/-- Take any run. A thread goes to sleep until a beat at some step of it, wakes
at a later step, and the run carries on to `s₃`. Then it woke at the first
moment its beat was due, by the tempo in force at that moment, out of every
tempo change in the finished Time State. The one thing asked is that no two
tempo changes share a time. -/
theorem wakes_first_due {s₀ s₁ s₂ s₃ : Sys V P} {k₀ k₁ k₂ : List Key} {tempo : List Addr}
    {due : Option (Entry V) → Time} (hw : s₀.WellFormed)
    (hr₀ : Run s₀ k₀ s₁) (hr₁ : Run s₁ k₁ s₂) (hr₂ : Run s₂ k₂ s₃)
    (one : ∀ e ∈ s₃.store, ∀ e' ∈ s₃.store, e.addr ∈ tempo → e'.addr ∈ tempo → e.key.time = e'.key.time → e = e')
    {th th' : Thread V P} (hth : th ∈ s₁.threads) (hrun : th.status = .running)
    (hsl : Sleeps (s₁.lang th.path th.prog) tempo due th.seen)
    (hth' : th' ∈ s₂.threads) (hp : th'.path = th.path) (harr : Arrived th.seen th') :
    Lands s₃.store tempo due th.time th'.time := by
  obtain ⟨⟨c₁, K₁⟩, _⟩ := hw.inv.run hr₀
  obtain ⟨⟨c₂, K₂⟩, _⟩ := K₁.run hr₁
  obtain ⟨⟨c₃, K₃⟩, _⟩ := K₂.run hr₂
  obtain ⟨hrun', ρ, g, hseen'⟩ := harr
  obtain ⟨hal, hwr⟩ := hr₁.alone K₁ (fun x hx => K₃.reads x (hr₂.reads_grow x hx)) th hth th' hth' hp
  have hW : 0 ≤ s₁.window := by rw [hr₀.store_grows.2.2]; exact hw.window
  refine (sleep_lands (lang := s₁.lang) (W := s₁.window) K₃.keys hW one ρ hal hrun rfl hsl ?_ hrun' hseen' ?_).1
  · intro k hk; exact ⟨((K₁.placed th hth).last k hk).1, (K₁.placed th hth).last_lt hk⟩
  · -- the thread changed no tempo while asleep
    intro e he hea hpath
    have later : ∀ {s s' : Sys V P} {ks : List Key} (hr : Run s ks s') {c}, Kept s c → ∀ x ∈ s.threads,
        x.path = th.path → e ∈ s'.store → e ∈ s.store ∨ x.n ≤ e.key.step.n := by
      intro s s' ks hr c K x hx hxp he
      obtain ⟨⟨c', K'⟩, _⟩ := K.run hr
      obtain ⟨x', hx', hxp'⟩ := hr.still_there K x hx
      rcases (hr.alone K K'.reads x hx x' hx' hxp').2 e he (hpath.trans hxp.symm) with h | ⟨X, h1, _, _, _, h2⟩
      · exact Or.inl h
      · right; rw [h2]; exact h1.n_le
    rcases later hr₂ K₂ th' hth' hp he with h | h
    · rcases hwr e h hpath with h | ⟨X, hX1, hX2, hX3, ⟨a, v, d, hX4⟩, hX5⟩
      · exact Or.inl (K₁.fresh e h th hth hpath)
      · right
        obtain ⟨p1, p2, p3⟩ := hX1.seen
        rcases hsl.onTheWay p3 (hseen' ▸ hX2.seen.2.2) with h | h
        · rw [hX2.same hX3 hrun' (by rw [h, hseen']; exact Nat.le_refl _), hX5]; exact Nat.le_refl _
        · rw [p1, p2] at hX4; exact absurd hX4 (h a v d)
    · exact Or.inr h

/-- The first moment a beat is due after two threads went to sleep is one
moment. So threads asleep until the same beat wake together, whenever each
went to sleep and however the tempo changed. -/
theorem same_beat_same_time {S : Store V} {tempo : List Addr} {due : Option (Entry V) → Time} {t t' D D' : Time}
    (h : Lands S tempo due t D) (h' : Lands S tempo due t' D') (h1 : t < D) (h2 : t' < D) (h3 : t < D') (h4 : t' < D') :
    D = D' := by
  have dueD : ∀ {t D}, Lands S tempo due t D → t < D → DueAt S tempo due D := by
    intro t D h hlt
    rcases h.why with ⟨h, _⟩ | ⟨g, hg, hd⟩ | h
    · time_arith
    · exact Or.inl ⟨g, hg, Time.le_of_eq hd⟩
    · exact Or.inr h
  rcases Time.lt_trichotomy D D' with hlt | heq | hlt
  · exact absurd (dueD h h1) (h'.first D h2 hlt)
  · exact heq
  · exact absurd (dueD h' h4) (h.first D' h3 hlt)

/-! ## Theorem 12: every thread on Link plays a beat at the same time -/

/-- The rule for a tempo change: it may move only the beats heard more than
`A` after it. `A` is the longest schedule-ahead of any thread, so by then no
thread has woken for a beat that moves. -/
def Spares (S : Store V) (tempo : List Addr) (beatTime : Option (Entry V) → Time) (A : Rat) : Prop :=
  ∀ e ∈ S, e.addr ∈ tempo →
    beatTime (some e) = beatTime (S.get tempo e.key) ∨
    (e.key.time + A < beatTime (some e) ∧ e.key.time + A < beatTime (S.get tempo e.key))

theorem count_lt {S : Store V} {p : Entry V} {k : Key} (hp : p ∈ S) (h : p.key < k) :
    (S.filter (fun x => decide (x.key < p.key))).length < (S.filter (fun x => decide (x.key < k))).length := by
  have mono : ∀ S : Store V, (S.filter (fun x => decide (x.key < p.key))).length ≤ (S.filter (fun x => decide (x.key < k))).length := by
    intro S
    induction S with
    | nil => exact Nat.le_refl _
    | cons x S ih =>
      by_cases h1 : x.key < p.key
      · simp only [List.filter_cons, h1, Key.lt_trans h1 h, decide_true, if_true, List.length_cons]; omega
      · by_cases h2 : x.key < k <;> simp only [List.filter_cons, h1, h2, decide_true, decide_false, if_true, List.length_cons, Bool.false_eq_true, if_false] <;> omega
  induction S with
  | nil => cases hp
  | cons x S ih =>
    rcases List.mem_cons.mp hp with rfl | hp
    · have := mono S
      simp only [List.filter_cons, h, Key.lt_irrefl, decide_true, decide_false, if_true, List.length_cons, Bool.false_eq_true, if_false]
      omega
    · have := ih hp
      by_cases h1 : x.key < p.key
      · simp only [List.filter_cons, h1, Key.lt_trans h1 h, decide_true, if_true, List.length_cons]; omega
      · by_cases h2 : x.key < k <;> simp only [List.filter_cons, h1, h2, decide_true, decide_false, if_true, List.length_cons, Bool.false_eq_true, if_false] <;> omega

/-- Once a beat is within `A`, no later tempo change moves it. -/
theorem settled {S : Store V} {tempo : List Addr} {beatTime : Option (Entry V) → Time} {A : Rat} (hu : KeysUnique S)
    (hS : Spares S tempo beatTime A) {D : Time} {g : Option (Entry V)} (hg : Into S tempo D g) (hX : beatTime g ≤ D + A) :
    ∀ n, ∀ e ∈ S, e.addr ∈ tempo → D ≤ e.key.time → (S.filter (fun x => decide (x.key < e.key))).length = n →
      beatTime (some e) = beatTime g := by
  intro n
  induction n using Nat.strongRecOn with
  | ind n ih =>
    intro e heS hea hD hn
    have hprev : beatTime (S.get tempo e.key) = beatTime g := by
      cases hp : S.get tempo e.key with
      | none =>
        have : Into S tempo D none := by
          intro x hx hxa
          exact Time.not_lt.mp fun h => get_any_none_iff.mp hp x hx hxa (Key.lt_of_time_lt (Time.lt_of_lt_of_le h hD))
        rw [Into.unique hu this hg]
      | some p =>
        obtain ⟨h1, h2, h3, h4⟩ := get_any_mem hp
        rcases Time.lt_or_le p.key.time D with h | h
        · have : Into S tempo D (some p) :=
            ⟨h1, h2, h, fun x hx hxa hxt => h4 x hx hxa (Key.lt_of_time_lt (Time.lt_of_lt_of_le hxt hD))⟩
          rw [Into.unique hu this hg]
        · exact ih _ (hn ▸ count_lt h1 h3) p h1 h2 h rfl
    rcases hS e heS hea with h | ⟨_, h⟩
    · exact h.trans hprev
    · rw [hprev] at h; time_arith

/-- A thread asleep on Link until a beat wakes exactly its own schedule-ahead
before the beat's time, as the tempo stands at any later time `T`. So its
sound is on the beat, and every thread on Link plays that beat at the same
time, whatever its schedule-ahead: `use_real_time` or not. The thread must
have gone to sleep before the beat was due. -/
theorem link_plays_together {S : Store V} {tempo : List Addr} {beatTime : Option (Entry V) → Time} {A a : Rat}
    {t D T : Time} {G : Option (Entry V)} (hu : KeysUnique S)
    (one : ∀ e ∈ S, ∀ e' ∈ S, e.addr ∈ tempo → e'.addr ∈ tempo → e.key.time = e'.key.time → e = e')
    (hS : Spares S tempo beatTime A) (ha : a ≤ A) (h : Lands S tempo (fun g => beatTime g - a) t D)
    (hG : Into S tempo T G) (hT : D ≤ T) (hin : t + a < beatTime G) : D + a = beatTime G := by
  -- what is settled at `D` still holds at `T`
  have keep : ∀ g, Into S tempo D g → beatTime g ≤ D + a → beatTime G = beatTime g := by
    intro g hg hX
    cases G with
    | none =>
      have : Into S tempo D none := fun e he hea => Time.le_trans hT (hG e he hea)
      rw [Into.unique hu this hg]
    | some G =>
      obtain ⟨h1, h2, h3, h4⟩ := hG
      rcases Time.lt_or_le G.key.time D with h | h
      · have : Into S tempo D (some G) := ⟨h1, h2, h, fun x hx hxa hxt => h4 x hx hxa (Time.lt_of_lt_of_le hxt hT)⟩
        rw [Into.unique hu this hg]
      · exact settled hu hS hg (by time_arith) _ G h1 h2 h rfl
  -- a change that makes the beat due at once is not one that moved it
  have back : DueAt S tempo (fun g => beatTime g - a) D → ∃ g, Into S tempo D g ∧ beatTime g ≤ D + a := by
    rintro (⟨g, hg, hd⟩ | ⟨e, ⟨he, hea, het⟩, hd⟩)
    · exact ⟨g, hg, by time_arith⟩
    · have hinto : Into S tempo D (S.get tempo e.key) := by
        cases hp : S.get tempo e.key with
        | none =>
          intro x hx hxa
          exact Time.not_lt.mp fun h => get_any_none_iff.mp hp x hx hxa (Key.lt_of_time_lt (by rw [het]; exact h))
        | some p =>
          obtain ⟨h1, h2, h3, h4⟩ := get_any_mem hp
          refine ⟨h1, h2, ?_, fun x hx hxa hxt => h4 x hx hxa (Key.lt_of_time_lt (by rw [het]; exact hxt))⟩
          rcases Time.lt_or_eq_of_le (Key.time_le_of_lt h3) with h | h
          · rw [← het]; exact h
          · rw [one p h1 e he h2 hea h] at h3; exact absurd h3 (Key.lt_irrefl _)
      refine ⟨_, hinto, ?_⟩
      rcases hS e he hea with h | ⟨h, _⟩ <;> time_arith
  rcases h.why with ⟨h1, h2⟩ | ⟨g, hg, hd⟩ | h2
  · rw [← h1] at h2
    obtain ⟨g, hg, hX⟩ := back h2
    have := keep g hg hX
    time_arith
  · have := keep g hg (by time_arith)
    time_arith
  · obtain ⟨g, hg, hX⟩ := back (Or.inr h2)
    have hk := keep g hg hX
    rcases Time.lt_or_eq_of_le hX with hlt | heq
    · -- due a moment sooner, so it would have woken then
      exfalso
      have hb := keep g hg hX
      cases g with
      | none =>
        refine h.first ((beatTime none - a + D) / 2) (by time_arith) (by time_arith) ?_
        exact Or.inl ⟨none, fun e he hea => by have := hg e he hea; time_arith, by time_arith⟩
      | some g =>
        obtain ⟨h1, h2, h3, h4⟩ := hg
        rcases Time.lt_or_le g.key.time (beatTime (some g) - a) with h5 | h5
        · refine h.first ((beatTime (some g) - a + D) / 2) (by time_arith) (by time_arith) ?_
          exact Or.inl ⟨some g, ⟨h1, h2, by time_arith, fun e he hea het => h4 e he hea (by time_arith)⟩, by time_arith⟩
        · refine h.first ((g.key.time + D) / 2) (by time_arith) (by time_arith) ?_
          exact Or.inl ⟨some g, ⟨h1, h2, by time_arith, fun e he hea het => h4 e he hea (by time_arith)⟩, by time_arith⟩
    · time_arith

#print axioms wakes_first_due
#print axioms same_beat_same_time
#print axioms link_plays_together
