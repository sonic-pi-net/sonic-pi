-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Fail

/-
# A listener hears every cue

The other theorems say the answer is always the same. This one says it is the
right one for the commonest program there is: a loop that syncs, does
something without sleeping, and syncs again, as a `live_loop` playing MIDI
notes does. It hears every entry at its addresses from the moment it starts, each once
and in key order, including the ones that share a moment, such as a chord,
and wherever the loop itself comes in the text. Its own entries it doesn't
hear, nor a `live_loop`'s automatic cue at the moment it starts.
-/

set_option linter.unusedSectionVars false
set_option linter.deprecated false
set_option linter.unusedVariables false
set_option linter.unusedSimpArgs false

variable {V P : Type}

open Store

/-- What a listener on `addrs` may do next: anything but `sleep` for a time,
`sync` on something else or for a time, `stop`, or look back past the window. -/
def Listens (W : Rat) (addrs : Pat V) : Act V P → Prop
  | .sync as => as = addrs
  | .syncTill _ _ => False
  | .sleep d => d = 0
  | .get _ back => 0 ≤ back ∧ back ≤ W
  | .stop => False
  | _ => True

/-- `L` is what a thread's `sync`s gave it, in order, out of all it has seen.
`act` is its next action given what it has seen. -/
inductive Heard (act : Seen V → Act V P) (addrs : Pat V) : Seen V → List (Entry V) → Prop
  | nil : Heard act addrs [] []
  | cue {seen L a} : Heard act addrs seen L → act seen = .sync addrs →
      Heard act addrs (seen ++ [some a]) (L ++ [a])
  | other {seen L o} : Heard act addrs seen L → (∀ as, act seen ≠ .sync as) →
      Heard act addrs (seen ++ [o]) L

/-- Everything a thread has done so far, and what it does next, is listening. -/
def AllListen (act : Seen V → Act V P) (W : Rat) (addrs : Pat V) (seen : Seen V) : Prop :=
  ∀ pre, pre <+: seen → Listens W addrs (act pre)

theorem AllListen.back {act : Seen V → Act V P} {W addrs seen} {o : Option (Entry V)}
    (h : AllListen act W addrs (seen ++ [o])) : AllListen act W addrs seen :=
  fun pre hp => h pre (hp.trans (List.prefix_append _ _))

theorem Thread.Placed.last_lt {th : Thread V P} (h : th.Placed) {k : Key} (hl : th.last = some k) : k < th.key := by
  obtain ⟨h1, h2⟩ := h.last k hl
  exact Key.lt_of_round_lt h1 (show k.round < th.round by omega)

theorem key_inj {S : Store V} (hu : KeysUnique S) {x y : Entry V} (hx : x ∈ S) (hy : y ∈ S)
    (hk : x.key = y.key) : x = y := by
  unfold KeysUnique at hu
  induction S with
  | nil => cases hx
  | cons a l ih =>
    rw [List.map_cons, List.nodup_cons] at hu
    rcases List.mem_cons.mp hx with hxa | hx <;> rcases List.mem_cons.mp hy with hya | hy
    · rw [hxa, hya]
    · exact absurd (List.mem_map.mpr ⟨y, hy, by rw [← hk, hxa]⟩) hu.1
    · exact absurd (List.mem_map.mpr ⟨x, hx, by rw [hk, hya]⟩) hu.1
    · exact ih hu.2 hx hy

/-- The entries a listener that starts at `t₀` with path `p` is to hear. -/
def Counts (addrs : Pat V) (t₀ : Time) (p : List Nat) (e : Entry V) : Prop :=
  addrs.Fits e ∧ e.key.step.thread ≠ p ∧ (t₀ < e.key.time ∨ (e.key.time = t₀ ∧ ¬ IsLoopCue e.addr))

/-- The invariant: `L` is what the listener has heard, and every other entry
it is to hear is still to come, after all of them. -/
structure Hears (act : Seen V → Act V P) (addrs : Pat V) (t₀ : Time) (S : Store V)
    (c : Option Key) (th : Thread V P) (L : List (Entry V)) : Prop where
  heard  : Heard act addrs th.seen L
  sorted : L.Pairwise (fun a b => a.key < b.key)
  real   : ∀ a ∈ L, a ∈ S ∧ Counts addrs t₀ th.path a ∧ a.key < th.key
  all    : ∀ e ∈ S, Counts addrs t₀ th.path e → e ∈ L ∨ ((∀ a ∈ L, a.key < e.key) ∧ th.time ≤ e.key.time)
  marks  : ∀ k, k ∈ th.heard ↔ ∃ a ∈ L, a.key = k ∧ k.time = th.time
  since  : (th.time = t₀ ∧ th.awaited = .nothing) ∨ (t₀ < th.time ∧ th.awaited = addrs)
  wait   : ∀ w k, th.status = .waiting w k →
             w = th.want addrs ∧ act th.seen = .sync addrs ∧ k.time = th.time ∧ (∀ a ∈ L, a.key < k) ∧
             (∃ cc, c = some cc ∧ k ≤ cc) ∧ ∀ e ∈ S, Counts addrs t₀ th.path e → e ∈ L ∨ k < e.key
  going  : th.status ≠ .stopped ∧ th.status ≠ .failed ∧ ∀ w k till, th.status ≠ .waitingTill w k till
  past   : (∀ a ∈ L, ∃ cc, c = some cc ∧ a.key ≤ cc) ∧ (t₀ < th.time → ∃ cc, c = some cc ∧ th.time ≤ cc.time)

namespace Hears

variable {act : Seen V → Act V P} {addrs : Pat V} {t₀ : Time} {S : Store V}
  {c : Option Key} {th : Thread V P} {L : List (Entry V)}

/-- At or after its own time, what its `sync` takes is what it is to hear. -/
theorem takes_iff (H : Hears act addrs t₀ S c th L) {k : Key} (hk : k.time = th.time) {e : Entry V}
    (he : th.time ≤ e.key.time) : (th.want addrs).Takes k e ↔ Counts addrs t₀ th.path e := by
  have hne : (some th.path ≠ some e.key.step.thread) ↔ e.key.step.thread ≠ th.path := by
    simp only [ne_eq, Option.some.injEq]; exact not_congr eq_comm
  simp only [Want.Takes, Thread.want, Counts, hk, hne, decide_eq_true_eq]
  rcases H.since with ⟨h1, h2⟩ | ⟨h1, h2⟩
  · rw [h2]; rw [h1] at he ⊢
    constructor
    · rintro ⟨ha, hl, hp⟩
      refine ⟨ha, hp, ?_⟩
      by_cases hc : IsLoopCue e.addr
      · exact Or.inl (hl ⟨hc, by simp⟩)
      · rcases Time.lt_or_eq_of_le he with h | h
        · exact Or.inl h
        · exact Or.inr ⟨h.symm, hc⟩
    · rintro ⟨ha, hp, h⟩
      refine ⟨ha, fun ⟨hc, _⟩ => ?_, hp⟩
      rcases h with h | h
      · exact h
      · exact absurd hc h.2
  · rw [h2]
    exact ⟨fun ⟨ha, _, hp⟩ => ⟨ha, hp, Or.inl (Time.lt_of_lt_of_le h1 he)⟩,
      fun ⟨ha, hp, _⟩ => ⟨ha, fun ⟨_, h⟩ => absurd ha.1 h, hp⟩⟩

/-- An entry it is to hear that is written at or after this step's key comes
after all it has heard. -/
theorem to_come (H : Hears act addrs t₀ S c th L) {κ : Key} (hc : ∀ cc, c = some cc → cc < κ)
    {e : Entry V} (he : κ ≤ e.key) (hC : Counts addrs t₀ th.path e) :
    (∀ a ∈ L, a.key < e.key) ∧ th.time ≤ e.key.time := by
  constructor
  · intro a ha
    obtain ⟨cc, hcc, hle⟩ := H.past.1 a ha
    exact Key.lt_of_lt_of_le (Key.lt_of_le_of_lt hle (hc cc hcc)) he
  · rcases H.since with ⟨h, _⟩ | ⟨h, _⟩
    · rw [h]
      rcases hC.2.2 with h' | h'
      · exact Time.le_of_lt h'
      · exact Time.le_of_eq h'.1.symm
    · obtain ⟨cc, hcc, hle⟩ := H.past.2 h
      exact Time.le_trans hle (Key.time_le_of_le (Key.le_trans (Key.le_of_lt (hc cc hcc)) he))

/-- A write by any thread leaves what this one has heard alone. -/
theorem write (H : Hears act addrs t₀ S c th L) {κ : Key}
    (hc : ∀ cc, c = some cc → cc < κ) {w : Store V} (hw : ∀ e ∈ w, κ ≤ e.key) :
    Hears act addrs t₀ (S ++ w) (some κ) th L where
  heard := H.heard
  sorted := H.sorted
  real := fun a ha => ⟨List.mem_append_left _ (H.real a ha).1, (H.real a ha).2⟩
  all := by
    intro e he hC
    rcases List.mem_append.mp he with he | he
    · exact H.all e he hC
    · exact Or.inr (H.to_come hc (hw e he) hC)
  marks := H.marks
  since := H.since
  wait := by
    intro w' k hst
    obtain ⟨h1, h2, h3, h4, ⟨cc, hcc, hle⟩, h6⟩ := H.wait w' k hst
    have hlt := Key.lt_of_le_of_lt hle (hc cc hcc)
    refine ⟨h1, h2, h3, h4, ⟨κ, rfl, Key.le_of_lt hlt⟩, fun e he hC => ?_⟩
    rcases List.mem_append.mp he with he | he
    · exact h6 e he hC
    · exact Or.inr (Key.lt_of_lt_of_le hlt (hw e he))
  going := H.going
  past := by
    refine ⟨fun a ha => ?_, fun h => ?_⟩
    · obtain ⟨cc, hcc, hle⟩ := H.past.1 a ha
      exact ⟨κ, rfl, Key.le_of_lt (Key.lt_of_le_of_lt hle (hc cc hcc))⟩
    · obtain ⟨cc, hcc, hle⟩ := H.past.2 h
      exact ⟨κ, rfl, Time.le_trans hle (Key.time_le_of_lt (hc cc hcc))⟩

/-- An action that is not a `sync` leaves it where it was. -/
theorem quiet (H : Hears act addrs t₀ S c th L)
    (hns : ∀ as, act th.seen ≠ .sync as) {th' : Thread V P} {o : Option (Entry V)}
    (hseen : th'.seen = th.seen ++ [o]) (hpath : th'.path = th.path) (htime : th'.time = th.time)
    (hhd : th'.heard = th.heard) (haw : th'.awaited = th.awaited)
    (hst' : th'.status = .running) (hkey : th.key < th'.key) : Hears act addrs t₀ S c th' L where
  heard := hseen ▸ .other H.heard hns
  sorted := H.sorted
  real := fun a ha => by
    obtain ⟨h1, h2, h3⟩ := H.real a ha
    exact ⟨h1, hpath ▸ h2, Key.lt_trans h3 hkey⟩
  all := by rw [hpath, htime]; exact H.all
  marks := by rw [hhd, htime]; exact H.marks
  since := by rw [haw, htime]; exact H.since
  wait := by intro w k h; rw [hst'] at h; cases h
  going := by rw [hst']; exact ⟨by simp, by simp, by simp⟩
  past := by rw [htime]; exact H.past

/-- What it hasn't heard at its own time is not marked. -/
theorem not_marked (H : Hears act addrs t₀ S c th L) {e : Entry V} (h : ∀ a ∈ L, a.key < e.key) : e.key ∉ th.heard := by
  intro hm
  obtain ⟨a, ha, hk, _⟩ := (H.marks _).mp hm
  exact Key.lt_irrefl _ (hk ▸ h a ha)

end Hears

/-- The listener's own step. -/
theorem Hears.own {lang : List Nat → P → Seen V → Act V P} {addrs : Pat V} {t₀ : Time} {S : Store V}
    {c : Option Key} {th : Thread V P} {L : List (Entry V)} {W : Rat} {κ : Key} {th' w r ch}
    (H : Hears (lang th.path th.prog) addrs t₀ S c th L) (hpl : th.Placed) (hu : KeysUnique S)
    (hc : ∀ cc, c = some cc → cc < κ) (hk : th.nextKey S = some κ)
    (he : th.effect lang S W = some (th', w, r, ch))
    (hl : Listens W addrs (lang th.path th.prog th.seen)) :
    ∃ L', Hears (lang th.path th.prog) addrs t₀ (S ++ w.toList) (some κ) th' L' := by
  have Sp := Thread.effect_spec hk he hpl
  -- enough to do it against the old store: its own write it doesn't hear
  suffices h : ∃ L', Hears (lang th.path th.prog) addrs t₀ S (some κ) th' L' by
    obtain ⟨L', H'⟩ := h
    have mine : ∀ e ∈ w.toList, ¬ Counts addrs t₀ th'.path e := by
      intro e he' hC
      cases hw : w with
      | none => simp [hw] at he'
      | some e₀ => simp [hw] at he'; subst he'; exact hC.2.1 ((Sp.write _ hw).2.1.trans Sp.path.symm)
    refine ⟨L', H'.heard, H'.sorted, fun a ha => ⟨List.mem_append_left _ (H'.real a ha).1, (H'.real a ha).2⟩,
      ?_, H'.marks, H'.since, ?_, H'.going, H'.past⟩
    · intro e he' hC
      exact H'.all e ((List.mem_append.mp he').resolve_right fun h => mine e h hC) hC
    · intro w' k hst
      obtain ⟨h1, h2, h3, h4, h5, h6⟩ := H'.wait w' k hst
      exact ⟨h1, h2, h3, h4, h5, fun e he' hC => h6 e ((List.mem_append.mp he').resolve_right fun h => mine e h hC) hC⟩
  have hpast : ∀ {th₂ : Thread V P} {L₂}, Hears (lang th.path th.prog) addrs t₀ S c th₂ L₂ →
      Hears (lang th.path th.prog) addrs t₀ S (some κ) th₂ L₂ := by
    intro th₂ L₂ H₂
    have := H₂.write (κ := κ) hc (w := []) (by simp)
    rwa [List.append_nil] at this
  unfold Thread.nextKey at hk
  unfold Thread.effect at he
  split at hk
  · rename_i hst
    cases hk
    simp only [hst] at he
    split at he
    · -- set
      rename_i addr v ahead hact
      cases he
      exact ⟨L, hpast (H.quiet (by simp [hact]) rfl rfl rfl rfl rfl rfl Thread.lt_succ_key)⟩
    · -- get
      rename_i addrs' back hact
      split at he
      · cases he
        exact ⟨L, hpast (H.quiet (by simp [hact]) rfl rfl rfl rfl rfl rfl Thread.lt_succ_key)⟩
      · rename_i hb; rw [hact] at hl; exact absurd hl hb
    · -- sync
      rename_i as hact
      rw [hact] at hl
      have hl : as = addrs := hl
      subst hl
      split at he
      · -- something of this moment
        rename_i a ha
        cases he
        obtain ⟨haS, ⟨hat, haT, hah⟩, hak, hmin⟩ := missed_some_mem ha
        have haT : a.key.time = th.time := haT
        have hC := (H.takes_iff (k := th.key) rfl (Time.le_of_eq haT.symm)).mp hat
        have hnew : ∀ x ∈ L, x.key < a.key := by
          rcases H.all a haS hC with h | h
          · exact absurd ((H.marks _).mpr ⟨a, h, rfl, haT⟩) hah
          · exact h.1
        refine ⟨L ++ [a], .cue H.heard hact, ?_, ?_, ?_, ?_, H.since, by simp [hst], by simp [hst], ?_, ?_⟩
        · rw [List.pairwise_append]
          exact ⟨H.sorted, by simp, fun x hx y hy => by simp only [List.mem_singleton] at hy; subst hy; exact hnew x hx⟩
        · intro x hx
          rcases List.mem_append.mp hx with hx | hx
          · obtain ⟨h1, h2, h3⟩ := H.real x hx
            exact ⟨h1, h2, Key.lt_trans h3 (Thread.lt_heard_key rfl rfl rfl rfl (Nat.lt_succ_self _))⟩
          · simp only [List.mem_singleton] at hx; subst hx
            exact ⟨haS, hC, Key.lt_trans hak (Thread.lt_heard_key rfl rfl rfl rfl (Nat.lt_succ_self _))⟩
        · intro e he' hCe
          rcases H.all e he' hCe with h | ⟨h1, h2⟩
          · exact Or.inl (List.mem_append_left _ h)
          · have hle : a.key ≤ e.key := by
              rcases Key.lt_trichotomy e.key th.key with h | h | h
              · exact hmin e he' ((H.takes_iff (k := th.key) rfl h2).mpr hCe)
                  (Rat.le_antisymm (Key.time_le_of_lt h) h2) (H.not_marked h1) h
              · exact Key.le_of_lt (h ▸ hak)
              · exact Key.le_of_lt (Key.lt_trans hak h)
            rcases Key.le_iff_lt_or_eq.mp hle with h | h
            · right
              refine ⟨fun x hx => ?_, h2⟩
              rcases List.mem_append.mp hx with hx | hx
              · exact h1 x hx
              · simp only [List.mem_singleton] at hx; subst hx; exact h
            · left; simp [key_inj hu haS he' h]
        · intro k
          simp only [List.mem_append, List.mem_singleton]
          constructor
          · rintro (h | h)
            · obtain ⟨x, hx, h⟩ := (H.marks k).mp h; exact ⟨x, Or.inl hx, h⟩
            · exact ⟨a, Or.inr rfl, h.symm, h ▸ haT⟩
          · rintro ⟨x, hx | hx, h1, h2⟩
            · exact Or.inl ((H.marks k).mpr ⟨x, hx, h1, h2⟩)
            · subst hx; exact Or.inr h1.symm
        · intro x hx
          rcases List.mem_append.mp hx with hx | hx
          · obtain ⟨cc, hcc, hle⟩ := H.past.1 x hx
            exact ⟨_, rfl, Key.le_of_lt (Key.lt_of_le_of_lt hle (hc cc hcc))⟩
          · simp only [List.mem_singleton] at hx; subst hx; exact ⟨_, rfl, Key.le_of_lt hak⟩
        · exact fun _ => ⟨_, rfl, Time.le_refl _⟩
      · -- nothing yet: it waits
        rename_i ha
        cases he
        refine ⟨L, H.heard, H.sorted, ?_, H.all, H.marks, H.since, ?_, by simp, ?_, fun _ => ⟨_, rfl, Time.le_refl _⟩⟩
        · intro a ha
          obtain ⟨h1, h2, h3⟩ := H.real a ha
          exact ⟨h1, h2, Key.lt_trans h3 Thread.lt_succ_key⟩
        · intro w' k h
          simp only [Status.waiting.injEq] at h
          obtain ⟨rfl, rfl⟩ := h
          refine ⟨rfl, hact, rfl, fun a ha => (H.real a ha).2.2, ⟨_, rfl, Key.le_refl _⟩, fun e he' hCe => ?_⟩
          rcases H.all e he' hCe with h | ⟨h1, h2⟩
          · exact Or.inl h
          · right
            rcases Key.lt_trichotomy e.key th.key with h | h | h
            · exact absurd h (missed_eq_none_iff.mp ha e he' ((H.takes_iff (k := th.key) rfl h2).mpr hCe)
                (Rat.le_antisymm (Key.time_le_of_lt h) h2) (H.not_marked h1))
            · exact absurd (congrArg (·.step.thread) h) hCe.2.1
            · exact h
        · intro a ha
          exact ⟨_, rfl, Key.le_of_lt (H.real a ha).2.2⟩
    · -- sync for a time
      rename_i hact; rw [hact] at hl; exact absurd hl (by simp [Listens])
    · -- sleep 0
      rename_i d hact
      cases he
      rw [hact] at hl
      have hl : d = 0 := hl
      subst hl
      exact ⟨L, hpast (H.quiet (by simp [hact]) rfl rfl (by simp) (by simp) (by simp) rfl
        (Key.lt_of_n_lt (by simp [Thread.key]) (by simp [Thread.key]) rfl rfl (Nat.lt_succ_self _)))⟩
    · -- spawn
      rename_i prog hact
      cases he
      exact ⟨L, hpast (H.quiet (by simp [hact]) rfl rfl rfl rfl rfl rfl
        (Key.lt_of_n_lt rfl rfl rfl rfl (Nat.lt_succ_self _)))⟩
    · -- stop
      rename_i hact; rw [hact] at hl; exact absurd hl (by simp [Listens])
  · -- it wakes: the next one, with nothing between it and the last
    rename_i w' k hst
    simp only [hst, Option.map_eq_some_iff] at he hk
    obtain ⟨a, ha, rfl⟩ := hk
    obtain ⟨a', ha', he⟩ := he
    rw [ha] at ha'; cases ha'
    cases he
    obtain ⟨rfl, hact, hkt, hLk, _, hrest⟩ := H.wait w' k hst
    obtain ⟨haS, hat, hka, hmin⟩ := sync_some_mem ha
    have hta : th.time ≤ a.key.time := hkt ▸ Key.time_le_of_lt hka
    have hC := (H.takes_iff hkt hta).mp hat
    refine ⟨L ++ [a], .cue H.heard hact, ?_, ?_, ?_, ?_, ?_, by simp, by simp, ?_, fun _ => ⟨_, rfl, Time.le_refl _⟩⟩
    · rw [List.pairwise_append]
      exact ⟨H.sorted, by simp, fun x hx y hy => by
        simp only [List.mem_singleton] at hy; subst hy; exact Key.lt_trans (hLk x hx) hka⟩
    · intro x hx
      have wake : a.key < (⟨a.key.time, a.key.round + 1, ⟨th.prio, th.path, th.n + 1⟩⟩ : Key) :=
        Key.lt_of_round_lt rfl (Nat.lt_succ_self _)
      rcases List.mem_append.mp hx with hx | hx
      · obtain ⟨h1, h2, _⟩ := H.real x hx
        exact ⟨h1, h2, Key.lt_trans (Key.lt_trans (hLk x hx) hka) wake⟩
      · simp only [List.mem_singleton] at hx; subst hx
        exact ⟨haS, hC, wake⟩
    · intro e he' hCe
      rcases hrest e he' hCe with h | h
      · exact Or.inl (List.mem_append_left _ h)
      · have hle := hmin e he' ((H.takes_iff hkt (hkt ▸ Key.time_le_of_lt h)).mpr hCe) h
        rcases Key.le_iff_lt_or_eq.mp hle with h' | h'
        · right
          refine ⟨fun x hx => ?_, Key.time_le_of_le hle⟩
          rcases List.mem_append.mp hx with hx | hx
          · exact Key.lt_trans (hLk x hx) h
          · simp only [List.mem_singleton] at hx; subst hx; exact h'
        · left; simp [key_inj hu haS he' h']
    · intro k'
      have hbefore : ∀ x ∈ L, x.key.time = a.key.time → a.key.time = th.time := by
        intro x hx h
        have := Key.time_le_of_lt (hLk x hx)
        rw [hkt, h] at this
        exact Rat.le_antisymm this hta
      simp only [List.mem_append, List.mem_singleton]
      constructor
      · rintro (h | h)
        · split at h
          · rename_i hs
            obtain ⟨x, hx, h1, h2⟩ := (H.marks k').mp h; exact ⟨x, Or.inl hx, h1, h2.trans hs.symm⟩
          · cases h
        · exact ⟨a, Or.inr rfl, h.symm, h ▸ rfl⟩
      · rintro ⟨x, hx | hx, h1, h2⟩
        · have hs := hbefore x hx (h1 ▸ h2)
          left; rw [if_pos hs]; exact (H.marks k').mpr ⟨x, hx, h1, h2.trans hs⟩
        · subst hx; exact Or.inr h1.symm
    · by_cases hs : a.key.time = th.time
      · simp only [if_pos hs, hs]; exact H.since
      · right
        simp only [if_neg hs]
        refine ⟨?_, rfl⟩
        have h0 : t₀ ≤ th.time := by
          rcases H.since with h | h
          · exact Time.le_of_eq h.1.symm
          · exact Time.le_of_lt h.1
        exact Time.lt_of_le_of_lt h0 ((Time.lt_or_eq_of_le hta).resolve_right fun h => hs h.symm)
    · intro x hx
      have wake : a.key ≤ (⟨a.key.time, a.key.round + 1, th.step⟩ : Key) :=
        Key.le_of_lt (Key.lt_of_round_lt rfl (Nat.lt_succ_self _))
      rcases List.mem_append.mp hx with hx | hx
      · exact ⟨_, rfl, Key.le_trans (Key.le_of_lt (Key.lt_trans (hLk x hx) hka)) wake⟩
      · simp only [List.mem_singleton] at hx; subst hx; exact ⟨_, rfl, wake⟩
  · rename_i as since till hst; exact absurd hst (H.going.2.2 as since till)
  · cases hk

/-! ## The whole run -/

/-- What becomes of a thread in one step of the scheduler. -/
theorem Sys.act_thread {s : Sys V P} {t : Thread V P} {κ : Key} (T : Tree s) (hn : s.next = some (t, κ))
    {th : Thread V P} (hth : th ∈ s.threads) :
    ∃ th' w r ch, t.effect s.lang s.store s.window = some (th', w, r, ch) ∧
      (s.act t).store = s.store ++ w.toList ∧
      ((th = t ∧ th' ∈ (s.act t).threads) ∨ (th.path ≠ t.path ∧ th ∈ (s.act t).threads)) := by
  obtain ⟨ht, hk, _⟩ := Sys.next_spec hn
  obtain ⟨th', w, r, ch, he⟩ := Thread.effect_isSome (lang := s.lang) (W := s.window) hk
  refine ⟨th', w, r, ch, he, by simp [Sys.act, he], ?_⟩
  by_cases hp : th.path = t.path
  · left
    refine ⟨path_inj T.paths hth ht hp, ?_⟩
    simp only [Sys.act, he]
    exact List.mem_append_left _ (List.mem_map.mpr ⟨t, ht, by simp⟩)
  · right
    refine ⟨hp, ?_⟩
    simp only [Sys.act, he]
    exact List.mem_append_left _ (List.mem_map.mpr ⟨th, hth, by simp [hp]⟩)

/-- An action adds at most one item to what a thread has seen, and leaves its
program alone. -/
theorem Thread.effect_seen {lang : List Nat → P → Seen V → Act V P} {th : Thread V P} {s : Store V} {W : Rat}
    {th' w r ch} (he : th.effect lang s W = some (th', w, r, ch)) :
    th'.path = th.path ∧ th'.prog = th.prog ∧ th.seen <+: th'.seen := by
  unfold Thread.effect at he
  split at he
  · simp only [Option.map_eq_some_iff] at he
    obtain ⟨a, _, he⟩ := he
    cases he; exact ⟨rfl, rfl, List.prefix_append _ _⟩
  · split at he <;> cases he <;> exact ⟨rfl, rfl, List.prefix_append _ _⟩
  · split at he
    · cases he; exact ⟨rfl, rfl, List.prefix_append _ _⟩
    · split at he
      · cases he; exact ⟨rfl, rfl, List.prefix_append _ _⟩
      · cases he; exact ⟨rfl, rfl, List.prefix_refl _⟩
    · split at he
      · cases he; exact ⟨rfl, rfl, List.prefix_append _ _⟩
      · cases he; exact ⟨rfl, rfl, List.prefix_refl _⟩
    · split at he
      · cases he; exact ⟨rfl, rfl, List.prefix_append _ _⟩
      · cases he; exact ⟨rfl, rfl, List.prefix_refl _⟩
    · cases he; exact ⟨rfl, rfl, List.prefix_append _ _⟩
    · cases he; exact ⟨rfl, rfl, List.prefix_append _ _⟩
    · cases he; exact ⟨rfl, rfl, List.prefix_refl _⟩
  · cases he

theorem Sys.act_lang (s : Sys V P) (t : Thread V P) : (s.act t).lang = s.lang ∧ (s.act t).window = s.window := by
  unfold Sys.act; split <;> exact ⟨rfl, rfl⟩

/-- What a thread has seen only grows. -/
theorem RunsTo.seen_grows {upTo : Time} {s s' : Sys V P} (hr : RunsTo upTo s s') (T : Tree s) :
    Tree s' ∧ ∀ th ∈ s.threads, ∀ th' ∈ s'.threads, th'.path = th.path → th.seen <+: th'.seen := by
  induction hr with
  | done _ =>
    refine ⟨T, fun th hth th' hth' hp => ?_⟩
    rw [path_inj T.paths hth' hth hp]; exact List.prefix_refl _
  | step hs _ ih =>
    obtain ⟨t, κ, hn, _, rfl⟩ := Sys.step?_eq_some hs
    obtain ⟨T', h⟩ := ih (T.act hn)
    refine ⟨T', fun th hth th' hth' hp => ?_⟩
    obtain ⟨t', w, r, ch, he, _, ⟨rfl, hm⟩ | ⟨_, hm⟩⟩ := Sys.act_thread T hn hth
    · obtain ⟨h1, _, h3⟩ := Thread.effect_seen he
      exact h3.trans (h t' hm th' hth' (by rw [h1]; exact hp))
    · exact h th hm th' hth' hp

theorem AllListen.prefix {act : Seen V → Act V P} {W : Rat} {addrs : Pat V} {a b : Seen V}
    (h : AllListen act W addrs b) (hp : a <+: b) : AllListen act W addrs a :=
  fun pre hpre => h pre (hpre.trans hp)

theorem Hears.run {upTo : Time} {s s' : Sys V P} {addrs : Pat V} {t₀ : Time} {lang : List Nat → P → Seen V → Act V P}
    {W : Rat} (hr : RunsTo upTo s s') : ∀ {c : Option Key}, Kept s c → s.lang = lang → s.window = W →
    ∀ th ∈ s.threads, ∀ L, Hears (lang th.path th.prog) addrs t₀ s.store c th L →
    ∀ th' ∈ s'.threads, th'.path = th.path → AllListen (lang th.path th.prog) W addrs th'.seen →
    ∃ c' L', Kept s' c' ∧ Hears (lang th.path th.prog) addrs t₀ s'.store c' th' L' ∧ s'.step? upTo = none := by
  induction hr with
  | done hs =>
    intro c K _ _ th hth L H th' hth' hp _
    rw [path_inj K.paths hth' hth hp]
    exact ⟨c, L, K, H, hs⟩
  | step hs hr ih =>
    intro c K hlang hW th hth L H th' hth' hp hall
    obtain ⟨t, κ, hn, _, rfl⟩ := Sys.step?_eq_some hs
    have T : Tree _ := ⟨K.paths, K.underT, K.placed⟩
    have hgrow := (RunsTo.seen_grows (.step hs hr) T).2 th hth th' hth' hp
    obtain ⟨ht, hk, _⟩ := Sys.next_spec hn
    obtain ⟨hl', hW'⟩ := Sys.act_lang _ t
    obtain ⟨t', w, r, ch, he, hstore, hcase⟩ := Sys.act_thread T hn hth
    have K' := K.step hn
    rcases hcase with ⟨rfl, hm⟩ | ⟨_, hm⟩
    · -- its own step
      rw [hlang, hW] at he
      obtain ⟨h1, h2, _⟩ := Thread.effect_seen he
      obtain ⟨L₁, H₁⟩ := H.own (K.placed _ hth) K.keys (K.lt_next hn) hk he (hall _ hgrow)
      have := ih K' (hl'.trans hlang) (hW'.trans hW) t' hm L₁ (by rw [h1, h2, hstore]; exact H₁) th' hth'
        (by rw [h1]; exact hp) (by rw [h1, h2]; exact hall)
      rw [h1, h2] at this
      exact this
    · -- another thread's
      have hw : ∀ e ∈ w.toList, κ ≤ e.key := by
        have Sp := Thread.effect_spec hk he (K.placed _ ht)
        intro e he'
        cases hw : w with
        | none => simp [hw] at he'
        | some e₀ => simp [hw] at he'; subst he'; exact (Sp.write _ hw).1
      have H₁ := H.write (K.lt_next hn) hw
      exact ih K' (hl'.trans hlang) (hW'.trans hW) th hm L (by rw [hstore]; exact H₁) th' hth' hp hall

/-! ## Theorem 9: a listener hears every cue -/

/-- Take a thread at the moment it starts, wherever in the run that is. If all
it does up to `upTo` is listen on `addrs` (sync on them, and anything between
that doesn't sleep), then its `sync`s gave it every entry there from its start
on and before `upTo`, but for its own and a `live_loop`'s automatic cue at the
moment it started: each once, in key order, and with nothing left out because
it shares a moment with another, or was there before the thread was. -/
theorem listener_hears_all {s s₁ s' : Sys V P} {ks : List Key} {upTo : Time} {addrs : Pat V}
    (hw : s.WellFormed) (hr₀ : Run s ks s₁) (hr : RunsTo upTo s₁ s')
    {th th' : Thread V P} (hth : th ∈ s₁.threads)
    (hseen : th.seen = []) (hheard : th.heard = []) (haw : th.awaited = .nothing) (hst : th.status = .running)
    (hth' : th' ∈ s'.threads) (hp : th'.path = th.path)
    (hall : AllListen (s₁.lang th.path th.prog) s₁.window addrs th'.seen) :
    ∃ L, Heard (s₁.lang th.path th.prog) addrs th'.seen L ∧
      L.Pairwise (fun a b => a.key < b.key) ∧
      (∀ a ∈ L, a ∈ s'.store ∧ Counts addrs th.time th.path a) ∧
      ∀ e ∈ s'.store, Counts addrs th.time th.path e → e.key.time < upTo → e ∈ L := by
  obtain ⟨⟨c, K⟩, _⟩ := hw.inv.run hr₀
  have H : Hears (s₁.lang th.path th.prog) addrs th.time s₁.store c th [] :=
    { heard := by rw [hseen]; exact .nil
      sorted := List.Pairwise.nil
      real := by simp
      all := fun e _ hC => Or.inr ⟨by simp, by
        rcases hC.2.2 with h | h
        · exact Time.le_of_lt h
        · exact Time.le_of_eq h.1.symm⟩
      marks := by simp [hheard]
      since := Or.inl ⟨rfl, haw⟩
      wait := by intro w k h; rw [hst] at h; cases h
      going := by rw [hst]; exact ⟨by simp, by simp, by simp⟩
      past := ⟨by simp, fun h => absurd h (Time.lt_irrefl _)⟩ }
  obtain ⟨c', L, K', H', hstop⟩ := Hears.run hr K rfl rfl th hth [] H th' hth' hp hall
  refine ⟨L, H'.heard, H'.sorted, fun a ha => ⟨(H'.real a ha).1, hp ▸ (H'.real a ha).2.1⟩, ?_⟩
  intro e he hC hu
  rw [← hp] at hC
  -- the scheduler would not have stopped: this thread still has a step before `upTo`
  have key : ∀ k, th'.nextKey s'.store = some k → upTo ≤ k.time := by
    intro k hk
    cases hn : s'.next with
    | none =>
      have : (th', k) ∈ s'.cands := by
        simp only [Sys.cands, List.mem_filterMap, Option.map_eq_some_iff]
        exact ⟨th', hth', k, hk, rfl⟩
      exact absurd trivial (best_eq_none_iff.mp hn _ this)
    | some x =>
      obtain ⟨t, κ⟩ := x
      have h1 := (Sys.next_spec hn).2.2 th' hth' k hk
      have h2 : ¬ κ.time < upTo := by
        intro hlt
        simp only [Sys.step?, hn, if_pos hlt] at hstop
        cases hstop
      have h3 := Key.time_le_of_le h1
      time_arith
  cases hst' : th'.status with
  | running =>
    rcases H'.all e he hC with h | h
    · exact h
    · have h1 := key th'.key (by simp [Thread.nextKey, hst'])
      have h3 : th'.key.time = th'.time := rfl
      have h2 := h.2
      exact absurd hu (by time_arith)
  | waiting w k =>
    obtain ⟨rfl, _, hkt, _, _, hrest⟩ := H'.wait w k hst'
    rcases hrest e he hC with h | h
    · exact h
    · exfalso
      have ht := (H'.takes_iff hkt (hkt ▸ Key.time_le_of_lt h)).mpr hC
      cases hs : s'.store.sync (th'.want addrs) k with
      | none => exact sync_eq_none_iff.mp hs e he ht h
      | some a =>
        have h1 := key _ (by simp [Thread.nextKey, hst', hs]; rfl)
        have h2 := Key.time_le_of_le ((sync_some_mem hs).2.2.2 e he ht h)
        simp only at h1
        time_arith
  | waitingTill as since till => exact absurd hst' (H'.going.2.2 as since till)
  | stopped => exact absurd hst' H'.going.1
  | failed => exact absurd hst' H'.going.2.1

#print axioms listener_hears_all
