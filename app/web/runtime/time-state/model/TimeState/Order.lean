-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Beat

/-
# Where a thread comes in the order doesn't change what its `sync` hears

A thread's place at a moment is its round, and after that its name and where it
was started. `Next` says what a `sync` is to hear, and mentions neither. It says
only what is in the finished Time State, the time the thread is at, and what
the thread has heard and was waiting for. `sync_hears_next` says that is what
every `sync` gets.

Which of several entries at one moment comes first still goes by the threads that
made them: by their loops' names (`Names.lean`), so not by the order the loops are
written in. All of them are heard (`listener_hears_all`).
-/

set_option linter.unusedVariables false

variable {V P : Type}

open Store

/-- `e` may be heard by a thread with path `p` at time `t`, that has heard
`heard` at that time and came to it by waiting for `awaited`. -/
def Hearable (addrs : Pat V) (t : Time) (heard : List Key) (awaited : Pat V) (p : List Nat) (e : Entry V) : Prop :=
  addrs.Fits e ∧ t ≤ e.key.time ∧ e.key ∉ heard ∧ e.key.step.thread ≠ p ∧
  (IsLoopCue e.addr → e.key.time = t → awaited.At e.addr)

/-- The first of them. -/
def Next (S : Store V) (addrs : Pat V) (t : Time) (heard : List Key) (awaited : Pat V) (p : List Nat) (e : Entry V) : Prop :=
  e ∈ S ∧ Hearable addrs t heard awaited p e ∧ ∀ e' ∈ S, Hearable addrs t heard awaited p e' → e.key ≤ e'.key

/-- There is only one. -/
theorem Next.unique {S : Store V} (hu : KeysUnique S) {addrs t heard awaited p} {e e' : Entry V}
    (h : Next S addrs t heard awaited p e) (h' : Next S addrs t heard awaited p e') : e = e' :=
  key_inj hu h.1 h'.1 (Key.le_antisymm (h.2.2 e' h'.1 h'.2.1) (h'.2.2 e h.1 h.2.1))

/-- What a `sync` takes, at or after the thread's own time. -/
theorem takes_iff_hearable {th : Thread V P} {addrs : Pat V} {k : Key} {e : Entry V} (hk : k.time = th.time)
    (ht : th.time ≤ e.key.time) (hh : e.key ∉ th.heard) :
    (th.want addrs).Takes k e ↔ Hearable addrs th.time th.heard th.awaited th.path e := by
  simp only [Want.Takes, Thread.want, Hearable, decide_eq_true_eq, hk, ne_eq, Option.some.injEq]
  constructor
  · rintro ⟨h1, h2, h3⟩
    refine ⟨h1, ht, hh, fun h => h3 h.symm, fun hc he => Classical.byContradiction fun hn => ?_⟩
    exact Time.lt_irrefl _ (he ▸ h2 ⟨hc, hn⟩)
  · rintro ⟨h1, _, _, h4, h5⟩
    refine ⟨h1, fun ⟨hc, hn⟩ => ?_, fun h => h4 h.symm⟩
    exact (Time.lt_or_eq_of_le ht).resolve_right fun h => hn (h5 hc h.symm)

/-- **What a `sync` hears.** `th` is any thread about to `sync` on `addrs`, and
`th'` is it once it has its answer, `a`. Then `a` is the first entry in the
finished Time State that it may hear. -/
theorem sync_hears_next {lang : List Nat → P → Seen V → Act V P} {S : Store V} {W : Rat} {th th' : Thread V P} {addrs : Pat V}
    (h : Alone lang S W th th') (hrun : th.status = .running) (hl : lang th.path th.prog th.seen = .sync addrs)
    (hheard : ∀ k ∈ th.heard, k < th.key) {a : Option (Entry V)} (hs : th.seen ++ [a] <+: th'.seen) :
    ∃ e, a = some e ∧ Next S addrs th.time th.heard th.awaited th.path e := by
  have grew : ¬ th'.seen <+: th.seen := fun h' => by
    have := (hs.trans h').length_le; simp only [List.length_append, List.length_singleton] at this; omega
  have only : ∀ {o}, th.seen ++ [o] <+: th'.seen → a = o := fun h' => by
    have := List.prefix_of_prefix_length_le hs h' (by simp)
    simpa using this.eq_of_length (by simp)
  rcases h.inv with rfl | ⟨th₁, w, r, ch, he, h⟩
  · exact absurd (List.prefix_refl _) grew
  simp only [Thread.effect, hrun, hl] at he
  split at he
  · -- it was already there
    rename_i e hm
    cases he
    obtain ⟨heS, ⟨ht, het, heh⟩, hlt, hmin⟩ := missed_some_mem hm
    have het : e.key.time = th.time := het
    refine ⟨e, only h.seen.2.2, heS, (takes_iff_hearable (k := th.key) rfl (Time.le_of_eq het.symm) heh).mp ht, fun e' he' hh => ?_⟩
    rcases Key.lt_trichotomy e'.key th.key with h' | h' | h'
    · exact hmin e' he' ((takes_iff_hearable (k := th.key) rfl hh.2.1 hh.2.2.1).mpr hh)
        (Rat.le_antisymm (Key.time_le_of_lt h') hh.2.1) hh.2.2.1 h'
    · exact Key.le_of_lt (h' ▸ hlt)
    · exact Key.le_of_lt (Key.lt_trans hlt h')
  · -- it waited
    rename_i hm
    cases he
    rcases h.inv with rfl | ⟨th₂, w, r, ch, he, h⟩
    · exact absurd (List.prefix_refl _) grew
    simp only [Thread.effect, Option.map_eq_some_iff] at he
    obtain ⟨e, hs', he⟩ := he
    cases he
    obtain ⟨heS, ht, hlt, hmin⟩ := sync_some_mem hs'
    have hle : th.time ≤ e.key.time := Key.time_le_of_lt hlt
    have fresh : ∀ x : Key, th.key < x → x ∉ th.heard := fun x hx hm => Key.lt_irrefl _ (Key.lt_trans hx (hheard x hm))
    refine ⟨e, only h.seen.2.2, heS, (takes_iff_hearable (k := th.key) rfl hle (fresh _ hlt)).mp ht, fun e' he' hh => ?_⟩
    have ht' := (takes_iff_hearable (k := th.key) rfl hh.2.1 hh.2.2.1).mpr hh
    rcases Key.lt_trichotomy e'.key th.key with h' | h' | h'
    · exact absurd h' (missed_eq_none_iff.mp hm e' he' ht' (Rat.le_antisymm (Key.time_le_of_lt h') hh.2.1) hh.2.2.1)
    · exact absurd (congrArg (·.step.thread) h') hh.2.2.2.1
    · exact hmin e' he' ht' h'

/-- What a thread has heard is in its past. -/
theorem Thread.effect_heard {lang : List Nat → P → Seen V → Act V P} {th : Thread V P} {s : Store V} {W : Rat} {κ : Key} {th' w r c}
    (hk : th.nextKey s = some κ) (he : th.effect lang s W = some (th', w, r, c)) (hpl : th.Placed)
    (h : ∀ k ∈ th.heard, k < th.key) : (∀ k ∈ th'.heard, k < th'.key) ∧ ∀ x, c = some x → x.heard = [] := by
  unfold Thread.nextKey at hk
  unfold Thread.effect at he
  split at hk
  · rename_i hst
    simp only [hst] at he
    split at he
    · cases he; exact ⟨fun k hk => Key.lt_trans (h k hk) lt_succ_key, by simp⟩
    · split at he <;> cases he
      · exact ⟨fun k hk => Key.lt_trans (h k hk) lt_succ_key, by simp⟩
      · exact ⟨h, by simp⟩
    · split at he
      · rename_i a ha
        cases he
        refine ⟨fun k hk => ?_, by simp⟩
        rcases List.mem_append.mp hk with hk | hk
        · exact Key.lt_trans (h k hk) (lt_heard_key rfl rfl rfl rfl (Nat.lt_succ_self _))
        · rw [List.mem_singleton.mp hk]; exact Key.lt_trans (missed_some_mem ha).2.2.1 (lt_heard_key rfl rfl rfl rfl (Nat.lt_succ_self _))
      · cases he; exact ⟨fun k hk => Key.lt_trans (h k hk) lt_succ_key, by simp⟩
    · split at he <;> cases he <;> exact ⟨fun k hk => Key.lt_trans (h k hk) lt_succ_key, by simp⟩
    · rename_i d _
      cases he
      refine ⟨fun k hk => ?_, by simp⟩
      by_cases hd : d ≤ 0
      · simp only [if_pos hd] at hk
        exact Key.lt_trans (h k hk) (Key.lt_of_n_lt (by simp [Thread.key, hd]) (by simp [Thread.key, hd]) rfl rfl (Nat.lt_succ_self _))
      · simp [hd] at hk
    · cases he
      exact ⟨fun k hk => Key.lt_trans (h k hk) (Key.lt_of_n_lt rfl rfl rfl rfl (Nat.lt_succ_self _)), fun x hx => by cases hx; rfl⟩
    · cases he; exact ⟨h, by simp⟩
  · rename_i want since hst
    simp only [hst] at he
    obtain ⟨a, ha, he⟩ := Option.map_eq_some_iff.mp he
    cases he
    obtain ⟨hwt, hwr⟩ := hpl.wait want since hst
    have hw := wake_lt hwt hwr (sync_some_mem ha).2.2.1 (Nat.lt_succ_self th.n)
    refine ⟨fun k hk => ?_, by simp⟩
    rcases List.mem_append.mp hk with hk | hk
    · split at hk
      · exact Key.lt_trans (h k hk) hw
      · cases hk
    · rw [List.mem_singleton.mp hk]; exact Key.lt_of_round_lt rfl (Nat.lt_succ_self _)
  · rename_i want since till hst
    simp only [hst] at he
    obtain ⟨hwt, hwr, _⟩ := hpl.waitTill want since till hst
    split at he
    · rename_i a ha
      cases he
      have hw := wake_lt hwt hwr (sync_some_mem (cueBy_some ha).1).2.2.1 (Nat.lt_succ_self th.n)
      refine ⟨fun k hk => ?_, by simp⟩
      simp only at hk
      split at hk
      · exact Key.lt_trans (h k hk) hw
      · cases hk
    · cases he; exact ⟨by simp, by simp⟩
  · cases hk

theorem Run.heard {s s' : Sys V P} {ks : List Key} (hr : Run s ks s') : ∀ {c : Option Key}, Kept s c →
    (∀ th ∈ s.threads, ∀ k ∈ th.heard, k < th.key) → ∀ th ∈ s'.threads, ∀ k ∈ th.heard, k < th.key := by
  induction hr with
  | nil => exact fun _ h => h
  | @cons s s₁ s₂ κ ks ht hr ih =>
    intro c K h
    cases ht with
    | mk hn =>
      rename_i t
      refine ih (K.step hn) fun x hx => ?_
      obtain ⟨ht, hk, _⟩ := Sys.next_spec hn
      obtain ⟨t', w, r, ch, he⟩ := Thread.effect_isSome (lang := s.lang) (W := s.window) hk
      have E := Thread.effect_heard hk he (K.placed t ht) (h t ht)
      simp only [Sys.act, he] at hx
      rcases Sys.mem_after x hx with rfl | ⟨hx, _⟩ | hc
      · exact E.1
      · exact h x hx
      · rw [E.2 x hc]; simp

/-- **What a `sync` hears, in any session.** Partway through, `th` is about to
`sync` on `addrs`. By the end it has its answer, `a`. That is the first entry
in the Time State at the end that it may hear, whatever order the threads
come in. -/
theorem session_sync {s s₁ s₂ : Sys V P} {ks ks' : List Key} (hw : s.WellFormed) (h0 : ∀ th ∈ s.threads, th.heard = [])
    (hr : Run s ks s₁) (hr' : Run s₁ ks' s₂) {th th' : Thread V P} (hth : th ∈ s₁.threads) (hth' : th' ∈ s₂.threads)
    (hp : th'.path = th.path) (hrun : th.status = .running) {addrs : Pat V}
    (hl : s₁.lang th.path th.prog th.seen = .sync addrs) {a : Option (Entry V)} (hs : th.seen ++ [a] <+: th'.seen) :
    ∃ e, a = some e ∧ Next s₂.store addrs th.time th.heard th.awaited th.path e := by
  obtain ⟨⟨c, K⟩, _⟩ := hw.inv.run hr
  obtain ⟨⟨_, K₂⟩, _⟩ := K.run hr'
  exact sync_hears_next (hr'.alone K K₂.reads th hth th' hth' hp).1 hrun hl
    (hr.heard hw.inv (fun x hx => by rw [h0 x hx]; simp) th hth) hs

/-- **Its place doesn't matter.** Two threads at the same time that have heard
the same, came there the same way, and sent nothing at `addrs` themselves: put
them anywhere in the order, and their `sync`s hear the same. -/
theorem place_doesnt_matter {S : Store V} (hu : KeysUnique S) {addrs t heard awaited} {p p' : List Nat} {e e' : Entry V}
    (hp : ∀ x ∈ S, addrs.Fits x → x.key.step.thread ≠ p ∧ x.key.step.thread ≠ p')
    (h : Next S addrs t heard awaited p e) (h' : Next S addrs t heard awaited p' e') : e = e' := by
  refine h.unique hu ⟨h'.1, ?_, fun x hx hh => h'.2.2 x hx ?_⟩
  · obtain ⟨a, b, c, _, d⟩ := h'.2.1; exact ⟨a, b, c, (hp _ h'.1 a).1, d⟩
  · obtain ⟨a, b, c, _, d⟩ := hh; exact ⟨a, b, c, (hp _ hx a).2, d⟩

#print axioms session_sync
#print axioms place_doesnt_matter
