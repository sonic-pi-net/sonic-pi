-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Steady

/-
# A change that turns up late

The scheduler has run to `u`, and then a change turns up for a time before `u`.
It can still be put in at its own time if it alters nothing that has been done:
every read made so far has the same answer with it there, and nobody who is
waiting would have been woken by it before `u`.

`late_is_fine_iff`: then the session is exactly what it would have been, had the
change been there from the start, and otherwise it can't be. So the scheduler needn't wait for everything
that happened before a moment, only for what could change its result.

`never_refused`: if it does wait for that, no change is ever refused, so being
refused can't be a race.
-/

set_option linter.unusedVariables false
set_option linter.unusedSectionVars false

variable {V P : Type}

open Store

namespace Store
variable {a m b : Store V} {addrs : Look V} {k : Key} {x : Entry V}

theorem missed_between {want : Want V} {heard : List Key} (hm : KeysUnique m) (h1 : ∀ e ∈ a, e ∈ m) (h2 : ∀ e ∈ m, e ∈ b)
    {o : Option (Entry V)} (ha : missed a want heard k = o) (hb : missed b want heard k = o) : missed m want heard k = o := by
  cases o with
  | none =>
    rw [missed_eq_none_iff] at hb ⊢
    exact fun e he => hb e (h2 e he)
  | some x =>
    obtain ⟨hx, h3, h4, _⟩ := missed_some_mem ha
    obtain ⟨_, _, _, hmin⟩ := missed_some_mem hb
    exact (missed_eq_some_iff hm).mpr ⟨h1 x hx, h3, h4, fun e he => hmin e (h2 e he)⟩

theorem sync_between {want : Want V} (hm : KeysUnique m) (h1 : ∀ e ∈ a, e ∈ m) (h2 : ∀ e ∈ m, e ∈ b)
    (ha : sync a want k = some x) (hb : sync b want k = some x) : sync m want k = some x := by
  obtain ⟨hx, hxa, hxk, _⟩ := sync_some_mem ha
  obtain ⟨_, _, _, hmin⟩ := sync_some_mem hb
  exact (sync_eq_some_iff hm).mpr ⟨h1 x hx, hxa, hxk, fun e he => hmin e (h2 e he)⟩

/-- With more in the store a `sync` finds something as early, or earlier. -/
theorem sync_more {want : Want V} (h2 : ∀ e ∈ m, e ∈ b) (hs : sync m want k = some x) :
    ∃ y, sync b want k = some y ∧ y.key ≤ x.key := by
  obtain ⟨hx, hxa, hxk, _⟩ := sync_some_mem hs
  cases hb : sync b want k with
  | none => exact absurd hxk (sync_eq_none_iff.mp hb x (h2 x hx) hxa)
  | some y => exact ⟨y, rfl, (sync_some_mem hb).2.2.2 x (h2 x hx) hxa hxk⟩
end Store

/-- Woken by an earlier entry, a thread acts earlier. -/
theorem wake_mono {x y : Key} {s : Step} (h : x ≤ y) : (⟨x.time, x.round + 1, s⟩ : Key) ≤ ⟨y.time, y.round + 1, s⟩ := by
  rcases Key.le_iff_lt_or_eq.mp h with h | rfl
  · rcases Time.lt_or_eq_of_le (Key.time_le_of_lt h) with ht | ht
    · exact Key.le_of_lt (Key.lt_of_time_lt ht)
    · rcases Nat.lt_or_eq_of_le (Key.round_le_of_lt h ht) with hr | hr
      · exact Key.le_of_lt (Key.lt_of_round_lt ht (Nat.succ_lt_succ hr))
      · exact Key.le_of_time_le (Time.le_of_eq ht) (congrArg (· + 1) hr) rfl
  · exact Key.le_refl _

namespace Thread
variable {lang : List Nat → P → Seen V → Act V P} {th : Thread V P} {a m b : Store V} {W : Rat} {κ : Key}

def Waits (th : Thread V P) : Prop :=
  (∃ addrs since, th.status = .waiting addrs since) ∨ ∃ addrs since till, th.status = .waitingTill addrs since till

/-- If the read an action made has the same answer with more in the store, then
with all of it there that is before the action the thread does the same, at the
same key. -/
theorem same_move (hm : KeysUnique m) (hb : KeysUnique b) (h1 : ∀ e ∈ a, e ∈ m) (h2 : ∀ e ∈ m, e ∈ b)
    (h3 : ∀ e ∈ b, e.key < κ → e ∈ m) {th' w r c} (hk : th.nextKey a = some κ) (he : th.effect lang a W = some (th', w, r, c))
    (hr : ∀ x, r = some x → x.Holds b) :
    th.nextKey m = some κ ∧ th.effect lang m W = some (th', w, r, c) := by
  unfold nextKey at hk ⊢
  unfold effect at he ⊢
  split at hk
  · rename_i hst
    simp only [hst] at he ⊢
    refine ⟨hk, ?_⟩
    split at he
    · exact he
    · split at he
      · rename_i as back _ hback
        cases he
        cases hk
        have : get m (th.look W as) (th.getKey back) = get b (th.look W as) (th.getKey back) :=
          get_congr_past hm hb fun e he => ⟨h2 e, fun h => h3 e h (Key.lt_of_lt_of_le he (getKey_le th hback.1))⟩
        rw [ite_eq_left hback, this.trans (hr _ rfl)]
      · rw [ite_eq_right (by assumption)]; exact he
    · rename_i as _
      have : missed m (th.want as) th.heard th.key = missed a (th.want as) th.heard th.key := by
        split at he <;> (rename_i ho; cases he; exact (missed_between hm h1 h2 ho (hr _ rfl)).trans ho.symm)
      rw [this]; exact he
    all_goals exact he
  · rename_i addrs since hst
    simp only [hst] at he ⊢
    obtain ⟨x, hx, rfl⟩ := Option.map_eq_some_iff.mp hk
    rw [hx] at he
    cases he
    rw [sync_between hm h1 h2 hx (hr _ rfl)]
    exact ⟨rfl, rfl⟩
  · rename_i addrs since till hst
    simp only [hst] at he ⊢
    cases hc : a.cueBy addrs since till with
    | some x =>
      rw [hc] at he hk
      cases he
      obtain ⟨hs, ht⟩ := cueBy_some hc
      rw [cueBy_eq_some (sync_between hm h1 h2 hs (hr _ rfl)) ht]
      exact ⟨hk, rfl⟩
    | none =>
      rw [hc] at he hk
      cases he
      have hq := hr _ rfl
      rw [cueBy_eq_none fun y hy => ?_]
      · exact ⟨hk, rfl⟩
      · obtain ⟨z, hz, hle⟩ := sync_more h2 hy
        exact Time.le_trans (hq z hz) (Key.time_le_of_le hle)
  · cases hk

/-- With more in the store a waiting thread acts as early, or earlier. -/
theorem sooner_with_more (h2 : ∀ e ∈ m, e ∈ b) (hw : th.Waits) {k : Key} (hk : th.nextKey m = some k) :
    ∃ k', th.nextKey b = some k' ∧ k' ≤ k := by
  unfold nextKey at hk ⊢
  rcases hw with ⟨addrs, since, hst⟩ | ⟨addrs, since, till, hst⟩
  · simp only [hst] at hk ⊢
    obtain ⟨x, hx, rfl⟩ := Option.map_eq_some_iff.mp hk
    obtain ⟨y, hy, hle⟩ := sync_more h2 hx
    exact ⟨_, by rw [hy]; rfl, wake_mono hle⟩
  · simp only [hst] at hk ⊢
    cases hc : m.cueBy addrs since till with
    | some x =>
      rw [hc] at hk; cases hk
      obtain ⟨hs, ht⟩ := cueBy_some hc
      obtain ⟨y, hy, hle⟩ := sync_more h2 hs
      rw [cueBy_eq_some hy (Time.lt_of_le_of_lt (Key.time_le_of_le hle) ht)]
      exact ⟨_, rfl, wake_mono hle⟩
    | none =>
      rw [hc] at hk; cases hk
      cases hb : b.cueBy addrs since till with
      | none => exact ⟨_, rfl, Key.le_refl _⟩
      | some y => exact ⟨_, rfl, Key.le_of_lt (Key.lt_of_time_lt (cueBy_some hb).2)⟩

/-- A thread that woke at `κ` with a read that holds in `b` wakes at `κ` in `b` too. -/
theorem wakes_same (hb : KeysUnique b) (hw : th.Waits) {th' w r c} (hk : th.nextKey a = some κ)
    (he : th.effect lang a W = some (th', w, r, c)) (hr : ∀ x, r = some x → x.Holds b) : th.nextKey b = some κ := by
  unfold nextKey at hk ⊢
  unfold effect at he
  rcases hw with ⟨addrs, since, hst⟩ | ⟨addrs, since, till, hst⟩
  · simp only [hst] at hk he ⊢
    obtain ⟨x, hx, rfl⟩ := Option.map_eq_some_iff.mp hk
    rw [hx] at he; cases he
    have : b.sync addrs since = some x := hr _ rfl
    rw [this]; rfl
  · simp only [hst] at hk he ⊢
    cases hc : a.cueBy addrs since till with
    | some x =>
      rw [hc] at hk he; cases he
      rw [cueBy_eq_some (hr _ rfl) (cueBy_some hc).2]; exact hk
    | none =>
      rw [hc] at hk he; cases he
      rw [cueBy_eq_none (hr _ rfl)]; exact hk
end Thread

/-- Threads have different paths. -/
theorem same_path {l : List (Thread V P)} (h : (l.map (·.path)).Nodup) {x y : Thread V P} (hx : x ∈ l) (hy : y ∈ l)
    (hp : x.path = y.path) : x = y := by
  induction l with
  | nil => cases hx
  | cons z l ih =>
    rw [List.map_cons, List.nodup_cons] at h
    rcases List.mem_cons.mp hx with rfl | hx' <;> rcases List.mem_cons.mp hy with rfl | hy'
    · rfl
    · exact absurd (List.mem_map.mpr ⟨y, hy', hp.symm⟩) h.1
    · exact absurd (List.mem_map.mpr ⟨x, hx', hp⟩) h.1
    · exact ih h.2 hx' hy'

/-- What an action leaves behind. -/
theorem Sys.act_eq {s : Sys V P} {th : Thread V P} {th' w r c} (he : th.effect s.lang s.store s.window = some (th', w, r, c)) :
    s.act th = { s with store := s.store ++ w.toList, reads := s.reads ++ r.toList,
                        threads := (s.threads.map fun x => if x.path = th.path then th' else x) ++ c.toList } := by
  unfold Sys.act; rw [he]

/-- A run only adds entries and reads. -/
theorem RunsTo.grows {u : Time} {s s' : Sys V P} (h : RunsTo u s s') :
    (∃ ws, s'.store = s.store ++ ws) ∧ ∃ rs, s'.reads = s.reads ++ rs := by
  induction h with
  | done _ => exact ⟨⟨[], by simp⟩, [], by simp⟩
  | step hs _ ih =>
    obtain ⟨th, κ, hn, _, rfl⟩ := Sys.step?_eq_some hs
    obtain ⟨_, hk, _⟩ := Sys.next_spec hn
    obtain ⟨th', w, r, c, he⟩ := Thread.effect_isSome (lang := Sys.lang _) (W := Sys.window _) hk
    rw [Sys.act_eq he] at ih
    obtain ⟨⟨ws, h1⟩, rs, h2⟩ := ih
    exact ⟨⟨w.toList ++ ws, by rw [h1]; simp⟩, r.toList ++ rs, by rw [h2]; simp⟩

/-- The key of the last step. -/
def lastKey : Option Key → List Key → Option Key
  | c, [] => c
  | _, κ :: ks => lastKey (some κ) ks

/-- `E` alters nothing that was done, the last of it at `c`: each read has the
same answer with it there, and nobody would have acted any earlier. -/
structure Alters0 (c : Option Key) (E : Store V) (s : Sys V P) : Prop where
  keys  : KeysUnique (s.store ++ E)
  reads : ∀ r ∈ s.reads, r.Holds (s.store ++ E)
  waits : ∀ th ∈ s.threads, ∀ k, th.nextKey (s.store ++ E) = some k → ∀ cc, c = some cc → cc < k

/-- A run only adds entries and reads. -/
theorem Run.grows {ks : List Key} {s s' : Sys V P} (h : Run s ks s') :
    (∃ ws, s'.store = s.store ++ ws) ∧ ∃ rs, s'.reads = s.reads ++ rs := by
  induction h with
  | nil => exact ⟨⟨[], by simp⟩, [], by simp⟩
  | cons ht _ ih =>
    cases ht with
    | mk hn =>
      obtain ⟨_, hk, _⟩ := Sys.next_spec hn
      obtain ⟨th', w, r, c, he⟩ := Thread.effect_isSome (lang := Sys.lang _) (W := Sys.window _) hk
      rw [Sys.act_eq he] at ih
      obtain ⟨⟨ws, h1⟩, rs, h2⟩ := ih
      exact ⟨⟨w.toList ++ ws, by rw [h1]; simp⟩, r.toList ++ rs, by rw [h2]; simp⟩

/-- With all of `E` there, a waiting thread acts after whatever has been done
already: either it still waits at the end, or the read that woke it holds. -/
theorem waits_later {ks : List Key} {s s' : Sys V P} (h : Run s ks s') {E : Store V} {cc : Key}
    (H : Alters0 (lastKey (some cc) ks) E s') (K : Kept s (some cc)) {x : Thread V P} (hx : x ∈ s.threads) (hw : x.Waits)
    {k : Key} (hk : x.nextKey (s'.store ++ E) = some k) : cc < k := by
  induction h generalizing cc with
  | nil => exact H.waits x hx k hk cc rfl
  | cons ht hrest ih =>
    cases ht with
    | mk hn =>
      rename_i s s₂ κ ks th
      obtain ⟨hth, hkth, _⟩ := Sys.next_spec hn
      obtain ⟨th', w, r, c, he⟩ := Thread.effect_isSome (lang := s.lang) (W := s.window) hkth
      have hcκ := K.lt_next hn cc rfl
      by_cases hp : x.path = th.path
      · have : x = th := same_path K.paths hx hth hp
        subst this
        have hr : ∀ y, r = some y → y.Holds (s₂.store ++ E) := by
          intro y hy
          obtain ⟨_, rs, hrs⟩ := hrest.grows
          apply H.reads
          rw [hrs, Sys.act_eq he, hy]; simp
        rw [x.wakes_same H.keys hw hkth he hr] at hk
        cases hk; exact hcκ
      · refine Key.lt_trans hcκ (ih H (K.step hn) ?_ hk)
        rw [Sys.act_eq he]
        exact List.mem_append_left _ (List.mem_map.mpr ⟨x, hx, by simp [hp]⟩)

/-- What a run writes is after the steps before it. -/
theorem Run.writes_after {ks : List Key} {s s' : Sys V P} {κ : Key} (h : Run s ks s') (K : Kept s (some κ)) :
    ∀ e ∈ s'.store, e ∈ s.store ∨ κ < e.key := by
  induction h generalizing κ with
  | nil => exact fun e he => .inl he
  | cons ht _ ih =>
    cases ht with
    | mk hn =>
      obtain ⟨hth, hk, _⟩ := Sys.next_spec hn
      obtain ⟨th', w, r, c, he⟩ := Thread.effect_isSome (lang := Sys.lang _) (W := Sys.window _) hk
      have hlt := K.lt_next hn κ rfl
      intro e he'
      rcases ih (K.step hn) e he' with h | h
      · rw [Sys.act_eq he] at h
        rcases List.mem_append.mp h with h | h
        · exact .inl h
        · exact .inr (Key.lt_of_lt_of_le hlt ((Thread.effect_spec hk he (K.placed _ hth)).write e (by simpa using h)).1)
      · exact .inr (Key.lt_trans hlt h)

/-- `R` is `L` with `E` there as well. -/
structure With (E : Store V) (L R : Sys V P) : Prop where
  threads : R.threads = L.threads
  lang    : R.lang = L.lang
  window  : R.window = L.window
  reads   : R.reads = L.reads
  store   : R.store.Perm (L.store ++ E)

theorem run_with {ks : List Key} {L L' : Sys V P} (h : Run L ks L') {E : Store V} {c : Option Key}
    (H : Alters0 (lastKey c ks) E L') (K : Kept L c) {R : Sys V P} (S : With E L R) : ∃ R', Run R ks R' ∧ With E L' R' := by
  induction h generalizing c R with
  | nil => exact ⟨R, .nil, S⟩
  | cons ht hrest ih =>
    cases ht with
    | mk hn =>
    rename_i L L₂ κ ks th
    obtain ⟨hth, hk, hmin⟩ := Sys.next_spec hn
    obtain ⟨th', w, r, c', he⟩ := Thread.effect_isSome (lang := L.lang) (W := L.window) hk
    obtain ⟨⟨ws, hws⟩, rs, hrs⟩ := hrest.grows
    rw [Sys.act_eq he] at hws hrs
    simp only at hws hrs
    have hLb : ∀ e ∈ L.store ++ E, e ∈ L₂.store ++ E := by
      intro e he'; rw [hws]; simp only [List.mem_append] at he' ⊢; rcases he' with h | h <;> simp [h]
    have hmb : ∀ e ∈ R.store, e ∈ L₂.store ++ E := fun e he' => hLb e (S.store.mem_iff.mp he')
    have ham : ∀ e ∈ L.store, e ∈ R.store := fun e he' => S.store.mem_iff.mpr (List.mem_append_left _ he')
    have hLE : KeysUnique (L.store ++ E) := by
      have := H.keys
      rw [hws] at this
      unfold KeysUnique at *
      refine List.Nodup.sublist (List.Sublist.map _ ?_) this
      exact List.Sublist.append_right (by rw [List.append_assoc]; exact List.sublist_append_left _ _) E
    have hm : KeysUnique R.store := keysUnique_perm hLE S.store.symm
    have hr : ∀ x, r = some x → x.Holds (L₂.store ++ E) := by
      intro x hx; apply H.reads; rw [hrs, hx]; simp
    have hKR : Kept (L.act th) (some κ) := K.step hn
    have hcut : ∀ e ∈ L₂.store ++ E, e.key < κ → e ∈ R.store := by
      intro e he' hlt
      rcases List.mem_append.mp he' with he' | he'
      · rcases Run.writes_after hrest hKR e he' with h | h
        · rw [Sys.act_eq he] at h
          rcases List.mem_append.mp h with h | h
          · exact ham e h
          · have := ((Thread.effect_spec hk he (K.placed th hth)).write e (by simpa using h)).1
            exact absurd hlt (Key.not_lt.mpr this)
        · exact absurd hlt (Key.not_lt.mpr (Key.le_of_lt h))
      · exact S.store.mem_iff.mpr (List.mem_append_right _ he')
    obtain ⟨hkR, heR⟩ := th.same_move hm H.keys ham hmb hcut hk he hr
    have hnR : R.next = some (th, κ) := by
      refine Tempo.next_of_least (by rw [S.threads]; exact K.paths) (S.threads ▸ hth) hkR ?_
      intro x hx k hxk hlt
      rw [S.threads] at hx
      by_cases hw : x.Waits
      · obtain ⟨k', hk', hle⟩ := x.sooner_with_more hmb hw hxk
        by_cases hp : x.path = th.path
        · have : x = th := same_path K.paths hx hth hp
          subst this
          rw [hkR] at hxk; cases hxk; exact Key.lt_irrefl _ hlt
        · have hx₁ : x ∈ (L.act th).threads := by
            rw [Sys.act_eq he]
            exact List.mem_append_left _ (List.mem_map.mpr ⟨x, hx, by simp [hp]⟩)
          have := waits_later hrest H (K.step hn) hx₁ hw hk'
          exact Key.lt_irrefl _ (Key.lt_trans this (Key.lt_of_le_of_lt hle hlt))
      · -- a running thread doesn't look at the store
        have : x.nextKey L.store = some k := by
          rw [← hxk]; unfold Thread.nextKey
          split
          · rfl
          · exact absurd (Or.inl ⟨_, _, by assumption⟩) hw
          · exact absurd (Or.inr ⟨_, _, _, by assumption⟩) hw
          · rfl
        exact Key.not_lt.mpr (hmin x hx k this) hlt
    have heR' : th.effect R.lang R.store R.window = some (th', w, r, c') := by rw [S.lang, S.window]; exact heR
    have S₁ : With E (L.act th) (R.act th) := by
      rw [Sys.act_eq he, Sys.act_eq heR']
      refine ⟨by simp only [S.threads], S.lang, S.window, by simp only [S.reads], ?_⟩
      simp only
      refine (S.store.append_right _).trans ?_
      rw [List.append_assoc, List.append_assoc]
      exact List.Perm.append_left _ List.perm_append_comm
    obtain ⟨R', hR, S'⟩ := ih H (K.step hn) S₁
    exact ⟨R', .cons (.mk hnR) hR, S'⟩

/-! ## The same for a run to a time -/

/-- `E` alters nothing that was done by `u`: each read has the same answer with
it there, and whoever is still waiting would not have been woken before `u`. -/
structure Harmless (u : Time) (E : Store V) (s : Sys V P) : Prop where
  keys  : KeysUnique (s.store ++ E)
  reads : ∀ r ∈ s.reads, r.Holds (s.store ++ E)
  waits : ∀ th ∈ s.threads, ∀ k, th.nextKey (s.store ++ E) = some k → u ≤ k.time

/-- A run to `u` is a run whose steps are all before `u`, with nothing left to do before it. -/
theorem runsTo_iff {u : Time} {s s' : Sys V P} :
    RunsTo u s s' ↔ (∃ ks, Run s ks s' ∧ ∀ κ ∈ ks, κ.time < u) ∧ s'.step? u = none := by
  constructor
  · intro h
    induction h with
    | done hn => exact ⟨⟨[], .nil, by simp⟩, hn⟩
    | step hs _ ih =>
      obtain ⟨th, κ, hn, hκ, rfl⟩ := Sys.step?_eq_some hs
      obtain ⟨⟨ks, hr, hks⟩, he⟩ := ih
      exact ⟨⟨κ :: ks, .cons (.mk hn) hr, by simpa using ⟨hκ, hks⟩⟩, he⟩
  · rintro ⟨⟨ks, hr, hks⟩, he⟩
    induction hr with
    | nil => exact .done he
    | cons ht _ ih =>
      cases ht with
      | mk hn =>
        exact .step (Sys.step?_of_next hn (hks _ (List.mem_cons_self ..))) (ih he (fun κ hκ => hks κ (List.mem_cons_of_mem _ hκ)))

theorem lastKey_lt {u : Time} : ∀ {c : Option Key} {ks : List Key}, (∀ cc, c = some cc → cc.time < u) → (∀ κ ∈ ks, κ.time < u) →
    ∀ cc, lastKey c ks = some cc → cc.time < u
  | _, [], hc, _, cc, h => hc cc h
  | _, κ :: ks, _, hks, cc, h =>
    lastKey_lt (c := some κ) (fun _ e => by cases e; exact hks _ (List.mem_cons_self ..)) (fun κ hκ => hks κ (List.mem_cons_of_mem _ hκ)) cc h

/-- The same entries in another order: nobody can tell. -/
theorem nextKey_perm {a b : Store V} (hu : KeysUnique a) (hp : a.Perm b) (th : Thread V P) : th.nextKey a = th.nextKey b := by
  have hsync : ∀ addrs since, sync a addrs since = sync b addrs since := fun _ _ => sync_perm hu hp
  unfold Thread.nextKey Store.cueBy; simp only [hsync]

theorem runs_with {u : Time} {L L' : Sys V P} (h : RunsTo u L L') {E : Store V} (H : Harmless u E L')
    (K : Kept L none) {R : Sys V P} (S : With E L R) : ∃ R', RunsTo u R R' ∧ With E L' R' := by
  obtain ⟨⟨ks, hr, hks⟩, _⟩ := runsTo_iff.mp h
  obtain ⟨R', hR, S'⟩ := run_with (c := none) hr
    ⟨H.keys, H.reads, fun th hth k hk cc hc =>
      Key.lt_of_time_lt (Time.lt_of_lt_of_le (lastKey_lt (by simp) hks cc hc) (H.waits th hth k hk))⟩ K S
  refine ⟨R', runsTo_iff.mpr ⟨⟨ks, hR, hks⟩, ?_⟩, S'⟩
  rw [Sys.step?_eq_none]
  intro th hth k hk
  exact H.waits th (S'.threads ▸ hth) k (by rw [← hk]; exact nextKey_perm H.keys S'.store.symm th)

theorem RunsTo.ends {u : Time} {s s' : Sys V P} (h : RunsTo u s s') : s'.step? u = none := by
  induction h with
  | done hn => exact hn
  | step _ _ ih => exact ih

/-- **A late change can go in at its own time exactly when it alters nothing done
so far.** The scheduler has run `s` to `u`, and only then does `E` turn up. If
each read made so far has the same answer with `E` there, and nobody waiting
would have been woken before `u`, then every thread has seen and done what it
would have with `E` there from the start, and the store holds the same entries.
If not, it can't have. -/
theorem late_is_fine_iff {u : Time} {s s' : Sys V P} {E : Store V} (hw : s.WellFormed)
    (hE : ({ s with store := s.store ++ E } : Sys V P).WellFormed) (h : RunsTo u s s') :
    Harmless u E s' ↔ ∃ r, RunsTo u { s with store := s.store ++ E } r ∧ With E s' r := by
  constructor
  · exact fun H => runs_with h H hw.inv ⟨rfl, rfl, rfl, rfl, List.Perm.refl _⟩
  · rintro ⟨r, hr, S⟩
    obtain ⟨ks, hk⟩ := hr.run
    have hu := keys_unique hE hk
    refine ⟨keysUnique_perm hu S.store, ?_, ?_⟩
    · intro x hx
      have := reads_final hE hk x (S.reads ▸ hx)
      cases x with
      | get addrs k ans => exact (get_perm hu S.store).symm.trans this
      | missed w hd k ans => exact (missed_perm hu S.store).symm.trans this
      | sync addrs since ans => exact (sync_perm hu S.store).symm.trans this
      | quiet addrs since k => intro a ha; exact this a ((sync_perm hu S.store).trans ha)
    · intro th hth k hk'
      refine Sys.step?_eq_none.mp hr.ends th (S.threads ▸ hth) k ?_
      rw [← hk']; exact nextKey_perm hu S.store th

/-- An entry at an address a `get` didn't ask for, or not before it, changes nothing. -/
theorem get_unmoved {s E : Store V} {look : Look V} {k : Key} (hu : KeysUnique (s ++ E))
    (h : ∀ e ∈ E, look.addr e.addr = true → k ≤ e.key) : get (s ++ E) look k = get s look k := by
  have hs : KeysUnique s := by
    unfold KeysUnique at *; rw [List.map_append] at hu; exact (List.nodup_append.mp hu).1
  apply get_congr hu hs
  intro e ha hk
  simp only [List.mem_append]
  exact ⟨fun h' => h'.resolve_right fun hE => Key.not_lt.mpr (h e hE ha) hk, Or.inl⟩

/-- Nor does one a `sync` can't take, or not before it. -/
theorem missed_unmoved {s E : Store V} {want : Want V} {heard : List Key} {k : Key} (hu : KeysUnique (s ++ E))
    (h : ∀ e ∈ E, want.pat.At e.addr → k ≤ e.key) : missed (s ++ E) want heard k = missed s want heard k := by
  have hs : KeysUnique s := by
    unfold KeysUnique at *; rw [List.map_append] at hu; exact (List.nodup_append.mp hu).1
  refine best_congr (earlierBy_beats _) hu hs fun e hq => ?_
  simp only [List.mem_append]
  exact ⟨fun h' => h'.resolve_right fun hE => Key.not_lt.mpr (h e hE hq.1.1.1.1) hq.2, Or.inl⟩

/-! ## With promises, nothing is ever refused -/

/-- A read looked at this address, or would have if anything were there. -/
def Read.At : Read V → Addr → Prop
  | .get look _ _, a => look.addr a = true
  | .missed want _ _ _, a | .sync want _ _, a | .quiet want _ _, a => want.pat.At a

/-- Whoever can write at an address from outside promises a time for it: they
have sent everything there from before then. The scheduler waited for that: each
read was made once every address in it was promised past the read, and if someone
is still waiting on an address, nobody has gone past its promise. -/
structure Waited (promise : Addr → Time) (u : Time) (s : Sys V P) : Prop where
  reads : ∀ r ∈ s.reads, ∀ a, r.At a → r.dep.time < promise a
  waits : ∀ th ∈ s.threads, ∀ addrs since, (th.status = .waiting addrs since ∨ ∃ till, th.status = .waitingTill addrs since till) →
            ∀ a, addrs.pat.At a → u ≤ promise a

/-- **No change that keeps its promise is ever refused.** Whenever it turns up,
however far the scheduler has gone, it goes in at its own time. So when it turns
up decides nothing. -/
theorem never_refused {u : Time} {s s' : Sys V P} {E : Store V} {promise : Addr → Time} (hw : s.WellFormed)
    (h : RunsTo u s s') (hu : KeysUnique (s'.store ++ E)) (hkept : ∀ e ∈ E, promise e.addr ≤ e.key.time)
    (W : Waited promise u s') : Harmless u E s' := by
  obtain ⟨ks, hk⟩ := h.run
  have hsub : ∀ e ∈ s'.store, e ∈ s'.store ++ E := fun e he => List.mem_append_left _ he
  -- an entry a `sync` finds with `E` there is from `E`, or no earlier than what it found without
  have found : ∀ {addrs since y}, sync (s'.store ++ E) addrs since = some y →
      (y ∈ E ∧ addrs.pat.At y.addr) ∨ ∃ b, sync s'.store addrs since = some b ∧ b.key ≤ y.key := by
    intro addrs since y hy
    obtain ⟨hmem, ha, hlt, _⟩ := sync_some_mem hy
    rcases List.mem_append.mp hmem with hm | hm
    · right
      cases hb : sync s'.store addrs since with
      | none => exact absurd hlt (sync_eq_none_iff.mp hb y hm ha)
      | some b => exact ⟨b, rfl, (sync_some_mem hb).2.2.2 y hm ha hlt⟩
    · exact .inl ⟨hm, ha.1.1⟩
  refine ⟨hu, ?_, ?_⟩
  · intro r hr
    have hold := reads_final hw hk r hr
    have hp := W.reads r hr
    cases r with
    | get addrs k ans =>
      exact (get_unmoved hu fun e he (ha : addrs.addr e.addr = true) =>
        Key.le_of_lt (Key.lt_of_time_lt (Time.lt_of_lt_of_le (hp _ ha) (hkept e he)))).trans hold
    | missed w hd k ans =>
      exact (missed_unmoved hu fun e he ha =>
        Key.le_of_lt (Key.lt_of_time_lt (Time.lt_of_lt_of_le (hp _ ha) (hkept e he)))).trans hold
    | sync addrs since ans =>
      obtain ⟨hm, ha, hlt, hmin⟩ := sync_some_mem hold
      refine (sync_eq_some_iff hu).mpr ⟨hsub _ hm, ha, hlt, fun e he ha' hlt' => ?_⟩
      rcases List.mem_append.mp he with he | he
      · exact hmin e he ha' hlt'
      · exact Key.le_of_lt (Key.lt_of_time_lt (Time.lt_of_lt_of_le (hp _ ha'.1.1) (hkept e he)))
    | quiet addrs since k =>
      intro y hy
      rcases found hy with ⟨hm, ha⟩ | ⟨b, hb, hle⟩
      · exact Time.le_of_lt (Time.lt_of_lt_of_le (hp _ ha) (hkept y hm))
      · exact Time.le_trans (hold b hb) (Key.time_le_of_le hle)
  · intro th hth k hk'
    have hend := Sys.step?_eq_none.mp h.ends th hth
    unfold Thread.nextKey at hk' hend
    split at hk'
    · rename_i hst; simp only [hst] at hend; exact hend k hk'
    · rename_i addrs since hst
      simp only [hst] at hend
      obtain ⟨y, hy, rfl⟩ := Option.map_eq_some_iff.mp hk'
      rcases found hy with ⟨hm, ha⟩ | ⟨b, hb, hle⟩
      · exact Time.le_trans (W.waits th hth addrs since (.inl hst) _ ha) (hkept y hm)
      · exact Time.le_trans (hend ⟨b.key.time, b.key.round + 1, th.step⟩ (by rw [hb]; rfl)) (show b.key.time ≤ y.key.time from Key.time_le_of_le hle)
    · rename_i addrs since till hst
      simp only [hst] at hend
      cases hc : (s'.store ++ E).cueBy addrs since till with
      | some y =>
        rw [hc] at hk'; cases hk'
        obtain ⟨hy, ht⟩ := cueBy_some hc
        rcases found hy with ⟨hm, ha⟩ | ⟨b, hb, hle⟩
        · exact Time.le_trans (W.waits th hth addrs since (.inr ⟨till, hst⟩) _ ha) (hkept y hm)
        · rw [cueBy_eq_some hb (Time.lt_of_le_of_lt (Key.time_le_of_le hle) ht)] at hend
          exact Time.le_trans (hend _ rfl) (show b.key.time ≤ y.key.time from Key.time_le_of_le hle)
      | none =>
        rw [hc] at hk'; cases hk'
        cases hb : s'.store.cueBy addrs since till with
        | none => rw [hb] at hend; exact hend _ rfl
        | some b =>
          obtain ⟨hs, ht⟩ := cueBy_some hb
          obtain ⟨y, hy, hle⟩ := sync_more hsub hs
          rw [cueBy_eq_some hy (Time.lt_of_le_of_lt (Key.time_le_of_le hle) ht)] at hc
          cases hc
    · cases hk'

#print axioms late_is_fine_iff
#print axioms never_refused
#print axioms get_unmoved
