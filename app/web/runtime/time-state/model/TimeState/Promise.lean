-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Late

/-
# Promises

Changes come from outside: knobs, MIDI, a DAW. Whoever sends them says which
addresses it writes to, and from time to time promises that everything it has
for before some time is in. It keeps that easily, since it gives each change its
time: one that turns up later gets a later time.

The scheduler always runs the thread with the least key, and before a step it
makes sure of two things (`May`):

* whatever a `get` is about to look at is promised past the time it looks at;
* whatever anyone is waiting for is promised past this step. Otherwise they
  might still be woken before it, and what they then do could matter to it.

If not, everyone waits, and nobody loses their place. Nothing else is held up:
an address that only code writes to needs no promise.

Old values are dropped a window behind how far everything has been run for good
(`Sys.Reached`), which counts whoever is still waiting.

`promised`: however the promises come, the changes turn up and old values are
dropped, the session is the one where every change was there from the start and
nothing was dropped. `arrival_decides_nothing`: so two sessions with the same
changes do the same.

The proof has two halves. `Promise.full` is about a session that drops nothing.
`Promise.undropped` puts one of those beside any session (`Dropped`), and shows
that what is missing can't be seen.
-/

set_option linter.unusedVariables false
set_option linter.unusedSectionVars false

variable {V P : Type}

open Store

/-- What is promised for each address. `none`: nobody outside writes there. -/
abbrev Promises := Addr → Option Time

/-- Everything from outside, at the addresses `at_` holds for, up to and
including `t` is in. There may be no end of such addresses: `/midi*/note_on`
is also about a keyboard nobody has plugged in yet. -/
def Promises.Past (pr : Promises) (t : Time) (at_ : Addr → Prop) : Prop := ∀ a, at_ a → ∀ p, pr a = some p → t < p

/-- It is enough to look at the addresses someone outside writes to. -/
theorem Promises.past_iff {pr : Promises} {known : List Addr} (h : ∀ a, a ∉ known → pr a = none) {t : Time} {at_ : Addr → Prop} :
    pr.Past t at_ ↔ ∀ a ∈ known, at_ a → ∀ p, pr a = some p → t < p := by
  refine ⟨fun H a _ => H a, fun H a ha p hp => ?_⟩
  by_cases hk : a ∈ known
  · exact H a hk ha p hp
  · rw [h a hk] at hp; cases hp

/-- What a thread is waiting for may be at this address. -/
def Thread.WaitsAt (th : Thread V P) (a : Addr) : Prop :=
  match th.status with
  | .waiting want _ | .waitingTill want _ _ => want.pat.At a
  | _ => False

/-- What a thread is about to look at in its turn, and at what time. -/
def Thread.looksAt (lang : List Nat → P → Seen V → Act V P) (W : Rat) (th : Thread V P) : (Addr → Prop) × Time :=
  match th.status with
  | .running => match lang th.path th.prog th.seen with
    | .get ask back => if 0 ≤ back ∧ back ≤ W then (fun a => ask.addr a = true, th.time - back) else (fun _ => False, 0)
    | .sync pat => (pat.At, th.time)
    | _ => (fun _ => False, 0)
  | _ => (fun _ => False, 0)

/-- Thread `th` may take its step, at key `κ`. A scheduler that can't tell if a
pattern could match an address may assume that it does: then it only steps when
this holds, and perhaps not always when it does. -/
def Sys.May (pr : Promises) (s : Sys V P) (th : Thread V P) (κ : Key) : Prop :=
  (∀ x ∈ s.threads, pr.Past κ.time x.WaitsAt) ∧ pr.Past (th.looksAt s.lang s.window).2 (th.looksAt s.lang s.window).1

/-- Everything before `R` has been run, for good. The next thread may be held,
and whoever is waiting could still be woken as early as what they wait for is
promised. -/
def Sys.Reached (pr : Promises) (s : Sys V P) (R : Time) : Prop :=
  (∀ th ∈ s.threads, ∀ k, th.nextKey s.store = some k → R ≤ k.time) ∧
  ∀ th ∈ s.threads, ∀ a, th.WaitsAt a → ∀ p, pr a = some p → R ≤ p

/-- A session from `s₀`, as it goes: what is promised, the last step taken, how
far it has been run for good, the changes that have turned up, and how things
stand. -/
inductive Promised (s₀ : Sys V P) : Promises → Option Key → Time → Store V → Sys V P → Prop
  | start {pr : Promises} {R} : (∀ th ∈ s₀.threads, R ≤ th.time) → Promised s₀ pr none R [] s₀
  /-- The next thread takes a step, if it may. -/
  | step {pr c R E s th κ} : Promised s₀ pr c R E s → s.next = some (th, κ) → s.May pr th κ →
      Promised s₀ pr (some κ) R E (s.act th)
  /-- Changes turn up, at any moment, however far the scheduler has gone. Each is
  for an address its sender writes to, and not for before what it promised. -/
  | change {pr c R E s} {es : Store V} : Promised s₀ pr c R E s → (∀ e ∈ es, ∃ p, pr e.addr = some p ∧ p ≤ e.key.time) →
      Promised s₀ pr c R (E ++ es) { s with store := s.store ++ es }
  /-- A promise moves on. Someone can also begin to write at an address, for times
  after everything that has been run. -/
  | promise {pr c R E s} {pr' : Promises} : Promised s₀ pr c R E s →
      (∀ a p', pr' a = some p' → (∃ p, pr a = some p ∧ p ≤ p') ∨ (R ≤ p' ∧ ∀ cc, c = some cc → cc.time < p')) →
      Promised s₀ pr' c R E s
  /-- The scheduler notes how far it has got, or not as far as that. -/
  | reach {pr c R E s} {R' : Time} : Promised s₀ pr c R E s → s.Reached pr R' → Promised s₀ pr c (max R R') E s
  /-- Old values are dropped, at any moment, a window behind that. -/
  | trim {pr c R E s} {h : Time} : Promised s₀ pr c R E s → h + s.window ≤ R →
      Promised s₀ pr c R E { s with store := s.store.trim h }

namespace Promise

/-- The same, with nothing ever dropped. -/
inductive Full (s₀ : Sys V P) : Promises → Option Key → Store V → Sys V P → Prop
  | start {pr : Promises} : Full s₀ pr none [] s₀
  | step {pr c E s th κ} : Full s₀ pr c E s → s.next = some (th, κ) → s.May pr th κ → Full s₀ pr (some κ) E (s.act th)
  | change {pr c E s} {es : Store V} : Full s₀ pr c E s → (∀ e ∈ es, ∃ p, pr e.addr = some p ∧ p ≤ e.key.time) →
      Full s₀ pr c (E ++ es) { s with store := s.store ++ es }
  | promise {pr c E s} {pr' : Promises} : Full s₀ pr c E s →
      (∀ a p', pr' a = some p' → (∃ p, pr a = some p ∧ p ≤ p') ∨ ∀ cc, c = some cc → cc.time < p') → Full s₀ pr' c E s

/-! ## The store in another order -/

theorem act_perm {s r : Sys V P} (S : With [] s r) (hu : KeysUnique r.store) {th : Thread V P} {κ : Key}
    (hn : s.next = some (th, κ)) : r.next = some (th, κ) ∧ With [] (s.act th) (r.act th) := by
  have hp : r.store.Perm s.store := by simpa using S.store
  have hget : ∀ addrs k, get s.store addrs k = get r.store addrs k := fun _ _ => (get_perm hu hp).symm
  have hsync : ∀ addrs k, sync s.store addrs k = sync r.store addrs k := fun _ _ => (sync_perm hu hp).symm
  have hmissed : ∀ w hd k, missed s.store w hd k = missed r.store w hd k := fun _ _ _ => (missed_perm hu hp).symm
  have hc : r.cands = s.cands := by
    unfold Sys.cands
    rw [S.threads]
    congr 1; funext x; rw [nextKey_perm hu hp]
  have he : th.effect r.lang r.store r.window = th.effect s.lang s.store s.window := by
    rw [S.lang, S.window]; unfold Thread.effect Store.cueBy; simp only [hget, hsync, hmissed]
  refine ⟨by unfold Sys.next; rw [hc]; exact hn, ?_⟩
  obtain ⟨_, hk, _⟩ := Sys.next_spec hn
  obtain ⟨th', w, x, c, hw⟩ := Thread.effect_isSome (lang := s.lang) (W := s.window) hk
  rw [Sys.act_eq hw, Sys.act_eq (he.trans hw)]
  exact ⟨by simp only [S.threads], S.lang, S.window, by simp only [S.reads], by simpa using hp.append_right _⟩

theorem lastKey_append {c : Option Key} {ks : List Key} {κ : Key} : lastKey c (ks ++ [κ]) = some κ := by
  induction ks generalizing c with
  | nil => rfl
  | cons _ _ ih => exact ih

theorem Run.snoc {ks : List Key} {s s' : Sys V P} (h : Run s ks s') {th : Thread V P} {κ : Key} (hn : s'.next = some (th, κ)) :
    Run s (ks ++ [κ]) (s'.act th) := by
  induction h with
  | nil => exact .cons (.mk hn) .nil
  | cons ht _ ih => exact .cons ht (ih hn)

/-- What is true of a run also holds of the last step's key. -/
theorem kept_last {ks : List Key} {s s' : Sys V P} {c : Option Key} (K : Kept s c) (h : Run s ks s') : Kept s' (lastKey c ks) := by
  induction h generalizing c with
  | nil => exact K
  | cons ht _ ih => cases ht with | mk hn => exact ih (K.step hn)

theorem kept_perm {s r : Sys V P} {c : Option Key} (S : With [] s r) (K : Kept r c) : Kept s c := by
  have hp : r.store.Perm s.store := by simpa using S.store
  have ht := S.threads
  refine ⟨ht ▸ K.paths, keysUnique_perm K.keys hp, ?_, ht ▸ K.underT, ?_, ?_, S.reads ▸ K.dep, ?_, ht ▸ K.seen, ht ▸ K.placed⟩
  · intro e he th hth; exact K.fresh e (hp.mem_iff.mpr he) th (ht ▸ hth)
  · intro e he th hth; exact K.underS e (hp.mem_iff.mpr he) th (ht ▸ hth)
  · intro x hx
    have := K.reads x (S.reads ▸ hx)
    cases x with
    | get addrs k ans => exact (get_perm K.keys hp).symm.trans this
    | missed w hd k ans => exact (missed_perm K.keys hp).symm.trans this
    | sync addrs since ans => exact (sync_perm K.keys hp).symm.trans this
    | quiet addrs since k => intro a ha; exact this a ((sync_perm K.keys hp).trans ha)
  · intro th hth k hk; exact K.later th (ht ▸ hth) k (by rw [nextKey_perm K.keys hp]; exact hk)

/-- No thread ever writes with the key of something from outside. -/
theorem own_key {ks : List Key} {s s' : Sys V P} (h : Run s ks s') {c : Option Key} (K : Kept s c) {k : Key}
    (hn : ∀ th ∈ s.threads, k.step.thread = th.path → k.step.n < th.n)
    (hu : ∀ th ∈ s.threads, ∀ j rest, k.step.thread = th.path ++ j :: rest → j < th.kids) :
    ∀ x ∈ s'.store, x.key = k → x ∈ s.store := by
  induction h generalizing c with
  | nil => exact fun x hx _ => hx
  | cons ht hrest ih =>
    cases ht with
    | mk hnx =>
      rename_i s s₂ κ ks th
      obtain ⟨hth, hk, _⟩ := Sys.next_spec hnx
      obtain ⟨th', w, r, ch, he⟩ := Thread.effect_isSome (lang := s.lang) (W := s.window) hk
      have S := Thread.effect_spec hk he (K.placed th hth)
      have hact := Sys.act_eq he
      intro x hx hxk
      have hx' := ih (K.step hnx) ?_ ?_ x hx hxk
      · rw [hact] at hx'
        rcases List.mem_append.mp hx' with h | h
        · exact h
        · obtain ⟨_, hp, hm, _⟩ := S.write x (by simpa using h)
          have := hn th hth (by rw [← hxk]; exact hp)
          rw [← hxk, hm] at this
          exact absurd this (Nat.lt_irrefl _)
      · intro y hy hky
        rw [hact] at hy
        rcases Sys.mem_after y hy with rfl | ⟨hy, _⟩ | hy
        · exact Nat.lt_of_lt_of_le (hn th hth (by rw [hky, S.path])) S.n_le
        · exact hn y hy hky
        · exact absurd (hu th hth th.kids [] (by rw [hky, (S.child y hy).1])) (Nat.lt_irrefl _)
      · intro y hy j rest hky
        rw [hact] at hy
        rcases Sys.mem_after y hy with rfl | ⟨hy, _⟩ | hy
        · exact Nat.lt_of_lt_of_le (hu th hth j rest (by rw [hky, S.path])) S.kids_le
        · exact hu y hy j rest hky
        · rw [(S.child y hy).1, List.append_assoc, List.singleton_append] at hky
          exact absurd (hu th hth th.kids (j :: rest) hky) (Nat.lt_irrefl _)

/-- Whatever wakes a thread that is only now starting to wait, it wakes after this step. -/
theorem wakes_after {th : Thread V P} {since k : Key} {m : Nat} (ht : since.time = th.time) (hr : th.round ≤ since.round + 1)
    (h : since < k) (hm : th.n < m) : th.key < ⟨k.time, k.round + 1, ⟨th.prio, th.path, m⟩⟩ := by
  have h1 : th.time ≤ k.time := ht ▸ Key.time_le_of_lt h
  rcases Time.lt_or_eq_of_le h1 with h1 | h1
  · exact Key.lt_of_time_lt h1
  · have h2 := Key.round_le_of_lt h (ht.trans h1)
    rcases Nat.lt_or_eq_of_le (show th.round ≤ k.round + 1 by omega) with h3 | h3
    · exact Key.lt_of_round_lt h1 h3
    · exact Key.lt_of_n_lt h1 h3 rfl rfl hm

/-! ## What the rule keeps true -/

/-- Every read so far is of something promised past it, and anything that could
still turn up for someone waiting would wake them after the last step. -/
structure Sure (pr : Promises) (c : Option Key) (s : Sys V P) : Prop where
  reads : ∀ r ∈ s.reads, pr.Past r.dep.time r.At
  waits : ∀ th ∈ s.threads, ∀ addrs since,
    (th.status = .waiting addrs since ∨ ∃ till, th.status = .waitingTill addrs since till) →
    ∀ a, addrs.pat.At a → ∀ p, pr a = some p → ∀ k : Key, since < k → p ≤ k.time →
    ∀ cc, c = some cc → cc < ⟨k.time, k.round + 1, th.step⟩

theorem Sure.step {pr : Promises} {c : Option Key} {s : Sys V P} (K : Kept s c) (U : Sure pr c s) {th : Thread V P} {κ : Key}
    (hn : s.next = some (th, κ)) (hm : s.May pr th κ) : Sure pr (some κ) (s.act th) := by
  obtain ⟨hth, hk, _⟩ := Sys.next_spec hn
  have hpl := K.placed th hth
  have hon := hm.1 th hth
  have hsee := hm.2
  -- those who were waiting already
  have others : ∀ x ∈ s.threads, ∀ addrs since,
      (x.status = .waiting addrs since ∨ ∃ till, x.status = .waitingTill addrs since till) →
      ∀ a, addrs.pat.At a → ∀ p, pr a = some p → ∀ k : Key, since < k → p ≤ k.time → κ < ⟨k.time, k.round + 1, x.step⟩ := by
    intro x hx addrs since hst a ha p hp k _ hle
    refine Key.lt_of_time_lt (Time.lt_of_lt_of_le (hm.1 x hx a ?_ p hp) hle)
    unfold Thread.WaitsAt
    rcases hst with hst | ⟨till, hst⟩ <;> simp only [hst] <;> exact ha
  obtain ⟨th', w, r, ch, he⟩ := Thread.effect_isSome (lang := s.lang) (W := s.window) hk
  -- the read it makes, and what it waits for now
  have new : (∀ x, r = some x → pr.Past x.dep.time x.At) ∧
      (∀ addrs since, (th'.status = .waiting addrs since ∨ ∃ till, th'.status = .waitingTill addrs since till) →
        ∀ k : Key, since < k → κ < ⟨k.time, k.round + 1, th'.step⟩) ∧
      ∀ x, ch = some x → x.status = .running := by
    unfold Thread.nextKey at hk
    unfold Thread.effect at he
    unfold Thread.WaitsAt at hon
    unfold Thread.looksAt at hsee
    split at hk
    · rename_i hst
      cases hk
      simp only [hst] at he hsee
      split at he
      · cases he; exact ⟨by simp, by simp, by simp⟩
      · rename_i addrs back hl
        simp only [hl] at hsee
        split at he
        · rename_i hb
          cases he
          rw [ite_eq_left hb] at hsee
          exact ⟨fun x hx => by cases hx; exact hsee, by simp, by simp⟩
        · cases he; exact ⟨by simp, by simp, by simp⟩
      · rename_i as hl
        simp only [hl] at hsee
        split at he
        · cases he; exact ⟨fun x hx => by cases hx; exact hsee, by simp [hst], by simp⟩
        · cases he
          refine ⟨fun x hx => by cases hx; exact hsee, ?_, by simp⟩
          intro addrs since h k hk
          simp only [Status.waiting.injEq, reduceCtorEq, exists_false, or_false] at h
          obtain ⟨_, rfl⟩ := h
          exact wakes_after rfl (Nat.le_succ _) hk (Nat.lt_succ_self _)
      · split at he
        · cases he; exact ⟨by simp, by simp, by simp⟩
        · cases he
          refine ⟨by simp, ?_, by simp⟩
          intro addrs since h k hk
          simp only [Status.waitingTill.injEq, reduceCtorEq, false_or] at h
          obtain ⟨_, _, rfl, _⟩ := h
          exact wakes_after hpl.syncFrom.1 hpl.syncFrom.2 hk (Nat.lt_succ_self _)
      · cases he; exact ⟨by simp, by simp, by simp⟩
      · cases he; exact ⟨by simp, by simp, fun x hx => by cases hx; rfl⟩
      · cases he; exact ⟨by simp, by simp, by simp⟩
    · rename_i addrs since hst
      simp only [hst] at he hon
      obtain ⟨a, ha, rfl⟩ := Option.map_eq_some_iff.mp hk
      rw [ha] at he; cases he
      exact ⟨fun x hx => by cases hx; exact hon, by simp, by simp⟩
    · rename_i addrs since till hst
      simp only [hst] at he hon
      cases hc : s.store.cueBy addrs since till with
      | some a =>
        rw [hc] at he hk; cases he; cases hk
        exact ⟨fun x hx => by cases hx; exact hon, by simp, by simp⟩
      | none =>
        rw [hc] at he hk; cases he; cases hk
        exact ⟨fun x hx => by cases hx; exact hon, by simp, by simp⟩
    · cases hk
  obtain ⟨n1, n2, n3⟩ := new
  rw [Sys.act_eq he]
  constructor
  · intro x hx
    rcases List.mem_append.mp hx with hx | hx
    · exact U.reads x hx
    · exact n1 x (by simpa using hx)
  · intro x hx addrs since hst a ha p hp k hk hle cc hcc
    cases hcc
    rcases Sys.mem_after x hx with rfl | ⟨hx, _⟩ | hx
    · exact n2 addrs since hst k hk
    · exact others x hx addrs since hst a ha p hp k hk hle
    · have := n3 x hx
      rcases hst with h | ⟨_, h⟩ <;> rw [this] at h <;> cases h

theorem Sure.promise {pr pr' : Promises} {c : Option Key} {s : Sys V P} (K : Kept s c) (U : Sure pr c s)
    (h : ∀ a p', pr' a = some p' → (∃ p, pr a = some p ∧ p ≤ p') ∨ ∀ cc, c = some cc → cc.time < p') : Sure pr' c s := by
  constructor
  · intro r hr a ha p' hp'
    rcases h a p' hp' with ⟨p, hp, hle⟩ | hc
    · exact Time.lt_of_lt_of_le (U.reads r hr a ha p hp) hle
    · obtain ⟨cc, hcc, hd⟩ := K.dep r hr
      exact Time.lt_of_le_of_lt (Key.time_le_of_le hd) (hc cc hcc)
  · intro th hth addrs since hst a ha p' hp' k hk hle cc hcc
    rcases h a p' hp' with ⟨p, hp, hpp⟩ | hc
    · exact U.waits th hth addrs since hst a ha p hp k hk (Time.le_trans hpp hle) cc hcc
    · exact Key.lt_of_time_lt (Time.lt_of_lt_of_le (hc cc hcc) hle)

/-- So whatever turns up, as promised, alters nothing that has been done. -/
theorem Sure.change {pr : Promises} {c : Option Key} {s : Sys V P} (K : Kept s c) (U : Sure pr c s) {es : Store V}
    (hu : KeysUnique (s.store ++ es)) (h : ∀ e ∈ es, ∃ p, pr e.addr = some p ∧ p ≤ e.key.time) : Alters0 c es s := by
  have hsub : ∀ e ∈ s.store, e ∈ s.store ++ es := fun e he => List.mem_append_left _ he
  have found : ∀ {addrs since y}, sync (s.store ++ es) addrs since = some y →
      (y ∈ es ∧ addrs.pat.At y.addr ∧ since < y.key) ∨ ∃ b, sync s.store addrs since = some b ∧ b.key ≤ y.key := by
    intro addrs since y hy
    obtain ⟨hmem, ha, hlt, _⟩ := sync_some_mem hy
    rcases List.mem_append.mp hmem with hm | hm
    · right
      cases hb : sync s.store addrs since with
      | none => exact absurd hlt (sync_eq_none_iff.mp hb y hm ha)
      | some b => exact ⟨b, rfl, (sync_some_mem hb).2.2.2 y hm ha hlt⟩
    · exact .inl ⟨hm, ha.1.1, hlt⟩
  refine ⟨hu, ?_, ?_⟩
  · intro r hr
    have hold := K.reads r hr
    have hp := U.reads r hr
    have late : ∀ e ∈ es, r.At e.addr → r.dep.time < e.key.time := by
      intro e he ha
      obtain ⟨p, hpr, hle⟩ := h e he
      exact Time.lt_of_lt_of_le (hp _ ha p hpr) hle
    cases r with
    | get addrs k ans =>
      exact (get_unmoved hu fun e he ha => Key.le_of_lt (Key.lt_of_time_lt (late e he ha))).trans hold
    | missed w hd k ans =>
      exact (missed_unmoved hu fun e he ha => Key.le_of_lt (Key.lt_of_time_lt (late e he ha))).trans hold
    | sync addrs since ans =>
      obtain ⟨hm, ha, hlt, hmin⟩ := sync_some_mem hold
      refine (sync_eq_some_iff hu).mpr ⟨hsub _ hm, ha, hlt, fun e he ha' hlt' => ?_⟩
      rcases List.mem_append.mp he with he | he
      · exact hmin e he ha' hlt'
      · exact Key.le_of_lt (Key.lt_of_time_lt (late e he ha'.1.1))
    | quiet addrs since k =>
      intro y hy
      rcases found hy with ⟨hm, ha, _⟩ | ⟨b, hb, hle⟩
      · exact Time.le_of_lt (late y hm ha)
      · exact Time.le_trans (hold b hb) (Key.time_le_of_le hle)
  · intro th hth k hk cc hcc
    have hlater := fun k hk => K.later th hth k hk cc hcc
    have woken : ∀ {addrs since y}, (th.status = .waiting addrs since ∨ ∃ till, th.status = .waitingTill addrs since till) →
        y ∈ es → addrs.pat.At y.addr → since < y.key → cc < ⟨y.key.time, y.key.round + 1, th.step⟩ := by
      intro addrs since y hst hy ha hlt
      obtain ⟨p, hpr, hle⟩ := h y hy
      exact U.waits th hth addrs since hst _ ha p hpr y.key hlt hle cc hcc
    unfold Thread.nextKey at hk hlater
    split at hk
    · rename_i hst; simp only [hst] at hlater; exact hlater k hk
    · rename_i addrs since hst
      simp only [hst] at hlater
      obtain ⟨y, hy, rfl⟩ := Option.map_eq_some_iff.mp hk
      rcases found hy with ⟨hm, ha, hlt⟩ | ⟨b, hb, hle⟩
      · exact woken (.inl hst) hm ha hlt
      · exact Key.lt_of_lt_of_le (hlater ⟨b.key.time, b.key.round + 1, th.step⟩ (by rw [hb]; rfl)) (wake_mono hle)
    · rename_i addrs since till hst
      simp only [hst] at hlater
      cases hc : (s.store ++ es).cueBy addrs since till with
      | some y =>
        rw [hc] at hk; cases hk
        obtain ⟨hy, ht⟩ := cueBy_some hc
        rcases found hy with ⟨hm, ha, hlt⟩ | ⟨b, hb, hle⟩
        · exact woken (.inr ⟨till, hst⟩) hm ha hlt
        · rw [cueBy_eq_some hb (Time.lt_of_le_of_lt (Key.time_le_of_le hle) ht)] at hlater
          exact Key.lt_of_lt_of_le (hlater _ rfl) (wake_mono hle)
      | none =>
        rw [hc] at hk; cases hk
        cases hb : s.store.cueBy addrs since till with
        | none => rw [hb] at hlater; exact hlater _ rfl
        | some b =>
          obtain ⟨hs, ht⟩ := cueBy_some hb
          obtain ⟨y, hy, hle⟩ := sync_more hsub hs
          rw [cueBy_eq_some hy (Time.lt_of_le_of_lt (Key.time_le_of_le hle) ht)] at hc
          cases hc
    · cases hk

end Promise

open Promise

/-! ## The theorem -/

/-- `s₀` with these changes there from the start. -/
def Sys.having (s₀ : Sys V P) (E : Store V) : Sys V P := { s₀ with store := s₀.store ++ E }

theorem Sys.having_wellFormed {s₀ : Sys V P} {E es : Store V} (h : (s₀.having (E ++ es)).WellFormed) : (s₀.having E).WellFormed where
  paths := h.paths
  keys := by have := h.keys; unfold Sys.having at this; simp only [← List.append_assoc] at this; exact keysUnique_of_append this
  fresh := fun e he => h.fresh e (by unfold Sys.having at *; simp only [List.mem_append] at he ⊢; rcases he with h | h <;> simp [h])
  underT := h.underT
  underS := fun e he => h.underS e (by unfold Sys.having at *; simp only [List.mem_append] at he ⊢; rcases he with h | h <;> simp [h])
  noReads := h.noReads
  seen := h.seen
  placed := h.placed
  window := h.window

/-- With nothing dropped. -/
theorem Promise.full {s₀ s : Sys V P} {pr : Promises} {c : Option Key} {E : Store V} (hw : (s₀.having E).WellFormed)
    (h : Full s₀ pr c E s) :
    ∃ ks r, Run (s₀.having E) ks r ∧ lastKey none ks = c ∧ With [] s r ∧ Sure pr c r := by
  induction h with
  | start =>
    refine ⟨[], _, .nil, rfl, ⟨rfl, rfl, rfl, rfl, by simp [Sys.having]⟩, ⟨?_, by simp⟩⟩
    intro r hr; rw [hw.noReads] at hr; cases hr
  | step _ hn hm ih =>
    obtain ⟨ks, r, hr, hc, S, U⟩ := ih hw
    have K := kept_last hw.inv hr
    rw [hc] at K
    obtain ⟨hn', S'⟩ := act_perm S K.keys hn
    refine ⟨ks ++ [_], _, Run.snoc hr hn', lastKey_append, S', U.step K hn' ?_⟩
    unfold Sys.May at hm ⊢
    rw [S.threads, S.lang, S.window]; exact hm
  | change _ hes ih =>
    rename_i pr c E s es _
    obtain ⟨ks, r, hr, hc, S, U⟩ := ih (Sys.having_wellFormed hw)
    have K := kept_last (Sys.having_wellFormed hw).inv hr
    rw [hc] at K
    -- a thread never writes with the key of something from outside
    have hu : KeysUnique (r.store ++ es) := by
      have hall := hw.keys
      unfold Sys.having KeysUnique at hall
      simp only [← List.append_assoc] at hall
      rw [List.map_append, List.nodup_append] at hall
      unfold KeysUnique
      rw [List.map_append, List.nodup_append]
      refine ⟨K.keys, hall.2.1, ?_⟩
      rintro _ hx _ he heq
      obtain ⟨x, hxr, rfl⟩ := List.mem_map.mp hx
      obtain ⟨e, he', rfl⟩ := List.mem_map.mp he
      have hmem : e ∈ (s₀.having (E ++ es)).store := by simp [Sys.having, he']
      have := own_key hr (Sys.having_wellFormed hw).inv (k := e.key) (hw.fresh e hmem) (hw.underS e hmem) x hxr heq
      exact hall.2.2 _ (List.mem_map_of_mem this) _ he heq
    obtain ⟨r', hr', S'⟩ := run_with hr (by rw [hc]; exact U.change K hu hes) (Sys.having_wellFormed hw).inv
      (R := s₀.having (E ++ es)) ⟨rfl, rfl, rfl, rfl, by simp [Sys.having]⟩
    refine ⟨ks, r', hr', hc, ⟨S'.threads.trans S.threads, S'.lang.trans S.lang, S'.window.trans S.window, S'.reads.trans S.reads, ?_⟩, ?_⟩
    · have : r.store.Perm s.store := by simpa using S.store
      simpa using S'.store.trans (this.append_right es)
    · exact ⟨by rw [S'.reads]; exact U.reads, by rw [S'.threads]; exact U.waits⟩
  | promise _ hp ih =>
    obtain ⟨ks, r, hr, hc, S, U⟩ := ih hw
    have K := kept_last hw.inv hr
    rw [hc] at K
    exact ⟨ks, r, hr, hc, S, U.promise K hp⟩

theorem Promise.le_last : ∀ {ks : List Key} {c : Option Key}, ks.Pairwise (· < ·) → ∀ κ ∈ ks, ∀ cc, lastKey c ks = some cc → κ ≤ cc
  | [], _, _, κ, h, _, _ => by cases h
  | κ₀ :: ks, c, hp, κ, h, cc, hl => by
    rw [List.pairwise_cons] at hp
    rcases List.mem_cons.mp h with rfl | h
    · cases ks with
      | nil => cases hl; exact Key.le_refl _
      | cons κ₁ ks =>
        exact Key.le_trans (Key.le_of_lt (hp.1 κ₁ (List.mem_cons_self ..)))
          (le_last (c := some κ) hp.2 κ₁ (List.mem_cons_self ..) cc hl)
    · exact le_last (c := some κ₀) hp.2 κ h cc hl

/-- With nothing dropped. -/
theorem Promise.full_same {s₀ s s' : Sys V P} {pr pr' : Promises} {c c' : Option Key} {E E' : Store V} {u : Time}
    (hw : (s₀.having E).WellFormed) (hw' : (s₀.having E').WellFormed) (same : E.Perm E')
    (h : Full s₀ pr c E s) (h' : Full s₀ pr' c' E' s')
    (far : (∀ cc, c = some cc → cc.time < u) ∧ s.step? u = none) (far' : (∀ cc, c' = some cc → cc.time < u) ∧ s'.step? u = none) :
    s'.threads = s.threads ∧ s'.reads = s.reads ∧ s'.store.Perm s.store := by
  -- each is the one run to `u`, with every change there from the start
  have toU : ∀ {E : Store V} {s : Sys V P} {pr c}, (s₀.having E).WellFormed → Full s₀ pr c E s →
      (∀ cc, c = some cc → cc.time < u) → s.step? u = none → ∃ r, RunsTo u (s₀.having E) r ∧ With [] s r := by
    intro E s pr c hw h hc he
    obtain ⟨ks, r, hr, hl, S, _⟩ := Promise.full hw h
    refine ⟨r, runsTo_iff.mpr ⟨⟨ks, hr, fun κ hκ => ?_⟩, ?_⟩, S⟩
    · cases hlk : lastKey none ks with
      | none =>
        cases ks with
        | nil => cases hκ
        | cons κ₀ ks =>
          have : ∀ (ks : List Key) (κ : Key), lastKey (some κ) ks ≠ none := by
            intro ks; induction ks with
            | nil => intro κ h; cases h
            | cons _ _ ih => intro κ; exact ih _
          exact absurd hlk (this ks κ₀)
      | some cc =>
        exact Time.lt_of_le_of_lt (Key.time_le_of_le (Promise.le_last (run_keys_increase hw hr) κ hκ cc hlk)) (hc cc (hl ▸ hlk))
    · have K := kept_last hw.inv hr
      rw [Sys.step?_eq_none] at he ⊢
      intro th hth k hk
      exact he th (S.threads ▸ hth) k (by rw [← hk]; exact (nextKey_perm K.keys (by simpa using S.store) th).symm)
  obtain ⟨r, hr, S⟩ := toU hw h far.1 far.2
  obtain ⟨r', hr', S'⟩ := toU hw' h' far'.1 far'.2
  -- the changes in another order
  obtain ⟨ks, hk⟩ := hr.run
  have hu := keys_unique hw hk
  obtain ⟨r₂, hr₂, S₂⟩ := runs_with hr (E := []) (R := s₀.having E')
    ⟨by simpa using hu, by simpa using reads_final hw hk, by simpa using Sys.step?_eq_none.mp hr.ends⟩ hw.inv
    ⟨rfl, rfl, rfl, rfl, by simpa [Sys.having] using same.symm.append_left s₀.store⟩
  have : r₂ = r' := runsTo_unique hr₂ hr'
  subst this
  refine ⟨(S'.threads.symm.trans S₂.threads).trans S.threads, (S'.reads.symm.trans S₂.reads).trans S.reads, ?_⟩
  have h1 : r₂.store.Perm s'.store := by simpa using S'.store
  have h2 : r₂.store.Perm r.store := by simpa using S₂.store
  have h3 : r.store.Perm s.store := by simpa using S.store
  exact h1.symm.trans (h2.trans h3)

/-! ## Dropping old values -/

namespace Promise

/-- A thread that acts at `κ` is never before `κ` afterwards. -/
theorem effect_time {lang : List Nat → P → Seen V → Act V P} {th : Thread V P} {s : Store V} {W : Rat} {κ : Key} {th' w r c}
    (hk : th.nextKey s = some κ) (he : th.effect lang s W = some (th', w, r, c)) : κ.time ≤ th'.time := by
  unfold Thread.nextKey at hk
  unfold Thread.effect at he
  split at hk
  · rename_i hst
    simp only [hst] at he
    cases hk
    have h0 : th.key.time = th.time := rfl
    split at he
    case h_5 d _ => cases he; show th.time ≤ if d ≤ 0 then th.time else th.time + d; split <;> time_arith
    all_goals first
      | (cases he; exact Time.le_refl _)
      | (split at he <;> cases he <;> exact Time.le_refl _)
  · rename_i addrs since hst
    simp only [hst] at he
    obtain ⟨a, ha, rfl⟩ := Option.map_eq_some_iff.mp hk
    rw [ha] at he; cases he; exact Time.le_refl _
  · rename_i addrs since till hst
    simp only [hst] at he
    cases hc : s.cueBy addrs since till <;> rw [hc] at he hk <;> cases he <;> cases hk <;> exact Time.le_refl _
  · cases hk

/-- What a thread in a `sync` waits for, and since when. -/
def For (th : Thread V P) (addrs : Want V) (since : Key) : Prop :=
  th.status = .waiting addrs since ∨ ∃ till, th.status = .waitingTill addrs since till

/-- `s` is `r` with old values dropped. `R` is how far it has been run for good:
nobody acts before it, and nothing that could wake anyone before it can still
turn up. What `s` lacks is behind something newer that is a window before `R`. -/
structure Dropped (pr : Promises) (R : Time) (s r : Sys V P) : Prop where
  threads : r.threads = s.threads
  lang    : r.lang = s.lang
  window  : r.window = s.window
  reads   : r.reads = s.reads
  sub     : s.store.Sublist r.store
  hidden  : ∀ e ∈ r.store, e ∉ s.store → ∃ e' ∈ s.store, e'.addr = e.addr ∧ e.key < e'.key ∧ e'.key.time + s.window < R
  due     : ∀ th ∈ r.threads, ∀ k, th.nextKey r.store = some k → R ≤ k.time
  still   : ∀ th ∈ r.threads, ∀ addrs since, For th addrs since → ∀ a, addrs.pat.At a → ∀ p, pr a = some p → R ≤ since.time ∨ R ≤ p

namespace Dropped
variable {pr : Promises} {R : Time} {s r : Sys V P} {c : Option Key}

/-- Nothing that was dropped could have woken anyone: it would have done already. -/
theorem same_sync (D : Dropped pr R s r) (hu : KeysUnique r.store) (hW : 0 ≤ s.window) {th : Thread V P} (hth : th ∈ r.threads)
    {addrs : Want V} {since : Key} (hst : For th addrs since) : sync s.store addrs since = sync r.store addrs since := by
  refine sync_congr ((D.sub.map _).nodup hu) hu fun e hea hlt => ⟨fun h => D.sub.subset h, fun he => ?_⟩
  refine Classical.byContradiction fun hn => ?_
  obtain ⟨e', _, _, hle, ht⟩ := D.hidden e he hn
  have h3 := Key.time_le_of_lt hle
  cases hs : sync r.store addrs since with
  | none => exact absurd hlt (sync_eq_none_iff.mp hs e he hea)
  | some a =>
    have h2 := Key.time_le_of_le ((sync_some_mem hs).2.2.2 e he hea hlt)
    rcases hst with hst | ⟨till, hst⟩
    · have := D.due th hth ⟨a.key.time, a.key.round + 1, th.step⟩ (by simp [Thread.nextKey, hst, hs])
      simp only at this; time_arith
    · by_cases ht' : a.key.time < till
      · have := D.due th hth ⟨a.key.time, a.key.round + 1, th.step⟩ (by simp [Thread.nextKey, hst, cueBy_eq_some hs ht'])
        simp only at this; time_arith
      · have := D.due th hth ⟨till, 0, th.step⟩ (by
          simp [Thread.nextKey, hst, cueBy_eq_none (s := r.store) (addrs := addrs) (since := since) (till := till) fun x hx => by
            rw [hs] at hx; cases hx; exact Time.not_lt.mp ht'])
        simp only at this; time_arith

theorem same_cueBy (D : Dropped pr R s r) (hu : KeysUnique r.store) (hW : 0 ≤ s.window) {th : Thread V P} (hth : th ∈ r.threads)
    {addrs : Want V} {since : Key} {till : Time} (hst : th.status = .waitingTill addrs since till) :
    s.store.cueBy addrs since till = r.store.cueBy addrs since till := by
  unfold Store.cueBy; rw [D.same_sync hu hW hth (.inr ⟨till, hst⟩)]

theorem same_nextKey (D : Dropped pr R s r) (hu : KeysUnique r.store) (hW : 0 ≤ s.window) {th : Thread V P} (hth : th ∈ r.threads) :
    th.nextKey s.store = th.nextKey r.store := by
  cases hst : th.status with
  | waiting addrs since => simp only [Thread.nextKey, hst, D.same_sync hu hW hth (.inl hst)]
  | waitingTill addrs since till => simp only [Thread.nextKey, hst, D.same_cueBy hu hW hth hst]
  | _ => simp only [Thread.nextKey, hst]

theorem same_next (D : Dropped pr R s r) (hu : KeysUnique r.store) (hW : 0 ≤ s.window) : r.next = s.next := by
  have : r.cands = s.cands := by
    unfold Sys.cands
    rw [← D.threads]
    have : ∀ l : List (Thread V P), (∀ th ∈ l, th ∈ r.threads) →
        (l.filterMap fun th => (th.nextKey r.store).map (th, ·)) = l.filterMap fun th => (th.nextKey s.store).map (th, ·) := by
      intro l; induction l with
      | nil => intro _; rfl
      | cons th l ih =>
        intro h
        rw [List.filterMap_cons, List.filterMap_cons, D.same_nextKey hu hW (h th (List.mem_cons_self ..)),
          ih fun x hx => h x (List.mem_cons_of_mem _ hx)]
    exact this _ fun _ h => h
  unfold Sys.next; rw [this]

theorem step (D : Dropped pr R s r) (K : Kept r c) (hW : 0 ≤ s.window) {th : Thread V P} {κ : Key} (hn : r.next = some (th, κ)) :
    Dropped pr R (s.act th) (r.act th) := by
  obtain ⟨hth, hk, _⟩ := Sys.next_spec hn
  have hRκ := D.due th hth κ hk
  have heff : th.effect s.lang s.store s.window = th.effect r.lang r.store r.window := by
    rw [D.lang, D.window]
    refine Thread.effect_congr ?_ ?_ (fun addrs since h => D.same_sync K.keys hW hth (.inl h))
      (fun addrs since till h => D.same_cueBy K.keys hW hth h)
    · intro hst addrs back hb
      refine (Store.get_sub_hidden ((D.sub.map _).nodup K.keys) (fun e he => D.sub.subset he) fun e he hne hea hlt => ?_).symm
      obtain ⟨e', he', ha', hlt', ht⟩ := D.hidden e he hne
      have hκ : th.key = κ := by simpa [Thread.nextKey, hst] using hk
      have h1 : κ.time = th.time := by rw [← hκ]; rfl
      have hlt : e'.key.time < (th.getKey back).time := by
        show e'.key.time < th.time - back
        have := hb.2
        time_arith
      exact ⟨e', he', ha', hlt, hlt', fun g hg => by rw [Thread.look_floor hg]; time_arith⟩
    · intro hst want heard
      have hκ : th.key = κ := by simpa [Thread.nextKey, hst] using hk
      have h1 : κ.time = th.time := by rw [← hκ]; rfl
      refine best_congr (earlierBy_beats _) ((D.sub.map _).nodup K.keys) K.keys fun e ⟨⟨_, het, _⟩, _⟩ =>
        ⟨fun he => D.sub.subset he, fun he => Classical.byContradiction fun hne => ?_⟩
      have het : e.key.time = th.time := het
      obtain ⟨e', _, _, hlt', ht⟩ := D.hidden e he hne
      have h2 := Key.time_le_of_lt hlt'
      time_arith
  obtain ⟨th', w, x, ch, he⟩ := Thread.effect_isSome (lang := r.lang) (W := r.window) hk
  have P := (K.step hn).placed
  have L := (K.step hn).later
  have hS := Thread.effect_spec hk he (K.placed th hth)
  rw [Sys.act_eq he] at P L ⊢
  rw [Sys.act_eq (heff.trans he)]
  refine ⟨by simp only [D.threads], D.lang, D.window, by simp only [D.reads], D.sub.append (List.Sublist.refl _), ?_, ?_, ?_⟩
  · intro e he hne
    simp only [List.mem_append, not_or] at he hne
    rcases he with he | he
    · obtain ⟨e', he', h⟩ := D.hidden e he hne.1
      exact ⟨e', List.mem_append_left _ he', h⟩
    · exact absurd he hne.2
  · intro y hy k hk'
    exact Time.le_trans hRκ (Key.time_le_of_lt (L y hy k hk' κ rfl))
  · intro y hy addrs since hst a ha p hp
    rcases Sys.mem_after y hy with rfl | ⟨hy', _⟩ | hc
    · left
      have hs : since.time = y.time := by
        rcases hst with h | ⟨till, h⟩
        · exact ((P y hy).wait addrs since h).1
        · exact ((P y hy).waitTill addrs since till h).1
      rw [hs]; exact Time.le_trans hRκ (effect_time hk he)
    · exact D.still y hy' addrs since hst a ha p hp
    · have := (hS.child y hc).2.2.2.1
      rcases hst with h | ⟨_, h⟩ <;> rw [this] at h <;> cases h

theorem change (D : Dropped pr R s r) {es : Store V} (h : ∀ e ∈ es, ∃ p, pr e.addr = some p ∧ p ≤ e.key.time) :
    Dropped pr R { s with store := s.store ++ es } { r with store := r.store ++ es } := by
  refine ⟨D.threads, D.lang, D.window, D.reads, D.sub.append (List.Sublist.refl _), ?_, ?_, D.still⟩
  · intro e he hne
    simp only [List.mem_append, not_or] at he hne
    rcases he with he | he
    · obtain ⟨e', he', h⟩ := D.hidden e he hne.1
      exact ⟨e', List.mem_append_left _ he', h⟩
    · exact absurd he hne.2
  · intro th hth k hk
    have hdue := D.due th hth
    -- it is woken by something that was there, or by what turned up, which can't be for before `R`
    have found : ∀ {addrs since y}, For th addrs since → sync (r.store ++ es) addrs since = some y →
        R ≤ y.key.time ∨ ∃ b, sync r.store addrs since = some b ∧ b.key ≤ y.key := by
      intro addrs since y hst hy
      obtain ⟨hmem, ha, hlt, _⟩ := sync_some_mem hy
      rcases List.mem_append.mp hmem with hm | hm
      · right
        cases hb : sync r.store addrs since with
        | none => exact absurd hlt (sync_eq_none_iff.mp hb y hm ha)
        | some b => exact ⟨b, rfl, (sync_some_mem hb).2.2.2 y hm ha hlt⟩
      · left
        obtain ⟨p, hp, hle⟩ := h y hm
        rcases D.still th hth addrs since hst _ ha.1.1 p hp with h1 | h1
        · exact Time.le_trans h1 (Key.time_le_of_lt hlt)
        · exact Time.le_trans h1 hle
    unfold Thread.nextKey at hk hdue
    split at hk
    · rename_i hst; simp only [hst] at hdue; exact hdue k hk
    · rename_i addrs since hst
      simp only [hst] at hdue
      obtain ⟨y, hy, rfl⟩ := Option.map_eq_some_iff.mp hk
      rcases found (.inl hst) hy with h1 | ⟨b, hb, hle⟩
      · exact h1
      · have h1 : R ≤ b.key.time := hdue ⟨b.key.time, b.key.round + 1, th.step⟩ (by rw [hb]; rfl)
        exact Time.le_trans h1 (show b.key.time ≤ y.key.time from Key.time_le_of_le hle)
    · rename_i addrs since till hst
      simp only [hst] at hdue
      cases hc : (r.store ++ es).cueBy addrs since till with
      | some y =>
        rw [hc] at hk; cases hk
        obtain ⟨hy, ht⟩ := cueBy_some hc
        rcases found (.inr ⟨till, hst⟩) hy with h1 | ⟨b, hb, hle⟩
        · exact h1
        · rw [cueBy_eq_some hb (Time.lt_of_le_of_lt (Key.time_le_of_le hle) ht)] at hdue
          have h1 : R ≤ b.key.time := hdue ⟨b.key.time, b.key.round + 1, th.step⟩ rfl
          exact Time.le_trans h1 (show b.key.time ≤ y.key.time from Key.time_le_of_le hle)
      | none =>
        rw [hc] at hk; cases hk
        cases hb : r.store.cueBy addrs since till with
        | none => rw [hb] at hdue; exact hdue _ rfl
        | some b =>
          rw [hb] at hdue
          exact Time.le_trans (hdue _ rfl) (Time.le_of_lt (cueBy_some hb).2)
    · cases hk

theorem trim (D : Dropped pr R s r) {h : Time} (hh : h + s.window ≤ R) :
    Dropped pr R { s with store := s.store.trim h } r := by
  refine ⟨D.threads, D.lang, D.window, D.reads, trim_sub.trans D.sub, ?_, D.due, D.still⟩
  intro e he hne
  by_cases hs : e ∈ s.store
  · obtain ⟨e', he', a, b, ht⟩ := trim_hider hs hne
    exact ⟨e', he', a, b, by show e'.key.time + s.window < R; time_arith⟩
  · obtain ⟨e₁, he₁, a₁, b₁, t₁⟩ := D.hidden e he hs
    by_cases hk₁ : e₁ ∈ s.store.trim h
    · exact ⟨e₁, hk₁, a₁, b₁, t₁⟩
    · obtain ⟨e₂, he₂, a₂, b₂, t₂⟩ := trim_hider he₁ hk₁
      exact ⟨e₂, he₂, a₂.trans a₁, Key.lt_trans b₁ b₂, by show e₂.key.time + s.window < R; time_arith⟩

end Dropped

/-- Dropping old values can't be seen: there is a session with nothing dropped
that has done the same. -/
theorem undropped {s₀ s : Sys V P} {pr : Promises} {c : Option Key} {R : Time} {E : Store V} (hw : (s₀.having E).WellFormed)
    (h : Promised s₀ pr c R E s) : ∃ r, Full s₀ pr c E r ∧ Dropped pr R s r ∧ Kept r c ∧ 0 ≤ s.window := by
  have kept : ∀ {E r pr c}, (s₀.having E).WellFormed → Full s₀ pr c E r → Kept r c := by
    intro E r pr c hw h
    obtain ⟨ks, r', hr, hc, S, _⟩ := Promise.full hw h
    have K := kept_last hw.inv hr
    rw [hc] at K
    exact kept_perm S K
  induction h with
  | start hR =>
    have K := kept hw (Full.start (pr := fun _ => none))
    refine ⟨s₀, .start, ⟨rfl, rfl, rfl, rfl, List.Sublist.refl _, fun e he hne => absurd he hne, ?_, ?_⟩, K, hw.window⟩
    · intro th hth k hk
      have hT := hR th hth
      have hp := K.placed th hth
      unfold Thread.nextKey at hk
      split at hk
      · cases hk; exact hT
      · rename_i addrs since hst
        obtain ⟨a, ha, rfl⟩ := Option.map_eq_some_iff.mp hk
        have := (hp.wait addrs since hst).1 ▸ Key.time_le_of_lt (sync_some_mem ha).2.2.1
        exact Time.le_trans hT this
      · rename_i addrs since till hst
        obtain ⟨h1, _, h2⟩ := hp.waitTill addrs since till hst
        split at hk
        · rename_i a ha
          cases hk
          have := h1 ▸ Key.time_le_of_lt (sync_some_mem (cueBy_some ha).1).2.2.1
          exact Time.le_trans hT this
        · cases hk; exact Time.le_trans hT (Time.le_of_lt h2)
      · cases hk
    · intro th hth addrs since hst a ha p hp
      left
      have hT := hR th hth
      have hpl := K.placed th hth
      rcases hst with h | ⟨till, h⟩
      · rw [(hpl.wait addrs since h).1]; exact hT
      · rw [(hpl.waitTill addrs since till h).1]; exact hT
  | step _ hn hm ih =>
    obtain ⟨r, F, D, K, hW⟩ := ih hw
    have hn' := (D.same_next K.keys hW).trans hn
    have F' := F.step hn' (by unfold Sys.May at hm ⊢; rw [D.threads, D.lang, D.window]; exact hm)
    exact ⟨_, F', D.step K hW hn', kept hw F', by rw [Sys.act_window]; exact hW⟩
  | change _ hes ih =>
    obtain ⟨r, F, D, _, hW⟩ := ih (Sys.having_wellFormed hw)
    exact ⟨_, F.change hes, D.change hes, kept hw (F.change hes), hW⟩
  | promise _ hp ih =>
    obtain ⟨r, F, D, K, hW⟩ := ih hw
    refine ⟨r, F.promise fun a p' h => (hp a p' h).imp_right (·.2), { D with still := ?_ }, K, hW⟩
    intro th hth addrs since hst a ha p' hp'
    rcases hp a p' hp' with ⟨p, h1, h2⟩ | ⟨h1, _⟩
    · exact (D.still th hth addrs since hst a ha p h1).imp_right (Time.le_trans · h2)
    · exact .inr h1
  | reach _ hr ih =>
    rename_i pr c R E s R' _
    obtain ⟨r, F, D, K, hW⟩ := ih hw
    obtain ⟨h1, h2⟩ := hr
    rcases Time.lt_or_le R' R with hl | hl
    · rw [Time.max_eq_left (Time.le_of_lt hl)]; exact ⟨r, F, D, K, hW⟩
    · rw [Time.max_eq_right hl]
      refine ⟨r, F, { D with hidden := ?_, due := ?_, still := ?_ }, K, hW⟩
      · intro e he hne
        obtain ⟨e', he', a, b, ht⟩ := D.hidden e he hne
        exact ⟨e', he', a, b, Time.lt_of_lt_of_le ht hl⟩
      · intro th hth k hk
        exact h1 th (D.threads ▸ hth) k ((D.same_nextKey K.keys hW hth).trans hk)
      · intro th hth addrs since hst a ha p hp
        refine .inr (h2 th (D.threads ▸ hth) a ?_ p hp)
        unfold Thread.WaitsAt
        rcases hst with h | ⟨_, h⟩ <;> simp only [h] <;> exact ha
  | trim _ hh ih =>
    obtain ⟨r, F, D, K, hW⟩ := ih hw
    exact ⟨r, F, D.trim hh, K, hW⟩

end Promise

/-- **However the promises come and the changes turn up, and whenever old values
are dropped, the session is the one where every change was there from the start
and nothing was dropped.** At every moment it has taken the same steps as that
one, in the same order, and each thread has seen the same. So a change that keeps
its sender's promise is never too late. -/
theorem promised {s₀ s : Sys V P} {pr : Promises} {c : Option Key} {R : Time} {E : Store V} (hw : (s₀.having E).WellFormed)
    (h : Promised s₀ pr c R E s) :
    ∃ ks r, Run (s₀.having E) ks r ∧ lastKey none ks = c ∧ s.threads = r.threads ∧ s.reads = r.reads := by
  obtain ⟨r₁, F, D, _, _⟩ := undropped hw h
  obtain ⟨ks, r, hr, hc, S, _⟩ := Promise.full hw F
  exact ⟨ks, r, hr, hc, (S.threads.trans D.threads).symm, (S.reads.trans D.reads).symm⟩

/-- **When things turn up decides nothing, and nor does when old values are
dropped.** Two sessions get the same changes from outside, in any order, at any
moments, with any promises along the way, and each drops what it may, whenever it
likes. Run as far, they have done exactly the same. -/
theorem arrival_decides_nothing {s₀ s s' : Sys V P} {pr pr' : Promises} {c c' : Option Key} {R R' : Time} {E E' : Store V} {u : Time}
    (hw : (s₀.having E).WellFormed) (hw' : (s₀.having E').WellFormed) (same : E.Perm E')
    (h : Promised s₀ pr c R E s) (h' : Promised s₀ pr' c' R' E' s')
    (far : (∀ cc, c = some cc → cc.time < u) ∧ s.step? u = none) (far' : (∀ cc, c' = some cc → cc.time < u) ∧ s'.step? u = none) :
    s'.threads = s.threads ∧ s'.reads = s.reads := by
  obtain ⟨r, F, D, K, hW⟩ := undropped hw h
  obtain ⟨r', F', D', K', hW'⟩ := undropped hw' h'
  have stop : ∀ {pr R c} {s r : Sys V P}, Dropped pr R s r → Kept r c → 0 ≤ s.window → s.step? u = none → r.step? u = none := by
    intro pr R c s r D K hW h
    rw [Sys.step?_eq_none] at h ⊢
    exact fun th hth k hk => h th (D.threads ▸ hth) k ((D.same_nextKey K.keys hW hth).trans hk)
  obtain ⟨h1, h2, _⟩ := Promise.full_same hw hw' same F F' ⟨far.1, stop D K hW far.2⟩ ⟨far'.1, stop D' K' hW' far'.2⟩
  exact ⟨(D'.threads.symm.trans h1).trans D.threads, (D'.reads.symm.trans h2).trans D.reads⟩

/-- **Nothing is held up for good.** Once everyone has promised up to `T`, every
step before `T` may be taken. -/
theorem never_stuck {s : Sys V P} {pr : Promises} {T : Time} (h : ∀ a p, pr a = some p → T ≤ p) {th : Thread V P} {κ : Key}
    (hn : s.next = some (th, κ)) (hκ : κ.time < T) : s.May pr th κ := by
  refine ⟨fun x _ a _ p hp => Time.lt_of_lt_of_le hκ (h a p hp), ?_⟩
  obtain ⟨_, hk, _⟩ := Sys.next_spec hn
  unfold Thread.nextKey at hk
  unfold Thread.looksAt
  split at hk
  · rename_i hst
    cases hk
    simp only [hst]
    split
    · split
      · rename_i hb
        intro a _ p hp
        have : th.time < T := hκ
        have := h a p hp
        have := hb.1
        show th.time - _ < p
        time_arith
      · intro a ha; exact ha.elim
    · exact fun a _ p hp => Time.lt_of_lt_of_le hκ (h a p hp)
    · intro a ha; exact ha.elim
  all_goals (rename_i hst; first | (simp only [hst]; intro a ha; exact ha.elim) | cases hk)

#print axioms promised
#print axioms arrival_decides_nothing
#print axioms never_stuck
