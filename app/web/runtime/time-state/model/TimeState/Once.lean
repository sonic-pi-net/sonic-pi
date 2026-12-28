-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Lang
import TimeState.Late

/-
# `defonce` runs once

In a small Sonic Pi (`Lang.lean`), a thread that comes to `defonce :foo` looks
for `/once/foo`. If nobody has begun it, it writes `running` there and runs the
block. This proves that the look can be trusted, whichever threads come to it,
and even if they do so at the same moment: a second block for one name begins
only if the first one had an error (`runs_once`).

With `override: true` it is meant to run again. Then a block begins only if the
last one is over, whether it was done or had an error (`one_at_a_time`).
-/

namespace Lang
open Store

/-- What a thread has to have found to write that a block begins. -/
def Val.Allows : Val → Option (Entry Val) → Prop
  | .running, o => Unclaimed o = true
  | .rerunning, o => Idle o = true
  | _, _ => False
/-- A block begins. -/
def Val.Begins (v : Val) : Prop := v = .running ∨ v = .rerunning

/-- A thread writes `running` only as the very next thing after it looked and
found the name was free. -/
theorem looked_first {a : Addr} {ah : Rat} {o : Option (Entry Val)} {v : Val} (hv : v.Begins) :
    ∀ (seen : Seen Val) (c : Option (String × Val)) (todo : List Instr), walk c todo (seen ++ [o]) = .set a v ah →
      ∃ nm, walk c todo seen = .get [onceAddr nm] 0 ∧ a = onceAddr nm ∧ ah = 0 ∧ v.Allows o := by
  have plain : ∀ todo : List Instr, walk none todo [] ≠ .set a v ah := by
    intro todo; cases todo with
    | nil => simp [walk]
    | cons i _ => rcases hv with rfl | rfl <;> cases i <;> simp [walk, Instr.act]
  intro seen
  induction seen with
  | nil =>
    intro c todo h
    cases c with
    | some nm => exact absurd h (plain todo)
    | none =>
      cases todo with
      | nil => simp [walk] at h
      | cons i rest =>
        simp only [List.nil_append, walk] at h
        cases hc : i.claims o with
        | none => rw [hc] at h; exact absurd h (plain _)
        | some nm =>
          rw [hc] at h
          simp only [walk, Act.set.injEq] at h
          obtain ⟨h1, rfl, h2⟩ := h
          cases i <;> simp only [Instr.claims, reduceCtorEq] at hc
          all_goals
            split at hc
            · cases hc; exact ⟨_, rfl, h1.symm, h2.symm, by assumption⟩
            · cases hc
  | cons x seen ih =>
    intro c todo h
    cases c with
    | some nm => exact ih none todo h
    | none =>
      cases todo with
      | nil => simp [walk] at h
      | cons i rest => exact ih _ _ h

/-- Nothing has a key between two actions of one thread at one moment. -/
theorem none_between {κ k x : Key} (hj : κ = ⟨k.time, k.round, ⟨k.step.prio, k.step.thread, k.step.n + 1⟩⟩) (h : k < x) (h' : x < κ) : False := by
  subst hj
  obtain ⟨kt, kr, ⟨kp, kth, kn⟩⟩ := k
  obtain ⟨t, r, ⟨p, th, n⟩⟩ := x
  have ht : t = kt := Time.le_antisymm (Key.time_le_of_lt h') (Key.time_le_of_lt h)
  subst ht
  have hr : r = kr := Nat.le_antisymm (Key.round_le_of_lt h' rfl) (Key.round_le_of_lt h rfl)
  subst hr
  rw [Key.lt_def, Key.cmp_unfold] at h h'
  simp only [Std.ReflCmp.compare_self, Ordering.eq_then] at h h'
  change Step.cmp _ _ = .lt at h h'
  simp only [Step.cmp, compareLex, compareOn, Ordering.then_eq_lt] at h h'
  rcases h with h | ⟨h, h2⟩
  · have := Std.OrientedCmp.gt_of_lt h; rcases h' with h' | ⟨h', _⟩ <;> rw [this] at h' <;> cases h'
  · rw [Std.LawfulEqCmp.compare_eq_iff_eq] at h
    subst h
    simp only [Std.ReflCmp.compare_self, reduceCtorEq, false_or, true_and] at h'
    rcases h2 with h2 | ⟨h2, h3⟩
    · have := Std.OrientedCmp.gt_of_lt h2; rcases h' with h' | ⟨h', _⟩ <;> rw [this] at h' <;> cases h'
    · rw [Std.LawfulEqCmp.compare_eq_iff_eq] at h2
      subst h2
      simp only [Std.ReflCmp.compare_self, reduceCtorEq, false_or, true_and] at h'
      rw [Nat.compare_eq_lt] at h3 h'
      omega

/-- `k` is where a thread looked, right before it wrote `running` at `κ`: the
name was free there, and nothing else has that key. -/
structure LookedAt (s : Sys Val (List Instr)) (a : Addr) (v : Val) (κ k : Key) : Prop where
  just  : κ = ⟨k.time, k.round, ⟨k.step.prio, k.step.thread, k.step.n + 1⟩⟩
  read  : ∃ ans, Read.get { addr := fun x => decide (x ∈ [a]) } k ans ∈ s.reads ∧ v.Allows ans
  empty : ∀ e ∈ s.store, e.key ≠ k

/-- Kept all through a run. -/
structure Honest (s : Sys Val (List Instr)) : Prop where
  claims : ∀ e ∈ s.store, e.val.Begins → ∃ k, LookedAt s e.addr e.val e.key k
  next   : ∀ th ∈ s.threads, ∀ a v ah, v.Begins → eval th.prog th.seen = .set a v ah → ah = 0 ∧ ∃ k, LookedAt s a v th.key k
  waits  : ∀ th ∈ s.threads, ∀ w since, th.status = .waiting w since → ∃ p, eval th.prog th.seen = .sync p
  never  : ∀ th ∈ s.threads, ∀ w since till, th.status ≠ .waitingTill w since till

theorem no_till (todo : List Instr) (seen : Seen Val) (p : Pat Val) (t : Time) : eval todo seen ≠ .syncTill p t := by
  unfold eval
  generalize (none : Option (String × Val)) = c
  induction seen generalizing c todo with
  | nil => cases c with
    | some _ => simp [walk]
    | none => cases todo with
      | nil => simp [walk]
      | cons i _ => cases i <;> simp [walk, Instr.act]
  | cons o seen ih => cases c with
    | some _ => exact ih _ _
    | none => cases todo with
      | nil => simp [walk]
      | cons i _ => exact ih _ _

theorem fresh_never_claims (todo : List Instr) (a : Addr) {v : Val} (hv : v.Begins) (ah : Rat) : eval todo [] ≠ .set a v ah := by
  cases todo with
  | nil => simp [eval, walk]
  | cons i _ => rcases hv with rfl | rfl <;> cases i <;> simp [eval, walk, Instr.act]

/-- What one action does, as far as this goes. -/
theorem effect_honest {th th' : Thread Val (List Instr)} {s : Store Val} {W : Rat} {w r ch}
    (hw : ∀ w since, th.status = .waiting w since → ∃ p, eval th.prog th.seen = .sync p)
    (hn : ∀ w since till, th.status ≠ .waitingTill w since till)
    (he : th.effect (fun _ => eval) s W = some (th', w, r, ch)) :
    (∀ a v ah, v.Begins → eval th'.prog th'.seen = .set a v ah → ah = 0 ∧ w = none ∧
      th'.key = ⟨th.key.time, th.key.round, ⟨th.key.step.prio, th.key.step.thread, th.key.step.n + 1⟩⟩ ∧
      ∃ ans, r = some (.get { addr := fun x => decide (x ∈ [a]) } th.key ans) ∧ v.Allows ans) ∧
    (∀ w since, th'.status = .waiting w since → ∃ p, eval th'.prog th'.seen = .sync p) ∧
    (∀ w since till, th'.status ≠ .waitingTill w since till) ∧
    (∀ e, w = some e → e.val.Begins → ∃ ah, eval th.prog th.seen = .set e.addr e.val ah ∧ e.key = th.setKey ah) := by
  have grown : ∀ {o a v ah}, v.Begins → eval th.prog (th.seen ++ [o]) = .set a v ah → ∃ nm, eval th.prog th.seen = .get [onceAddr nm] 0 ∧
      a = onceAddr nm ∧ ah = 0 ∧ v.Allows o := fun hv h => looked_first hv _ _ _ h
  unfold Thread.effect at he
  split at he
  · rename_i hst
    obtain ⟨p, hp⟩ := hw _ _ hst
    simp only [Option.map_eq_some_iff] at he
    obtain ⟨x, _, he⟩ := he
    cases he
    refine ⟨fun a v ah hv h => ?_, by simp, by simp, by simp⟩
    obtain ⟨_, h, _⟩ := grown hv h; rw [hp] at h; cases h
  · rename_i hst; exact absurd hst (hn _ _ _)
  · rename_i hrun
    have still : ∀ {x : Status Val}, x ≠ .running → th.status ≠ x := fun h h' => h (h'.symm.trans hrun)
    simp only at he
    cases hact : eval th.prog th.seen with
    | get q back =>
      simp only [hact] at he
      split at he
      · cases he
        refine ⟨fun a v ah hv h => ?_, fun _ _ h => absurd h (still (by simp)), fun _ _ _ => still (by simp), by simp⟩
        obtain ⟨nm, h1, rfl, rfl, h4⟩ := grown hv h
        rw [hact] at h1; cases h1
        have hk : th.getKey 0 = th.key := by
          unfold Thread.getKey Thread.key; congr 1; time_arith
        refine ⟨rfl, rfl, rfl, _, ?_, h4⟩
        simp only [Thread.look_any, hk]
      · cases he
        exact ⟨fun a v ah hv h => (by rw [hact] at h; cases h), by simp, by simp, by simp⟩
    | sync q =>
      simp only [hact] at he
      split at he
      · cases he
        refine ⟨fun a v ah hv h => ?_, fun _ _ h => absurd h (still (by simp)), fun _ _ _ => still (by simp), by simp⟩
        obtain ⟨_, h, _⟩ := grown hv h; rw [hact] at h; cases h
      · cases he
        exact ⟨fun a v ah hv h => (by rw [hact] at h; cases h), fun _ _ _ => ⟨q, hact⟩, by simp, by simp⟩
    | syncTill q t => exact absurd hact (no_till _ _ _ _)
    | stop =>
      simp only [hact] at he; cases he
      exact ⟨fun a v ah hv h => (by rw [hact] at h; cases h), by simp, by simp, by simp⟩
    | set q v ahead =>
      simp only [hact] at he; cases he
      refine ⟨fun a v ah hv h => ?_, fun _ _ h => absurd h (still (by simp)), fun _ _ _ => still (by simp), ?_⟩
      · obtain ⟨_, h, _⟩ := grown hv h; rw [hact] at h; cases h
      · rintro e he hv; cases he; exact ⟨ahead, rfl, rfl⟩
    | sleep d =>
      simp only [hact] at he; cases he
      refine ⟨fun a v ah hv h => ?_, fun _ _ h => absurd h (still (by simp)), fun _ _ _ => still (by simp), by simp⟩
      obtain ⟨_, h, _⟩ := grown hv h; rw [hact] at h; cases h
    | spawn q =>
      simp only [hact] at he; cases he
      refine ⟨fun a v ah hv h => ?_, fun _ _ h => absurd h (still (by simp)), fun _ _ _ => still (by simp), by simp⟩
      obtain ⟨_, h, _⟩ := grown hv h; rw [hact] at h; cases h
  · cases he

theorem Honest.act {s : Sys Val (List Instr)} {c : Option Key} (K : Kept s c) (H : Honest s) (hl : s.lang = fun _ => eval)
    {th : Thread Val (List Instr)} {κ : Key} (hn : s.next = some (th, κ)) : Honest (s.act th) := by
  obtain ⟨hth, hk, _⟩ := Sys.next_spec hn
  obtain ⟨th', w, r, ch, he⟩ := Thread.effect_isSome (lang := s.lang) (W := s.window) hk
  have S := Thread.effect_spec hk he (K.placed th hth)
  have hlt := K.lt_next hn
  rw [Sys.act_eq he]
  rw [hl] at he
  obtain ⟨h1, h2, h3, h4⟩ := effect_honest (H.waits th hth) (H.never th hth) he
  -- what was so before still is: nothing is written where someone has already looked
  have keep : ∀ {a v κ₀ k}, LookedAt s a v κ₀ k → LookedAt { s with
      store := s.store ++ w.toList, reads := s.reads ++ r.toList,
      threads := (s.threads.map fun x => if x.path = th.path then th' else x) ++ ch.toList } a v κ₀ k := by
    rintro a v κ₀ k ⟨j, ⟨ans, hr, hu⟩, hempty⟩
    refine ⟨j, ⟨ans, List.mem_append_left _ hr, hu⟩, fun e he' => ?_⟩
    rcases List.mem_append.mp he' with he' | he'
    · exact hempty e he'
    · obtain ⟨cc, hc, hd⟩ := K.dep _ hr
      have : k < κ := Key.lt_of_le_of_lt hd (hlt cc hc)
      have hw : w = some e := by cases w <;> simp_all
      intro hek
      exact Key.lt_irrefl _ (Key.lt_of_lt_of_le (hek ▸ this) (S.write e hw).1)
  have mem := Sys.mem_after (l := s.threads) (p := th.path) (th' := th') (ch := ch)
  have kid : ∀ x, ch = some x → x.seen = [] ∧ x.status = .running := fun x hx => ⟨(S.child x hx).2.2.1, (S.child x hx).2.2.2.1⟩
  refine ⟨fun e he' hv => ?_, fun x hx a v ah hv ha => ?_, fun x hx => ?_, fun x hx => ?_⟩
  · rcases List.mem_append.mp he' with he' | he'
    · obtain ⟨k, hk⟩ := H.claims e he' hv; exact ⟨k, keep hk⟩
    · have hw : w = some e := by cases w <;> simp_all
      obtain ⟨ah, ha, hkey⟩ := h4 e hw hv
      obtain ⟨rfl, k, hk⟩ := H.next th hth _ _ _ hv ha
      have : th.setKey 0 = th.key := by simp [Thread.setKey]
      rw [hkey, this]; exact ⟨k, keep hk⟩
  · rcases mem x hx with rfl | ⟨hx, _⟩ | hc
    · obtain ⟨rfl, hw, hkey, ans, hr, hu⟩ := h1 a v ah hv ha
      refine ⟨rfl, th.key, hkey, ⟨ans, List.mem_append_right _ (by simp [hr]), hu⟩, fun e he' hek => ?_⟩
      simp only [hw, Option.toList, List.append_nil] at he'
      have := K.fresh e he' th hth (by rw [hek]; rfl)
      rw [hek] at this
      exact Nat.lt_irrefl _ this
    · obtain ⟨h, k, hk⟩ := H.next x hx a v ah hv ha; exact ⟨h, k, keep hk⟩
    · rw [(kid x hc).1] at ha; exact absurd ha (fresh_never_claims _ _ hv _)
  · rcases mem x hx with rfl | ⟨hx, _⟩ | hc
    · exact h2
    · exact H.waits x hx
    · intro w since h; rw [(kid x hc).2] at h; cases h
  · rcases mem x hx with rfl | ⟨hx, _⟩ | hc
    · exact h3
    · exact H.never x hx
    · intro w since till h; rw [(kid x hc).2] at h; cases h

theorem Honest.run {u : Time} {s s' : Sys Val (List Instr)} (hr : RunsTo u s s') : ∀ {c : Option Key}, Kept s c →
    Honest s → s.lang = (fun _ => eval) → Honest s' ∧ ∃ c', Kept s' c' := by
  induction hr with
  | done _ => exact fun K H _ => ⟨H, _, K⟩
  | step hs _ ih =>
    intro c K H hl
    obtain ⟨th, κ, hn, _, rfl⟩ := Sys.step?_eq_some hs
    exact ih (K.step hn) (H.act K hl hn) (by rw [(Sys.act_lang _ _).1, hl])

/-- As it begins. -/
theorem Honest.fresh {s : Sys Val (List Instr)} (h0 : ∀ th ∈ s.threads, th.seen = [] ∧ th.status = .running)
    (hs : ∀ e ∈ s.store, ¬ e.val.Begins) : Honest s := by
  refine ⟨fun e he hv => absurd hv (hs e he), fun th hth a v ah hv h => ?_, fun th hth w k h => ?_, fun th hth w k t h => ?_⟩
  · rw [(h0 th hth).1] at h; exact absurd h (fresh_never_claims _ _ hv _)
  · rw [(h0 th hth).2] at h; cases h
  · rw [(h0 th hth).2] at h; cases h

/-- The last thing said of a name before a block began: what allowed it. -/
theorem before_it {u : Time} {s s' : Sys Val (List Instr)} (hw : s.WellFormed) (hl : s.lang = fun _ => eval)
    (hr : RunsTo u s s') (h0 : ∀ th ∈ s.threads, th.seen = [] ∧ th.status = .running) (hs : ∀ e ∈ s.store, ¬ e.val.Begins)
    {e₁ e₂ : Entry Val} (h1 : e₁ ∈ s'.store) (h2 : e₂ ∈ s'.store) (v2 : e₂.val.Begins)
    (ha : e₁.addr = e₂.addr) (hlt : e₁.key < e₂.key) :
    ∃ f ∈ s'.store, f.addr = e₂.addr ∧ e₂.val.Allows (some f) ∧ e₁.key ≤ f.key ∧ f.key < e₂.key := by
  have H0 := Honest.fresh h0 hs
  obtain ⟨H, _, K⟩ := Honest.run hr hw.inv H0 hl
  obtain ⟨k, hj, ⟨ans, hread, hu⟩, hempty⟩ := H.claims e₂ h2 v2
  have hk2 : k < e₂.key := by rw [hj]; exact Key.lt_of_n_lt rfl rfl rfl rfl (Nat.lt_succ_self _)
  -- nothing comes between the look and the claim
  have h1k : e₁.key < k := by
    rcases Key.le_iff_lt_or_eq.mp (Key.not_lt.mp fun h : k < e₁.key => none_between hj h hlt) with h | h
    · exact h
    · exact absurd h (hempty e₁ h1)
  have hget := K.reads _ hread
  simp only [Read.Holds] at hget
  cases ans with
  | none => exact absurd h1k (get_any_none_iff.mp hget e₁ h1 (by simp [ha]))
  | some f =>
    obtain ⟨hf, hfa, hfk, hnew⟩ := get_any_mem hget
    exact ⟨f, hf, List.mem_singleton.mp hfa, hu, hnew e₁ h1 (by simp [ha]) h1k, Key.lt_trans hfk hk2⟩

/-- **A `defonce` runs once.** In any run, whichever threads come to `defonce
:foo` and whenever, take a time that its block began, and any time before that
that it did. Between them the block's name was let go, which is what an error
does. So with no error the block runs once, even if two threads come to it at the
same moment. -/
theorem runs_once {u : Time} {s s' : Sys Val (List Instr)} (hw : s.WellFormed) (hl : s.lang = fun _ => eval)
    (hr : RunsTo u s s') (h0 : ∀ th ∈ s.threads, th.seen = [] ∧ th.status = .running) (hs : ∀ e ∈ s.store, ¬ e.val.Begins)
    {e₁ e₂ : Entry Val} (h1 : e₁ ∈ s'.store) (h2 : e₂ ∈ s'.store) (v1 : e₁.val.Begins) (v2 : e₂.val = .running)
    (ha : e₁.addr = e₂.addr) (hlt : e₁.key < e₂.key) :
    ∃ f ∈ s'.store, f.addr = e₂.addr ∧ f.val = .free ∧ e₁.key < f.key ∧ f.key < e₂.key := by
  obtain ⟨f, hf, hfa, hu, hle, hlt'⟩ := before_it hw hl hr h0 hs h1 h2 (.inl v2) ha hlt
  obtain ⟨ks, hks⟩ := hr.run
  obtain ⟨⟨_, K⟩, _⟩ := hw.inv.run hks
  rw [v2] at hu
  obtain ⟨fa, fk, fv⟩ := f
  have hfv : fv = .free := by cases fv <;> simp_all [Val.Allows, Unclaimed]
  subst hfv
  refine ⟨_, hf, hfa, rfl, (Key.le_iff_lt_or_eq.mp hle).resolve_right fun h => ?_, hlt'⟩
  have := key_inj K.keys h1 hf h
  rw [this] at v1; rcases v1 with h | h <;> cases h

/-- **With `override: true`, one at a time.** It runs again, but only once the
last block is over: it was done, or it had an error. -/
theorem one_at_a_time {u : Time} {s s' : Sys Val (List Instr)} (hw : s.WellFormed) (hl : s.lang = fun _ => eval)
    (hr : RunsTo u s s') (h0 : ∀ th ∈ s.threads, th.seen = [] ∧ th.status = .running) (hs : ∀ e ∈ s.store, ¬ e.val.Begins)
    {e₁ e₂ : Entry Val} (h1 : e₁ ∈ s'.store) (h2 : e₂ ∈ s'.store) (v1 : e₁.val.Begins) (v2 : e₂.val.Begins)
    (ha : e₁.addr = e₂.addr) (hlt : e₁.key < e₂.key) :
    ∃ f ∈ s'.store, f.addr = e₂.addr ∧ ¬ f.val.Begins ∧ e₁.key < f.key ∧ f.key < e₂.key := by
  obtain ⟨f, hf, hfa, hu, hle, hlt'⟩ := before_it hw hl hr h0 hs h1 h2 v2 ha hlt
  obtain ⟨ks, hks⟩ := hr.run
  obtain ⟨⟨_, K⟩, _⟩ := hw.inv.run hks
  have hfv : ¬ f.val.Begins := by
    obtain ⟨fa, fk, fv⟩ := f
    rcases v2 with v2 | v2 <;> rw [v2] at hu <;> rintro (h | h) <;> simp_all [Val.Allows, Unclaimed, Idle]
  refine ⟨f, hf, hfa, hfv, (Key.le_iff_lt_or_eq.mp hle).resolve_right fun h => ?_, hlt'⟩
  have := key_inj K.keys h1 hf h
  exact hfv (this ▸ v1)

#print axioms runs_once
#print axioms one_at_a_time

end Lang
