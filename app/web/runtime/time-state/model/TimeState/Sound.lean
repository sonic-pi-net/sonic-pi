-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Sched

/-
# Soundness of the reference

One invariant, `Kept`, holds before the first step and after every step.
Its heart is that every thread that can act next has a key later than the
last step's, and that every write is at or after the key of the step that
made it. So step keys only go up, no write ever lands below a read already
made, and every read stays true.
-/

set_option linter.unusedSectionVars false
set_option linter.deprecated false
set_option linter.unusedVariables false

variable {V P : Type}

open Store

/-! ## Store facts -/

theorem keysUnique_of_append {s more : Store V} (h : KeysUnique (s ++ more)) : KeysUnique s := by
  unfold KeysUnique at *; rw [List.map_append] at h; exact (List.nodup_append.mp h).1

/-- Adding one entry: a `sync` either finds the new entry or what it found
before. -/
theorem sync_append_one {s : Store V} {e a : Entry V} {addrs : Want V} {k : Key}
    (hu : KeysUnique (s ++ [e])) (h : sync (s ++ [e]) addrs k = some a) :
    a = e ∨ sync s addrs k = some a := by
  obtain ⟨ha, haa, hka, hmin⟩ := sync_some_mem h
  rcases List.mem_append.mp ha with ha | ha
  · right
    rw [sync_eq_some_iff (keysUnique_of_append hu)]
    exact ⟨ha, haa, hka, fun e' he' => hmin e' (List.mem_append_left _ he')⟩
  · left; simpa using ha

/-- Entries at or after a `get`'s key do not change it. -/
theorem get_append_future {s more : Store V} {addrs : Look V} {k : Key}
    (hu : KeysUnique (s ++ more)) (h : ∀ e ∈ more, ¬ e.key < k) :
    get (s ++ more) addrs k = get s addrs k := by
  apply get_congr_past hu (keysUnique_of_append hu)
  intro e hk
  simp only [List.mem_append]
  exact ⟨fun h' => h'.elim id (fun hm => absurd hk (h e hm)), Or.inl⟩

/-- Nor what a `sync` found of its own moment. -/
theorem missed_append_future {s more : Store V} {want : Want V} {heard : List Key} {k : Key}
    (hu : KeysUnique (s ++ more)) (h : ∀ e ∈ more, ¬ e.key < k) :
    missed (s ++ more) want heard k = missed s want heard k := by
  apply missed_congr_past hu (keysUnique_of_append hu)
  intro e hk
  simp only [List.mem_append]
  exact ⟨fun h' => h'.elim id (fun hm => absurd hk (h e hm)), Or.inl⟩

/-- Entries after a `sync`'s answer do not change it. -/
theorem sync_append_after {s more : Store V} {addrs : Want V} {k : Key} {a : Entry V}
    (hu : KeysUnique (s ++ more)) (hs : sync s addrs k = some a) (h : ∀ e ∈ more, a.key < e.key) :
    sync (s ++ more) addrs k = some a := by
  apply sync_congr_upto hu (j := a.key) _ hs (Key.le_refl _)
  intro e hk
  simp only [List.mem_append]
  exact ⟨Or.inl, fun h' => h'.elim id (fun hm => absurd hk (Key.not_le.mpr (h e hm)))⟩

theorem cueBy_some {s : Store V} {addrs : Want V} {since : Key} {till : Time} {a : Entry V}
    (h : s.cueBy addrs since till = some a) : sync s addrs since = some a ∧ a.key.time < till := by
  unfold Store.cueBy at h
  split at h
  · split at h
    · cases h; exact ⟨by assumption, by assumption⟩
    · cases h
  · cases h

theorem cueBy_none {s : Store V} {addrs : Want V} {since : Key} {till : Time}
    (h : s.cueBy addrs since till = none) : ∀ a, sync s addrs since = some a → till ≤ a.key.time := by
  intro a ha
  simp only [Store.cueBy, ha] at h
  split at h
  · cases h
  · exact Time.not_lt.mp ‹_›

theorem cueBy_eq_some {s : Store V} {addrs : Want V} {since : Key} {till : Time} {a : Entry V}
    (h : sync s addrs since = some a) (ht : a.key.time < till) : s.cueBy addrs since till = some a := by
  simp [Store.cueBy, h, ht]

theorem cueBy_eq_none {s : Store V} {addrs : Want V} {since : Key} {till : Time}
    (h : ∀ a, sync s addrs since = some a → till ≤ a.key.time) : s.cueBy addrs since till = none := by
  cases hc : s.cueBy addrs since till with
  | none => rfl
  | some a => have := cueBy_some hc; exact absurd (h a this.1) (Time.not_le.mpr this.2)

/-- Adding one entry leaves a timed `sync` as it was, unless it finds the new
entry. -/
theorem cueBy_append_one {s : Store V} {e : Entry V} {addrs : Want V} {k : Key} {till : Time}
    (hu : KeysUnique (s ++ [e])) :
    Store.cueBy (s ++ [e]) addrs k till = some e ∨ Store.cueBy (s ++ [e]) addrs k till = s.cueBy addrs k till := by
  cases hn : sync (s ++ [e]) addrs k with
  | none =>
    right
    have : sync s addrs k = none := by
      rw [sync_eq_none_iff] at hn ⊢; exact fun x hx => hn x (List.mem_append_left _ hx)
    simp [Store.cueBy, hn, this]
  | some a =>
    rcases sync_append_one hu hn with rfl | ho
    · by_cases ht : a.key.time < till
      · left; exact cueBy_eq_some hn ht
      · right
        rw [cueBy_eq_none (fun x hx => by rw [hn] at hx; cases hx; exact Time.not_lt.mp ht)]
        symm; apply cueBy_eq_none
        intro x hx
        obtain ⟨hxs, hxa, hxk, _⟩ := sync_some_mem hx
        have := Key.time_le_of_le ((sync_some_mem hn).2.2.2 x (List.mem_append_left _ hxs) hxa hxk)
        time_arith
    · right; simp [Store.cueBy, hn, ho]

/-! ## Paths -/

theorem path_ne_ext (p : List Nat) (j : Nat) (rest : List Nat) : p ≠ p ++ j :: rest := by
  intro h; have := congrArg List.length h; simp at this

/-- If a new child's path extends `q`, either `q` is its parent's path or
the parent's path already extends `q`. -/
theorem path_ext_cases {p q rest : List Nat} {k j : Nat} (h : p ++ [k] = q ++ j :: rest) :
    (q = p ∧ j = k) ∨ ∃ rest', p = q ++ j :: rest' := by
  induction q generalizing p with
  | nil =>
    cases p with
    | nil => simp at h; exact Or.inl ⟨rfl, h.1.symm⟩
    | cons a p => simp at h; exact Or.inr ⟨p, by simp [h.1]⟩
  | cons b q ih =>
    cases p with
    | nil => simp at h
    | cons a p =>
      simp only [List.cons_append, List.cons.injEq] at h
      obtain ⟨rfl, h⟩ := h
      rcases ih h with ⟨rfl, hj⟩ | ⟨rest', rfl⟩
      · exact Or.inl ⟨rfl, hj⟩
      · exact Or.inr ⟨rest', rfl⟩

/-! ## What one thread's action does -/

namespace Thread

theorem nextKey_step {th : Thread V P} {s : Store V} {k : Key} (h : th.nextKey s = some k) :
    k.step = th.step := by
  unfold nextKey at h
  split at h
  · cases h; rfl
  · simp only [Option.map_eq_some_iff] at h
    obtain ⟨_, _, rfl⟩ := h; rfl
  · split at h <;> cases h <;> rfl
  · cases h

theorem lt_succ_key {th : Thread V P} : th.key < { th with n := th.n + 1 }.key :=
  Key.lt_of_n_lt rfl rfl rfl rfl (Nat.lt_succ_self _)

theorem round_le_after (th : Thread V P) (r : Nat) : th.round ≤ th.roundAfter r := by
  unfold roundAfter; split <;> omega

/-- A `sync` that finds something at once moves its thread on, never back. -/
theorem lt_heard_key {th x : Thread V P} {r : Nat} (ht : x.time = th.time) (hr : x.round = th.roundAfter r)
    (hp : x.prio = th.prio) (hpa : x.path = th.path) (hn : th.n < x.n) : th.key < x.key := by
  rcases Nat.lt_or_eq_of_le (hr ▸ th.round_le_after r) with h | h
  · exact Key.lt_of_round_lt ht.symm h
  · exact Key.lt_of_n_lt ht.symm h hp.symm hpa.symm hn

theorem getKey_le (th : Thread V P) {back : Rat} (h : 0 ≤ back) : th.getKey back ≤ th.key :=
  Key.le_of_time_le (show th.time - back ≤ th.time by time_arith) rfl rfl

theorem le_setKey (th : Thread V P) (ahead : Rat) : th.key ≤ th.setKey ahead := by
  unfold setKey
  split
  · exact Key.le_refl _
  · rename_i h
    exact Key.le_of_lt (Key.lt_of_time_lt (show th.time < th.time + ahead by time_arith))

/-- A thread that looks for cues from its own moment wakes after the key it
had. -/
theorem wake_lt {th : Thread V P} {since : Key} {a : Entry V} {m : Nat}
    (ht : since.time = th.time) (hr : th.round ≤ since.round + 1) (hsa : since < a.key) (hm : th.n < m) :
    th.key < ⟨a.key.time, a.key.round + 1, ⟨th.prio, th.path, m⟩⟩ := by
  have h1 : th.time ≤ a.key.time := ht ▸ Key.time_le_of_lt hsa
  rcases Time.lt_or_eq_of_le h1 with h1 | h1
  · exact Key.lt_of_time_lt h1
  · have h2 := Key.round_le_of_lt hsa (ht.trans h1)
    rcases Nat.lt_or_eq_of_le (show th.round ≤ a.key.round + 1 by omega) with h3 | h3
    · exact Key.lt_of_round_lt h1 h3
    · exact Key.lt_of_n_lt h1 h3 rfl rfl hm

theorem Placed.syncFrom {th : Thread V P} (h : th.Placed) :
    th.syncFrom.time = th.time ∧ th.round ≤ th.syncFrom.round + 1 := by
  unfold Thread.syncFrom
  cases hl : th.last with
  | none => exact ⟨rfl, Nat.le_succ _⟩
  | some k =>
    obtain ⟨h1, h2⟩ := h.last k hl
    exact ⟨h1, Nat.le_of_eq h2.symm⟩

/-- Everything the scheduler needs from one action of the thread that acts
at key `κ`. -/
structure Spec (th : Thread V P) (s : Store V) (κ : Key)
    (th' : Thread V P) (w : Option (Entry V)) (r : Option (Read V)) (c : Option (Thread V P)) : Prop where
  path   : th'.path = th.path
  n_le   : th.n ≤ th'.n
  write  : ∀ e, w = some e → κ ≤ e.key ∧ e.key.step.thread = th.path ∧ e.key.step.n = th.n ∧ th.n < th'.n
  later  : ∀ k', th'.nextKey (s ++ w.toList) = some k' → κ < k'
  read   : ∀ x, r = some x → x.Holds s ∧ x.dep ≤ κ
  one    : w ≠ none → r = none
  seen   : (∀ e, some e ∈ th.seen → e.key < th.key) → ∀ e, some e ∈ th'.seen → e.key < th'.key
  placed : th'.Placed
  nokid  : c = none → th'.kids = th.kids
  kid    : ∀ x, c = some x → (∃ new, x = th.child new) ∧ th'.kids = th.kids + 1 ∧ κ < x.key ∧ w = none

theorem effect_isSome {lang : List Nat → P → Seen V → Act V P} {th : Thread V P} {s : Store V} {W : Rat} {κ : Key}
    (hk : th.nextKey s = some κ) : ∃ th' w r c, th.effect lang s W = some (th', w, r, c) := by
  unfold nextKey at hk
  unfold effect
  split at hk
  · rename_i hst
    simp only [hst]
    split
    · exact ⟨_, _, _, _, rfl⟩
    · split
      · exact ⟨_, _, _, _, rfl⟩
      · exact ⟨_, _, _, _, rfl⟩
    · split <;> exact ⟨_, _, _, _, rfl⟩
    · split
      · exact ⟨_, _, _, _, rfl⟩
      · exact ⟨_, _, _, _, rfl⟩
    · exact ⟨_, _, _, _, rfl⟩
    · exact ⟨_, _, _, _, rfl⟩
    · exact ⟨_, _, _, _, rfl⟩
  · rename_i addrs since hst
    simp only [hst]
    simp only [Option.map_eq_some_iff] at hk
    obtain ⟨a, ha, _⟩ := hk
    simp [ha]
  · rename_i addrs since till hst
    simp only [hst]
    split <;> exact ⟨_, _, _, _, rfl⟩
  · cases hk

theorem effect_spec {lang : List Nat → P → Seen V → Act V P} {th : Thread V P} {s : Store V} {W : Rat} {κ : Key} {th' w r c}
    (hk : th.nextKey s = some κ) (he : th.effect lang s W = some (th', w, r, c))
    (hpl : th.Placed) :
    Spec th s κ th' w r c := by
  unfold nextKey at hk
  unfold effect at he
  split at hk
  · -- running: it acts at its own key
    rename_i hst
    cases hk
    simp only [hst] at he
    split at he
    · -- set
      rename_i addr v ahead _
      cases he
      refine ⟨rfl, Nat.le_succ _, ?_, ?_, by simp, by simp, ?_, ?_, fun _ => rfl, fun _ h => by cases h⟩
      · intro e he; cases he
        exact ⟨le_setKey th ahead, by unfold setKey; split <;> rfl,
          by unfold setKey; split <;> rfl, Nat.lt_succ_self _⟩
      · intro k' hk'; simp only [nextKey, hst] at hk'; cases hk'; exact lt_succ_key
      · intro hs e he'
        simp only [List.mem_append, List.mem_singleton] at he'
        rcases he' with he' | he'
        · exact Key.lt_trans (hs e he') lt_succ_key
        · cases he'
      · exact ⟨fun k h => hpl.last k h, fun _ _ h => by simp [hst] at h, fun _ _ _ h => by simp [hst] at h⟩
    · -- get
      rename_i addrs back _
      split at he
      · rename_i hb
        cases he
        refine ⟨rfl, Nat.le_succ _, by simp, ?_, ?_, by simp, ?_, ?_, fun _ => rfl, fun _ h => by cases h⟩
        · intro k' hk'; simp only [nextKey, hst, List.append_nil] at hk'; cases hk'; exact lt_succ_key
        · intro x hx; cases hx
          exact ⟨rfl, getKey_le th hb.1⟩
        · intro hs e he'
          simp only [List.mem_append, List.mem_singleton] at he'
          rcases he' with he' | he'
          · exact Key.lt_trans (hs e he') lt_succ_key
          · obtain ⟨_, _, hlt, _⟩ := get_some_mem he'.symm
            exact Key.lt_of_lt_of_le hlt (Key.le_trans (getKey_le th hb.1) (Key.le_of_lt lt_succ_key))
        · exact ⟨fun k h => hpl.last k h, fun _ _ h => by simp [hst] at h, fun _ _ _ h => by simp [hst] at h⟩
      · cases he
        refine ⟨rfl, Nat.le_refl _, by simp, ?_, by simp, by simp, fun hs => hs, ?_, fun _ => rfl, fun _ h => by cases h⟩
        · intro k' hk'; simp [nextKey] at hk'
        · exact ⟨fun k h => hpl.last k h, fun _ _ h => by simp at h, fun _ _ _ h => by simp at h⟩
    · -- sync: something of this moment, or it waits from its own key
      rename_i addrs _
      split at he
      · rename_i a ha
        cases he
        refine ⟨rfl, Nat.le_succ _, by simp, ?_, ?_, by simp, ?_, ?_, fun _ => rfl, fun _ h => by cases h⟩
        · intro k' hk'; simp only [nextKey, hst] at hk'; cases hk'
          exact lt_heard_key rfl rfl rfl rfl (Nat.lt_succ_self _)
        · intro x hx; cases hx; exact ⟨ha, Key.le_refl _⟩
        · intro hs e he'
          simp only [List.mem_append, List.mem_singleton, Option.some.injEq] at he'
          rcases he' with he' | rfl
          · exact Key.lt_trans (hs e he') (lt_heard_key rfl rfl rfl rfl (Nat.lt_succ_self _))
          · exact Key.lt_trans (missed_some_mem ha).2.2.1 (lt_heard_key rfl rfl rfl rfl (Nat.lt_succ_self _))
        · refine ⟨fun k h => ?_, fun _ _ h => by simp [hst] at h, fun _ _ _ h => by simp [hst] at h⟩
          simp only [roundAfter]
          split at h
          · rename_i hr
            cases h; rw [if_pos hr]; exact ⟨(missed_some_mem ha).2.1.2.1, rfl⟩
          · rename_i hr
            rw [if_neg hr]; exact hpl.last k h
      · rename_i ha
        cases he
        refine ⟨rfl, Nat.le_succ _, by simp, ?_, ?_, by simp, ?_, ?_, fun _ => rfl, fun _ h => by cases h⟩
        · intro k' hk'
          simp only [nextKey, Option.toList, List.append_nil, Option.map_eq_some_iff] at hk'
          obtain ⟨a, ha, rfl⟩ := hk'
          obtain ⟨_, _, hka, _⟩ := sync_some_mem ha
          exact wake_lt rfl (Nat.le_succ _) hka (Nat.lt_succ_self _)
        · intro x hx; cases hx; exact ⟨ha, Key.le_refl _⟩
        · intro hs e he'; exact Key.lt_trans (hs e he') lt_succ_key
        · refine ⟨fun k h => hpl.last k h, fun addrs' since h => ?_, fun _ _ _ h => by simp at h⟩
          simp only [Status.waiting.injEq] at h
          obtain ⟨_, rfl⟩ := h
          exact ⟨rfl, Nat.le_succ _⟩
    · -- sync with a time to give up at
      rename_i addrs till _
      split at he
      · cases he
        refine ⟨rfl, Nat.le_succ _, by simp, ?_, by simp, by simp, ?_, ?_, fun _ => rfl, fun _ h => by cases h⟩
        · intro k' hk'; simp only [nextKey, hst] at hk'; cases hk'; exact lt_succ_key
        · intro hs e he'
          simp only [List.mem_append, List.mem_singleton] at he'
          rcases he' with he' | he'
          · exact Key.lt_trans (hs e he') lt_succ_key
          · cases he'
        · exact ⟨fun k h => hpl.last k h, fun _ _ h => by simp [hst] at h, fun _ _ _ h => by simp [hst] at h⟩
      · rename_i htill
        have htill : th.time < till := Time.not_le.mp htill
        cases he
        refine ⟨rfl, Nat.le_succ _, by simp, ?_, by simp, by simp, ?_, ?_, fun _ => rfl, fun _ h => by cases h⟩
        · intro k' hk'
          simp only [nextKey, List.append_nil, Option.toList] at hk'
          obtain ⟨h1, h2⟩ := hpl.syncFrom
          split at hk'
          · rename_i a ha
            cases hk'
            obtain ⟨_, _, hka, _⟩ := sync_some_mem (cueBy_some ha).1
            exact wake_lt h1 h2 hka (Nat.lt_succ_self _)
          · cases hk'; exact Key.lt_of_time_lt htill
        · intro hs e he'; exact Key.lt_trans (hs e he') lt_succ_key
        · refine ⟨fun k h => hpl.last k h, fun _ _ h => by simp at h, fun addrs' since till' h => ?_⟩
          simp only [Status.waitingTill.injEq] at h
          obtain ⟨_, rfl, rfl⟩ := h
          exact ⟨hpl.syncFrom.1, hpl.syncFrom.2, htill⟩
    · -- sleep
      rename_i d _
      cases he
      have hlt : th.key < ({ th with seen := th.seen ++ [none], time := if d ≤ 0 then th.time else th.time + d, round := if d ≤ 0 then th.round else 0, n := th.n + 1, last := if d ≤ 0 then th.last else none, heard := if d ≤ 0 then th.heard else [], awaited := if d ≤ 0 then th.awaited else .nothing } : Thread V P).key := by
        by_cases hd : d ≤ 0
        · exact Key.lt_of_n_lt (by simp [key, hd]) (by simp [key, hd]) rfl rfl (Nat.lt_succ_self _)
        · exact Key.lt_of_time_lt (by simp only [key, if_neg hd]; time_arith)
      refine ⟨rfl, Nat.le_succ _, by simp, ?_, by simp, by simp, ?_, ?_, fun _ => rfl, fun _ h => by cases h⟩
      · intro k' hk'; simp only [nextKey, hst] at hk'; cases hk'; exact hlt
      · intro hs e he'
        simp only [List.mem_append, List.mem_singleton] at he'
        rcases he' with he' | he'
        · exact Key.lt_trans (hs e he') hlt
        · cases he'
      · refine ⟨fun k h => ?_, fun _ _ h => by simp [hst] at h, fun _ _ _ h => by simp [hst] at h⟩
        by_cases hd : d ≤ 0
        · simp only [if_pos hd] at h ⊢
          exact hpl.last k h
        · simp [hd] at h
    · -- spawn: it starts a thread below it
      rename_i prog _
      cases he
      refine ⟨rfl, Nat.le_succ _, by simp, ?_, by simp, by simp, ?_, ?_, by simp, ?_⟩
      · intro k' hk'; simp only [nextKey, hst] at hk'; cases hk'
        exact Key.lt_of_n_lt rfl rfl rfl rfl (Nat.lt_succ_self _)
      · intro hs e he'
        simp only [List.mem_append, List.mem_singleton] at he'
        rcases he' with he' | he'
        · exact Key.lt_trans (hs e he') (Key.lt_of_n_lt rfl rfl rfl rfl (Nat.lt_succ_self _))
        · cases he'
      · exact ⟨fun k h => hpl.last k h, fun _ _ h => by simp [hst] at h, fun _ _ _ h => by simp [hst] at h⟩
      · intro x hx; cases hx
        exact ⟨⟨prog, rfl⟩, rfl, Key.lt_of_round_lt rfl (Nat.lt_succ_self _), rfl⟩
    · -- stop
      cases he
      refine ⟨rfl, Nat.le_refl _, by simp, ?_, by simp, by simp, fun hs => hs, ?_, fun _ => rfl, fun _ h => by cases h⟩
      · intro k' hk'; simp [nextKey] at hk'
      · exact ⟨fun k h => hpl.last k h, fun _ _ h => by simp at h, fun _ _ _ h => by simp at h⟩
  · -- waiting with an answer: it wakes just after it
    rename_i addrs since hst
    simp only [hst, Option.map_eq_some_iff] at he hk
    obtain ⟨a, ha, rfl⟩ := hk
    obtain ⟨a', ha', he⟩ := he
    rw [ha] at ha'; cases ha'
    cases he
    obtain ⟨_, _, hsa, _⟩ := sync_some_mem ha
    obtain ⟨hwt, hwr⟩ := hpl.wait addrs since hst
    have hwake : th.key < ({ th with seen := th.seen ++ [some a], time := a.key.time, round := a.key.round + 1, n := th.n + 1, status := .running, last := some a.key, heard := (if a.key.time = th.time then th.heard else []) ++ [a.key], awaited := if a.key.time = th.time then th.awaited else addrs.pat } : Thread V P).key :=
      wake_lt hwt hwr hsa (Nat.lt_succ_self _)
    refine ⟨rfl, Nat.le_succ _, by simp, ?_, ?_, by simp, ?_, ?_, fun _ => rfl, fun _ h => by cases h⟩
    · intro k' hk'; simp only [nextKey] at hk'; cases hk'
      exact Key.lt_of_n_lt rfl rfl rfl rfl (Nat.lt_succ_self _)
    · intro x hx; cases hx
      exact ⟨ha, Key.le_of_lt (Key.lt_of_round_lt rfl (Nat.lt_succ_self _))⟩
    · intro hs e he'
      simp only [List.mem_append, List.mem_singleton, Option.some.injEq] at he'
      rcases he' with he' | rfl
      · exact Key.lt_trans (hs e he') hwake
      · exact Key.lt_of_round_lt rfl (Nat.lt_succ_self _)
    · refine ⟨fun k h => ?_, fun _ _ h => by simp at h, fun _ _ _ h => by simp at h⟩
      cases h; exact ⟨rfl, rfl⟩
  · -- waiting with a time to give up at: the cue, or the time
    rename_i addrs since till hst
    simp only [hst] at he
    obtain ⟨hwt, hwr, htill⟩ := hpl.waitTill addrs since till hst
    split at hk
    · rename_i a ha
      cases hk
      simp only [ha] at he
      cases he
      obtain ⟨hsync, _⟩ := cueBy_some ha
      obtain ⟨_, _, hsa, _⟩ := sync_some_mem hsync
      have hwake : th.key < ({ th with seen := th.seen ++ [some a], time := a.key.time, round := a.key.round + 1, n := th.n + 1, status := .running, last := some a.key, heard := if a.key.time = th.time then th.heard else [], awaited := if a.key.time = th.time then th.awaited else .nothing } : Thread V P).key :=
        wake_lt hwt hwr hsa (Nat.lt_succ_self _)
      refine ⟨rfl, Nat.le_succ _, by simp, ?_, ?_, by simp, ?_, ?_, fun _ => rfl, fun _ h => by cases h⟩
      · intro k' hk'; simp only [nextKey] at hk'; cases hk'
        exact Key.lt_of_n_lt rfl rfl rfl rfl (Nat.lt_succ_self _)
      · intro x hx; cases hx
        exact ⟨hsync, Key.le_of_lt (Key.lt_of_round_lt rfl (Nat.lt_succ_self _))⟩
      · intro hs e he'
        simp only [List.mem_append, List.mem_singleton, Option.some.injEq] at he'
        rcases he' with he' | rfl
        · exact Key.lt_trans (hs e he') hwake
        · exact Key.lt_of_round_lt rfl (Nat.lt_succ_self _)
      · refine ⟨fun k h => ?_, fun _ _ h => by simp at h, fun _ _ _ h => by simp at h⟩
        cases h; exact ⟨rfl, rfl⟩
    · rename_i ha
      cases hk
      simp only [ha] at he
      cases he
      have hwake : th.key < ({ th with seen := th.seen ++ [none], time := till, round := 0, n := th.n + 1, status := .running, last := none, heard := [], awaited := .nothing } : Thread V P).key :=
        Key.lt_of_time_lt htill
      refine ⟨rfl, Nat.le_succ _, by simp, ?_, ?_, by simp, ?_, ?_, fun _ => rfl, fun _ h => by cases h⟩
      · intro k' hk'; simp only [nextKey] at hk'; cases hk'
        exact Key.lt_of_n_lt rfl rfl rfl rfl (Nat.lt_succ_self _)
      · intro x hx; cases hx
        exact ⟨cueBy_none ha, Key.le_refl _⟩
      · intro hs e he'
        simp only [List.mem_append, List.mem_singleton] at he'
        rcases he' with he' | he'
        · exact Key.lt_trans (hs e he') hwake
        · cases he'
      · exact ⟨fun k h => by simp at h, fun _ _ h => by simp at h, fun _ _ _ h => by simp at h⟩
  · cases hk

end Thread

/-! ## One step keeps the invariant -/

namespace Sys

theorem next_spec {s : Sys V P} {th : Thread V P} {κ : Key} (h : s.next = some (th, κ)) :
    th ∈ s.threads ∧ th.nextKey s.store = some κ ∧
      ∀ th₂ ∈ s.threads, ∀ k₂, th₂.nextKey s.store = some k₂ → κ ≤ k₂ := by
  have h' : best (earlierBy (fun x : Thread V P × Key => x.2)) (fun _ => True) s.cands = some (th, κ) := h
  obtain ⟨hmem, _, hmin⟩ := best_isBest (earlierBy_beats (fun x : Thread V P × Key => x.2)) h'
  simp only [cands, List.mem_filterMap, Option.map_eq_some_iff] at hmem
  obtain ⟨th₀, hth₀, k₀, hk₀, heq⟩ := hmem
  cases heq
  refine ⟨hth₀, hk₀, fun th₂ hth₂ k₂ hk₂ => ?_⟩
  have : (th₂, k₂) ∈ s.cands := by
    simp only [cands, List.mem_filterMap, Option.map_eq_some_iff]
    exact ⟨th₂, hth₂, k₂, hk₂, rfl⟩
  exact Key.not_lt.mp (hmin _ this trivial)

theorem mem_replace {l : List (Thread V P)} {p : List Nat} {th' x : Thread V P}
    (h : x ∈ l.map fun y => if y.path = p then th' else y) : x = th' ∨ (x ∈ l ∧ x.path ≠ p) := by
  simp only [List.mem_map] at h
  obtain ⟨y, hy, rfl⟩ := h
  by_cases hp : y.path = p
  · left; simp [hp]
  · right; simp [hp, hy]

theorem paths_replace {l : List (Thread V P)} {p : List Nat} {th' : Thread V P} (hp : th'.path = p) :
    (l.map fun y => if y.path = p then th' else y).map (·.path) = l.map (·.path) := by
  rw [List.map_map]
  congr 1
  funext y
  simp only [Function.comp]
  split
  · rename_i h; rw [hp, h]
  · rfl

end Sys

theorem Kept.lt_next {s : Sys V P} {c : Option Key} {th : Thread V P} {κ : Key}
    (K : Kept s c) (h : s.next = some (th, κ)) : ∀ cc, c = some cc → cc < κ := by
  obtain ⟨hth, hk, _⟩ := Sys.next_spec h
  exact K.later th hth κ hk

/-- Who is in the thread list after an action. -/
theorem Sys.mem_after {l : List (Thread V P)} {p : List Nat} {th' : Thread V P} {ch : Option (Thread V P)} :
    ∀ x, x ∈ (l.map fun x => if x.path = p then th' else x) ++ ch.toList →
      x = th' ∨ (x ∈ l ∧ x.path ≠ p) ∨ ch = some x := by
  intro x hx
  rcases List.mem_append.mp hx with hx | hx
  · rcases Sys.mem_replace hx with h1 | h1
    · exact Or.inl h1
    · exact Or.inr (Or.inl h1)
  · right; right
    cases ch with
    | none => simp at hx
    | some y => simp at hx; rw [hx]

/-- The thread an action started, if it started one. -/
theorem Thread.Spec.child {th th' : Thread V P} {s : Store V} {κ : Key} {w r ch} (S : Thread.Spec th s κ th' w r ch) :
    ∀ x, ch = some x → x.path = th.path ++ [th.kids] ∧ x.kids = 0 ∧ x.seen = [] ∧
      x.status = .running ∧ th'.kids = th.kids + 1 ∧ κ < x.key ∧ w = none := by
  intro x hx
  obtain ⟨⟨prog, rfl⟩, hk1, hlt, hw⟩ := S.kid x hx
  exact ⟨rfl, rfl, rfl, rfl, hk1, hlt, hw⟩

theorem Thread.Spec.kids_le {th th' : Thread V P} {s : Store V} {κ : Key} {w r ch} (S : Thread.Spec th s κ th' w r ch) :
    th.kids ≤ th'.kids := by
  cases hc : ch with
  | none => rw [S.nokid hc]; exact Nat.le_refl _
  | some x => rw [(S.child x hc).2.2.2.2.1]; exact Nat.le_succ _

/-- The part of the invariant that is only about threads: their paths are
different, and none sits where another's next child would go. The store can
change under it, so it holds all through a live session. -/
structure Tree (s : Sys V P) : Prop where
  paths : (s.threads.map (·.path)).Nodup
  underT : ∀ x ∈ s.threads, ∀ th ∈ s.threads, ∀ j rest, x.path = th.path ++ j :: rest → j < th.kids
  placed : ∀ th ∈ s.threads, th.Placed

theorem Tree.act {s : Sys V P} {th : Thread V P} {κ : Key}
    (K : Tree s) (h : s.next = some (th, κ)) : Tree (s.act th) := by
  obtain ⟨hth, hk, _⟩ := Sys.next_spec h
  obtain ⟨th', w, r, ch, he⟩ := Thread.effect_isSome (lang := s.lang) (W := s.window) hk
  have S := Thread.effect_spec hk he (K.placed th hth)
  have hact : s.act th = { s with store := s.store ++ w.toList, reads := s.reads ++ r.toList, threads := (s.threads.map fun x => if x.path = th.path then th' else x) ++ ch.toList } := by
    simp [Sys.act, he]
  rw [hact]
  have hmem := Sys.mem_after (l := s.threads) (p := th.path) (th' := th') (ch := ch)
  have hkid := S.child
  have hkids := S.kids_le
  refine ⟨?_, ?_, ?_⟩
  · -- paths: the new thread's is not taken
    dsimp only
    rw [List.map_append, Sys.paths_replace S.path]
    cases hc : ch with
    | none => simpa using K.paths
    | some x =>
      have hxp := (hkid x hc).1
      rw [List.nodup_append]
      refine ⟨K.paths, by simp, ?_⟩
      intro a ha b hb hab
      simp only [Option.toList, List.map_cons, List.map_nil, List.mem_singleton] at hb
      subst hb
      obtain ⟨y, hy, rfl⟩ := List.mem_map.mp ha
      have := K.underT y hy th hth th.kids [] (by rw [hab, hxp])
      exact Nat.lt_irrefl _ this
  · -- no thread is where a thread's next child would go
    intro x hx y hy j rest hxy
    simp only at hx hy
    rcases hmem y hy with rfl | ⟨hy', hne⟩ | hcy
    · -- below the acting thread: its count only grew
      rcases hmem x hx with rfl | ⟨hx', _⟩ | hcx
      · exact absurd hxy (path_ne_ext _ _ _)
      · exact Nat.lt_of_lt_of_le (K.underT x hx' th hth j rest (by rw [hxy, S.path])) hkids
      · obtain ⟨hxp, _, _, _, hk1, _, _⟩ := hkid x hcx
        rw [hxp, S.path] at hxy
        have h2 := List.append_cancel_left hxy
        simp only [List.cons.injEq] at h2
        rw [hk1, ← h2.1]; exact Nat.lt_succ_self _
    · -- below another thread that was there
      rcases hmem x hx with rfl | ⟨hx', _⟩ | hcx
      · exact K.underT th hth y hy' j rest (by rw [← S.path]; exact hxy)
      · exact K.underT x hx' y hy' j rest hxy
      · have hxp := (hkid x hcx).1
        rw [hxp] at hxy
        rcases path_ext_cases hxy with ⟨hq, _⟩ | ⟨rest', hp'⟩
        · exact absurd hq hne
        · exact K.underT th hth y hy' j rest' hp'
    · -- below the new thread: nothing is
      obtain ⟨hyp, _, _, _, _, _, _⟩ := hkid y hcy
      exfalso
      rw [hyp, List.append_assoc, List.singleton_append] at hxy
      rcases hmem x hx with rfl | ⟨hx', _⟩ | hcx
      · rw [S.path] at hxy; exact path_ne_ext _ _ _ hxy
      · exact Nat.lt_irrefl _ (K.underT x hx' th hth th.kids (j :: rest) hxy)
      · rw [hcy] at hcx
        cases hcx
        rw [hyp] at hxy
        have := List.append_cancel_left hxy
        simp at this
  · -- every thread looks for cues from its own moment
    intro th₂ hth₂
    simp only at hth₂
    rcases hmem th₂ hth₂ with rfl | ⟨hth₂, _⟩ | hc
    · exact S.placed
    · exact K.placed th₂ hth₂
    · obtain ⟨⟨prog, rfl⟩, _⟩ := S.kid th₂ hc
      exact ⟨fun k h => by simp [Thread.child] at h, fun _ _ h => by simp [Thread.child] at h, fun _ _ _ h => by simp [Thread.child] at h⟩

theorem Kept.step {s : Sys V P} {c : Option Key} {th : Thread V P} {κ : Key}
    (K : Kept s c) (h : s.next = some (th, κ)) : Kept (s.act th) (some κ) := by
  obtain ⟨hth, hk, hmin⟩ := Sys.next_spec h
  have hcκ := K.lt_next h
  obtain ⟨th', w, r, ch, he⟩ := Thread.effect_isSome (lang := s.lang) (W := s.window) hk
  have S := Thread.effect_spec hk he (K.placed th hth)
  have hκ := Thread.nextKey_step hk
  have hact : s.act th = { s with store := s.store ++ w.toList, reads := s.reads ++ r.toList, threads := (s.threads.map fun x => if x.path = th.path then th' else x) ++ ch.toList } := by
    simp [Sys.act, he]
  have T : Tree (s.act th) := Tree.act ⟨K.paths, K.underT, K.placed⟩ h
  rw [hact] at T ⊢
  -- the new store's keys are unique
  have hkeys : KeysUnique (s.store ++ w.toList) := by
    cases hw : w with
    | none => simpa using K.keys
    | some e =>
      obtain ⟨_, hth_e, hn_e, _⟩ := S.write e hw
      unfold KeysUnique
      rw [List.map_append, List.nodup_append]
      refine ⟨K.keys, by simp, ?_⟩
      intro a ha b hb
      simp only [Option.toList, List.map_cons, List.map_nil, List.mem_singleton] at hb
      subst hb
      simp only [List.mem_map] at ha
      obtain ⟨e₀, he₀, rfl⟩ := ha
      intro heq
      have := K.fresh e₀ he₀ th hth (by rw [heq]; exact hth_e)
      rw [heq, hn_e] at this
      exact Nat.lt_irrefl _ this
  -- what the new entry is like, if there is one
  have hnew : ∀ e ∈ w.toList, κ ≤ e.key := by
    intro e he'
    cases hw : w with
    | none => simp [hw] at he'
    | some e₀ =>
      simp [hw] at he'; subst he'
      exact (S.write _ hw).1
  -- who is in the new thread list, and the thread it started
  have hmem := Sys.mem_after (l := s.threads) (p := th.path) (th' := th') (ch := ch)
  have hkid := S.child
  have hkids := S.kids_le
  refine ⟨?_, hkeys, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
  · exact T.paths
  · -- fresh
    intro e he' th₂ hth₂ hpath
    simp only at hth₂ he'
    rcases hmem th₂ hth₂ with rfl | ⟨hth₂, hne⟩ | hc
    · rcases List.mem_append.mp he' with he' | he'
      · exact Nat.lt_of_lt_of_le (K.fresh e he' th hth (by rw [hpath, S.path])) S.n_le
      · cases hw : w with
        | none => simp [hw] at he'
        | some e₀ =>
          simp [hw] at he'; subst he'
          obtain ⟨_, _, hn_e, hlt⟩ := S.write _ hw
          rw [hn_e]; exact hlt
    · rcases List.mem_append.mp he' with he' | he'
      · exact K.fresh e he' th₂ hth₂ hpath
      · cases hw : w with
        | none => simp [hw] at he'
        | some e₀ =>
          simp [hw] at he'; subst he'
          obtain ⟨_, hth_e, _, _⟩ := S.write _ hw
          exact absurd (hpath.symm.trans hth_e) hne
    · obtain ⟨hxp, _, _, _, _, _, hw⟩ := hkid th₂ hc
      rw [hw] at he'
      simp only [Option.toList, List.append_nil] at he'
      have := K.underS e he' th hth th.kids [] (by rw [hpath, hxp])
      exact absurd this (Nat.lt_irrefl _)
  · exact T.underT
  · -- no entry is where a thread's next child would go
    intro e he' y hy j rest hey
    simp only at he' hy
    rcases List.mem_append.mp he' with he' | he'
    · rcases hmem y hy with rfl | ⟨hy, _⟩ | hcy
      · exact Nat.lt_of_lt_of_le (K.underS e he' th hth j rest (by rw [hey, S.path])) hkids
      · exact K.underS e he' y hy j rest hey
      · have hyp := (hkid y hcy).1
        rw [hyp, List.append_assoc, List.singleton_append] at hey
        exact absurd (K.underS e he' th hth th.kids (j :: rest) hey) (Nat.lt_irrefl _)
    · cases hw : w with
      | none => simp [hw] at he'
      | some e₀ =>
        simp [hw] at he'; subst he'
        obtain ⟨_, hth_e, _, _⟩ := S.write _ hw
        rw [hth_e] at hey
        rcases hmem y hy with rfl | ⟨hy, _⟩ | hcy
        · rw [S.path] at hey; exact absurd hey (path_ne_ext _ _ _)
        · exact K.underT th hth y hy j rest hey
        · have := (hkid y hcy).2.2.2.2.2.2
          rw [hw] at this; cases this
  · -- every read still holds
    intro x hx
    simp only at hx ⊢
    rcases List.mem_append.mp hx with hx | hx
    · obtain ⟨cc, hc, hdep⟩ := K.dep x hx
      have hdκ : x.dep < κ := Key.lt_of_le_of_lt hdep (hcκ cc hc)
      have hold := K.reads x hx
      cases x with
      | get addrs k ans =>
        simp only [Read.Holds] at hold ⊢
        simp only [Read.dep] at hdκ
        rw [get_append_future hkeys (fun e he' => Key.not_lt.mpr
          (Key.le_trans (Key.le_of_lt hdκ) (hnew e he'))), hold]
      | missed want heard k ans =>
        simp only [Read.Holds] at hold ⊢
        simp only [Read.dep] at hdκ
        rw [missed_append_future hkeys (fun e he' => Key.not_lt.mpr
          (Key.le_trans (Key.le_of_lt hdκ) (hnew e he'))), hold]
      | sync addrs since ans =>
        simp only [Read.Holds] at hold ⊢
        simp only [Read.dep] at hdκ
        exact sync_append_after hkeys hold (fun e he' => Key.lt_of_lt_of_le hdκ (hnew e he'))
      | quiet addrs since k =>
        simp only [Read.Holds] at hold ⊢
        simp only [Read.dep] at hdκ
        intro a ha
        obtain ⟨haS, haa, hak, _⟩ := sync_some_mem ha
        rcases List.mem_append.mp haS with h | h
        · cases hs : sync s.store addrs since with
          | none => exact absurd hak (sync_eq_none_iff.mp hs a h haa)
          | some b =>
            have h1 := hold b hs
            have h2 := Key.time_le_of_le ((sync_some_mem hs).2.2.2 a h haa hak)
            time_arith
        · exact Key.time_le_of_lt (Key.lt_of_lt_of_le hdκ (hnew a h))
    · cases hr : r with
      | none => simp [hr] at hx
      | some x₀ =>
        simp [hr] at hx; subst hx
        have hw : w = none := by
          cases hw' : w with
          | none => rfl
          | some e => exact absurd (S.one (by simp [hw'])) (by simp [hr])
        rw [hw]; simpa using (S.read _ hr).1
  · -- every read's key is at or before this step's
    intro x hx
    simp only at hx
    rcases List.mem_append.mp hx with hx | hx
    · obtain ⟨cc, hc, hdep⟩ := K.dep x hx
      exact ⟨κ, rfl, Key.le_of_lt (Key.lt_of_le_of_lt hdep (hcκ cc hc))⟩
    · cases hr : r with
      | none => simp [hr] at hx
      | some x₀ =>
        simp [hr] at hx; subst hx
        exact ⟨κ, rfl, (S.read _ hr).2⟩
  · -- every thread that can act next is after this step
    intro th₂ hth₂ k₂ hk₂ cc hcc
    cases hcc
    simp only at hth₂ hk₂
    rcases hmem th₂ hth₂ with rfl | ⟨hth₂, hne⟩ | hc
    · exact S.later k₂ hk₂
    · -- another thread: same next key as before, or just after the new entry
      have hold : ∀ k, th₂.nextKey s.store = some k → κ < k := by
        intro k hk'
        rcases Key.le_iff_lt_or_eq.mp (hmin th₂ hth₂ k hk') with hlt | heq
        · exact hlt
        · have h1 := Thread.nextKey_step hk'
          rw [← heq, hκ] at h1
          exact absurd (congrArg Step.thread h1).symm hne
      cases hw : w with
      | none => simp [hw] at hk₂; exact hold k₂ hk₂
      | some e =>
        rw [hw] at hkeys hnew hk₂
        unfold Thread.nextKey at hk₂
        split at hk₂
        · rename_i hst
          exact hold k₂ (by simp [Thread.nextKey, hst] at hk₂ ⊢; exact hk₂)
        · rename_i addrs since hst
          simp only [Option.toList, Option.map_eq_some_iff] at hk₂
          obtain ⟨a, ha, rfl⟩ := hk₂
          rcases sync_append_one hkeys ha with rfl | ha'
          · exact Key.lt_of_le_of_lt (hnew a (by simp)) (Key.lt_of_round_lt rfl (Nat.lt_succ_self _))
          · exact hold _ (by simp [Thread.nextKey, hst, ha'])
        · rename_i addrs since till hst
          simp only [Option.toList] at hk₂
          rcases cueBy_append_one (addrs := addrs) (k := since) (till := till) hkeys with hc | hc
          · simp only [hc] at hk₂; cases hk₂
            exact Key.lt_of_le_of_lt (hnew e (by simp)) (Key.lt_of_round_lt rfl (Nat.lt_succ_self _))
          · rw [hc] at hk₂
            exact hold _ (by simp only [Thread.nextKey, hst]; exact hk₂)
        · cases hk₂
    · -- the new thread: after the step that started it
      obtain ⟨_, _, _, hst, _, hlt, _⟩ := hkid th₂ hc
      simp only [Thread.nextKey, hst] at hk₂
      cases hk₂; exact hlt
  · -- no thread holds an entry it saw that is not before its key
    intro th₂ hth₂ e he'
    simp only at hth₂
    rcases hmem th₂ hth₂ with rfl | ⟨hth₂, _⟩ | hc
    · exact S.seen (K.seen th hth) e he'
    · exact K.seen th₂ hth₂ e he'
    · obtain ⟨_, _, hs, _⟩ := hkid th₂ hc
      rw [hs] at he'; cases he'
  · exact T.placed

theorem Kept.run {s s' : Sys V P} {c : Option Key} {ks : List Key} (K : Kept s c) (hr : Run s ks s') :
    (∃ c', Kept s' c') ∧ ks.Pairwise (· < ·) ∧ ∀ k ∈ ks, ∀ cc, c = some cc → cc < k := by
  induction hr generalizing c with
  | nil => exact ⟨⟨c, K⟩, List.Pairwise.nil, by simp⟩
  | cons ht _ ih =>
    cases ht with
    | mk hn =>
      have hlt := K.lt_next hn
      obtain ⟨hk', hpw, hall⟩ := ih (K.step hn)
      refine ⟨hk', List.pairwise_cons.mpr ⟨fun k hk => hall k hk _ rfl, hpw⟩, ?_⟩
      intro k hk cc hcc
      rcases List.mem_cons.mp hk with rfl | hk
      · exact hlt cc hcc
      · exact Key.lt_trans (hlt cc hcc) (hall k hk _ rfl)

/-! ## Theorem 2: soundness of the reference -/

/-- Every step happens at a later key than the one before it. -/
theorem run_keys_increase {s s' : Sys V P} {ks : List Key} (hw : s.WellFormed) (hr : Run s ks s') :
    ks.Pairwise (· < ·) :=
  (hw.inv.run hr).2.1

/-- Every answer a thread got is still the answer that read gives at the
end: no write ever lands where it would change a read already made. -/
theorem reads_final {s s' : Sys V P} {ks : List Key} (hw : s.WellFormed) (hr : Run s ks s') :
    ∀ r ∈ s'.reads, r.Holds s'.store := by
  obtain ⟨⟨c', K⟩, _⟩ := hw.inv.run hr
  exact K.reads

/-- No thread holds an entry it saw that is not before its own key: an
effect never comes before its cause. The old `sync` broke this
(`Before`: sync before cue). -/
theorem seen_before_key {s s' : Sys V P} {ks : List Key} (hw : s.WellFormed) (hr : Run s ks s') :
    ∀ th ∈ s'.threads, ∀ e, some e ∈ th.seen → e.key < th.key := by
  obtain ⟨⟨c', K⟩, _⟩ := hw.inv.run hr
  exact K.seen

/-- The scheduler never gives two entries the same key. -/
theorem keys_unique {s s' : Sys V P} {ks : List Key} (hw : s.WellFormed) (hr : Run s ks s') :
    KeysUnique s'.store := by
  obtain ⟨⟨c', K⟩, _⟩ := hw.inv.run hr
  exact K.keys

/-! Which axioms the soundness theorems rest on: Lean's three standard ones,
and no `sorry`. -/
#print axioms run_keys_increase
#print axioms reads_final
#print axioms seen_before_key
#print axioms keys_unique
