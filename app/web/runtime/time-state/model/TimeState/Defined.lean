-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Once

/-
# After a `defonce`, the function is there

Once a thread is past a `defonce :foo`, `foo` is defined for it: a call on the
next line, or any line after, finds something (`there_on_the_next_line`). That is
so whether it ran the block itself, waited while another thread did, or came along
later, and with `override: true` too.
-/

namespace Lang
open Store

/-- What a thread is past, having done `i` and found `o`. A `defonce` inside its
own block is skipped, and doesn't count. -/
def Instr.past : Instr → Option (Entry Val) → Option String
  | .defonce nm _ _, some _ => some nm
  | .onceDone nm _, _ => some nm
  | _, _ => none

/-- The `defonce`s a thread is past. -/
def passed : Option (String × Val) → List Instr → Seen Val → List String
  | some _, todo, _ :: seen => passed none todo seen
  | none, i :: rest, o :: seen => (i.past o).toList ++ passed (i.claims o) (i.next o rest) seen
  | _, _, _ => []

@[simp] theorem passed_nil (c : Option (String × Val)) (todo : List Instr) : passed c todo [] = [] := by
  cases c <;> cases todo <;> rfl

/-- One more thing done: it is past no more than before, or it found the
function, or it has just defined it. -/
theorem passed_snoc {nm : String} {o : Option (Entry Val)} : ∀ (seen : Seen Val) (c : Option (String × Val)) (todo : List Instr),
    nm ∈ passed c todo (seen ++ [o]) → nm ∈ passed c todo seen ∨
      (walk c todo seen = .get (Ask.of [defAddr nm]) 0 ∧ o ≠ none) ∨ ∃ r, walk c todo seen = .set (defAddr nm) (.body r) 0 := by
  intro seen
  induction seen with
  | nil =>
    intro c todo h
    cases c with
    | some _ => simp only [List.nil_append, passed, passed_nil] at h; cases h
    | none => cases todo with
      | nil => simp [passed] at h
      | cons i rest =>
        simp only [List.nil_append, passed, passed_nil, List.append_nil, Option.mem_toList] at h
        right
        cases i <;> simp only [Instr.past, reduceCtorEq] at h
        · cases o with
          | none => cases h
          | some e => cases h; exact Or.inl ⟨rfl, by simp⟩
        · cases h; exact Or.inr ⟨_, rfl⟩
  | cons x seen ih =>
    intro c todo h
    cases c with
    | some _ => exact ih none todo h
    | none => cases todo with
      | nil => simp [passed] at h
      | cons i rest =>
        simp only [List.cons_append, passed, List.mem_append] at h ⊢
        rcases h with h | h
        · exact Or.inl (Or.inl h)
        · rcases ih _ _ h with h | h
          · exact Or.inl (Or.inr h)
          · exact Or.inr h

/-- Something at `a` that a `get` of the language sees, from key `k`. -/
def Shows (s : Store Val) (a : Addr) (k : Key) : Prop :=
  ∃ e ∈ s, e.addr = a ∧ e.key < k ∧ (e.key.step.thread = k.step.thread ∨ e.key.time ≠ k.time ∨ e.key.round ≠ k.round ∨
    e.key.step.prio.level < k.step.prio.level)

/-- What a thread can see it goes on seeing. -/
theorem Shows.later {s : Store Val} {a : Addr} {k k' : Key} (h : Shows s a k) (hk : k ≤ k') (ht : k'.step.thread = k.step.thread)
    (hp : k'.step.prio = k.step.prio) : Shows s a k' := by
  obtain ⟨e, he, ha, hlt, hs⟩ := h
  refine ⟨e, he, ha, Key.lt_of_lt_of_le hlt hk, ?_⟩
  rw [ht, hp]
  rcases hs with h | h | h | h
  · exact Or.inl h
  · by_cases h' : e.key.time = k'.time
    · exact absurd (Time.le_antisymm (Key.time_le_of_lt hlt) (h' ▸ Key.time_le_of_le hk)) h
    · exact Or.inr (Or.inl h')
  · by_cases h' : e.key.time = k'.time
    · refine Or.inr (Or.inr (Or.inl fun h'' => h ?_))
      have h1 : e.key.time = k.time := Time.le_antisymm (Key.time_le_of_lt hlt) (h' ▸ Key.time_le_of_le hk)
      refine Nat.le_antisymm (Key.round_le_of_lt hlt h1) ?_
      rw [h'']
      rcases Key.le_iff_lt_or_eq.mp hk with x | x
      · exact Key.round_le_of_lt x (h1.symm.trans h')
      · rw [x]; exact Nat.le_refl _
    · exact Or.inr (Or.inl h')
  · exact Or.inr (Or.inr (Or.inr h))

theorem Shows.grow {s s' : Store Val} {a : Addr} {k : Key} (h : Shows s a k) (hs : ∀ e ∈ s, e ∈ s') : Shows s' a k := by
  obtain ⟨e, he, h⟩ := h; exact ⟨e, hs e he, h⟩

/-- And so a `get` of the language finds something. -/
theorem Shows.found {s : Store Val} {a : Addr} {th : Thread Val (List Instr)} (W : Rat) (h : Shows s a th.key) :
    ∃ e, s.get (th.look W (Ask.of [a])) th.key = some e ∧ e.addr = a := by
  cases hg : s.get (th.look W (Ask.of [a])) th.key with
  | some e =>
    have := (get_some_mem hg).2.1.1.1
    exact ⟨e, rfl, by simpa [Thread.look, Ask.of] using this⟩
  | none =>
    obtain ⟨e, he, ha, hlt, hs⟩ := h
    refine absurd hlt (get_eq_none_iff.mp hg e he ⟨by simp [Thread.look, Ask.of, ha], ?_⟩ (by simp [Thread.look, Ask.of, Look.Passes]))
    simp only [Thread.look, Ask.of, ite_true, Option.some.injEq]
    exact Or.inr (hs.imp_left fun h => h.symm)

/-- Everything a thread is past, it can call. -/
def Ready (s : Sys Val (List Instr)) : Prop :=
  ∀ th ∈ s.threads, ∀ nm ∈ passed none th.prog th.seen, Shows s.store (defAddr nm) th.key

theorem key_le {th th' : Thread Val (List Instr)} (ht : th.time ≤ th'.time) (hr : th.time = th'.time → th.round ≤ th'.round)
    (hp : th'.prio = th.prio) (hq : th'.path = th.path) (hn : th.n ≤ th'.n) : th.key ≤ th'.key := by
  rw [Key.le_iff_lt_or_eq]
  rcases Time.lt_or_eq_of_le ht with h | h
  · exact Or.inl (Key.lt_of_time_lt h)
  · rcases Nat.lt_or_eq_of_le (hr h) with h' | h'
    · exact Or.inl (Key.lt_of_round_lt h h')
    · rcases Nat.lt_or_eq_of_le hn with h'' | h''
      · exact Or.inl (Key.lt_of_n_lt h h' hp.symm hq.symm h'')
      · right; simp only [Thread.key, Thread.step, h, h', hp, hq, h'']

/-- What one action does, as far as this goes. -/
theorem effect_past {th th' : Thread Val (List Instr)} {s : Store Val} {W : Rat} {κ : Key} {w r ch}
    (hw : ∀ w since, th.status = .waiting w since → ∃ p, eval th.prog th.seen = .sync p)
    (hn : ∀ w since till, th.status ≠ .waitingTill w since till) (hpl : th.Placed) (hk : th.nextKey s = some κ)
    (he : th.effect (fun _ => eval) s W = some (th', w, r, ch)) :
    th'.prog = th.prog ∧ th'.path = th.path ∧ th'.prio = th.prio ∧ th.key ≤ th'.key ∧
    (th'.seen = th.seen ∨ ∃ o, th'.seen = th.seen ++ [o] ∧ th.key < th'.key ∧
      (∀ a, eval th.prog th.seen = .get (Ask.of [a]) 0 → o = s.get (th.look W (Ask.of [a])) th.key) ∧
      (∀ a v, eval th.prog th.seen = .set a v 0 → w = some ⟨a, th.key, v⟩)) := by
  unfold Thread.nextKey at hk
  unfold Thread.effect at he
  split at he
  · rename_i want since hst
    obtain ⟨p, hp⟩ := hw _ _ hst
    simp only [Option.map_eq_some_iff] at he
    obtain ⟨a, ha, he⟩ := he
    cases he
    obtain ⟨hwt, hwr⟩ := hpl.wait want since hst
    have := Thread.wake_lt hwt hwr (sync_some_mem ha).2.2.1 (Nat.lt_succ_self th.n)
    exact ⟨rfl, rfl, rfl, Key.le_of_lt this, .inr ⟨_, rfl, this, fun a h => (by rw [hp] at h; cases h), fun a v h => (by rw [hp] at h; cases h)⟩⟩
  · rename_i hst; exact absurd hst (hn _ _ _)
  · simp only at he
    have up : ∀ {x : Thread Val (List Instr)}, x.time = th.time → x.round = th.round → x.prio = th.prio → x.path = th.path →
        x.n = th.n + 1 → th.key < x.key := fun h1 h2 h3 h4 h5 =>
      Key.lt_of_n_lt h1.symm h2.symm h3.symm h4.symm (by show th.n < _; simp only [Thread.key, Thread.step, h5]; exact Nat.lt_succ_self _)
    cases hact : eval th.prog th.seen with
    | get q back =>
      simp only [hact] at he
      split at he <;> cases he
      · refine ⟨rfl, rfl, rfl, Key.le_of_lt (up rfl rfl rfl rfl rfl), .inr ⟨_, rfl, up rfl rfl rfl rfl rfl, fun a h => ?_, fun a v h => by cases h⟩⟩
        cases h
        have : th.getKey 0 = th.key := by unfold Thread.getKey Thread.key; congr 1; time_arith
        rw [this]
      · exact ⟨rfl, rfl, rfl, Key.le_refl _, .inl rfl⟩
    | sync q =>
      simp only [hact] at he
      split at he <;> cases he
      · refine ⟨rfl, rfl, rfl, Key.le_of_lt ?_, .inr ⟨_, rfl, ?_, fun a h => (by cases h), fun a v h => by cases h⟩⟩ <;>
          exact Thread.lt_heard_key rfl rfl rfl rfl (Nat.lt_succ_self _)
      · exact ⟨rfl, rfl, rfl, Key.le_of_lt (up rfl rfl rfl rfl rfl), .inl rfl⟩
    | syncTill q t => exact absurd hact (no_till _ _ _ _)
    | stop => simp only [hact] at he; cases he; exact ⟨rfl, rfl, rfl, Key.le_refl _, .inl rfl⟩
    | set q v ahead =>
      simp only [hact] at he; cases he
      refine ⟨rfl, rfl, rfl, Key.le_of_lt (up rfl rfl rfl rfl rfl), .inr ⟨_, rfl, up rfl rfl rfl rfl rfl, fun a h => (by cases h), fun a v h => ?_⟩⟩
      cases h; simp [Thread.setKey]
    | sleep d =>
      simp only [hact] at he; cases he
      have h : ∀ x : Thread Val (List Instr), x.time = (if d ≤ 0 then th.time else th.time + d) → x.round = (if d ≤ 0 then th.round else 0) →
          x.prio = th.prio → x.path = th.path → x.n = th.n + 1 → th.key < x.key := fun x h1 h2 h3 h4 h5 => by
        by_cases hd : d ≤ 0
        · exact up (by simpa [hd] using h1) (by simpa [hd] using h2) h3 h4 h5
        · refine Key.lt_of_time_lt ?_
          rw [ite_eq_right hd] at h1
          show th.time < x.time
          rw [h1]; time_arith
      refine ⟨rfl, rfl, rfl, Key.le_of_lt ?_, .inr ⟨_, rfl, ?_, fun a h => (by cases h), fun a v h => by cases h⟩⟩ <;>
        exact h _ rfl rfl rfl rfl rfl
    | spawn q =>
      simp only [hact] at he; cases he
      exact ⟨rfl, rfl, rfl, Key.le_of_lt (up rfl rfl rfl rfl rfl), .inr ⟨_, rfl, up rfl rfl rfl rfl rfl, fun a h => (by cases h), fun a v h => by cases h⟩⟩
  · cases he

theorem Ready.act {s : Sys Val (List Instr)} {c : Option Key} (K : Kept s c) (H : Honest s) (R : Ready s) (hl : s.lang = fun _ => eval)
    {th : Thread Val (List Instr)} {κ : Key} (hn : s.next = some (th, κ)) : Ready (s.act th) := by
  obtain ⟨hth, hk, _⟩ := Sys.next_spec hn
  obtain ⟨th', w, r, ch, he⟩ := Thread.effect_isSome (lang := s.lang) (W := s.window) hk
  have S := Thread.effect_spec hk he (K.placed th hth)
  rw [Sys.act_eq he]
  rw [hl] at he
  obtain ⟨h1, h2, h3, h4, h5⟩ := effect_past (H.waits th hth) (H.never th hth) (K.placed th hth) hk he
  have mem := Sys.mem_after (l := s.threads) (p := th.path) (th' := th') (ch := ch)
  have grow : ∀ e ∈ s.store, e ∈ s.store ++ w.toList := fun e he => List.mem_append_left _ he
  intro x hx nm hnm
  rcases mem x hx with rfl | ⟨hx, _⟩ | hc
  · have old : nm ∈ passed none th.prog th.seen → Shows (s.store ++ w.toList) (defAddr nm) x.key := fun h =>
      ((R th hth nm h).later h4 (by simp only [Thread.key, Thread.step, h2]) (by simp only [Thread.key, Thread.step, h3])).grow grow
    rcases h5 with h5 | ⟨o, h5, hlt, hg, hs⟩
    · rw [h1, h5] at hnm; exact old hnm
    · rw [h1, h5] at hnm
      rcases passed_snoc _ _ _ hnm with h | ⟨h, ho⟩ | ⟨b, h⟩
      · exact old h
      · -- it found it
        have := hg _ h
        cases o with
        | none => exact absurd rfl ho
        | some e =>
          obtain ⟨he1, ⟨he2, _⟩, he3, _⟩ := get_some_mem this.symm
          have : Shows s.store (defAddr nm) th.key := by
            refine ⟨e, he1, by simpa [Thread.look, Ask.of] using he2.1, he3, ?_⟩
            have := he2.2
            simp only [Thread.look, Ask.of, ite_true, reduceCtorEq, Option.some.injEq, false_or] at this
            exact this.imp_left Eq.symm
          exact (this.later h4 (by simp only [Thread.key, Thread.step, h2]) (by simp only [Thread.key, Thread.step, h3])).grow grow
      · -- it defined it
        have := hs _ _ h
        subst this
        exact ⟨_, List.mem_append_right _ (List.mem_singleton.mpr rfl), rfl, hlt, .inl h2.symm⟩
  · exact (R x hx nm hnm).grow grow
  · rw [(S.child x hc).2.2.1] at hnm; simp at hnm

theorem Ready.run {u : Time} {s s' : Sys Val (List Instr)} (hr : RunsTo u s s') : ∀ {c : Option Key}, Kept s c →
    Honest s → Ready s → s.lang = (fun _ => eval) → Ready s' := by
  induction hr with
  | done _ => exact fun _ _ R _ => R
  | step hs _ ih =>
    intro c K H R hl
    obtain ⟨th, κ, hn, _, rfl⟩ := Sys.step?_eq_some hs
    exact ih (K.step hn) (H.act K hl hn) (R.act K H hl hn) (by rw [(Sys.act_lang _ _).1, hl])

/-- **After a `defonce`, the function is there.** In any run, take any thread that
is past a `defonce :foo`, or one with `override: true`: on the next line, or any
after that. A `get` where `foo` is defined finds something, so a call of `foo`
runs. It doesn't matter who ran the block or when, or what else is going on. -/
theorem there_on_the_next_line {u : Time} {s s' : Sys Val (List Instr)} (hw : s.WellFormed) (hl : s.lang = fun _ => eval)
    (hr : RunsTo u s s') (h0 : ∀ th ∈ s.threads, th.seen = [] ∧ th.status = .running) (hs : ∀ e ∈ s.store, ¬ e.val.Begins)
    {th : Thread Val (List Instr)} (hth : th ∈ s'.threads) {nm : String} (hp : nm ∈ passed none th.prog th.seen) :
    ∃ e, s'.store.get (th.look s'.window (Ask.of [defAddr nm])) th.key = some e ∧ e.addr = defAddr nm :=
  (Ready.run hr hw.inv (Honest.fresh h0 hs) (fun x hx nm h => by rw [(h0 x hx).1] at h; simp at h) hl th hth nm hp).found _

#print axioms there_on_the_next_line

end Lang
