-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Promise
import TimeState.Fail

/-
# Threads killed while others wait for promises

`Fail.lean` has threads that die, and `Promise.lean` has changes that come late.
This has both at once. Someone stops a thread from outside, at any moment, whether
it is asleep or waiting for something. It is gone at once: nobody waits for it, or
for anything it was waiting for.

`killed_is_stopped`: the session is then the one where that thread stopped by
itself, after as many actions, with every change there from the start. If it was
waiting for something, it stopped instead of beginning to wait. Nobody else can
tell, as beginning to wait writes nothing.

In the proof the two sessions go side by side. A thread killed in its sleep still
has to come to its turn in the other one, only to stop there. `flush` lets those go
by before anything later happens.
-/

set_option linter.unusedVariables false
set_option linter.unusedSectionVars false

variable {V P : Type}

open Store

/-- It is in a `sync`, or asleep until something changes. -/
def Thread.Hangs (th : Thread V P) : Prop := match th.status with
  | .waiting _ _ | .waitingTill _ _ _ => True
  | _ => False

/-- It has stopped, been killed or had an error. -/
def Thread.Over (th : Thread V P) : Prop := match th.status with
  | .stopped | .failed => True
  | _ => False

/-- The thread at `path` is killed. -/
def Sys.kill (s : Sys V P) (path : List Nat) : Sys V P :=
  { s with threads := s.threads.map fun x => if x.path = path then { x with status := .stopped } else x }

/-- `Promised`, with threads killed along the way. `fs` is who, and how much each
had seen. -/
inductive Killing (s₀ : Sys V P) : Promises → Option Key → Time → Store V → List Failure → Sys V P → Prop
  | start {pr : Promises} {R} : (∀ th ∈ s₀.threads, R ≤ th.time) → Killing s₀ pr none R [] [] s₀
  | step {pr c R E fs s th κ} : Killing s₀ pr c R E fs s → s.next = some (th, κ) → s.May pr th κ →
      Killing s₀ pr (some κ) R E fs (s.act th)
  | change {pr c R E fs s} {es : Store V} : Killing s₀ pr c R E fs s → (∀ e ∈ es, ∃ p, pr e.addr = some p ∧ p ≤ e.key.time) →
      Killing s₀ pr c R (E ++ es) fs { s with store := s.store ++ es }
  | promise {pr c R E fs s} {pr' : Promises} : Killing s₀ pr c R E fs s →
      (∀ a p', pr' a = some p' → (∃ p, pr a = some p ∧ p ≤ p') ∨ (R ≤ p' ∧ ∀ cc, c = some cc → cc.time < p')) →
      Killing s₀ pr' c R E fs s
  | reach {pr c R E fs s} {R' : Time} : Killing s₀ pr c R E fs s → s.Reached pr R' → Killing s₀ pr c (max R R') E fs s
  | trim {pr c R E fs s} {h : Time} : Killing s₀ pr c R E fs s → h + s.window ≤ R →
      Killing s₀ pr c R E fs { s with store := s.store.trim h }
  /-- At any moment, a thread is killed. -/
  | kill {pr c R E fs s th} : Killing s₀ pr c R E fs s → th ∈ s.threads →
      Killing s₀ pr c R E (⟨th.path, th.seen.length⟩ :: fs) (s.kill th.path)

namespace Killed

/-- `x`, and the same thread in the session where it stops by itself: the same,
or over there already, or killed here and yet to stop there. -/
inductive Twin (fs : List Failure) (x y : Thread V P) : Prop
  | same : y = x → (x.Hangs → stopsAt fs x.path x.seen.length = false) → Twin fs x y
  | gone : y.path = x.path → y.seen = x.seen → y.prog = x.prog → y.Over → x.status ≠ .running →
      stopsAt fs x.path x.seen.length = true → Twin fs x y
  | late : y.path = x.path → y.seen = x.seen → y.prog = x.prog → y.status = .running → x.Over →
      stopsAt fs x.path x.seen.length = true → Twin fs x y

inductive Twins (fs : List Failure) : List (Thread V P) → List (Thread V P) → Prop
  | nil : Twins fs [] []
  | cons {x y l m} : Twin fs x y → Twins fs l m → Twins fs (x :: l) (y :: m)

theorem Twins.left {fs : List Failure} {l m : List (Thread V P)} (h : Twins fs l m) : ∀ x ∈ l, ∃ y ∈ m, Twin fs x y := by
  induction h with
  | nil => intro x hx; cases hx
  | cons h _ ih =>
    intro x hx
    rcases List.mem_cons.mp hx with rfl | hx
    · exact ⟨_, List.mem_cons_self .., h⟩
    · obtain ⟨y, hy, h⟩ := ih x hx; exact ⟨y, List.mem_cons_of_mem _ hy, h⟩

theorem Twins.right {fs : List Failure} {l m : List (Thread V P)} (h : Twins fs l m) : ∀ y ∈ m, ∃ x ∈ l, Twin fs x y := by
  induction h with
  | nil => intro x hx; cases hx
  | cons h _ ih =>
    intro y hy
    rcases List.mem_cons.mp hy with rfl | hy
    · exact ⟨_, List.mem_cons_self .., h⟩
    · obtain ⟨x, hx, h⟩ := ih y hy; exact ⟨x, List.mem_cons_of_mem _ hx, h⟩

theorem Twins.append {fs : List Failure} {l m l' m' : List (Thread V P)} (h : Twins fs l m) (h' : Twins fs l' m') :
    Twins fs (l ++ l') (m ++ m') := by
  induction h with
  | nil => exact h'
  | cons h _ ih => exact .cons h ih

theorem Twins.map {fs : List Failure} {l m : List (Thread V P)} (h : Twins fs l m) {f g : Thread V P → Thread V P}
    (hfg : ∀ x ∈ l, ∀ y ∈ m, Twin fs x y → Twin fs (f x) (g y)) : Twins fs (l.map f) (m.map g) := by
  induction h with
  | nil => exact .nil
  | cons h _ ih =>
    exact .cons (hfg _ (List.mem_cons_self ..) _ (List.mem_cons_self ..) h)
      (ih fun x hx y hy => hfg x (List.mem_cons_of_mem _ hx) y (List.mem_cons_of_mem _ hy))

theorem Twin.path {fs : List Failure} {x y : Thread V P} (h : Twin fs x y) : y.path = x.path := by
  cases h with
  | same h _ => rw [h]
  | gone h => exact h
  | late h => exact h

theorem Twin.alike {fs : List Failure} {x y : Thread V P} (h : Twin fs x y) : (y.path, y.prog, y.seen) = (x.path, x.prog, x.seen) := by
  cases h with
  | same h _ => rw [h]
  | gone h1 h2 h3 => rw [h1, h2, h3]
  | late h1 h2 h3 => rw [h1, h2, h3]

theorem Twins.alike {fs : List Failure} {l m : List (Thread V P)} (h : Twins fs l m) :
    m.map (fun y => (y.path, y.prog, y.seen)) = l.map fun x => (x.path, x.prog, x.seen) := by
  induction h with
  | nil => rfl
  | cons h _ ih => rw [List.map_cons, List.map_cons, ih, h.alike]

theorem over_key {x : Thread V P} (h : x.Over) (s : Store V) : x.nextKey s = none := by
  unfold Thread.Over at h; unfold Thread.nextKey
  cases hst : x.status <;> simp_all

theorem over_waits {x : Thread V P} (h : x.Over) (a : Addr) : ¬ x.WaitsAt a := by
  unfold Thread.Over at h; unfold Thread.WaitsAt
  cases hst : x.status <;> simp_all

theorem running_waits {x : Thread V P} (h : x.status = .running) (a : Addr) : ¬ x.WaitsAt a := by
  unfold Thread.WaitsAt; simp [h]

theorem running_hangs {x : Thread V P} (h : x.status = .running) : ¬ x.Hangs := by
  unfold Thread.Hangs; simp [h]

theorem over_hangs {x : Thread V P} (h : x.Over) : ¬ x.Hangs := by
  unfold Thread.Over at h; unfold Thread.Hangs
  cases hst : x.status <;> simp_all

/-- Whatever is waited for there is waited for here. -/
theorem Twin.waits {fs : List Failure} {x y : Thread V P} (h : Twin fs x y) {a : Addr} (hk : y.WaitsAt a) : y = x := by
  cases h with
  | same h _ => exact h
  | gone _ _ _ h => exact absurd hk (over_waits h a)
  | late _ _ _ h => exact absurd hk (running_waits h a)

/-- `f` hasn't been passed: its thread has seen no more than that. -/
def Yet (f : Failure) (s : Sys V P) : Prop := ∀ th ∈ s.threads, th.path = f.path → th.seen.length ≤ f.after

theorem stops_iff {fs : List Failure} {p : List Nat} {k : Nat} : stopsAt fs p k = true ↔ ∃ f ∈ fs, f.path = p ∧ f.after ≤ k := by
  simp [stopsAt]

/-- `next`, from what it means. -/
theorem next_of {s : Sys V P} (T : Tree s) {th : Thread V P} {κ : Key} (hth : th ∈ s.threads) (hk : th.nextKey s.store = some κ)
    (hmin : ∀ x ∈ s.threads, ∀ k, x.nextKey s.store = some k → κ ≤ k) : s.next = some (th, κ) := by
  cases hn : s.next with
  | none =>
    have hmem : (th, κ) ∈ s.cands := by
      simp only [Sys.cands, List.mem_filterMap, Option.map_eq_some_iff]; exact ⟨th, hth, κ, hk, rfl⟩
    have := (best_eq_none_iff.mp hn) (th, κ) hmem
    exact absurd trivial this
  | some x =>
    obtain ⟨th', κ'⟩ := x
    obtain ⟨h1, h2, h3⟩ := Sys.next_spec hn
    have hκ : κ' = κ := Key.le_antisymm (h3 th hth κ hk) (hmin th' h1 κ' h2)
    subst hκ
    have := congrArg Step.thread ((Thread.nextKey_step h2).symm.trans (Thread.nextKey_step hk))
    rw [path_inj T.paths h1 hth this]

/-- What one action does, as far as this goes: it is one more thing seen, or the
thread is over or waits, and nothing else has changed. -/
theorem effect_kind {lang : List Nat → P → Seen V → Act V P} {th : Thread V P} {s : Store V} {W : Rat} {th' w r c}
    (he : th.effect lang s W = some (th', w, r, c)) :
    (∃ o, th'.seen = th.seen ++ [o] ∧ th'.status = .running) ∨
    (th.status = .running ∧ th'.seen = th.seen ∧ th'.prog = th.prog ∧ th'.path = th.path ∧ th'.status ≠ .running ∧ w = none ∧ c = none) := by
  unfold Thread.effect at he
  split at he
  · obtain ⟨a, _, he⟩ := Option.map_eq_some_iff.mp he
    cases he; exact .inl ⟨_, rfl, rfl⟩
  · split at he <;> cases he <;> exact .inl ⟨_, rfl, rfl⟩
  · rename_i hst
    split at he
    · cases he; exact .inl ⟨_, rfl, hst⟩
    · split at he <;> cases he
      · exact .inl ⟨_, rfl, hst⟩
      · exact .inr ⟨hst, rfl, rfl, rfl, by simp, rfl, rfl⟩
    · split at he <;> cases he
      · exact .inl ⟨_, rfl, hst⟩
      · exact .inr ⟨hst, rfl, rfl, rfl, by simp, rfl, rfl⟩
    · split at he <;> cases he
      · exact .inl ⟨_, rfl, hst⟩
      · exact .inr ⟨hst, rfl, rfl, rfl, by simp, rfl, rfl⟩
    · cases he; exact .inl ⟨_, rfl, hst⟩
    · cases he; exact .inl ⟨_, rfl, hst⟩
    · cases he; exact .inr ⟨hst, rfl, rfl, rfl, by simp, rfl, rfl⟩
  · cases he

/-- A thread that is to stop here stops. -/
theorem effect_stops {lang : List Nat → P → Seen V → Act V P} {fs : List Failure} {th : Thread V P} {s : Store V} {W : Rat}
    (hr : th.status = .running) (hd : stopsAt fs th.path th.seen.length = true) :
    th.effect (failing lang fs) s W = some ({ th with status := .stopped }, none, none, none) := by
  simp [Thread.effect, hr, failing, hd]

/-- One that isn't does what it would have done. -/
theorem effect_goes {lang : List Nat → P → Seen V → Act V P} {fs : List Failure} {th : Thread V P} {s : Store V} {W : Rat}
    (hd : stopsAt fs th.path th.seen.length = false) : th.effect (failing lang fs) s W = th.effect lang s W := by
  simp [Thread.effect, failing, hd]

theorem count_le {l : List (Thread V P)} {p : List Nat} {y' : Thread V P} (h : y'.status ≠ .running) :
    (l.map fun x => if x.path = p then y' else x).countP (fun x => decide (x.status = .running)) ≤ l.countP fun x => decide (x.status = .running) := by
  induction l with
  | nil => simp
  | cons a l ih =>
    simp only [List.map_cons, List.countP_cons]
    by_cases ha : a.path = p
    · simp [-List.countP_map, ha, h]; omega
    · simp only [ha, ite_false]; omega

theorem count_lt {l : List (Thread V P)} {y y' : Thread V P} (hy : y ∈ l) (hr : y.status = .running) (h : y'.status ≠ .running) :
    (l.map fun x => if x.path = y.path then y' else x).countP (fun x => decide (x.status = .running)) < l.countP fun x => decide (x.status = .running) := by
  induction l with
  | nil => cases hy
  | cons a l ih =>
    simp only [List.map_cons, List.countP_cons]
    rcases List.mem_cons.mp hy with rfl | hy
    · have := count_le (l := l) (p := y.path) h
      simp [-List.countP_map, hr, h]; omega
    · have := ih hy
      by_cases ha : a.path = y.path
      · simp [-List.countP_map, ha, h]; omega
      · simp only [ha, ite_false]; omega

/-- The two sessions, side by side. -/
structure Beside (s₀ : Sys V P) (FS : List Failure) (pr : Promises) (R : Time) (E : Store V) (c : Option Key) (s r : Sys V P) : Prop where
  session : Promised (s₀.failing s₀.lang FS) pr c R E r
  twins   : Twins FS s.threads r.threads
  store   : r.store = s.store
  window  : r.window = s.window
  langS   : s.lang = s₀.lang
  langR   : r.lang = failing s₀.lang FS
  treeS   : Tree s
  treeR   : Tree r

/-- **Threads that were killed asleep come to their turn in the other session, and
stop.** All those whose turn is early (`Q`) can do that now, as long as whatever is
waited for is promised past it, and nobody still going has a turn as early. -/
theorem flush {s₀ s : Sys V P} {FS : List Failure} {pr : Promises} {R : Time} {E : Store V} {Q : Key → Prop}
    (down : ∀ {k k'}, k ≤ k' → Q k' → Q k)
    (past : ∀ k, Q k → ∀ x ∈ s.threads, pr.Past k.time x.WaitsAt)
    (none_here : ∀ x ∈ s.threads, ∀ k, x.nextKey s.store = some k → ¬ Q k) :
    ∀ (n : Nat) {c : Option Key} {r : Sys V P}, r.threads.countP (fun x => decide (x.status = .running)) ≤ n → Beside s₀ FS pr R E c s r →
      ∃ c' r', Beside s₀ FS pr R E c' s r' ∧ (c' = c ∨ ∃ k, c' = some k ∧ Q k) ∧
        ∀ y ∈ r'.threads, ∀ k, y.nextKey r'.store = some k → ¬ Q k := by
  intro n
  induction n with
  | zero =>
    intro c r hn B
    refine ⟨c, r, B, .inl rfl, fun y hy k hk hq => ?_⟩
    obtain ⟨x, hx, t⟩ := B.twins.right y hy
    cases t with
    | same h _ => subst h; exact none_here _ hx k (B.store ▸ hk) hq
    | gone _ _ _ h => rw [over_key h] at hk; cases hk
    | late _ _ _ h =>
      have := List.countP_eq_zero.mp (Nat.le_zero.mp hn) y hy
      simp [h] at this
  | succ n ih =>
    intro c r hn B
    by_cases hall : ∀ y ∈ r.threads, ∀ k, y.nextKey r.store = some k → ¬ Q k
    · exact ⟨c, r, B, .inl rfl, hall⟩
    · obtain ⟨y₀, hy₀, k₀, hk₀, hq₀⟩ : ∃ y ∈ r.threads, ∃ k, y.nextKey r.store = some k ∧ Q k :=
        Classical.byContradiction fun h => hall fun y hy k hk hq => h ⟨y, hy, k, hk, hq⟩
      cases hnx : r.next with
      | none =>
        have hmem : (y₀, k₀) ∈ r.cands := by
          simp only [Sys.cands, List.mem_filterMap, Option.map_eq_some_iff]; exact ⟨y₀, hy₀, k₀, hk₀, rfl⟩
        exact absurd trivial ((best_eq_none_iff.mp hnx) (y₀, k₀) hmem)
      | some z =>
        obtain ⟨y, k⟩ := z
        obtain ⟨hy, hk, hmin⟩ := Sys.next_spec hnx
        have hq : Q k := down (hmin y₀ hy₀ k₀ hk₀) hq₀
        obtain ⟨x, hx, t⟩ := B.twins.right y hy
        cases t with
        | same h _ => subst h; exact absurd hq (none_here _ hx k (B.store ▸ hk))
        | gone _ _ _ h => rw [over_key h] at hk; cases hk
        | late h1 h2 h3 hr ho hd =>
          have hd' : stopsAt FS y.path y.seen.length = true := by rw [h1, h2]; exact hd
          have he : y.effect r.lang r.store r.window = some ({ y with status := .stopped }, none, none, none) := by
            rw [B.langR]; exact effect_stops hr hd'
          have may : r.May pr y k := by
            refine ⟨fun w hw a ha p hp => ?_, ?_⟩
            · obtain ⟨v, hv, tv⟩ := B.twins.right w hw
              have := tv.waits ha; subst this
              exact past k hq _ hv a ha p hp
            · intro a ha
              simp [Thread.looksAt, hr, B.langR, failing, hd'] at ha
          have S := B.session.step hnx may
          have T := B.treeR.act hnx
          have hact := Sys.act_eq he
          simp only [Option.toList_none, List.append_nil] at hact
          rw [hact] at S T
          obtain ⟨c', r', B', hc, hdone⟩ := ih (c := some k)
            (r := { r with threads := r.threads.map fun x => if x.path = y.path then { y with status := .stopped } else x })
            (Nat.le_of_lt_succ (Nat.lt_of_lt_of_le (count_lt hy hr (by simp)) hn))
            { session := S
              twins := by
                have := B.twins.map (f := id) (g := fun x => if x.path = y.path then { y with status := .stopped } else x) (by
                  intro a ha b hb tab
                  by_cases hp : b.path = y.path
                  · have hb' : b = y := path_inj B.treeR.paths hb hy hp
                    have ha' : a = x := path_inj B.treeS.paths ha hx (by rw [← tab.path, hp, h1])
                    subst hb' ha'
                    simp only [id, ite_true]
                    refine .gone h1 h2 h3 (by simp [Thread.Over]) ?_ hd
                    intro h; simp [Thread.Over, h] at ho
                  · simp only [hp, ite_false, id]; exact tab)
                simpa using this
              store := B.store, window := B.window, langS := B.langS, langR := B.langR, treeS := B.treeS, treeR := T }
          refine ⟨c', r', B', ?_, hdone⟩
          rcases hc with h | h
          · exact .inr ⟨k, h, hq⟩
          · exact .inr h

/-- Seen before the step, no more than after it. If the thread's own action was one
more thing seen, it hadn't come to where it is to stop. -/
theorem Yet.back {f : Failure} {s : Sys V P} {th : Thread V P} {κ : Key} {th' w r c} (T : Tree s) (hn : s.next = some (th, κ))
    (he : th.effect s.lang s.store s.window = some (th', w, r, c)) (h : Yet f (s.act th)) :
    Yet f s ∧ ((∃ o, th'.seen = th.seen ++ [o]) → th.path = f.path → th.seen.length < f.after) := by
  obtain ⟨hth, hk, _⟩ := Sys.next_spec hn
  have S := Thread.effect_spec hk he (T.placed th hth)
  rw [Sys.act_eq he] at h
  have hin : th' ∈ (s.threads.map fun x => if x.path = th.path then th' else x) ++ c.toList :=
    List.mem_append_left _ (List.mem_map.mpr ⟨th, hth, by simp⟩)
  have hown : th.path = f.path → th'.seen.length ≤ f.after := fun hp => h th' hin (S.path.trans hp)
  refine ⟨fun x hx hp => ?_, ?_⟩
  · by_cases hxt : x.path = th.path
    · have hx' : x = th := path_inj T.paths hx hth hxt
      subst hx'
      have := hown hp
      rcases effect_kind he with ⟨o, h1, _⟩ | ⟨_, h1, _⟩
      · rw [h1, List.length_append] at this; omega
      · rw [h1] at this; exact this
    · exact h x (List.mem_append_left _ (List.mem_map.mpr ⟨x, hx, by simp [hxt]⟩)) hp
  · rintro ⟨o, h1⟩ hp
    have := hown hp
    rw [h1, List.length_append, List.length_singleton] at this; omega

theorem Tree.kill {s : Sys V P} (T : Tree s) (p : List Nat) : Tree (s.kill p) := by
  have hm : ∀ x ∈ (s.kill p).threads, ∃ y ∈ s.threads, x.path = y.path ∧ x.kids = y.kids ∧ (x = y ∨ x = { y with status := .stopped }) := by
    intro x hx
    obtain ⟨y, hy, rfl⟩ := List.mem_map.mp hx
    refine ⟨y, hy, ?_⟩
    split
    · exact ⟨rfl, rfl, .inr rfl⟩
    · exact ⟨rfl, rfl, .inl rfl⟩
  refine ⟨?_, ?_, ?_⟩
  · have : (s.kill p).threads.map (·.path) = s.threads.map (·.path) := by
      simp only [Sys.kill, List.map_map]
      apply List.map_congr_left
      intro x _; simp only [Function.comp]; split <;> rfl
    rw [this]; exact T.paths
  · intro x hx th hth j rest h
    obtain ⟨x', hx', h1, _⟩ := hm x hx
    obtain ⟨y', hy', h2, h3, _⟩ := hm th hth
    rw [h3]; exact T.underT x' hx' y' hy' j rest (by rw [← h1, ← h2]; exact h)
  · intro x hx
    obtain ⟨y, hy, _, _, h⟩ := hm x hx
    rcases h with rfl | rfl
    · exact T.placed _ hy
    · have := T.placed y hy
      exact ⟨this.last, fun _ _ h => by simp at h, fun _ _ _ h => by simp at h⟩

/-- Those killed are over, and have seen what they had. -/
theorem done_for {s₀ s : Sys V P} {pr : Promises} {c : Option Key} {R : Time} {E : Store V} {fs : List Failure} (T₀ : Tree s₀)
    (h : Killing s₀ pr c R E fs s) : Tree s ∧ ∀ f ∈ fs, ∃ th ∈ s.threads, th.path = f.path ∧ th.Over ∧ th.seen.length = f.after := by
  induction h with
  | start _ => exact ⟨T₀, fun f hf => by cases hf⟩
  | step _ hn _ ih =>
    rename_i s th κ _ _
    obtain ⟨T, D⟩ := ih
    refine ⟨T.act hn, fun f hf => ?_⟩
    obtain ⟨x, hx, h1, h2, h3⟩ := D f hf
    obtain ⟨hth, hk, _⟩ := Sys.next_spec hn
    obtain ⟨th', w, r, ch, he⟩ := Thread.effect_isSome (lang := s.lang) (W := s.window) hk
    rw [Sys.act_eq he]
    refine ⟨x, List.mem_append_left _ (List.mem_map.mpr ⟨x, hx, ?_⟩), h1, h2, h3⟩
    split
    · rename_i hp
      have := path_inj T.paths hx hth hp; subst this
      rw [over_key h2] at hk; cases hk
    · rfl
  | change _ _ ih => exact ⟨⟨ih.1.paths, ih.1.underT, ih.1.placed⟩, ih.2⟩
  | promise _ _ ih => exact ih
  | reach _ _ ih => exact ih
  | trim _ _ ih => exact ⟨⟨ih.1.paths, ih.1.underT, ih.1.placed⟩, ih.2⟩
  | kill _ hth ih =>
    rename_i s th _
    obtain ⟨T, D⟩ := ih
    refine ⟨Tree.kill T _, fun f hf => ?_⟩
    rcases List.mem_cons.mp hf with rfl | hf
    · exact ⟨_, List.mem_map.mpr ⟨th, hth, rfl⟩, by simp, by simp [Thread.Over], by simp⟩
    · obtain ⟨x, hx, h1, h2, h3⟩ := D f hf
      refine ⟨_, List.mem_map.mpr ⟨x, hx, rfl⟩, ?_⟩
      split
      · exact ⟨h1, by simp [Thread.Over], h3⟩
      · exact ⟨h1, h2, h3⟩

theorem beside {s₀ s : Sys V P} {pr : Promises} {c : Option Key} {R : Time} {E : Store V} {fs FS : List Failure} (T₀ : Tree s₀)
    (awake : ∀ th ∈ s₀.threads, ¬ th.Hangs) (h : Killing s₀ pr c R E fs s) (hsub : ∀ f ∈ fs, f ∈ FS) (hyet : ∀ f ∈ FS, Yet f s) :
    ∃ c' r, Beside s₀ FS pr R E c' s r ∧ ∀ cc, c' = some cc → c = some cc ∨ cc.time < R := by
  induction h with
  | start hR =>
    refine ⟨none, s₀.failing s₀.lang FS, ⟨.start hR, ?_, rfl, rfl, rfl, rfl, T₀, ⟨T₀.paths, T₀.underT, T₀.placed⟩⟩, fun _ h => by cases h⟩
    show Twins FS s₀.threads s₀.threads
    have : ∀ l : List (Thread V P), (∀ x ∈ l, ¬ x.Hangs) → Twins FS l l := by
      intro l; induction l with
      | nil => exact fun _ => .nil
      | cons a l ih =>
        exact fun h => .cons (.same rfl fun hh => absurd hh (h a (List.mem_cons_self ..))) (ih fun x hx => h x (List.mem_cons_of_mem _ hx))
    exact this _ awake
  | step hs hn hm ih =>
    rename_i pr c R E fs s th κ
    have T := (done_for T₀ hs).1
    obtain ⟨hth, hk, hmin⟩ := Sys.next_spec hn
    obtain ⟨th', w, rd, ch, he⟩ := Thread.effect_isSome (lang := s.lang) (W := s.window) hk
    have back := fun f hf => Yet.back T hn he (hyet f hf)
    obtain ⟨c₁, r₁, B₁, _⟩ := ih hsub fun f hf => (back f hf).1
    obtain ⟨c', r, B, _, hq⟩ := flush (Q := fun k => k < κ) (fun h h' => Key.lt_of_le_of_lt h h')
      (fun k hk x hx a ha p hp => Time.lt_of_le_of_lt (Key.time_le_of_lt hk) (hm.1 x hx a ha p hp))
      (fun x hx k hk => Key.not_lt.mpr (hmin x hx k hk)) _ (Nat.le_refl _) B₁
    -- one more thing seen: it hadn't come to where it stops
    have grew : (∃ o, th'.seen = th.seen ++ [o]) → stopsAt FS th.path th.seen.length = false := by
      intro ho
      cases hd : stopsAt FS th.path th.seen.length with
      | false => rfl
      | true =>
        obtain ⟨f, hf, hp, hle⟩ := stops_iff.mp hd
        exact absurd ((back f hf).2 ho hp.symm) (Nat.not_lt.mpr hle)
    -- so the thread is there too, and next
    obtain ⟨y, hy, t⟩ := B.twins.left th hth
    have hyt : y = th := by
      cases t with
      | same h _ => exact h
      | gone _ _ _ _ hr hd =>
        rcases effect_kind he with ⟨o, h1, _⟩ | ⟨h1, _⟩
        · rw [grew ⟨o, h1⟩] at hd; cases hd
        · exact absurd h1 hr
      | late _ _ _ _ ho _ => rw [over_key ho] at hk; cases hk
    subst hyt
    have hn' : r.next = some (y, κ) := next_of B.treeR hy (B.store ▸ hk) fun x hx k hk' => Key.not_lt.mp (hq x hx k hk')
    have may : r.May pr y κ := by
      refine ⟨fun v hv a ha p hp => ?_, ?_⟩
      · obtain ⟨u, hu, tu⟩ := B.twins.right v hv
        have := tu.waits ha; subst this
        exact hm.1 _ hu a ha p hp
      · have h2 := hm.2
        cases hd : stopsAt FS y.path y.seen.length with
        | false =>
          have : y.looksAt r.lang r.window = y.looksAt s.lang s.window := by
            simp only [Thread.looksAt, B.langR, B.langS, B.window, failing, hd]; rfl
          rw [this]; exact h2
        | true =>
          intro a ha
          unfold Thread.looksAt at ha
          cases hst : y.status <;> simp [hst, B.langR, failing, hd] at ha
    have S := B.session.step hn' may
    have TR := B.treeR.act hn'
    have TS := T.act hn
    refine ⟨some κ, r.act y, ?_, fun cc h => .inl h⟩
    have hrun : ∀ x, ch = some x → ¬ x.Hangs := by
      intro x hx
      obtain ⟨new, rfl⟩ := ((Thread.effect_spec hk he (T.placed _ hth)).kid x hx).1
      exact running_hangs rfl
    cases hd : stopsAt FS y.path y.seen.length with
    | false =>
      have he' : y.effect r.lang r.store r.window = some (th', w, rd, ch) := by
        rw [B.langR, effect_goes hd, B.store, B.window, ← B.langS]; exact he
      have hsame : Twin FS th' th' := by
        refine .same rfl fun hh => ?_
        rcases effect_kind he with ⟨_, _, h⟩ | ⟨_, h1, _, h2, _⟩
        · exact absurd hh (running_hangs h)
        · rw [h1, h2]; exact hd
      rw [Sys.act_eq he'] at S TR ⊢
      rw [Sys.act_eq he] at TS ⊢
      refine ⟨S, ?_, by simp only [B.store], B.window, B.langS, B.langR, TS, TR⟩
      refine (B.twins.map fun a _ b _ tab => ?_).append ?_
      · simp only [tab.path]; split
        · exact hsame
        · exact tab
      · cases ch with
        | none => exact .nil
        | some x => exact .cons (.same rfl fun hh => absurd hh (hrun x rfl)) .nil
    | true =>
      obtain ⟨hr, h1, h2, h3, h4, hw, hc⟩ : y.status = .running ∧ th'.seen = y.seen ∧ th'.prog = y.prog ∧ th'.path = y.path ∧
          th'.status ≠ .running ∧ w = none ∧ ch = none := by
        rcases effect_kind he with ⟨o, h1, _⟩ | h
        · rw [grew ⟨o, h1⟩] at hd; cases hd
        · exact h
      subst hw hc
      have he' : y.effect r.lang r.store r.window = some ({ y with status := .stopped }, none, none, none) := by
        rw [B.langR]; exact effect_stops hr hd
      rw [Sys.act_eq he'] at S TR ⊢
      rw [Sys.act_eq he] at TS ⊢
      refine ⟨S, ?_, by simp only [B.store], B.window, B.langS, B.langR, TS, TR⟩
      refine (B.twins.map fun a _ b _ tab => ?_).append .nil
      simp only [tab.path]; split
      · exact .gone h3.symm h1.symm h2.symm (by simp [Thread.Over]) h4 (by rw [h3, h1]; exact hd)
      · exact tab
  | change _ hes ih =>
    obtain ⟨c', r, B, hc⟩ := ih hsub hyet
    exact ⟨c', _, { B with session := B.session.change hes, store := by simp only [B.store]
                           treeS := ⟨B.treeS.paths, B.treeS.underT, B.treeS.placed⟩, treeR := ⟨B.treeR.paths, B.treeR.underT, B.treeR.placed⟩ }, hc⟩
  | promise _ hp ih =>
    obtain ⟨c', r, B, hc⟩ := ih hsub hyet
    refine ⟨c', r, { B with session := B.session.promise fun a p' h => (hp a p' h).imp_right fun ⟨h1, h2⟩ => ⟨h1, fun cc hcc => ?_⟩ }, hc⟩
    rcases hc cc hcc with h | h
    · exact h2 cc h
    · exact Time.lt_of_lt_of_le h h1
  | reach _ hr ih =>
    rename_i pr c R E fs s R' _
    obtain ⟨c₁, r₁, B₁, hc₁⟩ := ih hsub hyet
    obtain ⟨c', r, B, hc, hq⟩ := flush (Q := fun k => k.time < R') (fun h h' => Time.lt_of_le_of_lt (Key.time_le_of_le h) h')
      (fun k hk x hx a ha p hp => Time.lt_of_lt_of_le hk (hr.2 x hx a ha p hp))
      (fun x hx k hk => Time.not_lt.mpr (hr.1 x hx k hk)) _ (Nat.le_refl _) B₁
    refine ⟨c', r, { B with session := B.session.reach ⟨fun y hy k hk => Time.not_lt.mp (hq y hy k hk), fun y hy a ha p hp => ?_⟩ }, fun cc hcc => ?_⟩
    · obtain ⟨x, hx, t⟩ := B.twins.right y hy
      have := t.waits ha; subst this
      exact hr.2 _ hx a ha p hp
    · rcases hc with h | ⟨k, h, hk⟩
      · exact (hc₁ cc (h ▸ hcc)).imp_right fun h => by time_arith
      · rw [h] at hcc; cases hcc; right; time_arith
  | trim _ hh ih =>
    obtain ⟨c', r, B, hc⟩ := ih hsub hyet
    exact ⟨c', _, { B with session := B.session.trim (by rw [B.window]; exact hh), store := by simp only [B.store]
                           treeS := ⟨B.treeS.paths, B.treeS.underT, B.treeS.placed⟩, treeR := ⟨B.treeR.paths, B.treeR.underT, B.treeR.placed⟩ }, hc⟩
  | kill hs hth ih =>
    rename_i pr c R E fs s th
    have T := (done_for T₀ hs).1
    obtain ⟨c', r, B, hc⟩ := ih (fun f hf => hsub f (List.mem_cons_of_mem _ hf)) fun f hf x hx hp => by
      have := hyet f hf _ (List.mem_map.mpr ⟨x, hx, rfl⟩) (by split <;> exact hp)
      split at this <;> exact this
    refine ⟨c', r, { B with twins := ?_, treeS := Tree.kill T _ }, hc⟩
    have := B.twins.map (f := fun x => if x.path = th.path then { x with status := .stopped } else x) (g := id) (by
      intro x hx y hy t
      by_cases hp : x.path = th.path
      · have := path_inj T.paths hx hth hp; subst this
        have hd : stopsAt FS x.path x.seen.length = true := stops_iff.mpr ⟨_, hsub _ (List.mem_cons_self ..), rfl, Nat.le_refl _⟩
        simp only [ite_true, id]
        cases t with
        | same h hh =>
          subst h
          cases hst : y.status with
          | running => exact .late rfl rfl rfl hst (by simp [Thread.Over]) hd
          | waiting _ _ => rw [hh (by simp [Thread.Hangs, hst])] at hd; cases hd
          | waitingTill _ _ _ => rw [hh (by simp [Thread.Hangs, hst])] at hd; cases hd
          | stopped => exact .gone rfl rfl rfl (by simp [Thread.Over, hst]) (by simp) hd
          | failed => exact .gone rfl rfl rfl (by simp [Thread.Over, hst]) (by simp) hd
        | gone h1 h2 h3 h4 _ _ => exact .gone h1 h2 h3 h4 (by simp) hd
        | late h1 h2 h3 h4 _ _ => exact .late h1 h2 h3 h4 (by simp [Thread.Over]) hd
      · simp only [hp, ite_false, id]; exact t)
    simpa [Sys.kill] using this

theorem yet {s₀ s : Sys V P} {pr : Promises} {c : Option Key} {R : Time} {E : Store V} {fs : List Failure} (T₀ : Tree s₀)
    (h : Killing s₀ pr c R E fs s) : ∀ f ∈ fs, Yet f s := by
  intro f hf x hx hp
  obtain ⟨T, D⟩ := done_for T₀ h
  obtain ⟨y, hy, h1, _, h3⟩ := D f hf
  have := path_inj T.paths hx hy (hp.trans h1.symm); subst this
  exact Nat.le_of_eq h3

theorem failing_wellFormed {s₀ : Sys V P} {E : Store V} {fs : List Failure} (h : (s₀.having E).WellFormed) :
    ((s₀.failing s₀.lang fs).having E).WellFormed :=
  ⟨h.paths, h.keys, h.fresh, h.underT, h.underS, h.noReads, h.seen, h.placed, h.window⟩

end Killed

open Killed

/-- What each thread is running, and all it has seen. What a thread does follows
from these. -/
def Sys.lives (s : Sys V P) : List (List Nat × P × Seen V) := s.threads.map fun x => (x.path, x.prog, x.seen)

/-- **A thread that is killed might as well have stopped there by itself.** However
the promises come, the changes turn up and threads are killed, everyone has seen
the same as when every change was there from the start and those threads stopped
after as many actions. The entries are the same too, apart from old ones that were
dropped. -/
theorem killed_is_stopped {s₀ s : Sys V P} {pr : Promises} {c : Option Key} {R : Time} {E : Store V} {fs : List Failure}
    (hw : (s₀.having E).WellFormed) (awake : ∀ th ∈ s₀.threads, ¬ th.Hangs) (h : Killing s₀ pr c R E fs s) :
    ∃ ks r, Run ((s₀.failing s₀.lang fs).having E) ks r ∧ s.lives = r.lives := by
  have T₀ : Tree s₀ := ⟨hw.paths, hw.underT, hw.placed⟩
  obtain ⟨c', r', B, _⟩ := beside T₀ awake h (fun _ h => h) (yet T₀ h)
  obtain ⟨ks, r, hr, _, ht, _⟩ := promised (failing_wellFormed hw) B.session
  exact ⟨ks, r, hr, by unfold Sys.lives; rw [← ht]; exact B.twins.alike.symm⟩

/-- **When things turn up decides nothing, and all that a kill decides is how much
its thread had seen.** Two sessions with the same changes, and the same threads
killed at the same places in what they do, come to the same once both have been run
for good as far as `u`. It doesn't matter what else was going on, or how far the
others had got when each was killed. -/
theorem kills_are_replayed {s₀ s s' : Sys V P} {pr pr' : Promises} {c c' : Option Key} {R R' : Time} {E E' : Store V}
    {fs fs' : List Failure} {u : Time} (hw : (s₀.having E).WellFormed) (hw' : (s₀.having E').WellFormed)
    (awake : ∀ th ∈ s₀.threads, ¬ th.Hangs) (same : E.Perm E') (kills : ∀ f, f ∈ fs ↔ f ∈ fs')
    (h : Killing s₀ pr c R E fs s) (h' : Killing s₀ pr' c' R' E' fs' s')
    (far : (∀ cc, c = some cc → cc.time < u) ∧ R ≤ u ∧ s.Reached pr u)
    (far' : (∀ cc, c' = some cc → cc.time < u) ∧ R' ≤ u ∧ s'.Reached pr' u) : s'.lives = s.lives := by
  have T₀ : Tree s₀ := ⟨hw.paths, hw.underT, hw.placed⟩
  have settle : ∀ {s pr c R E fs}, Killing s₀ pr c R E fs s → (∀ cc, c = some cc → cc.time < u) → R ≤ u → s.Reached pr u →
      ∃ c' r, Beside s₀ fs pr R E c' s r ∧ (∀ cc, c' = some cc → cc.time < u) ∧ r.step? u = none := by
    intro s pr c R E fs h hc hR hr
    obtain ⟨c₁, r₁, B₁, hc₁⟩ := beside T₀ awake h (fun _ h => h) (yet T₀ h)
    obtain ⟨c', r, B, hc', hq⟩ := flush (Q := fun k => k.time < u) (fun h h' => Time.lt_of_le_of_lt (Key.time_le_of_le h) h')
      (fun k hk x hx a ha p hp => Time.lt_of_lt_of_le hk (hr.2 x hx a ha p hp))
      (fun x hx k hk => Time.not_lt.mpr (hr.1 x hx k hk)) _ (Nat.le_refl _) B₁
    refine ⟨c', r, B, fun cc hcc => ?_, Sys.step?_eq_none.mpr fun y hy k hk => Time.not_lt.mp (hq y hy k hk)⟩
    rcases hc' with h | ⟨k, h, hk⟩
    · rcases hc₁ cc (h ▸ hcc) with h | h
      · exact hc cc h
      · exact Time.lt_of_lt_of_le h hR
    · rw [h] at hcc; cases hcc; exact hk
  have hl : failing s₀.lang fs' = failing s₀.lang fs := by
    funext p q seen
    have : stopsAt fs' p seen.length = stopsAt fs p seen.length := by
      rw [Bool.eq_iff_iff, stops_iff, stops_iff]
      exact ⟨fun ⟨f, hf, h⟩ => ⟨f, (kills f).mpr hf, h⟩, fun ⟨f, hf, h⟩ => ⟨f, (kills f).mp hf, h⟩⟩
    simp only [failing, this]
  obtain ⟨c₁, r, B, hc, hstop⟩ := settle h far.1 far.2.1 far.2.2
  obtain ⟨c₂, r₂, B₂, hc₂, hstop₂⟩ := settle h' far'.1 far'.2.1 far'.2.2
  have S₂ : Promised (s₀.failing s₀.lang fs) pr' c₂ R' E' r₂ := by
    have := B₂.session; unfold Sys.failing at this ⊢; rw [hl] at this; exact this
  have ht := (arrival_decides_nothing (failing_wellFormed hw) (failing_wellFormed hw') same B.session S₂ ⟨hc, hstop⟩ ⟨hc₂, hstop₂⟩).1
  unfold Sys.lives
  rw [← B.twins.alike, ← B₂.twins.alike, ht]

#print axioms killed_is_stopped
#print axioms kills_are_replayed
