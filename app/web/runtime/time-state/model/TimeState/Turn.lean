-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Steady

/-
# A thread keeps its turn

The model picks the least thread again after every action. The Rust
(`../src/sched.rs`) lets a thread carry on until it sleeps, waits or stops, and
only then picks again. `keeps_turn` says that is the same: after any other
action the thread that acted is the least again, whatever it wrote, whoever that
woke, and whichever thread it started.
-/

open Store

variable {V P : Type}

/-- Two keys at one moment that differ only in the thread's own count are on the
same side of any other thread's key. -/
theorem Key.lt_of_same_moment {κ κ' k : Key} (ht : κ'.time = κ.time) (hr : κ'.round = κ.round) (hp : κ'.step.prio = κ.step.prio)
    (hth : κ'.step.thread = κ.step.thread) (hne : κ.step.thread ≠ k.step.thread) (h : κ < k) : κ' < k := by
  have step (a b : Step) : compare a b = (compare a.prio b.prio).then ((compare a.thread b.thread).then (compare a.n b.n)) := rfl
  rw [Key.lt_def, Key.cmp_unfold, step] at h ⊢
  rw [ht, hr, hp, hth]
  have hne' : compare κ.step.thread k.step.thread ≠ .eq := fun e => hne (Std.LawfulEqOrd.eq_of_compare e)
  revert h hne'
  cases compare κ.time k.time <;> cases compare κ.round k.round <;> cases compare κ.step.prio k.step.prio <;>
    cases compare κ.step.thread k.step.thread <;> simp [Ordering.then]

theorem eq_of_same_path {l : List (Thread V P)} (h : (l.map (·.path)).Nodup) {x y : Thread V P} (hx : x ∈ l) (hy : y ∈ l) (e : x.path = y.path) : x = y := by
  induction l with
  | nil => cases hx
  | cons a l ih =>
    rw [List.map_cons, List.nodup_cons] at h
    rcases List.mem_cons.mp hx with rfl | hx' <;> rcases List.mem_cons.mp hy with rfl | hy'
    · rfl
    · exact absurd (List.mem_map.mpr ⟨y, hy', e.symm⟩) h.1
    · exact absurd (List.mem_map.mpr ⟨x, hx', e⟩) h.1
    · exact ih h.2 hx' hy'

theorem Thread.effect_prio {lang : List Nat → P → Seen V → Act V P} {th th' : Thread V P} {s : Store V} {W : Rat} {w r ch}
    (he : th.effect lang s W = some (th', w, r, ch)) : th'.prio = th.prio := by
  unfold Thread.effect at he
  repeat' split at he
  all_goals first
    | (simp only [Option.map_eq_some_iff] at he; obtain ⟨_, _, he⟩ := he; cases he; rfl)
    | (cases he; done)
    | (cases he; rfl)

/-- **A thread keeps its turn.** It acted, it is still running, and it is still
the same moment: it is next again. -/
theorem keeps_turn {s : Sys V P} {c : Option Key} (K : Kept s c) {th th' : Thread V P} {κ : Key} {w r ch}
    (hn : s.next = some (th, κ)) (he : th.effect s.lang s.store s.window = some (th', w, r, ch))
    (hs : th'.status = .running) (ht : th'.time = κ.time) (hr : th'.round = κ.round) :
    (s.act th).next = some (th', th'.key) := by
  obtain ⟨hth, hk, _⟩ := Sys.next_spec hn
  have S := Thread.effect_spec hk he (K.placed th hth)
  have K' := K.step hn
  have hκ := Thread.nextKey_step hk
  have hact : s.act th = { s with store := s.store ++ w.toList, reads := s.reads ++ r.toList, threads := (s.threads.map fun x => if x.path = th.path then th' else x) ++ ch.toList } := by
    simp [Sys.act, he]
  have hmem : th' ∈ (s.act th).threads := by
    rw [hact]
    exact List.mem_append_left _ (List.mem_map.mpr ⟨th, hth, by simp⟩)
  have hown : th'.nextKey (s.act th).store = some th'.key := by simp only [Thread.nextKey, hs]
  refine Tempo.next_of_least K'.paths hmem hown fun z hz k hzk => ?_
  have hlt := K'.later z hz k hzk κ rfl
  by_cases hzp : z.path = th'.path
  · -- it is the same thread
    have : z = th' := eq_of_same_path K'.paths hz hmem hzp
    subst this
    rw [hown] at hzk; cases hzk
    exact Key.lt_irrefl _
  · refine Key.lt_asymm (Key.lt_of_same_moment (κ := κ) ht hr ?_ ?_ ?_ hlt)
    · rw [hκ]; exact Thread.effect_prio he
    · rw [hκ]; exact S.path
    · rw [hκ, Thread.nextKey_step hzk]
      exact fun e => hzp (e.symm.trans S.path.symm)

#print axioms keeps_turn
