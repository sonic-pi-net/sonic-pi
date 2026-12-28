-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Promise

/-
# The host's clock

The scheduler's times are exact. The clock of whoever hosts it is not: a browser
and a plugin read theirs as floats, so a reading can be a hair before a time
that is already past, or can stand still while two notes come in.

So the host only says what it read (`t`, below), and nothing is assumed of that:
it can be off by any amount, stand still, or go back. The scheduler keeps

* `ran`: how far it has run, which is what it has promised for everyone outside;
* `told`: the latest time it has given anything from outside.

It gives what comes from outside the time `max t ran`. On a tick it runs whoever
is due by the reading or by `told`, each to `step` past their time.

`hosted_promised`: every such session is one that keeps its promises. So nothing
from outside is ever refused, and by `clock_decides_nothing` what the clock read
matters only for the times it led to. `heard_at_once`: when a tick ends, nobody
has a turn left at or before the time of anything that has come in.
`given_soon`: a time given is the one read, or within a step of the later of the
clock and the last time given.

This is about changes to values. A run or a new tempo from outside is given its
time by the same rule in the Rust, but is not in this model.
-/

variable {V P : Type}

open Store

/-- What a host has promised for the addresses written from outside: all it has run. -/
def hostPr (out : Addr → Bool) (ran : Time) : Promises := fun a => if out a then some ran else none

/-- A hosted session: the latest the clock has read, `ran`, `told`, and the rest as `Promised` has it. -/
inductive Hosted (step : Rat) (out : Addr → Bool) (s₀ : Sys V P) :
    Time → Time → Time → Option Key → Time → Store V → Sys V P → Prop
  | start {R z : Time} : (∀ th ∈ s₀.threads, R ≤ th.time) → Hosted step out s₀ z z z none R [] s₀
  /-- Something comes from outside, when the clock reads `t`. -/
  | heard {clock ran told c R E s} {t : Time} {es : Store V} : Hosted step out s₀ clock ran told c R E s →
      (∀ e ∈ es, out e.addr = true ∧ e.key.time = max t ran) →
      Hosted step out s₀ (max clock t) ran (max told (max t ran)) c R (E ++ es) { s with store := s.store ++ es }
  /-- In a tick, when the clock reads `t`: the next thread has its turn, if it is due. -/
  | turn {clock ran told c R E s th κ} {t : Time} : Hosted step out s₀ clock ran told c R E s →
      s.next = some (th, κ) → κ.time ≤ max t told →
      Hosted step out s₀ (max clock t) (max ran (κ.time + step)) told (some κ) R E (s.act th)
  | reach {clock ran told c R E s} {R' : Time} : Hosted step out s₀ clock ran told c R E s →
      s.Reached (hostPr out ran) R' → Hosted step out s₀ clock ran told c (max R R') E s
  | trim {clock ran told c R E s} {h : Time} : Hosted step out s₀ clock ran told c R E s → h + s.window ≤ R →
      Hosted step out s₀ clock ran told c R E { s with store := s.store.trim h }

/-- A tick read at `t` is over when nobody is due by then, or by the last thing told. -/
def TickOver (t told : Time) (s : Sys V P) : Prop := ∀ th κ, s.next = some (th, κ) → max t told < κ.time

theorem hostPr_some {out : Addr → Bool} {ran p : Time} {a : Addr} (h : hostPr out ran a = some p) : p = ran := by
  unfold hostPr at h; split at h
  · exact (Option.some.inj h).symm
  · cases h

/-- Whatever the clock reads, every promise is kept, and whoever is due may have their turn. -/
theorem hosted_promised {step : Rat} (hs : 0 < step) {out : Addr → Bool} {s₀ s : Sys V P} {clock ran told : Time} {c : Option Key}
    {R : Time} {E : Store V} (h : Hosted step out s₀ clock ran told c R E s) : Promised s₀ (hostPr out ran) c R E s := by
  induction h with
  | start h => exact .start h
  | @heard _ ran _ _ _ _ _ t es _ hes ih =>
    refine .change ih fun e he => ?_
    obtain ⟨ho, ht⟩ := hes e he
    exact ⟨ran, by simp [hostPr, ho], by rw [ht]; exact Time.le_max_right _ _⟩
  | @turn _ ran _ _ _ _ s th κ t _ hn hd ih =>
    have ih' := Promised.promise (pr' := hostPr out (max ran (κ.time + step))) ih fun a p' hp => by
      refine .inl ⟨ran, ?_, by rw [hostPr_some hp]; exact Time.le_max_left _ _⟩
      unfold hostPr at hp ⊢; split at hp <;> simp_all
    refine .step ih' hn (never_stuck (T := max ran (κ.time + step)) (fun a p hp => by rw [hostPr_some hp]; exact Time.le_refl _) hn ?_)
    time_arith
  | reach _ hr ih => exact .reach ih hr
  | trim _ hh ih => exact .trim ih hh

/-- **What the clock read decides nothing but the times it led to.** Two hosts, each with any clock, that gave the
same things the same times: run as far, the two sessions have done exactly the same. -/
theorem clock_decides_nothing {step step' : Rat} (hs : 0 < step) (hs' : 0 < step') {out : Addr → Bool} {s₀ s s' : Sys V P}
    {clock clock' ran ran' told told' : Time} {c c' : Option Key} {R R' : Time} {E E' : Store V} {u : Time}
    (hw : (s₀.having E).WellFormed) (hw' : (s₀.having E').WellFormed) (same : E.Perm E')
    (h : Hosted step out s₀ clock ran told c R E s) (h' : Hosted step' out s₀ clock' ran' told' c' R' E' s')
    (far : (∀ cc, c = some cc → cc.time < u) ∧ s.step? u = none) (far' : (∀ cc, c' = some cc → cc.time < u) ∧ s'.step? u = none) :
    s'.threads = s.threads ∧ s'.reads = s.reads :=
  arrival_decides_nothing hw hw' same (hosted_promised hs h) (hosted_promised hs' h') far far'

theorem heard_by_told {step : Rat} {out : Addr → Bool} {s₀ s : Sys V P} {clock ran told : Time} {c : Option Key}
    {R : Time} {E : Store V} (h : Hosted step out s₀ clock ran told c R E s) : ∀ e ∈ E, e.key.time ≤ told := by
  induction h with
  | start _ => simp
  | heard _ hes ih =>
    intro e he
    rcases List.mem_append.mp he with he | he
    · exact Time.le_trans (ih e he) (Time.le_max_left _ _)
    · rw [(hes e he).2]; exact Time.le_max_right _ _
  | turn _ _ _ ih => exact ih
  | reach _ _ ih => exact ih
  | trim _ _ ih => exact ih

/-- **It is heard on the very next tick, whatever that tick's clock reads.** When a tick is over, nobody has a turn
left at or before the time of anything that has come in. -/
theorem heard_at_once {step : Rat} {out : Addr → Bool} {s₀ s : Sys V P} {clock ran told t : Time} {c : Option Key}
    {R : Time} {E : Store V} (h : Hosted step out s₀ clock ran told c R E s) (over : TickOver t told s) :
    ∀ e ∈ E, ∀ th ∈ s.threads, ∀ k, th.nextKey s.store = some k → e.key.time < k.time := by
  intro e he th hth k hk
  have h1 := heard_by_told h e he
  cases hn : s.next with
  | none =>
    have : (th, k) ∈ s.cands := by
      simp only [Sys.cands, List.mem_filterMap, Option.map_eq_some_iff]; exact ⟨th, hth, k, hk, rfl⟩
    exact absurd (best_eq_none_iff.mp hn _ this) (by simp)
  | some p =>
    obtain ⟨th₀, κ₀⟩ := p
    have h2 := over th₀ κ₀ hn
    have h3 := Key.time_le_of_le ((Sys.next_spec hn).2.2 th hth k hk)
    time_arith

/-- So nobody is still waiting for something that has come in. -/
theorem nobody_left_waiting {step : Rat} {out : Addr → Bool} {s₀ s : Sys V P} {clock ran told t : Time} {c : Option Key}
    {R : Time} {E : Store V} (h : Hosted step out s₀ clock ran told c R E s) (over : TickOver t told s)
    {th : Thread V P} (hth : th ∈ s.threads) {want since} (hst : th.status = .waiting want since)
    {e : Entry V} (hf : s.store.sync want since = some e) : e ∉ E := fun he => by
  have := heard_at_once h over e he th hth ⟨e.key.time, e.key.round + 1, th.step⟩
    (by unfold Thread.nextKey; simp only [hst, hf, Option.map_some])
  exact absurd this (Time.lt_irrefl _)

/-- It has never run further than a step past the later of the clock and the last thing told. -/
theorem ran_no_further {step : Rat} (hs : 0 < step) {out : Addr → Bool} {s₀ s : Sys V P} {clock ran told : Time} {c : Option Key}
    {R : Time} {E : Store V} (h : Hosted step out s₀ clock ran told c R E s) : ran ≤ max clock told + step := by
  induction h with
  | start _ => time_arith
  | heard _ _ ih => time_arith
  | turn _ _ _ ih => time_arith
  | reach _ _ ih => exact ih
  | trim _ _ ih => exact ih

/-- **The time given is the one read, or within a step of the later of the clock and the last time given.** So each
note of a chord that comes in at one reading is at most a step after the one before. -/
theorem given_soon {step : Rat} (hs : 0 < step) {out : Addr → Bool} {s₀ s : Sys V P} {clock ran told t : Time} {c : Option Key}
    {R : Time} {E : Store V} (h : Hosted step out s₀ clock ran told c R E s) :
    max t ran = t ∨ max t ran ≤ max clock told + step := by
  have := ran_no_further hs h
  time_arith

/-- What went wrong before this. The clock reads in halves. It has been run to 100 3/10, which the host was told as
100. The second note of a chord, given 100, was before what had been run, and was refused. By the rule it is at 100 3/10,
and the tick that reads 100 still runs it. -/
example : ¬ ((100 + 3 / 10 : Rat) ≤ 100) ∧ max (100 : Rat) (100 + 3 / 10) = 100 + 3 / 10 ∧
    (100 + 3 / 10 : Rat) ≤ max 100 (max 100 (100 + 3 / 10)) := by decide +kernel

#print axioms hosted_promised
#print axioms clock_decides_nothing
#print axioms heard_at_once
#print axioms nobody_left_waiting
#print axioms given_soon
