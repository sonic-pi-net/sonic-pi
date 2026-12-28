-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Live

/-
# Real time

Everything else here is in virtual time. This file adds a clock, as in
"Temporal Semantics for a Live Coding Language" (Aaron, Orchard and Blackwell,
FARM 2014), for many threads run one at a time.

* `never_early`: no step starts before its virtual time. That is the paper's
  Lemma 1, for every thread at once.
* `on_time_iff`: a step's sound is on time exactly when, over every stretch of
  work leading up to it, the work took no longer than the stretch plus the
  schedule-ahead. The paper says this in Section 3 without proving it.
* `clock_keeps_rules`: if the scheduler never runs more than `lead` ahead of
  the clock, and an input is stamped at least `lead` after it arrives, no input
  is ever late. So rule C6 follows from the clock and need not be assumed.
* `moving_lead_keeps_rules`: the same when `lead` changes as the session runs,
  as it does when the global time warp slider goes below zero, if an input is
  also never stamped before a time already run.
-/

set_option linter.unusedVariables false

namespace Clock

/-- One step of the scheduler: when it is due, and how long it takes. The
cost is whatever the machine took this time: nothing here predicts it. -/
structure Job where
  due  : Rat
  cost : Rat
deriving DecidableEq, Repr

/-- When a step starts, if the scheduler is busy until `free`: when it is due,
or when the step before it ends, whichever is later. -/
def start (free : Rat) (j : Job) : Rat := max free j.due

/-- When the scheduler is free after these steps. -/
def free : Rat → List Job → Rat
  | f, [] => f
  | f, j :: js => free (start f j + j.cost) js

def work : List Job → Rat
  | [] => 0
  | j :: js => j.cost + work js

/-- When the last step of `js ++ [j]` ends. -/
def ends (f : Rat) (js : List Job) (j : Job) : Rat := start (free f js) j + j.cost

/-- Never too early: a step starts at or after its virtual time, however long
the steps before it took. -/
theorem never_early (f : Rat) (js : List Job) (j : Job) : j.due ≤ start (free f js) j :=
  Time.le_max_right _ _

theorem free_append (f : Rat) (js : List Job) (j : Job) : free f (js ++ [j]) = ends f js j := by
  induction js generalizing f with
  | nil => rfl
  | cons a js ih => exact ih _

theorem work_append (js js' : List Job) : work (js ++ js') = work js + work js' := by
  induction js with
  | nil => simp only [List.nil_append, work]; time_arith
  | cons a js ih => simp only [List.cons_append, work, ih]; time_arith

theorem free_le_iff {f X : Rat} {js : List Job} :
    free f js ≤ X ↔ f + work js ≤ X ∧ ∀ pre j rest, js = pre ++ j :: rest → j.due + work (j :: rest) ≤ X := by
  induction js generalizing f with
  | nil => simp only [free, work]; simp; constructor <;> (intro h; time_arith)
  | cons a js ih =>
    simp only [free, ih, start]
    constructor
    · rintro ⟨h1, h2⟩
      refine ⟨by simp only [work]; time_arith, ?_⟩
      intro pre j rest h
      cases pre with
      | nil => simp only [List.nil_append, List.cons.injEq] at h; obtain ⟨rfl, rfl⟩ := h; simp only [work]; time_arith
      | cons b pre => simp only [List.cons_append, List.cons.injEq] at h; exact h2 pre j rest h.2
    · rintro ⟨h1, h2⟩
      have h0 := h2 [] a js rfl
      simp only [work] at h0 h1
      exact ⟨by time_arith, fun pre j rest h => h2 (a :: pre) j rest (by simp [h])⟩

/-- Every step of the run ends in time for its sound, which goes out `ahead`
after the step's virtual time. -/
def OnTime (f : Rat) (ahead : Rat) (js : List Job) : Prop :=
  ∀ pre j post, js = pre ++ j :: post → ends f pre j ≤ j.due + ahead

/-- On time exactly when no stretch of the run holds more work than it has
room for. A stretch `l` runs from a step `a` to a step `j`: all its work must
fit in the time from `a` to `j` plus the schedule-ahead. The work is every
thread's: with one scheduler, one slow thread makes the others late. -/
theorem on_time_iff {f : Rat} {ahead : Rat} {js : List Job} (hf : ∀ j ∈ js, f ≤ j.due) :
    OnTime f ahead js ↔
      ∀ pre l post a j, js = pre ++ l ++ post → l.head? = some a → l.getLast? = some j →
        work l ≤ (j.due - a.due) + ahead := by
  constructor
  · intro h pre l post a j hjs ha hj
    obtain ⟨m, rfl⟩ := List.getLast?_eq_some_iff.mp hj
    have h1 := h (pre ++ m) j post (by rw [hjs]; simp)
    rw [← free_append, free_le_iff] at h1
    obtain ⟨rest, hrest⟩ := List.head?_eq_some_iff.mp ha
    have h2 := h1.2 pre a rest (by rw [List.append_assoc, hrest])
    rw [hrest]; time_arith
  · intro h pre j post hjs
    rw [← free_append, free_le_iff]
    have key : ∀ p a rest, pre ++ [j] = p ++ a :: rest → a.due + work (a :: rest) ≤ j.due + ahead := by
      intro p a rest hp
      have hl : (a :: rest).getLast? = some j := by
        have h3 : (pre ++ [j]).getLast? = some j := by simp
        rw [hp, List.getLast?_append] at h3
        cases hr : (a :: rest).getLast? with
        | none => simp at hr
        | some x => rw [hr] at h3; simpa using h3
      have := h p (a :: rest) post a j (by rw [← hp, hjs]; simp) rfl hl
      time_arith
    refine ⟨?_, key⟩
    cases hq : pre ++ [j] with
    | nil => simp at hq
    | cons a rest =>
      have h1 := key [] a rest (by simpa using hq)
      have h2 : f ≤ a.due := hf a (by
        rw [hjs]
        have : a ∈ pre ++ [j] := by rw [hq]; exact List.mem_cons_self
        rcases List.mem_append.mp this with h | h
        · exact List.mem_append_left _ h
        · simp at h; subst h; simp)
      time_arith

end Clock

/-! ## The live rules, kept by the clock -/

variable {V P : Type}

/-- A live session with the clock time of each event. The scheduler never runs
more than `lead` ahead of the clock. An input is stamped at least `lead` after
the moment it arrives. A trim stays a window behind the scheduler, which has
run to `f`. -/
def Clocked (W lead : Rat) : Time → Time → List (Time × Op V) → Prop
  | _, _, [] => True
  | now, f, (a, .deliver es) :: ops => now ≤ a ∧ (∀ e ∈ es, a + lead ≤ e.key.time) ∧ Clocked W lead a f ops
  | now, f, (a, .run upTo) :: ops => now ≤ a ∧ upTo ≤ a + lead ∧ Clocked W lead a (max f upTo) ops
  | now, f, (a, .trim h) :: ops => now ≤ a ∧ h + W ≤ f ∧ Clocked W lead a f ops

/-- A session that keeps to the clock keeps the live rules: no input arrives
at a time already run. So `live_eq_reference` holds for it. -/
theorem clock_keeps_rules {W lead : Rat} : ∀ {now f : Time} {ops : List (Time × Op V)},
    f ≤ now + lead → Clocked W lead now f ops → Keeps W f (ops.map (·.2))
  | _, _, [], _, _ => trivial
  | now, f, (a, .deliver es) :: ops, hf, ⟨ha, hes, hc⟩ => by
    refine ⟨fun e he => ?_, clock_keeps_rules (now := a) (by time_arith) hc⟩
    have := hes e he
    time_arith
  | now, f, (a, .run upTo) :: ops, hf, ⟨ha, hu, hc⟩ =>
    clock_keeps_rules (now := a) (f := max f upTo) (by time_arith) hc
  | now, f, (a, .trim h) :: ops, hf, ⟨ha, hh, hc⟩ =>
    ⟨hh, clock_keeps_rules (now := a) (by time_arith) hc⟩

/-! ## A lead that changes

The global time warp slider goes from -250 ms to +999 ms. Below zero, sounds go out
sooner, so threads must run that much further ahead of the clock. Moving the
slider back up shortens the lead, but the scheduler has already run further
than the new lead allows. -/

/-- When an input that arrives at `a` happened, for a scheduler that has run
to `f` and now leads the clock by `lead`. -/
def stampAt (a : Time) (lead : Rat) (f : Time) : Time := max (a + lead) f

/-- A session whose lead changes. Each event carries the lead at the time. -/
def Moving (W : Rat) : Time → List (Time × Rat × Op V) → Prop
  | _, [] => True
  | f, (a, lead, .deliver es) :: ops => (∀ e ∈ es, stampAt a lead f ≤ e.key.time) ∧ Moving W f ops
  | f, (a, lead, .run upTo) :: ops => upTo ≤ a + lead ∧ Moving W (max f upTo) ops
  | f, (a, lead, .trim h) :: ops => h + W ≤ f ∧ Moving W f ops

/-- However the lead moves, no input is late. So `live_eq_reference` holds. -/
theorem moving_lead_keeps_rules {W : Rat} : ∀ {f : Time} {ops : List (Time × Rat × Op V)},
    Moving W f ops → Keeps W f (ops.map (·.2.2))
  | _, [], _ => trivial
  | f, (a, lead, .deliver es) :: ops, ⟨hes, hc⟩ =>
    ⟨fun e he => Time.le_trans (Time.le_max_right _ _) (hes e he), moving_lead_keeps_rules hc⟩
  | f, (a, lead, .run upTo) :: ops, ⟨_, hc⟩ => moving_lead_keeps_rules (f := max f upTo) hc
  | f, (a, lead, .trim h) :: ops, ⟨hh, hc⟩ => ⟨hh, moving_lead_keeps_rules hc⟩

/-- And an input is never put later than the longest lead after it arrived. -/
theorem stamp_not_far {a f : Time} {lead most : Rat} (h : lead ≤ most) (hf : f ≤ a + most) :
    stampAt a lead f ≤ a + most := by
  unfold stampAt; time_arith

/-- Without the `max` it can be late. The scheduler runs to 350 at clock 100
with a lead of 250. The slider goes back to 0, and a note at clock 110 is
stamped 110: long past. With the `max` it is stamped 350. -/
example : ¬ ((350 : Rat) ≤ 110 + 0) ∧ stampAt 110 0 350 = 350 := by decide +kernel

#print axioms moving_lead_keeps_rules
#print axioms Clock.on_time_iff
#print axioms clock_keeps_rules
