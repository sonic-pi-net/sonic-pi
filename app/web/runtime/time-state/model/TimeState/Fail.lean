-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Live

/-
# When a thread fails

A thread can fail for reasons its program knows nothing about: it fell too far
behind real time, it ran out of memory, someone pressed Stop. Which thread and
when depends on the machine, so no model can predict it. What a model can say
is what happens next.

A failure is recorded as a thread's path and how many actions it had taken:
"thread [0, 2] stopped after its 17th action". No clock is in the record.
From then on the thread does nothing, and everything else carries on.

`failures_eq_reference`: a live session in which threads fail, at any moment,
sees exactly what the reference sees when it is given the same inputs and the
list of failures. So a failure changes what happens only by stopping that
thread there. The rest of the session is still determined, and a session with
failures in it can be replayed from its inputs and its list.
-/

set_option linter.unusedSectionVars false
set_option linter.unusedVariables false

variable {V P : Type}

open Store

/-- A thread stopped after this many actions. -/
structure Failure where
  path  : List Nat
  after : Nat
deriving DecidableEq, Repr

/-- Whether this list stops a thread that has taken `k` actions. -/
def stopsAt (fs : List Failure) (path : List Nat) (k : Nat) : Bool :=
  fs.any fun f => decide (f.path = path ∧ f.after ≤ k)

/-- Language `lang`, on a machine where these threads fail. -/
def failing (lang : List Nat → P → Seen V → Act V P) (fs : List Failure) : List Nat → P → Seen V → Act V P :=
  fun path p seen => if stopsAt fs path seen.length then .stop else lang path p seen

/-- System `s` with these failures. -/
def Sys.failing (s : Sys V P) (lang : List Nat → P → Seen V → Act V P) (fs : List Failure) : Sys V P :=
  { s with lang := _root_.failing lang fs }

theorem failing_nil (lang : List Nat → P → Seen V → Act V P) : failing lang [] = lang := by
  funext path p seen; simp [failing, stopsAt]

/-- A thread that has failed writes nothing, reads nothing and starts nothing
when its turn comes: it only stops. -/
theorem failed_does_nothing {lang : List Nat → P → Seen V → Act V P} {fs : List Failure} {f : Failure}
    {th : Thread V P} {s : Store V} {W : Rat}
    (hf : f ∈ fs) (hp : f.path = th.path) (hn : f.after ≤ th.seen.length) (hr : th.status = .running) :
    th.effect (failing lang fs) s W = some ({ th with status := .stopped }, none, none, none) := by
  have : stopsAt fs th.path th.seen.length = true := by
    simp only [stopsAt, List.any_eq_true, decide_eq_true_eq]; exact ⟨f, hf, hp, hn⟩
  simp [Thread.effect, hr, failing, this]

/-! ## Failures happen while the session runs -/

/-- Failure `f` can happen now: its thread has not yet taken an action past
the point it stops at. A thread waiting on a `sync` is part way through one,
so it can only stop after it. -/
def Failure.ahead (f : Failure) (s : Sys V P) : Prop :=
  ∀ th ∈ s.threads, th.path = f.path →
    if th.status = .running then th.seen.length ≤ f.after else th.seen.length < f.after

/-- The scheduler runs everything before `upTo`, and threads may fail between
any two steps. `fs` is the list so far. -/
inductive FRunsTo (lang : List Nat → P → Seen V → Act V P) (upTo : Time) :
    List Failure → Sys V P → List Failure → Sys V P → Prop
  | done {fs s} : (s.failing lang fs).step? upTo = none → FRunsTo lang upTo fs s fs (s.failing lang fs)
  | step {fs fs' s s₁ s₂} : (s.failing lang fs).step? upTo = some s₁ →
      FRunsTo lang upTo fs s₁ fs' s₂ → FRunsTo lang upTo fs s fs' s₂
  | fail {fs fs' s s₂ f} : f.ahead s →
      FRunsTo lang upTo (f :: fs) s fs' s₂ → FRunsTo lang upTo fs s fs' s₂

/-- A live session in which threads may fail, also between batches. -/
inductive FLive (lang : List Nat → P → Seen V → Act V P) :
    List Failure → Sys V P → List (Op V) → List Failure → Sys V P → Prop
  | nil {fs s} : FLive lang fs s [] fs (s.failing lang fs)
  | deliver {fs fs' s s' es ops} :
      FLive lang fs { s with store := s.store ++ es } ops fs' s' → FLive lang fs s (.deliver es :: ops) fs' s'
  | run {fs fs₁ fs' s s₁ s' upTo ops} :
      FRunsTo lang upTo fs s fs₁ s₁ → FLive lang fs₁ s₁ ops fs' s' → FLive lang fs s (.run upTo :: ops) fs' s'
  | trim {fs fs' s s' h ops} :
      FLive lang fs { s with store := s.store.trim h } ops fs' s' → FLive lang fs s (.trim h :: ops) fs' s'

theorem path_inj {l : List (Thread V P)} (hnd : (l.map (·.path)).Nodup) {x y : Thread V P}
    (hx : x ∈ l) (hy : y ∈ l) (hp : x.path = y.path) : x = y := by
  induction l with
  | nil => cases hx
  | cons a l ih =>
    rw [List.map_cons, List.nodup_cons] at hnd
    rcases List.mem_cons.mp hx with hxa | hx <;> rcases List.mem_cons.mp hy with hya | hy
    · rw [hxa, hya]
    · exact absurd (List.mem_map.mpr ⟨y, hy, by rw [← hp, hxa]⟩) hnd.1
    · exact absurd (List.mem_map.mpr ⟨x, hx, by rw [hp, hya]⟩) hnd.1
    · exact ih hnd.2 hx hy

/-! ## Learning of a failure late is the same as knowing it all along -/

/-- If a failure is still ahead after a step, it was ahead before it, and the
thread that acted was not yet stopped by it. -/
theorem Failure.ahead_back {f : Failure} {s : Sys V P} {th : Thread V P} {κ : Key}
    (T : Tree s) (hn : s.next = some (th, κ)) (ha : f.ahead (s.act th)) :
    f.ahead s ∧ (th.status = .running → th.path = f.path → th.seen.length < f.after) := by
  obtain ⟨hth, hk, _⟩ := Sys.next_spec hn
  obtain ⟨th', w, r, ch, he⟩ := Thread.effect_isSome (lang := s.lang) (W := s.window) hk
  have S := Thread.effect_spec hk he (T.placed th hth)
  have hact : (s.act th).threads = (s.threads.map fun x => if x.path = th.path then th' else x) ++ ch.toList := by
    simp [Sys.act, he]
  -- the acting thread: one action further on
  have hmain : th.path = f.path → th.seen.length < f.after := by
    intro hp
    have hin : th' ∈ (s.act th).threads := by
      rw [hact]; exact List.mem_append_left _ (List.mem_map.mpr ⟨th, hth, by simp⟩)
    have h := ha th' hin (S.path.trans hp)
    unfold Thread.effect at he
    split at he
    · simp only [Option.map_eq_some_iff] at he
      obtain ⟨a, _, he⟩ := he
      cases he
      simp only [ite_true, List.length_append, List.length_singleton] at h
      exact h
    · split at he <;> cases he <;>
        (simp only [ite_true, List.length_append, List.length_singleton] at h; exact h)
    · split at he
      · cases he; simp only [List.length_append, List.length_singleton] at h; split at h <;> omega
      · split at he
        · cases he; simp only [List.length_append, List.length_singleton] at h; split at h <;> omega
        · cases he; simpa using h
      · split at he
        · cases he; simp only [List.length_append, List.length_singleton] at h; split at h <;> omega
        · cases he; simpa using h
      · split at he
        · cases he; simp only [List.length_append, List.length_singleton] at h; split at h <;> omega
        · cases he; simpa using h
      · cases he; simp only [List.length_append, List.length_singleton] at h; split at h <;> omega
      · cases he; simp only [List.length_append, List.length_singleton] at h; split at h <;> omega
      · cases he; simpa using h
    · cases he
  refine ⟨?_, fun _ => hmain⟩
  intro x hx hp
  by_cases hxt : x.path = th.path
  · have := hmain (hxt.symm.trans hp)
    have hxe : x = th := by
      exact path_inj T.paths hx hth hxt
    subst hxe
    split
    · exact Nat.le_of_lt this
    · exact this
  · refine ha x ?_ hp
    rw [hact]
    exact List.mem_append_left _ (List.mem_map.mpr ⟨x, hx, by simp [hxt]⟩)

/-- Two lists of failures give the same next step, when every failure that is
in one and not the other is still ahead after it. -/
theorem step_failing {lang : List Nat → P → Seen V → Act V P} {fs fs' : List Failure} {s s₁ : Sys V P} {u : Time}
    (T : Tree s) (hs : (s.failing lang fs).step? u = some s₁)
    (hsub : ∀ f ∈ fs, f ∈ fs') (hah : ∀ f ∈ fs', f ∈ fs ∨ f.ahead s₁) :
    (s.failing lang fs').step? u = some (s₁.failing lang fs') ∧ Tree s₁ ∧
      ∀ f ∈ fs', f ∈ fs ∨ f.ahead s := by
  obtain ⟨th, κ, hn, hκ, rfl⟩ := Sys.step?_eq_some hs
  have T₀ : Tree (s.failing lang fs) := ⟨T.paths, T.underT, T.placed⟩
  have hback : ∀ f ∈ fs', f ∈ fs ∨ (f.ahead s ∧ (th.status = .running → th.path = f.path → th.seen.length < f.after)) := by
    intro f hf
    rcases hah f hf with h | h
    · exact Or.inl h
    · exact Or.inr (Failure.ahead_back (s := s.failing lang fs) T₀ hn h)
  refine ⟨?_, T₀.act hn, fun f hf => (hback f hf).imp id (·.1)⟩
  have hn' : (s.failing lang fs').next = some (th, κ) := hn
  rw [Sys.step?_of_next hn' hκ]
  have heff : th.effect (failing lang fs') s.store s.window = th.effect (failing lang fs) s.store s.window := by
    unfold Thread.effect
    cases hst : th.status with
    | running =>
      have : stopsAt fs' th.path th.seen.length = stopsAt fs th.path th.seen.length := by
        rw [Bool.eq_iff_iff]
        simp only [stopsAt, List.any_eq_true, decide_eq_true_eq]
        constructor
        · rintro ⟨f, hf, hp, hle⟩
          rcases hback f hf with h | ⟨_, h⟩
          · exact ⟨f, h, hp, hle⟩
          · exact absurd (h hst hp.symm) (Nat.not_lt.mpr hle)
        · rintro ⟨f, hf, h⟩; exact ⟨f, hsub f hf, h⟩
      simp only [failing, this]
    | _ => rfl
  simp only [Sys.act, Sys.failing] at heff ⊢
  rw [heff]
  split <;> rfl

/-- A run in which threads fail along the way is the run with those failures
known from its start. -/
theorem FRunsTo.known {lang : List Nat → P → Seen V → Act V P} {u : Time} {fs fs' : List Failure} {s s₂ : Sys V P}
    (h : FRunsTo lang u fs s fs' s₂) (T : Tree s) :
    RunsTo u (s.failing lang fs') s₂ ∧ Tree s₂ ∧ (∀ f ∈ fs, f ∈ fs') ∧ (∀ f ∈ fs', f ∈ fs ∨ f.ahead s) := by
  induction h with
  | done hs => exact ⟨.done hs, ⟨T.paths, T.underT, T.placed⟩, fun _ h => h, fun _ h => Or.inl h⟩
  | step hs _ ih =>
    rename_i fs fs' s s₁ s₂ _
    obtain ⟨th, κ, hn, _, hs₁⟩ := Sys.step?_eq_some hs
    have T₁ : Tree s₁ := by
      subst hs₁; exact Tree.act (s := s.failing lang fs) ⟨T.paths, T.underT, T.placed⟩ hn
    obtain ⟨hr, T₂, hsub, hah⟩ := ih T₁
    obtain ⟨hs', _, hah'⟩ := step_failing T hs hsub hah
    exact ⟨.step hs' hr, T₂, hsub, hah'⟩
  | fail hf _ ih =>
    rename_i fs fs' s s₂ f _
    obtain ⟨hr, T₂, hsub, hah⟩ := ih T
    refine ⟨hr, T₂, fun g hg => hsub g (List.mem_cons_of_mem _ hg), fun g hg => ?_⟩
    rcases hah g hg with h | h
    · rcases List.mem_cons.mp h with rfl | h
      · exact Or.inr hf
      · exact Or.inl h
    · exact Or.inr h

/-- Failures still ahead at the end of a run change nothing in it. -/
theorem RunsTo.more {lang : List Nat → P → Seen V → Act V P} {u : Time} {fs fs' : List Failure} {x y : Sys V P}
    (h : RunsTo u x y) (T : Tree x) (hx : x.lang = failing lang fs)
    (hsub : ∀ f ∈ fs, f ∈ fs') (hah : ∀ f ∈ fs', f ∈ fs ∨ f.ahead y) :
    RunsTo u (x.failing lang fs') (y.failing lang fs') ∧ ∀ f ∈ fs', f ∈ fs ∨ f.ahead x := by
  induction h with
  | done hs => exact ⟨.done (by rw [Sys.step?_eq_none] at hs ⊢; exact hs), hah⟩
  | step hs _ ih =>
    rename_i x x₁ y _
    have hxe : x.failing lang fs = x := by simp [Sys.failing, ← hx]
    have hx₁ : x₁.lang = failing lang fs := by
      obtain ⟨th, κ, _, _, rfl⟩ := Sys.step?_eq_some hs
      rw [← hx]; unfold Sys.act; split <;> rfl
    have T₁ : Tree x₁ := by
      obtain ⟨th, κ, hn, _, rfl⟩ := Sys.step?_eq_some hs
      exact T.act hn
    obtain ⟨hr, hah₁⟩ := ih T₁ hx₁ hah
    obtain ⟨hs', _, hah'⟩ := step_failing T (hxe.symm ▸ hs) hsub hah₁
    exact ⟨.step hs' hr, hah'⟩

/-- A live session in which threads fail along the way is the live session
with those failures known from its start. -/
theorem FLive.known {lang : List Nat → P → Seen V → Act V P} {fs fs' : List Failure} {s s' : Sys V P}
    {ops : List (Op V)} (h : FLive lang fs s ops fs' s') (T : Tree s) :
    Live (s.failing lang fs') ops s' ∧ (∀ f ∈ fs, f ∈ fs') ∧ (∀ f ∈ fs', f ∈ fs ∨ f.ahead s) := by
  induction h with
  | nil => exact ⟨.nil, fun _ h => h, fun _ h => Or.inl h⟩
  | deliver _ ih =>
    obtain ⟨hl, h1, h2⟩ := ih ⟨T.paths, T.underT, T.placed⟩
    exact ⟨.deliver hl, h1, h2⟩
  | trim _ ih =>
    obtain ⟨hl, h1, h2⟩ := ih ⟨T.paths, T.underT, T.placed⟩
    exact ⟨.trim hl, h1, h2⟩
  | run hr _ ih =>
    rename_i fs fs₁ fs' s s₁ s' u ops _
    obtain ⟨hr₁, T₁, hsub, hah⟩ := hr.known T
    obtain ⟨hl, h1, h2⟩ := ih T₁
    obtain ⟨hr₂, h3⟩ := hr₁.more ⟨T.paths, T.underT, T.placed⟩ rfl h1 h2
    refine ⟨.run hr₂ hl, fun f hf => h1 f (hsub f hf), fun f hf => ?_⟩
    rcases h3 f hf with h | h
    · exact hah f h
    · exact Or.inr h

theorem Sys.WellFormed.failing {lang : List Nat → P → Seen V → Act V P} {fs : List Failure} {s : Sys V P}
    (hw : s.WellFormed) : (s.failing lang fs).WellFormed :=
  ⟨hw.paths, hw.keys, hw.fresh, hw.underT, hw.underS, hw.noReads, hw.seen, hw.placed, hw.window⟩

/-! ## Theorem 7: determinism with failures -/

/-- A live session in which threads fail, at any moments, sees exactly what
the reference sees with the same inputs and the same failures. The machine
decides which threads fail and when. Everything after that is determined. -/
theorem failures_eq_reference {lang : List Nat → P → Seen V → Act V P} {s s' r : Sys V P} {ops : List (Op V)}
    {fs : List Failure} {f₀ : Time}
    (hw : (s.withInputs ops).WellFormed)
    (hf : ∀ th ∈ s.threads, f₀ ≤ th.time)
    (hk : Keeps s.window f₀ ops)
    (hl : FLive lang [] s ops fs s')
    (hr : RunsTo (Op.reach f₀ ops) ((s.withInputs ops).failing lang fs) r) :
    s'.observed = r.observed :=
  live_eq_reference (s := s.failing lang fs) (hw.failing (lang := lang) (fs := fs)) hf hk
    (hl.known ⟨hw.paths, hw.underT, hw.placed⟩).1 hr

/-- Two sessions with the same inputs and the same failures see the same
thing, however they were batched and trimmed. So a session can be replayed
from its inputs and its list of failures. -/
theorem failures_replay {lang : List Nat → P → Seen V → Act V P} {s s₁ s₂ : Sys V P} {ops₁ ops₂ : List (Op V)}
    {fs : List Failure} {f₀ : Time}
    (hin : (Op.inputs ops₁).Perm (Op.inputs ops₂))
    (hw : (s.withInputs ops₁).WellFormed)
    (hf : ∀ th ∈ s.threads, f₀ ≤ th.time)
    (hreach : Op.reach f₀ ops₁ = Op.reach f₀ ops₂)
    (hk₁ : Keeps s.window f₀ ops₁) (hk₂ : Keeps s.window f₀ ops₂)
    (hl₁ : FLive lang [] s ops₁ fs s₁) (hl₂ : Live (s.failing lang fs) ops₂ s₂) :
    s₁.observed = s₂.observed :=
  live_eq_live (s := s.failing lang fs) hin (hw.failing (lang := lang) (fs := fs)) hf hreach hk₁ hk₂
    (hl₁.known ⟨hw.paths, hw.underT, hw.placed⟩).1 hl₂

#print axioms failures_eq_reference
#print axioms failures_replay
