-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Best

/-
# Params: Time State and the param table

A `param` is stored in Time State, and synths read it from the param table
(Clockwork's region of slots, copied to control buses each block). The two
must agree, or code that reads `get :cutoff` and a synth mapped to the same
knob would disagree about what the knob is.

There are two routes into the table:

* timed: code, and DAW automation. A write at time `t` is in Time State at
  `t` and reaches the table at `t + ahead`, when the sound made at `t` plays.
* live: a knob turned now. It goes into Time State at now, and into the
  table at the next block, without waiting `ahead`, so a running synth
  responds straight away.

A live write can therefore reach the table before an older timed write does.
What the slot does then is decision D5.
-/

inductive Route where
  | timed
  | live
deriving DecidableEq, Repr

structure PWrite where
  key   : Key
  slot  : Nat
  val   : Int
  route : Route
deriving DecidableEq, Repr

namespace Params

variable {ws : List PWrite} {slot ahead : Nat} {T : Time} {w w' : PWrite}

/-- When a write reaches the table, in session time. -/
def lands (ahead : Nat) (w : PWrite) : Time :=
  match w.route with
  | .timed => w.key.time + ahead
  | .live  => w.key.time

/-- Time State's value for a slot at time `t`: the newest write at or
before `t`. -/
def tsAt (ws : List PWrite) (slot : Nat) (t : Time) : Option PWrite :=
  best (laterBy (·.key)) (fun w => w.slot = slot ∧ w.key.time ≤ t) ws

/-- Proposed: the slot keeps whichever landed write has the newest key. The
slot has to hold the write's time (or key) next to its value. -/
def tableByKey (ahead : Nat) (ws : List PWrite) (slot : Nat) (T : Time) : Option PWrite :=
  best (laterBy (·.key)) (fun w => w.slot = slot ∧ lands ahead w ≤ T) ws

/-- Landed later, or landed at the same moment with the newer key. -/
def landsLater (ahead : Nat) (x y : PWrite) : Prop :=
  lands ahead y < lands ahead x ∨ (lands ahead y = lands ahead x ∧ y.key < x.key)

instance : DecidableRel (landsLater ahead) := fun x y =>
  inferInstanceAs (Decidable (_ ∨ _))

/-- What a plain f32 slot does: the write that landed last wins. -/
def tableByLanding (ahead : Nat) (ws : List PWrite) (slot : Nat) (T : Time) : Option PWrite :=
  best (landsLater ahead) (fun w => w.slot = slot ∧ lands ahead w ≤ T) ws

theorem lands_timed (h : w.route = .timed) : lands ahead w = w.key.time + ahead := by
  simp [lands, h]

theorem time_le_lands : w.key.time ≤ lands ahead w := by
  unfold lands; split <;> time_arith

theorem lands_le : lands ahead w ≤ w.key.time + ahead := by
  unfold lands; split <;> time_arith

/-! ## Theorem 5: the two stores agree -/

/-- With only timed writes, the synth at time `T` hears exactly what Time
State held at `T - ahead`. -/
theorem timed_table_eq_ts (h : ∀ w ∈ ws, w.route = .timed) :
    tableByKey ahead ws slot T = tsAt ws slot (T - ahead) := by
  unfold tableByKey tsAt
  apply best_congr_pred
  intro w hw
  rw [lands_timed (h w hw)]
  constructor <;> (rintro ⟨h1, h2⟩; exact ⟨h1, by time_arith⟩)

/-- ...and so does a plain slot where the last write to land wins. -/
theorem timed_landing_eq_ts (h : ∀ w ∈ ws, w.route = .timed) :
    tableByLanding ahead ws slot T = tsAt ws slot (T - ahead) := by
  rw [← timed_table_eq_ts h]
  unfold tableByLanding tableByKey
  apply best_congr_beats
  intro x hx y hy
  simp only [landsLater, laterBy, lands_timed (h x hx), lands_timed (h y hy)]
  constructor
  · rintro (hlt | ⟨_, hlt⟩)
    · exact Key.lt_of_time_lt (by time_arith)
    · exact hlt
  · intro hlt
    have := Key.time_le_of_lt hlt
    rcases Time.lt_or_eq_of_le this with h' | h'
    · left; time_arith
    · right; exact ⟨by rw [h'], hlt⟩

/-- With the proposed slot rule and both routes, the synth is never behind
Time State: at time `T` it hears what Time State held at `T - ahead`, or a
newer write (a knob that skipped ahead). -/
theorem table_never_behind (hw : tsAt ws slot (T - ahead) = some w) :
    ∃ w', tableByKey ahead ws slot T = some w' ∧ w.key ≤ w'.key := by
  obtain ⟨hmem, ⟨hs, ht⟩, _⟩ := best_isBest (laterBy_beats _) hw
  have hl := lands_le (ahead := ahead) (w := w)
  have hland : lands ahead w ≤ T := by time_arith
  cases htb : tableByKey ahead ws slot T with
  | none => exact absurd ⟨hs, hland⟩ (best_eq_none_iff.mp htb w hmem)
  | some w' =>
    obtain ⟨_, _, hmax⟩ := best_isBest (laterBy_beats _) htb
    exact ⟨w', rfl, Key.not_lt.mp (hmax w hmem ⟨hs, hland⟩)⟩

/-- ...and never ahead of it: what the synth hears at `T` was written at or
before `T`. -/
theorem table_never_ahead (hw : tableByKey ahead ws slot T = some w') :
    w' ∈ ws ∧ w'.key.time ≤ T := by
  obtain ⟨hmem, ⟨_, hl⟩, _⟩ := best_isBest (laterBy_beats _) hw
  have := time_le_lands (ahead := ahead) (w := w')
  exact ⟨hmem, by time_arith⟩

/-- When nothing was written to the slot in the last `ahead`, the synth hears
exactly what Time State holds now. -/
theorem table_settles (hq : ∀ w ∈ ws, w.slot = slot → ¬ (T - ahead < w.key.time ∧ w.key.time ≤ T)) :
    tableByKey ahead ws slot T = tsAt ws slot T := by
  unfold tableByKey tsAt
  apply best_congr_pred
  intro w hw
  have h1 := time_le_lands (ahead := ahead) (w := w)
  have h2 := lands_le (ahead := ahead) (w := w)
  constructor
  · rintro ⟨hs, hl⟩; exact ⟨hs, by time_arith⟩
  · rintro ⟨hs, ht⟩
    have := hq w hw hs
    exact ⟨hs, by time_arith⟩

end Params
