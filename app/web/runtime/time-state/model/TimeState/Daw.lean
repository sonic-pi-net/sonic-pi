-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Moving

/-
# Staying on a DAW's beat

In a plugin the DAW owns the tempo. When it changes, the next schedule-ahead has
already gone out at the old tempo, so our count and the DAW's differ by a sliver.

`follow` goes from where our count is straight to a point on the DAW's line, and
is the DAW's line from there on (`follow_is_the_daws`). The point can be as soon
as you like after both the schedule-ahead and the moment the DAW reaches our
count.

`daw_tempo`: a session whose tempo is a DAW's, followed that way, does the same
things on the same beats as at one tempo throughout. Theorem 16 asks each change
to join on; here nothing is asked of the DAW's own line.
-/

set_option linter.unusedVariables false

open Store

namespace Tempo

/-- The DAW's line is `d`, heard of at `t`. We are on it from `m`. -/
structure CanMeet (p : Per) (ls : List Line) (t : Time) (d : Line) (m : Time) : Prop where
  later : t + ahead < m
  there : d.timeOf (beatAt p ls (t + ahead)) < m

theorem Line.beatOf_after (d : Line) {n : Rat} {m : Time} (h : d.timeOf n < m) : n < d.beatOf m := by
  rcases Time.lt_or_le n (d.beatOf m) with h' | h'
  · exact h'
  · exfalso
    have := d.timeOf_mono h'
    rw [d.timeOf_beatOf] at this
    time_arith

theorem CanMeet.pos {p : Per} {ls : List Line} {t : Time} {d : Line} {m : Time} (h : CanMeet p ls t d m) :
    0 < (m - (t + ahead)) / (d.beatOf m - beatAt p ls (t + ahead)) := by
  have h1 := h.later
  have h2 := d.beatOf_after h.there
  rw [Rat.div_def]
  exact Rat.mul_pos (by time_arith) (Rat.inv_pos.mpr (by time_arith))

def follow (p : Per) (ls : List Line) (t : Time) (d : Line) (m : Time) (h : CanMeet p ls t d m) : List Line :=
  ⟨m, d.beatOf m, d.per⟩ :: change p ls t ⟨_, h.pos⟩
/-- A DAW that is level with our count or past it can be met as soon as you like. -/
theorem CanMeet.soon {p : Per} {ls : List Line} {t : Time} {d : Line} (h : beatAt p ls (t + ahead) ≤ d.beatOf (t + ahead))
    {m : Time} (hm : t + ahead < m) : CanMeet p ls t d m := by
  refine ⟨hm, ?_⟩
  have := d.timeOf_mono h
  rw [d.timeOf_beatOf] at this
  time_arith

theorem follow_smooth {p : Per} {ls : List Line} (hs : Smooth p ls) {t : Time} {d : Line} {m : Time} (h : CanMeet p ls t d m) :
    Smooth p (follow p ls t d m h) := by
  refine ⟨?_, change_smooth hs _ _⟩
  have h2 := d.beatOf_after h.there
  have hT : timeAt p ls (beatAt p ls (t + ahead)) = t + ahead := timeAt_beatAt hs _
  simp only [change, timeAt]
  rw [ite_eq_left (Time.le_of_lt h2)]
  simp only [Line.timeOf, hT]
  have := Rat.div_mul_cancel (a := m - (t + ahead)) (b := d.beatOf m - beatAt p ls (t + ahead)) (by time_arith)
  time_arith

theorem follow_spares {p : Per} {ls : List Line} (hs : Smooth p ls) {t : Time} {d : Line} {m : Time} (h : CanMeet p ls t d m) (b : Rat) :
    Near t (timeAt p (follow p ls t d m h) b) (timeAt p ls b) := by
  have h2 := d.beatOf_after h.there
  have hl := h.later
  unfold follow
  rw [timeAt]
  split
  · rename_i hb
    simp only at hb
    right
    have h3 := Line.timeOf_mono ⟨m, d.beatOf m, d.per⟩ hb
    have h4 : Line.timeOf ⟨m, d.beatOf m, d.per⟩ (d.beatOf m) = m := Line.timeOf_start _
    have h5 := timeAt_lt hs.joined (show beatAt p ls (t + ahead) < b by time_arith)
    rw [timeAt_beatAt hs] at h5
    constructor <;> time_arith
  · exact change_spares hs _ _ b

/-- From `m` on the beat is the DAW's own. -/
theorem follow_is_the_daws {p : Per} {ls : List Line} {t : Time} {d : Line} {m : Time} (h : CanMeet p ls t d m) {τ : Time} (hτ : m ≤ τ) :
    beatAt p (follow p ls t d m h) τ = d.beatOf τ := by
  simp only [follow, beatAt]
  rw [ite_eq_left hτ]
  simp only [Line.beatOf, Rat.div_def]
  have : (τ - d.at_) * d.per.q⁻¹ = (m - d.at_) * d.per.q⁻¹ + (τ - m) * d.per.q⁻¹ := by
    rw [← Rat.add_mul]; congr 1; time_arith
  time_arith

/-- `e` is a DAW's change of tempo, followed from the tempo before it. -/
def Followed (p : Per) (S : Store Val) (e : Entry Val) : Prop :=
  ∃ d m, ∃ h : CanMeet p (linesOf (S.get [tempoAddr] e.key)) e.key.time d m,
    e.val = .tempo (follow p (linesOf (S.get [tempoAddr] e.key)) e.key.time d m h)

theorem followed_fit {p : Per} {S : Store Val} (H : ∀ e ∈ S, IsTempo e → Followed p S e) : ∀ e ∈ S, IsTempo e → Fits p S e := by
  have : ∀ n, ∀ e ∈ S, IsTempo e → (S.filter (fun x => decide (x.key < e.key))).length = n → Fits p S e := by
    intro n
    induction n using Nat.strongRecOn with
    | ind n ih =>
      intro e he hea hn
      obtain ⟨d, m, h, hv⟩ := H e he hea
      have hs : Smooth p (linesOf (S.get [tempoAddr] e.key)) := by
        cases hp : S.get [tempoAddr] e.key with
        | none => trivial
        | some z =>
          obtain ⟨h1, h2, h3, _⟩ := get_any_mem hp
          exact (ih _ (hn ▸ count_lt h1 h3) z h1 ((isTempo_iff z).mp h2) rfl).smooth
      have hl : linesOf (some e) = follow p (linesOf (S.get [tempoAddr] e.key)) e.key.time d m h := by
        generalize hg : follow p (linesOf (S.get [tempoAddr] e.key)) e.key.time d m h = L at hv
        obtain ⟨a, k', v⟩ := e; simp only at hv; subst hv; rfl
      refine ⟨by rw [hl]; exact follow_smooth hs h, fun b => ?_⟩
      unfold beatTime
      rw [hl]
      exact follow_spares hs h b
  exact fun e he hea => this _ e he hea rfl

/-- **On the DAW's beat.** Every tempo change is the DAW's, followed. The session
does the same things on the same beats as at any one tempo throughout. -/
theorem daw_tempo {p : Per} {s s' : Sys Val Cfg} {upTo : Time} (hw : s.WellFormed) (hl : s.lang = eval exact)
    (hf : ∀ th ∈ s.threads, Fresh p th ∧ PlainIf False th.prog.todo) (hr : RunsTo upTo s s')
    (hF : ∀ e ∈ s.store, IsTempo e → Followed p s'.store e) (q : Per) :
    ∃ a, RunsTo (flatTime p q s'.store upTo) (steady p q (lines s'.store) s) a ∧
      deeds id a = deeds (flatTime p q s'.store) s' ∧ held id a = held (flatTime p q s'.store) s' := by
  obtain ⟨ks, hrun⟩ := hr.run
  have hu : KeysUnique s'.store := keys_unique hw hrun
  have honly : ∀ e ∈ s'.store, IsTempo e → e ∈ s.store := fun e he hea =>
    (sets_run (code := False) hu hrun rfl hw.inv hl hw.window (fun x hx => (hf x hx).1.sets (hf x hx).2) e he hea).elim id fun h => h.1.elim
  have hfit := followed_fit fun e he hea => hF e (honly e he hea) hea
  exact tempo_moves hw hl (fun x hx => (hf x hx).1) hr (fun e he hea => hfit e ((Run.store_grows hrun).1 e he) hea) q

instance (p : Per) (ls : List Line) (t : Time) (d : Line) (m : Time) : Decidable (CanMeet p ls t d m) :=
  decidable_of_iff (t + ahead < m ∧ d.timeOf (beatAt p ls (t + ahead)) < m) ⟨fun h => ⟨h.1, h.2⟩, fun h => ⟨h.1, h.2⟩⟩

#print axioms follow_is_the_daws
#print axioms daw_tempo

/-! ## One DAW change, three ways

The schedule-ahead is 20, which stands for 50 ms, so a beat lasts 200 at 120 BPM
and 1200/7 at 140.

    in_thread do            in_thread do
      sleep 3.108             sleep 3.118
      set :x, 1               puts get[:x]
    end                     end

The DAW goes from 120 to 140 as beat 3 is heard. -/

section Examples
open Before

def at120 : Per := 200
def at140 : Per := ⟨1200 / 7, by decide +kernel⟩
def close : List (Thread Val Cfg) :=
  (programs [[.sleep (len 3108 1000), .set "/x" 1], [.sleep (len 3118 1000), .get ["/x"]]]).map fun th =>
    { th with prog := { th.prog with st := { th.prog.st with first := at120 } } }

/-- The DAW's line: beat 3 is heard at 620. -/
def daws : Line := ⟨620, 3, at140⟩

/-- As the plugin did it up to 6.2: the DAW's line, a schedule-ahead later. -/
def asBefore : Store Val := [input 620 0 tempoAddr (.tempo [⟨640, daws.beatOf 640, at140⟩])]
/-- Followed: on the DAW's line 1 ms after that. -/
def followed : Store Val := [input 620 0 tempoAddr (.tempo (follow at120 [] 620 daws (640 + 2 / 5) (by decide +kernel)))]

/-- At a steady 120 the `get` sees the `set`. With the change as the plugin does
it before it doesn't. Followed, it does. -/
example : got ((session close []).runFor 1000 1000) = [[], [1]] ∧
    got ((session close asBefore).runFor 1000 1000) = [[], []] ∧
    got ((session close followed).runFor 1000 1000) = [[], [1]] := by decide +kernel

end Examples

end Tempo
