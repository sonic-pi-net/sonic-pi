-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Ahead

/-
# Theorem 38: a density is a quicker tempo, `time_warp` and all

`density 2` at 60 BPM is meant to be 120 BPM. This proves that it is, note for
note, for a block with any `time_warp`s in it, because a density shares out how far
a `time_warp` goes along with every sleep (`density_is_a_tempo`).

If it left a `time_warp`'s own distance alone, as the desktop's docs say it does,
that would not be so (`left_alone_is_not`).
-/

namespace Ahead
open Store
open Tempo (Per Val exact)

/-- What can be in the block: anything but a change to its BPM, or to Link, or
another density. -/
inductive Plain : Instr → Prop
  | set a n : Plain (.set a n)
  | get as : Plain (.get as)
  | sync as : Plain (.sync as)
  | play n : Plain (.play n)
  | sound n l : Plain (.sound n l)
  | sleep b : Plain (.sleep b)
  | useLead l : Plain (.useLead l)
  | setLead l : Plain (.setLead l)
  | setTempo p : Plain (.setTempo p)
  | putLead l t : Plain (.putLead l t)
  | newTempo p : Plain (.newTempo p)
  | tempoFrom p t : Plain (.tempoFrom p t)
  | putTempo ls : Plain (.putTempo ls)
  | inThread body : Plain (.inThread body)
  | timeWarp b body : (∀ i ∈ body, Plain i) → Plain (.timeWarp b body)
  | unwarp was on : Plain (.unwarp was none on)

/-- The same place in the same code: one at `p` a beat and `d` times the density,
and the other at `p'`. -/
structure Twin (p p' d : Per) (c c' : Cfg) : Prop where
  own  : c'.st.own = some p'
  st   : c.st = { c'.st with own := some p, dens := c'.st.dens * d.q }
  todo : c.todo = c'.todo
  body : ∀ i ∈ c'.todo, Plain i

variable {h : Rat → Rat} {p p' d : Per}

theorem same_wake (hp : p.q = p'.q * d.q) (s : St) (b : Rat) :
    ownWake h p { s with own := some p, dens := s.dens * d.q } b = ownWake h p' s b := by
  have hd := d.pos
  have e : b / (s.dens * d.q) * p.q = b / s.dens * p'.q := by rw [hp]; grind
  simp only [ownWake, St.place, St.shift, e]

theorem Twin.step (hp : p.q = p'.q * d.q) {c c' : Cfg} (H : Twin p p' d c c') (o : Option (Entry Val)) :
    Twin p p' d (c.step h o) (c'.step h o) := by
  obtain ⟨st, todo⟩ := c
  obtain ⟨st', todo'⟩ := c'
  obtain ⟨h1, h2, h3, h4⟩ := H
  simp only at h1 h2 h3 h4
  subst h2 h3
  cases todo with
  | nil => exact ⟨h1, rfl, rfl, h4⟩
  | cons i rest =>
    have hr : ∀ j ∈ rest, Plain j := fun j hj => h4 j (List.mem_cons_of_mem _ hj)
    have hi := h4 i List.mem_cons_self
    obtain ⟨now, beat, own, lead, behind, back, warp, first, dens, reach, on, rejoins, grid, since, got⟩ := st'
    simp only at h1
    subst h1
    cases hi with
    | sleep b =>
      have w := same_wake (h := h) hp ⟨now, beat, some p', lead, behind, back, warp, first, dens, reach, on, rejoins, grid, since, got⟩ b
      simp only at w
      cases warp <;> (simp only [Cfg.step, w]; exact ⟨rfl, rfl, rfl, hr⟩)
    | sync as => cases warp <;> exact ⟨rfl, rfl, rfl, hr⟩
    | play n => exact ⟨rfl, rfl, rfl, fun j hj => (List.mem_cons.mp hj).elim (· ▸ .sound ..) (hr j)⟩
    | setTempo q =>
      simp only [Cfg.step]
      refine ⟨rfl, rfl, rfl, fun j hj => ?_⟩
      split at hj
      · exact hr j hj
      · exact (List.mem_cons.mp hj).elim (· ▸ .newTempo _) (hr j)
    | newTempo q => exact ⟨rfl, rfl, rfl, fun j hj => (List.mem_cons.mp hj).elim (· ▸ .tempoFrom ..) (hr j)⟩
    | tempoFrom q t => exact ⟨rfl, rfl, rfl, fun j hj => (List.mem_cons.mp hj).elim (· ▸ .putTempo _) (hr j)⟩
    | setLead l =>
      simp only [Cfg.step]
      refine ⟨rfl, rfl, rfl, fun j hj => ?_⟩
      split at hj
      · exact hr j hj
      · exact (List.mem_cons.mp hj).elim (· ▸ .putLead ..) (hr j)
    | timeWarp b body hb =>
      refine ⟨rfl, rfl, rfl, fun j hj => ?_⟩
      simp only [Cfg.step, Option.isNone_some, Bool.false_eq_true, ite_false, List.cons_append, List.mem_cons, List.mem_append] at hj
      rcases hj with rfl | hj | rfl | hj
      · exact .sleep _
      · exact hb j hj
      · exact .unwarp ..
      · exact hr j hj
    | _ => exact ⟨rfl, rfl, rfl, hr⟩

/-- **A density is a quicker tempo.** Take a thread at `p` a beat, and a block with
`time_warp`s, sleeps and notes in it. At `d` times the density, every note is heard
when it is at `p / d` a beat, whatever the block sees, and the thread wakes at the
same times. -/
theorem density_is_a_tempo (hp : p.q = p'.q * d.q) (st : St) (body : List Instr) (hb : ∀ i ∈ body, Plain i) (seen : Seen Val) :
    let c : Cfg := ⟨{ st with own := some p, dens := st.dens * d.q }, body⟩
    let c' : Cfg := ⟨{ st with own := some p' }, body⟩
    c.sounds h seen = c'.sounds h seen ∧ (c.walk h seen).st.place = (c'.walk h seen).st.place ∧
      (c.walk h seen).st.now = (c'.walk h seen).st.now := by
  intro c c'
  have H : Twin p p' d c c' := ⟨rfl, rfl, rfl, hb⟩
  clear_value c c'
  induction seen generalizing c c' with
  | nil =>
    refine ⟨rfl, ?_, ?_⟩
    · show c.st.place = c'.st.place; rw [H.st]; rfl
    · show c.st.now = c'.st.now; rw [H.st]
  | cons o seen ih =>
    obtain ⟨a1, a2⟩ := ih _ _ (H.step (h := h) hp o)
    refine ⟨?_, a2⟩
    simp only [Cfg.sounds, a1]
    congr 1
    have e : ∀ l, c.st.plays l = c'.st.plays l := fun l => by
      rw [H.st]; simp only [St.plays, H.own, Option.isNone_some, Bool.false_eq_true, false_and, if_false]; rfl
    rw [H.todo]
    simp only [e]

/-- **The docs' rule is not.** `b * dens` is a `time_warp b` that no density
shares out. Its block then starts somewhere else at `d` times the density than at
the quicker tempo, for any density but 1. -/
theorem left_alone_is_not (hp : p.q = p'.q * d.q) (hd : d.q ≠ 1) {b : Rat} (hb : b ≠ 0) (st : St) (hs : st.dens = 1) (body : List Instr) (o o' : Option (Entry Val)) :
    let c : Cfg := ⟨{ st with own := some p, dens := st.dens * d.q }, [.timeWarp (b * (st.dens * d.q)) body]⟩
    let c' : Cfg := ⟨{ st with own := some p' }, [.timeWarp b body]⟩
    ((c.step exact o).step exact o').st.place = st.place + b * p.q ∧
    ((c'.step exact o).step exact o').st.place = st.place + b * p.q / d.q ∧
    st.place + b * p.q ≠ st.place + b * p.q / d.q := by
  have h1 := d.pos
  have h2 := p'.pos
  obtain ⟨now, beat, own, lead, behind, back, warp, first, dens, reach, on, rejoins, grid, since, got⟩ := st
  simp only at hs
  subst hs
  have e1 : b * (1 * d.q) / (1 * d.q) * p.q = b * p.q := by grind
  have e2 : b / 1 * p'.q = b * p.q / d.q := by rw [hp]; grind
  refine ⟨?_, ?_, fun h => hd ?_⟩
  · simp only [Cfg.step, List.cons_append, ownWake, exact, St.place, St.shift, Option.getD_some]
    split <;> (try rw [e1]) <;> time_arith
  · simp only [Cfg.step, List.cons_append, ownWake, exact, St.place, St.shift, Option.getD_some]
    split <;> (try rw [e2]) <;> time_arith
  · have h3 : b * p.q = b * p.q / d.q := by clear e1 e2; time_arith
    have h4 : p.q ≠ 0 := Rat.ne_of_gt p.pos
    grind

#print axioms density_is_a_tempo
#print axioms left_alone_is_not

end Ahead
