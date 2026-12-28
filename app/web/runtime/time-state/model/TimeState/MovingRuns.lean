-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Moving

/-
# Sessions whose tempo moves, computed
-/

set_option linter.unusedVariables false
set_option linter.unusedSimpArgs false

open Store

namespace Tempo

/-! ## Computed sessions -/

section Examples
open Before

/-- A beat lasts 20 to begin with. A DAW shortens it step by step to 5, and
puts it back to 20 at 66. -/
def ramp : Store Val := curve 20 0 [] [(0, 19), (6, 17), (12, 15), (18, 13), (24, 11), (30, 9), (36, 7), (42, 5), (66, 20)]

/-- The two sessions side by side, run to the same beat. The notes come at
other times, and everything is on the same beat. -/
example : let b := (session players ramp).runFor 90 1000
    let a := (session players []).runFor (flatTime 20 20 b.store 90) 1000
    (heard b).map (·.length) = [6, 8, 4] ∧ heard a ≠ heard b ∧ deeds id a = deeds (flatTime 20 20 b.store) b := by decide +kernel

/-- `any_curve` applies to it: this session meets every condition. -/
example : (session players ramp).WellFormed ∧ (∀ th ∈ (session players ramp).threads, Fresh 20 th ∧ th.time = 0 ∧ PlainIf False th.prog.todo) ∧
    Rising 0 [((0 : Time), (19 : Per)), (6, 17), (12, 15), (18, 13), (24, 11), (30, 9), (36, 7), (42, 5), (66, 20)] ∧
    ∃ s', RunsTo 90 (session players ramp) s' := by
  have hthree : ∀ P : Thread Val Cfg → Prop, (∀ is i, is ∈ parts → P (thread i is)) → ∀ th ∈ (session players ramp).threads, P th := by
    intro P h th hth
    simp only [session, players, parts, programs, List.zipIdx, List.map_cons, List.map_nil, List.mem_cons, List.not_mem_nil, or_false] at hth
    rcases hth with rfl | rfl | rfl
    · exact h _ 0 (by simp [parts])
    · exact h _ 1 (by simp [parts])
    · exact h _ 2 (by simp [parts])
  have hone : ∀ th ∈ (session players ramp).threads, th.path.length = 1 := hthree _ fun _ _ _ => rfl
  have hins : ∀ e ∈ (session players ramp).store, e.key.step.thread = [9] := by decide +kernel
  refine ⟨⟨by decide +kernel, by unfold KeysUnique; decide +kernel, by decide +kernel, ?_, ?_, rfl, ?_, ?_, by decide +kernel⟩, ?_, ?_, ?_⟩
  · intro x hx th hth j rest h
    have := congrArg List.length h
    rw [List.length_append, hone x hx, hone th hth] at this; simp at this
  · intro e he th hth j rest h
    have := congrArg List.length h
    rw [List.length_append, hins e he, hone th hth] at this; simp at this
  · exact hthree _ fun _ _ _ e he => by cases he
  · exact hthree _ fun _ _ _ => ⟨fun k h => (by cases h), fun as since h => (by cases h), fun as since till h => (by cases h)⟩
  · refine hthree _ fun is i his => ?_
    have hp : PlainIf False is := by
      simp only [parts, List.mem_cons, List.not_mem_nil, or_false] at his
      rcases his with rfl | rfl | rfl <;>
        simp only [List.replicate, List.flatten_cons, List.flatten_nil, List.cons_append, List.nil_append, PlainIf] <;> decide
    exact ⟨⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, hp.plain⟩, rfl, hp⟩
  · simp only [Rising]; decide +kernel
  · exact ⟨_, runFor_runsTo 1000 (by decide +kernel)⟩

end Examples

end Tempo
