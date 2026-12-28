-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Hear

/-
# A thread that keeps its own time

A thread is never told the time. A language can work it out from what the
thread has seen, one step at a time. `Clocked.run` says that is never wrong,
for any language whose steps move its idea of the time as its actions say.
`Tempo.lean` and `Ahead.lean` both are.
-/

set_option linter.unusedVariables false
set_option linter.unusedSimpArgs false
set_option linter.deprecated false

open Store

namespace Tempo

variable {V C : Type}

/-- The time after a wait that was to end at `till`. -/
def after (now till : Time) : Option (Entry V) → Time
  | some e => e.key.time
  | none => if till ≤ now then now else till

/-- The time after a `sleep` of `d`. -/
def slept (now : Time) (d : Rat) : Time := if d ≤ 0 then now else now + d

/-- What a step should make of the time. -/
def told (now : Time) (o : Option (Entry V)) : Act V C → Time
  | .sleep d => slept now d
  | .sync _ => (o.map (·.key.time)).getD now
  | .syncTill _ till => after now till o
  | _ => now

/-- A language that goes one step at a time and keeps the time as it goes. `walk`
is where a thread is after all it has seen. -/
structure Steps (act : C → Act V C) (step : C → Option (Entry V) → C) (walk : C → Seen V → C) (now : C → Time) : Prop where
  nil   : ∀ c, walk c [] = c
  snoc  : ∀ c seen o, walk c (seen ++ [o]) = step (walk c seen) o
  time  : ∀ c o, now (step c o) = told (now c) o (act c)
  child : ∀ c s, act c = .spawn s → now s.prog = now c

/-- A thread's own idea of the time is right, and what it waits for is what
its program asked for. -/
structure Clocked (act : C → Act V C) (walk : C → Seen V → C) (now : C → Time) (th : Thread V C) : Prop where
  now   : now (walk th.prog th.seen) = th.time
  wait  : ∀ as since, th.status = .waiting as since → act (walk th.prog th.seen) = .sync as.pat
  waitT : ∀ as since till, th.status = .waitingTill as since till →
            act (walk th.prog th.seen) = .syncTill as.pat till ∧ th.time < till

variable {act : C → Act V C} {step : C → Option (Entry V) → C} {walk : C → Seen V → C} {now : C → Time}

theorem Clocked.effect (L : Steps act step walk now) {th th' : Thread V C} {s : Store V} {W : Rat} {w r ch}
    (H : Clocked act walk now th) (he : th.effect (fun _ c seen => act (walk c seen)) s W = some (th', w, r, ch)) :
    Clocked act walk now th' ∧ ∀ x, ch = some x → Clocked act walk now x := by
  have hn := H.now
  unfold Thread.effect at he
  split at he
  · rename_i as since hst
    simp only [Option.map_eq_some_iff] at he
    obtain ⟨a, _, he⟩ := he
    cases he
    refine ⟨⟨?_, by simp, by simp⟩, by simp⟩
    rw [L.snoc, L.time, H.wait as since hst]; rfl
  · rename_i as since till hst
    obtain ⟨hact, hlt⟩ := H.waitT as since till hst
    split at he
    · cases he
      refine ⟨⟨?_, by simp, by simp⟩, by simp⟩
      rw [L.snoc, L.time, hact]; rfl
    · cases he
      refine ⟨⟨?_, by simp, by simp⟩, by simp⟩
      rw [L.snoc, L.time, hact]
      simp only [told, after, hn]
      rw [if_neg (Time.not_le.mpr hlt)]
  · rename_i hst
    split at he
    · rename_i a v d hact
      have hact : act (walk th.prog th.seen) = _ := hact
      cases he
      refine ⟨⟨?_, by simp [hst], by simp [hst]⟩, by simp⟩
      rw [L.snoc, L.time, hact]; exact hn
    · rename_i as back hact
      have hact : act (walk th.prog th.seen) = _ := hact
      split at he
      · cases he
        refine ⟨⟨?_, by simp [hst], by simp [hst]⟩, by simp⟩
        rw [L.snoc, L.time, hact]; exact hn
      · cases he; exact ⟨⟨hn, by simp, by simp⟩, by simp⟩
    · rename_i as hact
      have hact : act (walk th.prog th.seen) = _ := hact
      split at he
      · rename_i a ha
        cases he
        refine ⟨⟨?_, by simp [hst], by simp [hst]⟩, by simp⟩
        rw [L.snoc, L.time, hact]; exact (missed_some_mem ha).2.1.2.1
      · cases he
        refine ⟨⟨hn, fun as' since e => ?_, by simp⟩, by simp⟩
        simp only [Status.waiting.injEq] at e
        rw [← e.1]; exact hact
    · rename_i as till hact
      have hact : act (walk th.prog th.seen) = _ := hact
      split at he
      · rename_i hle
        cases he
        refine ⟨⟨?_, by simp [hst], by simp [hst]⟩, by simp⟩
        rw [L.snoc, L.time, hact]
        simp only [told, after, hn, if_pos hle]
      · rename_i hle
        cases he
        refine ⟨⟨hn, by simp, fun as' since till' e => ?_⟩, by simp⟩
        simp only [Status.waitingTill.injEq] at e
        rw [← e.1, ← e.2.2]; exact ⟨hact, Time.not_le.mp hle⟩
    · rename_i d hact
      have hact : act (walk th.prog th.seen) = _ := hact
      cases he
      refine ⟨⟨?_, by simp [hst], by simp [hst]⟩, by simp⟩
      rw [L.snoc, L.time, hact]; simp only [hn, told, slept]
    · rename_i prog hact
      have hact : act (walk th.prog th.seen) = _ := hact
      cases he
      refine ⟨⟨?_, by simp [hst], by simp [hst]⟩, ?_⟩
      · rw [L.snoc, L.time, hact]; exact hn
      · intro x hx
        cases hx
        refine ⟨?_, by simp [Thread.child], by simp [Thread.child]⟩
        simp only [Thread.child]
        rw [L.nil, L.child _ _ hact]; exact hn
    · cases he; exact ⟨⟨hn, by simp, by simp⟩, by simp⟩
  · cases he

/-- In any run, every thread knows what time it is. -/
theorem Clocked.run (L : Steps act step walk now) {s s' : Sys V C} {ks : List Key} (hr : Run s ks s')
    (hl : s.lang = fun _ c seen => act (walk c seen)) (H : ∀ th ∈ s.threads, Clocked act walk now th) :
    ∀ th ∈ s'.threads, Clocked act walk now th := by
  induction hr with
  | nil => exact H
  | @cons s s₁ s₂ κ ks ht hr ih =>
    cases ht with
    | mk hn =>
      rename_i t
      apply ih ((Sys.act_lang s t).1.trans hl)
      obtain ⟨ht, hk, _⟩ := Sys.next_spec hn
      obtain ⟨t', w, r, ch, he⟩ := Thread.effect_isSome (lang := s.lang) (W := s.window) hk
      have E := Clocked.effect L (H t ht) (hl ▸ he)
      intro x hx
      simp only [Sys.act, he] at hx
      rcases Sys.mem_after x hx with rfl | ⟨hx, _⟩ | hc
      · exact E.1
      · exact H x hx
      · exact E.2 x hc

end Tempo
