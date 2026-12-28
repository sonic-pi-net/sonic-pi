-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Moving

/-
# More sessions whose tempo moves, computed
-/

set_option linter.unusedVariables false
set_option linter.unusedSimpArgs false

open Store

namespace Tempo

section Examples
open Before

/-- `set_link_bpm!` in the code, twice, while the others sleep. In the steady
session two actions that do nothing take its place. -/
def setsTempo (set : Per → List Instr) : List (Thread Val Cfg) :=
  players ++ [thread 3 ([.sleep (len 1 2)] ++ set 7 ++ [.sleep 2] ++ set 33)]
example : let b := (session (setsTempo fun p => [.setTempo p]) []).runFor 150 1000
    let a := (session (setsTempo fun _ => [.get [], .get []]) []).runFor (flatTime 20 20 b.store 150) 1000
    (lines b.store).length = 2 ∧ heard a ≠ heard b ∧ deeds id a = deeds (flatTime 20 20 b.store) b := by decide +kernel

/-! ### What the rule for tempo changes is for

A DAW moves its playhead: at 30 the beat jumps on by 2. The new line doesn't
join the one before it, so it breaks the rule. Beat 4 comes round before beat 3
does, and the `get` on beat 4 misses the `set` on beat 3. -/
def jump : Store Val := [input 30 0 tempoAddr (.tempo [⟨50, 7 / 2, 20⟩])]
def sleepers : List (Thread Val Cfg) := programs [[.sleep 3, .set "/a" 1], [.sleep 4, .get ["/a"]]]
example : got ((session sleepers jump).runFor 1000 1000) = [[], []] ∧ got ((session sleepers []).runFor 1000 1000) = [[], [1]] := by decide +kernel

end Examples

end Tempo
