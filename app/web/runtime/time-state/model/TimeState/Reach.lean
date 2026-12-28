-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Density
import TimeState.Limit

/-
# Theorems 40 and 41: how far back a `get` can look

**40.** Whether a `get` is too far back depends only on how many beats back it is,
by the thread's own BPM (`reach_own`) or on Link (`reach_link`), through any
changes of tempo on the way. A density counts as the quicker tempo it is
(`reach_dense`). The scheduler keeps values for a time in seconds, the same for
everyone. If that is long enough, it never refuses what the language lets through
(`reach_kept`).

**41.** Both numbers can be made bigger later. Until some `get` is refused, a
session runs the same, step for step, with a longer window (`longer_window`) and
with more beats (`more_beats`). So all a bigger one does is turn errors into
answers, and keep more. That isn't so of a `get` with a guard, which goes no
further than the window and can find nothing there: `guards_go_further`.
-/

open Store

/-! ## A longer window -/

section
variable {V P : Type}

/-- If the thread whose turn it is would do the same at every step, the run is the
same run. -/
theorem same_steps {lang' : List Nat → P → Seen V → Act V P} {W' : Rat} (upTo : Time) : ∀ (fuel : Nat) (s : Sys V P),
    (∀ n, n < fuel → ∀ th k, (s.runFor upTo n).next = some (th, k) → k.time < upTo →
      th.effect lang' (s.runFor upTo n).store W' = th.effect s.lang (s.runFor upTo n).store s.window) →
    ({ s with lang := lang', window := W' } : Sys V P).runFor upTo fuel = { s.runFor upTo fuel with lang := lang', window := W' } := by
  intro fuel
  induction fuel with
  | zero => intro s _; rfl
  | succ f ih =>
    intro s H
    have hn : ({ s with lang := lang', window := W' } : Sys V P).next = s.next := rfl
    simp only [Sys.runFor, Sys.step?, hn]
    cases hs : s.next with
    | none => rfl
    | some x =>
      obtain ⟨th, k⟩ := x
      by_cases hk : k.time < upTo
      · have he := H 0 (Nat.succ_pos _) th k hs hk
        simp only [Sys.runFor] at he
        have ha : ({ s with lang := lang', window := W' } : Sys V P).act th = { s.act th with lang := lang', window := W' } := by
          simp only [Sys.act, he]
          cases th.effect s.lang s.store s.window <;> rfl
        simp only [ite_eq_left hk, ha]
        refine ih (s.act th) fun n hn' t k' ht hk' => ?_
        have hr : s.runFor upTo (n + 1) = (s.act th).runFor upTo n := by simp only [Sys.runFor, Sys.step?, hs, ite_eq_left hk]
        have := H (n + 1) (Nat.succ_lt_succ hn') t k' (hr ▸ ht) hk'
        rw [hr] at this
        rw [this, (Sys.act_lang s th).1, (Sys.act_lang s th).2]
      · simp only [ite_eq_right hk]

/-- No thread has been refused anything. -/
def Sys.Unrefused (s : Sys V P) : Prop := ∀ th ∈ s.threads, th.status ≠ .failed

/-- If nobody has been by the next step, this one wasn't refused. -/
theorem not_refused {upTo : Time} {s : Sys V P} {n : Nat} {th : Thread V P} {k : Key} (hs : (s.runFor upTo n).next = some (th, k))
    (hk : k.time < upTo) (hu : (s.runFor upTo (n + 1)).Unrefused) {th' : Thread V P} {w r c}
    (he : th.effect (s.runFor upTo n).lang (s.runFor upTo n).store (s.runFor upTo n).window = some (th', w, r, c)) : th'.status ≠ .failed := by
  induction n generalizing s with
  | zero =>
    simp only [Sys.runFor] at hs he
    simp only [Sys.runFor, Sys.step?, hs, ite_eq_left hk, Sys.act, he] at hu
    exact hu th' (List.mem_append_left _ (List.mem_map.mpr ⟨th, (Sys.next_spec hs).1, by simp⟩))
  | succ n ih =>
    simp only [Sys.runFor] at hs he hu
    cases h : s.step? upTo with
    | none =>
      simp only [h] at hs
      simp only [Sys.step?, hs, ite_eq_left hk] at h; cases h
    | some s' =>
      simp only [h] at hs he hu
      exact ih hs hu he

theorem runFor_lang (upTo : Time) (s : Sys V P) (n : Nat) : (s.runFor upTo n).lang = s.lang ∧ (s.runFor upTo n).window = s.window := by
  induction n generalizing s with
  | zero => exact ⟨rfl, rfl⟩
  | succ n ih =>
    simp only [Sys.runFor]
    cases h : s.step? upTo with
    | none => exact ⟨rfl, rfl⟩
    | some s' =>
      simp only [Sys.step?] at h
      split at h
      · split at h
        · cases h
          exact ⟨(ih _).1.trans (Sys.act_lang s _).1, (ih _).2.trans (Sys.act_lang s _).2⟩
        · cases h
      · cases h

/-- **A longer window changes nothing until a `get` is refused.** The threads, what
each has seen, and every entry are the same, step for step, as long as nobody has
been refused and no `get` has a guard. -/
theorem longer_window {s : Sys V P} {W' : Rat} (hW : s.window ≤ W') (upTo : Time) (fuel : Nat)
    (hu : ∀ n, n ≤ fuel → (s.runFor upTo n).Unrefused)
    (hg : ∀ path prog seen ask back, s.lang path prog seen = .get ask back → ask.guard = none) :
    ({ s with window := W' } : Sys V P).runFor upTo fuel = { s.runFor upTo fuel with window := W' } := by
  have key := same_steps (lang' := s.lang) (W' := W') upTo fuel s fun n hn th k hs hk => ?_
  · have e : ({ s.runFor upTo fuel with lang := s.lang, window := W' } : Sys V P) = { s.runFor upTo fuel with window := W' } := by
      rw [← (runFor_lang upTo s fuel).1]
    exact key.trans e
  · have hl := runFor_lang upTo s n
    have hok := fun {th' w r c} he => not_refused (th' := th') (w := w) (r := r) (c := c) hs hk (hu (n + 1) hn) he
    rw [hl.1, hl.2] at hok
    cases hst : th.status with
    | running =>
      cases ha : s.lang th.path th.prog th.seen with
      | get ask back =>
        have hgn := hg _ _ _ _ _ ha
        by_cases hb : 0 ≤ back ∧ back ≤ s.window
        · have hb' : 0 ≤ back ∧ back ≤ W' := ⟨hb.1, Rat.le_trans hb.2 hW⟩
          have hlook : th.look W' ask = th.look s.window ask := by simp only [Thread.look, hgn, Option.map_none]
          simp only [Thread.effect, hst, ha]
          rw [ite_eq_left hb, ite_eq_left hb', hlook]
        · exact absurd rfl (hok (by simp only [Thread.effect, hst, ha]; rw [ite_eq_right hb]))
      | _ => simp only [Thread.effect, hst, ha]
    | _ => simp only [Thread.effect, hst]
end

namespace Ahead
open Tempo (Per Val exact linesOf beatAt timeAt)

variable {h : Rat → Rat}

/-! ## More beats -/

def Cfg.withReach (c : Cfg) (r : Rat) : Cfg := ⟨{ c.st with reach := r }, c.todo⟩

/-- How many beats a program can look back isn't the program's to say. -/
def settled : Act Val Cfg → Act Val Cfg
  | .spawn new => .spawn { new with prog := new.prog.withReach 32 }
  | a => a

/-- The language, where a `get` may look `r` beats back. -/
def speaks (h : Rat → Rat) (r : Rat) : List Nat → Cfg → Seen Val → Act Val Cfg :=
  fun _ c seen => settled (((c.walk h seen).withReach r).act h)

/-- What a thread learns is the same however far back it may look, so it makes no
difference if that is set at the start or at the end. -/
theorem step_reach (c : Cfg) (r : Rat) (o : Option (Entry Val)) : (c.withReach r).step h o = (c.step h o).withReach r := by
  obtain ⟨⟨now, beat, own, lead, behind, back, warp, first, dens, reach, on, rejoins, grid, since, got⟩, todo⟩ := c
  cases todo with
  | nil => rfl
  | cons i rest =>
    cases i
    case unwarp was beat n =>
      by_cases e : on = n <;> cases beat <;> cases own <;> simp [Cfg.step, Cfg.withReach, e]
    case syncBpm as => cases warp <;> cases o with
      | none => rfl
      | some e => obtain ⟨a, k, v⟩ := e; rcases v with n | ⟨n, _ | p, m⟩ | _ | _ | _ | _ <;> rfl
    case meetSync n q ph first =>
      cases warp with
      | some w => rfl
      | none =>
        simp only [Cfg.step, Cfg.withReach, Option.isSome_none, Bool.false_eq_true, ite_false]
        by_cases hs : Tempo.stoppedOf o
        · simp only [hs, ite_true]; rfl
        · cases ht : Tempo.startedOf now o <;> cases first <;> by_cases e : on = n <;> cases own <;> simp [St.onto, hs, e]
    all_goals (cases own <;> cases warp <;> cases o <;> rfl)

theorem walk_reach (c : Cfg) (r : Rat) (seen : Seen Val) : (c.withReach r).walk h seen = (c.walk h seen).withReach r := by
  induction seen generalizing c with
  | nil => rfl
  | cons o seen ih => show ((c.withReach r).step h o).walk h seen = _; rw [step_reach, ih]; rfl

theorem ite_refused {c c' : Prop} [Decidable c] [Decidable c'] {a : Act Val Cfg} (H : c → c') (hok : (if c then a else refused) ≠ refused) :
    (if c' then a else refused) = if c then a else refused := by
  by_cases hc : c
  · rw [ite_eq_left hc, ite_eq_left (H hc)]
  · exact absurd (ite_eq_right hc) hok

theorem ite_settled {c c' : Prop} [Decidable c] [Decidable c'] {x y z z' : Act Val Cfg} (H : settled z = settled z') :
    settled (if c then x else if c' then z else y) = settled (if c then x else if c' then z' else y) := by
  split
  · rfl
  · split
    · exact H
    · rfl

/-- With more beats it asks for the same, unless it was refused. -/
theorem act_reach (c : Cfg) {r r' : Rat} (hr : r ≤ r') (hok : (c.withReach r).act h ≠ refused) :
    settled ((c.withReach r').act h) = settled ((c.withReach r).act h) := by
  have hm : r + 1 / 1000 ≤ r' + 1 / 1000 := by time_arith
  obtain ⟨⟨now, beat, own, lead, behind, back, warp, first, dens, reach, on, rejoins, grid, since, got⟩, todo⟩ := c
  cases todo with
  | nil => rfl
  | cons i rest =>
    cases i
    case get as =>
      cases own with
      | none => rfl
      | some p => exact congrArg settled (ite_refused (fun H => Rat.le_trans H (Rat.mul_le_mul_of_nonneg_right hm (Rat.le_of_lt p.pos))) hok)
    case lookBack as g l => exact congrArg settled (ite_refused (fun H => Rat.le_trans H hm) hok)
    case inThread body => rfl
    case setLead l => exact ite_settled rfl
    case setTempo l => exact ite_settled rfl
    all_goals (cases own <;> cases warp <;> rfl)

theorem act_get {c : Cfg} {ask : Ask Val} {back : Rat} (H : c.act h = .get ask back) : ask.guard = none := by
  obtain ⟨st, todo⟩ := c
  unfold Cfg.act Cfg.starts refused at H
  repeat' split at H
  all_goals first | cases H <;> rfl | cases H

theorem speaks_get {r : Rat} {path : List Nat} {c : Cfg} {seen : Seen Val} {ask : Ask Val} {back : Rat}
    (H : speaks h r path c seen = .get ask back) : ask.guard = none := by
  unfold speaks at H
  generalize ha : ((c.walk h seen).withReach r).act h = a at H
  cases a <;> simp only [settled] at H <;> cases H
  exact act_get ha

/-- **Looking back further is only a matter of memory.** With more beats, and a
longer window to match, the threads, what each has seen, and every entry are the
same, step for step, until the first time a `get` would have been refused. -/
theorem more_beats {s : Sys Val Cfg} {r r' W' : Rat} (hs : s.lang = speaks h r) (hr : r ≤ r') (hW : s.window ≤ W') (upTo : Time) (fuel : Nat)
    (hu : ∀ n, n ≤ fuel → (s.runFor upTo n).Unrefused) :
    ({ s with lang := speaks h r', window := W' } : Sys Val Cfg).runFor upTo fuel =
      { s.runFor upTo fuel with lang := speaks h r', window := W' } := by
  have a : ∀ m, m ≤ fuel → ({ s with lang := speaks h r' } : Sys Val Cfg).runFor upTo m = { s.runFor upTo m with lang := speaks h r' } := by
    intro m hm
    have := same_steps (lang' := speaks h r') (W' := s.window) upTo m s fun n hn th k hnx hk => ?_
    · refine this.trans ?_
      rw [← (runFor_lang upTo s m).2]
    · have hl := runFor_lang upTo s n
      have hok := fun {th' w r c} he => not_refused (th' := th') (w := w) (r := r) (c := c) hnx hk (hu (n + 1) (by omega)) he
      rw [hl.1, hl.2, hs] at hok
      rw [hs]
      cases hst : th.status with
      | running =>
        have he : speaks h r' th.path th.prog th.seen = speaks h r th.path th.prog th.seen := by
          refine act_reach _ hr fun hx => ?_
          have ha : speaks h r th.path th.prog th.seen = refused := by unfold speaks; rw [hx]; rfl
          exact hok (by simp only [Thread.effect, hst, ha, refused]; rw [ite_eq_right fun x => absurd x.1 (by decide +kernel)]) rfl
        simp only [Thread.effect, hst, he]
      | _ => simp only [Thread.effect, hst]
  have b := longer_window (s := { s with lang := speaks h r' }) (W' := W') hW upTo fuel
    (fun n hn => by rw [a n hn]; exact hu n hn) (fun p _ _ _ _ H => speaks_get (path := p) H)
  refine b.trans ?_
  rw [a fuel (Nat.le_refl _)]

/-! ## Theorem 40: how far is in beats -/

/-- At its own BPM, `n` beats back is let through if `n` is no more than the most,
whatever the BPM is. -/
theorem reach_own {st : St} {p : Per} (hp : st.own = some p) (as : List Addr) (rest : List Instr) (n : Rat)
    (hn : st.looksBack * st.dens = n * p.q) :
    Cfg.act h ⟨st, .get as :: rest⟩ = if n ≤ st.most then .get (Ask.of as) st.looksBack else refused := by
  have e : st.looksBack * st.dens ≤ st.most * p.q ↔ n ≤ st.most := by
    rw [hn]; exact ⟨fun H => Rat.le_of_mul_le_mul_right H p.pos, fun H => Rat.mul_le_mul_of_nonneg_right H (Rat.le_of_lt p.pos)⟩
  simp only [Cfg.act, hp, e]

/-- On Link too, from beat `b` to the beat `n` before it, whatever changes of tempo
there are between them. -/
theorem reach_link {st : St} {g l : Option (Entry Val)} (hj : Tempo.Joined st.first (linesOf g)) (as : List Addr) (rest : List Instr)
    (b n : Rat) (hb : st.now + st.leads l = timeAt st.first (linesOf g) b)
    (hn : st.looksBack = timeAt st.first (linesOf g) b - timeAt st.first (linesOf g) (b - n)) :
    Cfg.act exact ⟨st, .lookBack as g l :: rest⟩ = if n * st.dens ≤ st.most then .get (Ask.of as) st.looksBack else refused := by
  have e : st.beatsBack exact g l = n := by
    simp only [St.beatsBack, exact, hn, hb]
    rw [show timeAt st.first (linesOf g) b - (timeAt st.first (linesOf g) b - timeAt st.first (linesOf g) (b - n)) =
      timeAt st.first (linesOf g) (b - n) by time_arith, Tempo.beatAt_timeAt hj, Tempo.beatAt_timeAt hj]
    time_arith
  simp only [Cfg.act, e]

/-- At `d` times the density it is as far as at `d` times the BPM. -/
theorem reach_dense {p p' d : Per} (hp : p.q = p'.q * d.q) (st : St) (as : List Addr) (rest : List Instr) :
    Cfg.act h ⟨{ st with own := some p, dens := st.dens * d.q }, .get as :: rest⟩ =
      Cfg.act h ⟨{ st with own := some p' }, .get as :: rest⟩ := by
  have e : st.looksBack * (st.dens * d.q) ≤ st.most * p.q ↔ st.looksBack * st.dens ≤ st.most * p'.q := by
    rw [hp, ← Rat.mul_assoc, ← Rat.mul_assoc]
    exact ⟨fun H => Rat.le_of_mul_le_mul_right H d.pos, fun H => Rat.mul_le_mul_of_nonneg_right H (Rat.le_of_lt d.pos)⟩
  show (if st.looksBack * (st.dens * d.q) ≤ st.most * p.q then Act.get (Ask.of as) st.looksBack else refused) =
    (if st.looksBack * st.dens ≤ st.most * p'.q then Act.get (Ask.of as) st.looksBack else refused)
  simp only [e]

/-- If the window is as long as that many beats, the scheduler never refuses one the
language lets through. -/
theorem reach_kept {st : St} {p : Per} (hp : st.own = some p) {W : Rat} (hd : 0 < st.dens) (hW : st.most * p.q ≤ W * st.dens)
    (as : List Addr) (rest : List Instr) (hok : Cfg.act h ⟨st, .get as :: rest⟩ ≠ refused) :
    Cfg.act h ⟨st, .get as :: rest⟩ = .get (Ask.of as) st.looksBack ∧ st.looksBack ≤ W := by
  simp only [Cfg.act, hp] at hok ⊢
  split at hok
  · rename_i hle
    exact ⟨by rw [ite_eq_left hle], Rat.le_of_mul_le_mul_right (Rat.le_trans hle hW) hd⟩
  · exact absurd rfl hok

/-! ## But not so with a guard -/

/-- `/a` is 1, then 20, then 30. At 8, a `get` for less than 10 finds nothing in a
window of 4, and the 1 in a window of 8. -/
theorem guards_go_further :
    let S : Store Nat := [(0, 1), (3, 20), (5, 30)].map fun (t, n) => ⟨"/a", ⟨t, 0, ⟨0, [0], t.num.toNat⟩⟩, n⟩
    let th : Thread Nat Unit := { path := [1], prio := 0, prog := (), seen := [], time := 8, round := 0, n := 0, kids := 0, status := .running }
    let ask : Ask Nat := { addr := (· == "/a"), guard := some fun _ n => decide (n < 10) }
    (S.get (th.look 4 ask) th.key).map (·.val) = none ∧ (S.get (th.look 8 ask) th.key).map (·.val) = some 1 := by
  decide +kernel

#print axioms longer_window
#print axioms more_beats
#print axioms reach_own
#print axioms reach_link
#print axioms reach_dense
#print axioms reach_kept
#print axioms guards_go_further

end Ahead
