-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Steady

/-
# Theorem 16: a tempo that moves changes when, never what

* `tempo_moves`: a session whose tempo moves, against the same session at one
  tempo throughout. Every thread does the same things on the same beats.
* `any_two_tempos`: so two sessions that differ only in what their tempos do
  are the same, beat for beat.
* `any_curve`: a DAW's tempo automation, against the very same session with the
  automation removed.

Tempo changes from code need no condition: `set_link_bpm!` always keeps the rule
(`all_fit`). One from outside must join on to the tempo before it and start at
least a schedule-ahead after it is made (`Fits`). Threads must be on Link with
the session's schedule-ahead. `Slower.lean` shows `use_bpm` and `use_real_time`
reading something else at another tempo.
-/

set_option linter.unusedVariables false
set_option linter.unusedSimpArgs false
set_option linter.deprecated false
set_option linter.unusedSectionVars false

open Store

namespace Tempo

/-- A thread about to start, on Link, at the session's schedule-ahead. -/
structure Fresh (p : Per) (th : Thread Val Cfg) : Prop where
  seen   : th.seen = []
  status : th.status = .running
  last   : th.last = none
  heard  : th.heard = []
  awaited : th.awaited = .nothing
  now    : th.prog.st.now = th.time
  own    : th.prog.st.own = none
  lead   : th.prog.st.lead = ahead
  first  : th.prog.st.first = p
  plain  : Plain th.prog.todo

/-! ## `set_link_bpm!` keeps the rule for a tempo change -/

/-- `Plain`, with `set_link_bpm!` only if `code`. -/
def PlainIf (code : Prop) : List Instr → Prop
  | [] => True
  | .set a _ :: is => a ≠ tempoAddr ∧ PlainIf code is
  | .get as :: is => tempoAddr ∉ as ∧ PlainIf code is
  | .sync as :: is => tempoAddr ∉ as ∧ PlainIf code is
  | .inThread body :: is => PlainIf code body ∧ PlainIf code is
  | .play _ :: is => PlainIf code is
  | .sleep _ :: is => PlainIf code is
  | .useLink :: is => PlainIf code is
  | .setTempo _ :: is => code ∧ PlainIf code is
  | _ :: _ => False

/-- `e` was written by a thread that had just read the tempo. -/
def Made (p : Per) (S : Store Val) (e : Entry Val) : Prop :=
  ∃ k per, (∀ z ∈ S, IsTempo z → (z.key < e.key ↔ z.key < k)) ∧
    e.val = .tempo (change p (linesOf (S.get [tempoAddr] k)) e.key.time per)

def Setting (code : Prop) (p : Per) (S : Store Val) (x : Thread Val Cfg) : List Instr → Prop
  | .putTempo ls :: is => code ∧ (∃ g per, JustRead S x g ∧ ls = change p (linesOf g) x.time per) ∧ PlainIf code is
  | .toBeat _ :: is => PlainIf code is
  | .aim _ _ :: is => PlainIf code is
  | is => PlainIf code is

theorem PlainIf.setting {code : Prop} {p : Per} {S : Store Val} {x : Thread Val Cfg} {is : List Instr} (h : PlainIf code is) :
    Setting code p S x is := by
  cases is with
  | nil => trivial
  | cons i is => cases i <;> first | exact h | (simp only [PlainIf] at h; done)

/-- What holds of every thread as the session runs. -/
structure Sets (code : Prop) (p : Per) (S : Store Val) (x : Thread Val Cfg) : Prop where
  own   : (here x).st.own = none
  first : (here x).st.first = p
  step  : InStep exact x
  todo  : Setting code p S x (here x).todo

theorem sets_step {code : Prop} {p : Per} {S s : Store Val} {W : Rat} (hu : KeysUnique S) (hW : 0 ≤ W) {x : Thread Val Cfg} {κ : Key}
    (H : Sets code p S x) {x' : Thread Val Cfg} {w r ch} (hn : x.nextKey s = some κ)
    (he : x.effect (eval exact) s W = some (x', w, r, ch)) (N : Now S s x κ w) :
    Sets code p S x' ∧ (∀ c, ch = some c → Sets code p S c) ∧ ∀ e, w = some e → IsTempo e → code ∧ Made p S e := by
  have hi := InStep.effect H.step he
  have now := H.step.now
  have hwait := H.step.wait
  have hwaitT := H.step.waitT
  change (here x).st.now = x.time at now
  change ∀ as since, x.status = _ → (here x).act exact = _ at hwait
  change ∀ as since till, x.status = _ → (here x).act exact = _ ∧ _ at hwaitT
  have own := H.own
  have first := H.first
  have htodo := H.todo
  -- the next place, after seeing `o`
  have next : ∀ (z : Thread Val Cfg) (o : Option (Entry Val)), z.prog = x.prog → z.seen = x.seen ++ [o] → InStep exact z →
      ((here x).step exact o).st.own = none → ((here x).step exact o).st.first = p →
      Setting code p S z ((here x).step exact o).todo → Sets code p S z := by
    intro z o h1 h2 h3 h4 h5 h6
    have e := here_snoc h1 h2
    exact ⟨by rw [e]; exact h4, by rw [e]; exact h5, h3, by rw [e]; exact h6⟩
  cases hxc : here x with
  | mk st todo =>
    obtain ⟨xnow, beat, xown, xlead, xfirst⟩ := st
    rw [hxc] at own first now htodo hwait hwaitT next
    simp only at own first now htodo
    subst own; subst first; subst now
    cases hx : x.status with
    | waiting as since =>
      have ha := hwait as since hx
      simp only [Thread.effect, hx, Option.map_eq_some_iff] at he
      obtain ⟨a, _, he⟩ := he; cases he
      refine ⟨?_, by simp, by simp⟩
      cases todo with
      | nil => simp [Cfg.act] at ha
      | cons i is =>
        cases i <;> simp only [Cfg.act, reduceCtorEq] at ha
        case awaitPlay => change PlainIf _ _ at htodo; simp only [PlainIf] at htodo
        case sync as' =>
          have hp : PlainIf code is := by change PlainIf _ _ at htodo; simp only [PlainIf] at htodo; exact htodo.2
          exact next _ (some a) rfl rfl hi.1 rfl rfl (by show PlainIf _ _; simpa only [PlainIf] using hp)
    | waitingTill as since till =>
      have ha := (hwaitT as since till hx).1
      have : ∃ o, x'.prog = x.prog ∧ x'.seen = x.seen ++ [o] ∧ w = none ∧ ch = none := by
        simp only [Thread.effect, hx] at he
        split at he <;> cases he <;> exact ⟨_, rfl, rfl, rfl, rfl⟩
      obtain ⟨o, h1, h2, rfl, rfl⟩ := this
      refine ⟨?_, by simp, by simp⟩
      cases todo with
      | nil => simp [Cfg.act] at ha
      | cons i is =>
        cases i <;> simp only [Cfg.act, reduceCtorEq] at ha
        case land => change PlainIf _ _ at htodo; simp only [PlainIf] at htodo
        case landPlaying => change PlainIf _ _ at htodo; simp only [PlainIf] at htodo
        case aim b g =>
          have hp : PlainIf code is := htodo
          refine next _ o h1 h2 hi.1 ?_ ?_ ?_ <;> cases o <;> first | rfl | exact hp | exact hp.setting
    | stopped => simp [Thread.nextKey, hx] at hn
    | failed => simp [Thread.nextKey, hx] at hn
    | running =>
      have hκ : κ = x.key := by simp only [Thread.nextKey, hx, Option.some.injEq] at hn; exact hn.symm
      subst hκ
      have ax : eval exact x.path x.prog x.seen = Cfg.act exact ⟨⟨x.time, beat, none, xlead, xfirst⟩, todo⟩ := by
        show (here x).act exact = _; rw [hxc]
      cases todo with
      | nil =>
        rw [effect_stop hx ax] at he; cases he
        refine ⟨⟨?_, ?_, hi.1, ?_⟩, by simp, by simp⟩
        · show (here x).st.own = _; rw [hxc]
        · show (here x).st.first = _; rw [hxc]
        · show Setting _ _ _ _ (here x).todo; rw [hxc]; exact htodo
      | cons i is =>
        cases i
        case useBpm => change PlainIf _ _ at htodo; simp only [PlainIf] at htodo
        case useRealTime => change PlainIf _ _ at htodo; simp only [PlainIf] at htodo
        case link => change PlainIf _ _ at htodo; simp only [PlainIf] at htodo
        case setLinkBpm => change PlainIf _ _ at htodo; simp only [PlainIf] at htodo
        case seek => change PlainIf _ _ at htodo; simp only [PlainIf] at htodo
        case land => change PlainIf _ _ at htodo; simp only [PlainIf] at htodo
        case again => change PlainIf _ _ at htodo; simp only [PlainIf] at htodo
        case linkSync => change PlainIf _ _ at htodo; simp only [PlainIf] at htodo
        case awaitPlay => change PlainIf _ _ at htodo; simp only [PlainIf] at htodo
        case reckon => change PlainIf _ _ at htodo; simp only [PlainIf] at htodo
        case seekPlaying => change PlainIf _ _ at htodo; simp only [PlainIf] at htodo
        case landPlaying => change PlainIf _ _ at htodo; simp only [PlainIf] at htodo
        case set a n =>
          change PlainIf _ _ at htodo; simp only [PlainIf] at htodo
          rw [effect_set hx ax] at he; cases he
          exact ⟨next _ none rfl rfl hi.1 rfl rfl htodo.2.setting, by simp, fun e h1 h2 => by cases h1; exact absurd h2 htodo.1⟩
        case get as =>
          change PlainIf _ _ at htodo; simp only [PlainIf] at htodo
          rw [effect_ask hW hx ax] at he; cases he
          exact ⟨next _ _ rfl rfl hi.1 rfl rfl htodo.2.setting, by simp, by simp⟩
        case play n =>
          change PlainIf _ _ at htodo; simp only [PlainIf] at htodo
          rw [effect_get hW hx ax] at he; cases he
          exact ⟨next _ _ rfl rfl hi.1 rfl rfl htodo.setting, by simp, by simp⟩
        case sleep b =>
          change PlainIf _ _ at htodo; simp only [PlainIf] at htodo
          rw [effect_sleep rfl hx ax] at he; cases he
          exact ⟨next _ none rfl rfl hi.1 rfl rfl htodo, by simp, by simp⟩
        case toBeat b =>
          rw [effect_get hW hx ax] at he; cases he
          exact ⟨next _ _ rfl rfl hi.1 rfl rfl htodo, by simp, by simp⟩
        case useLink =>
          change PlainIf _ _ at htodo; simp only [PlainIf] at htodo
          rw [effect_get hW hx ax] at he; cases he
          exact ⟨next _ _ rfl rfl hi.1 rfl rfl htodo.setting, by simp, by simp⟩
        case sync as =>
          cases hm : s.missed (x.want as) x.heard x.key with
          | some a =>
            rw [effect_hears hx ax hm] at he; cases he
            have hp : PlainIf code is := by change PlainIf _ _ at htodo; simp only [PlainIf] at htodo; exact htodo.2
            exact ⟨next _ (some a) rfl rfl hi.1 rfl rfl (by show PlainIf _ _; simpa only [PlainIf] using hp), by simp, by simp⟩
          | none =>
            rw [effect_sync hx ax hm] at he; cases he
            refine ⟨⟨?_, ?_, hi.1, ?_⟩, by simp, by simp⟩
            · show (here x).st.own = _; rw [hxc]
            · show (here x).st.first = _; rw [hxc]
            · show Setting _ _ _ _ (here x).todo; rw [hxc]; exact htodo
        case inThread body =>
          change PlainIf _ _ at htodo; simp only [PlainIf] at htodo
          rw [effect_spawn hx ax] at he; cases he
          refine ⟨next _ none rfl rfl hi.1 rfl rfl htodo.2.setting, fun c hc => ?_, by simp⟩
          have := hi.2 c hc
          cases hc
          exact ⟨rfl, rfl, this, htodo.1.setting⟩
        case aim b g =>
          by_cases hle : due exact xfirst xlead b g ≤ x.time
          · rw [effect_on hle hx ax] at he; cases he
            exact ⟨next _ none rfl rfl hi.1 rfl rfl (PlainIf.setting htodo), by simp, by simp⟩
          · rw [effect_wait (Time.not_le.mp hle) hx ax] at he; cases he
            refine ⟨⟨?_, ?_, hi.1, ?_⟩, by simp, by simp⟩
            · show (here x).st.own = _; rw [hxc]
            · show (here x).st.first = _; rw [hxc]
            · show Setting _ _ _ _ (here x).todo; rw [hxc]; exact htodo
        case setTempo per =>
          change PlainIf _ _ at htodo; simp only [PlainIf] at htodo
          rw [effect_get hW hx ax] at he; cases he
          refine ⟨next _ _ rfl rfl hi.1 rfl rfl ⟨htodo.1, ⟨s.get [tempoAddr] x.key, per, ?_, rfl⟩, htodo.2⟩, by simp, by simp⟩
          refine ⟨x.n, rfl, get_congr_past N.keys hu fun e he => ⟨N.sub e, fun h => (N.cut e h).resolve_right (Key.not_le.mpr he)⟩, fun e he heq => ?_⟩
          change e.key = x.key at heq
          rcases N.after e he with h | h
          · have := N.fresh e (by simpa using h) (by rw [heq]; rfl)
            rw [heq] at this; exact Nat.lt_irrefl _ this
          · rw [heq] at h; exact Key.lt_irrefl _ h
        case putTempo ls =>
          obtain ⟨hcode, ⟨g, per, ⟨m, hm, hg, hne⟩, hls⟩, hp⟩ := htodo
          rw [effect_set hx ax] at he; cases he
          refine ⟨next _ none rfl rfl hi.1 rfl rfl hp.setting, by simp, fun e h1 _ => ?_⟩
          cases h1
          refine ⟨hcode, _, per, fun z hz _ => ?_, by rw [hls, hg]; rfl⟩
          constructor
          · intro h
            rcases Key.lt_trichotomy z.key ⟨x.time, x.round, ⟨x.prio, x.path, m⟩⟩ with h' | h' | h'
            · exact h'
            · exact absurd h' (hne z hz)
            · exact (Key.no_gap h' (show z.key < ⟨x.time, x.round, ⟨x.prio, x.path, m + 1⟩⟩ by rw [← hm]; exact h)).elim
          · intro h
            exact Key.lt_trans h (Key.lt_of_n_lt rfl rfl rfl rfl (show m < x.n by omega))

theorem sets_run {code : Prop} {p : Per} {S : Store Val} (hu : KeysUnique S) {s s' : Sys Val Cfg} {ks : List Key} (hr : Run s ks s')
    (hS : s'.store = S) : ∀ {c : Option Key}, Kept s c → s.lang = eval exact → 0 ≤ s.window → (∀ x ∈ s.threads, Sets code p S x) →
      ∀ e ∈ S, IsTempo e → e ∈ s.store ∨ (code ∧ Made p S e) := by
  induction hr with
  | nil => intro c _ _ _ _ e he _; exact Or.inl (hS ▸ he)
  | @cons s s₁ s₂ κ ks ht hr ih =>
    intro c K hl hW H e he hea
    cases ht with
    | mk hn =>
      rename_i x
      obtain ⟨hx, hk, hmin⟩ := Sys.next_spec hn
      obtain ⟨x', w, r, ch, hef⟩ := Thread.effect_isSome (lang := s.lang) (W := s.window) hk
      have Sp := Thread.effect_spec hk hef (K.placed x hx)
      have K₁ := K.step hn
      have hst : (s.act x).store = s.store ++ w.toList := by simp only [Sys.act, hef]
      have hafter : ∀ e ∈ S, e ∈ s.store ++ w.toList ∨ κ < e.key := fun e he =>
        (Run.later hr K₁ e (hS ▸ he)).imp (fun h => hst ▸ h) fun h => h κ rfl
      have hsub : ∀ e ∈ s.store ++ w.toList, e ∈ S := fun e he => hS ▸ (Run.store_grows hr).1 e (hst ▸ he)
      have hcut : ∀ e ∈ S, e ∈ s.store ∨ κ ≤ e.key := fun e hes => by
        rcases hafter e hes with h | h
        · rcases List.mem_append.mp h with h | h
          · exact Or.inl h
          · right
            cases hw : w with
            | none => simp [hw] at h
            | some w₀ => simp [hw] at h; subst h; exact (Sp.write e hw).1
        · exact Or.inr (Key.le_of_lt h)
      have N : Now S s.store x κ w :=
        ⟨K.keys, fun e hes => K.fresh e hes x hx, fun e hes => hsub e (List.mem_append_left _ hes), hcut, hafter, K.placed x hx⟩
      obtain ⟨h1, h2, h3⟩ := sets_step hu hW (H x hx) hk (hl ▸ hef) N
      have hal := Sys.act_lang s x
      rcases ih hS K₁ (hal.1.trans hl) (by rw [hal.2]; exact hW) (fun z hz => by
          simp only [Sys.act, hef] at hz
          rcases Sys.mem_after z hz with rfl | ⟨hz, _⟩ | hc
          · exact h1
          · exact H z hz
          · exact h2 z hc) e he hea with h | h
      · rw [hst] at h
        rcases List.mem_append.mp h with h | h
        · exact Or.inl h
        · right
          cases hw : w with
          | none => simp [hw] at h
          | some w₀ => simp [hw] at h; subst h; exact h3 e hw hea
      · exact Or.inr h

/-- If every tempo change from outside keeps the rule, every tempo change does. -/
theorem all_fit {p : Per} {S : Store Val} (hu : KeysUnique S) {code : Prop} (H : ∀ e ∈ S, IsTempo e → Fits p S e ∨ (code ∧ Made p S e)) :
    ∀ e ∈ S, IsTempo e → Fits p S e := by
  have : ∀ n, ∀ e ∈ S, IsTempo e → (S.filter (fun x => decide (x.key < e.key))).length = n → Fits p S e := by
    intro n
    induction n using Nat.strongRecOn with
    | ind n ih =>
      intro e he hea hn
      rcases H e he hea with h | ⟨_, k, per, hk, hv⟩
      · exact h
      have hg : S.get [tempoAddr] e.key = S.get [tempoAddr] k :=
        best_congr_pred fun z hz => by
          simp only [Look.sees_any, Look.passes_any, and_true]
          constructor
          · rintro ⟨h1, h2⟩; exact ⟨h1, (hk z hz ((isTempo_iff z).mp h1)).mp h2⟩
          · rintro ⟨h1, h2⟩; exact ⟨h1, (hk z hz ((isTempo_iff z).mp h1)).mpr h2⟩
      have hs : Smooth p (linesOf (S.get [tempoAddr] k)) := by
        rw [← hg]
        cases hp : S.get [tempoAddr] e.key with
        | none => trivial
        | some z =>
          obtain ⟨h1, h2, h3, _⟩ := get_any_mem hp
          exact (ih _ (hn ▸ count_lt h1 h3) z h1 ((isTempo_iff z).mp h2) rfl).smooth
      have hl : linesOf (some e) = change p (linesOf (S.get [tempoAddr] k)) e.key.time per := by
        obtain ⟨a, k', v⟩ := e; simp only at hv; subst hv; rfl
      refine ⟨by rw [hl]; exact change_smooth hs _ _, fun b => ?_⟩
      unfold beatTime
      rw [hl, hg]; exact change_spares hs _ _ b
  exact fun e he hea => this _ e he hea rfl

theorem Plain.if {is : List Instr} (h : Plain is) : PlainIf True is := by
  match is, h with
  | [], _ => simp only [PlainIf]
  | .set a n :: is, h => simp only [Plain, PlainIf] at h ⊢; exact ⟨h.1, h.2.if⟩
  | .get as :: is, h => simp only [Plain, PlainIf] at h ⊢; exact ⟨h.1, h.2.if⟩
  | .sync as :: is, h => simp only [Plain, PlainIf] at h ⊢; exact ⟨h.1, h.2.if⟩
  | .inThread body :: is, h => simp only [Plain, PlainIf] at h ⊢; exact ⟨h.1.if, h.2.if⟩
  | .play n :: is, h => simp only [Plain, PlainIf] at h ⊢; exact h.if
  | .sleep b :: is, h => simp only [Plain, PlainIf] at h ⊢; exact h.if
  | .useLink :: is, h => simp only [Plain, PlainIf] at h ⊢; exact h.if
  | .setTempo p :: is, h => simp only [Plain, PlainIf] at h ⊢; exact ⟨trivial, h.if⟩
  | .useBpm _ :: _, h => simp only [Plain] at h
  | .useRealTime :: _, h => simp only [Plain] at h
  | .toBeat _ :: _, h => simp only [Plain] at h
  | .aim _ _ :: _, h => simp only [Plain] at h
  | .putTempo _ :: _, h => simp only [Plain] at h
  | .link _ _ :: _, h => simp only [Plain] at h
  | .setLinkBpm _ :: _, h => simp only [Plain] at h
  | .seek _ _ _ _ :: _, h => simp only [Plain] at h
  | .land _ _ _ _ :: _, h => simp only [Plain] at h
  | .again _ _ :: _, h => simp only [Plain] at h
  | .linkSync _ _ _ :: _, h => simp only [Plain] at h
  | .awaitPlay _ _ :: _, h => simp only [Plain] at h
  | .reckon _ _ _ :: _, h => simp only [Plain] at h
  | .seekPlaying _ _ _ _ :: _, h => simp only [Plain] at h
  | .landPlaying _ _ _ _ :: _, h => simp only [Plain] at h

theorem PlainIf.plain {code : Prop} {is : List Instr} (h : PlainIf code is) : Plain is := by
  match is, h with
  | [], _ => simp only [Plain]
  | .set a n :: is, h => simp only [Plain, PlainIf] at h ⊢; exact ⟨h.1, h.2.plain⟩
  | .get as :: is, h => simp only [Plain, PlainIf] at h ⊢; exact ⟨h.1, h.2.plain⟩
  | .sync as :: is, h => simp only [Plain, PlainIf] at h ⊢; exact ⟨h.1, h.2.plain⟩
  | .inThread body :: is, h => simp only [Plain, PlainIf] at h ⊢; exact ⟨h.1.plain, h.2.plain⟩
  | .play n :: is, h => simp only [Plain, PlainIf] at h ⊢; exact h.plain
  | .sleep b :: is, h => simp only [Plain, PlainIf] at h ⊢; exact h.plain
  | .useLink :: is, h => simp only [Plain, PlainIf] at h ⊢; exact h.plain
  | .setTempo p :: is, h => simp only [Plain, PlainIf] at h ⊢; exact h.2.plain
  | .useBpm _ :: _, h => simp only [PlainIf] at h
  | .useRealTime :: _, h => simp only [PlainIf] at h
  | .toBeat _ :: _, h => simp only [PlainIf] at h
  | .aim _ _ :: _, h => simp only [PlainIf] at h
  | .putTempo _ :: _, h => simp only [PlainIf] at h
  | .link _ _ :: _, h => simp only [PlainIf] at h
  | .setLinkBpm _ :: _, h => simp only [PlainIf] at h
  | .seek _ _ _ _ :: _, h => simp only [PlainIf] at h
  | .land _ _ _ _ :: _, h => simp only [PlainIf] at h
  | .again _ _ :: _, h => simp only [PlainIf] at h
  | .linkSync _ _ _ :: _, h => simp only [PlainIf] at h
  | .awaitPlay _ _ :: _, h => simp only [PlainIf] at h
  | .reckon _ _ _ :: _, h => simp only [PlainIf] at h
  | .seekPlaying _ _ _ _ :: _, h => simp only [PlainIf] at h
  | .landPlaying _ _ _ _ :: _, h => simp only [PlainIf] at h

/-- With no `set_link_bpm!` in it, the steady program is the program. -/
theorem steadyProg_same {is : List Instr} (h : PlainIf False is) : steadyProg is = is := by
  match is, h with
  | [], _ => simp only [steadyProg]
  | .set a n :: is, h => simp only [PlainIf, steadyProg] at h ⊢; rw [steadyProg_same h.2]
  | .get as :: is, h => simp only [PlainIf, steadyProg] at h ⊢; rw [steadyProg_same h.2]
  | .sync as :: is, h => simp only [PlainIf, steadyProg] at h ⊢; rw [steadyProg_same h.2]
  | .inThread body :: is, h => simp only [PlainIf, steadyProg] at h ⊢; rw [steadyProg_same h.1, steadyProg_same h.2]
  | .play n :: is, h => simp only [PlainIf, steadyProg] at h ⊢; rw [steadyProg_same h]
  | .sleep b :: is, h => simp only [PlainIf, steadyProg] at h ⊢; rw [steadyProg_same h]
  | .useLink :: is, h => simp only [PlainIf, steadyProg] at h ⊢; rw [steadyProg_same h]
  | .setTempo p :: is, h => simp only [PlainIf] at h; exact h.1.elim
  | .useBpm _ :: _, h => simp only [PlainIf] at h
  | .useRealTime :: _, h => simp only [PlainIf] at h
  | .toBeat _ :: _, h => simp only [PlainIf] at h
  | .aim _ _ :: _, h => simp only [PlainIf] at h
  | .putTempo _ :: _, h => simp only [PlainIf] at h
  | .link _ _ :: _, h => simp only [PlainIf] at h
  | .setLinkBpm _ :: _, h => simp only [PlainIf] at h
  | .seek _ _ _ _ :: _, h => simp only [PlainIf] at h
  | .land _ _ _ _ :: _, h => simp only [PlainIf] at h
  | .again _ _ :: _, h => simp only [PlainIf] at h
  | .linkSync _ _ _ :: _, h => simp only [PlainIf] at h
  | .awaitPlay _ _ :: _, h => simp only [PlainIf] at h
  | .reckon _ _ _ :: _, h => simp only [PlainIf] at h
  | .seekPlaying _ _ _ _ :: _, h => simp only [PlainIf] at h
  | .landPlaying _ _ _ _ :: _, h => simp only [PlainIf] at h

/-! ## The steady session starts well -/

theorem Fresh.sets {code : Prop} {p : Per} {S : Store Val} {th : Thread Val Cfg} (h : Fresh p th) (hc : PlainIf code th.prog.todo) :
    Sets code p S th := by
  have e : here th = th.prog := by unfold here; rw [h.seen]; rfl
  refine ⟨by rw [e]; exact h.own, by rw [e]; exact h.first, ⟨?_, ?_, ?_⟩, by rw [e]; exact hc.setting⟩
  · show (here th).st.now = _; rw [e]; exact h.now
  · intro as since hs; rw [h.status] at hs; cases hs
  · intro as since till hs; rw [h.status] at hs; cases hs

section
variable {p : Per} (q : Per) {S : Store Val} (M : Tempos p S)
include M

theorem levelKey_same (k : Key) : SameKey (flatTime p q S) k (levelKey p q (lines S) k) := ⟨rfl, rfl, rfl, rfl⟩

theorem levelKey_cmp (k k' : Key) : Key.cmp k k' = Key.cmp (levelKey p q (lines S) k) (levelKey p q (lines S) k') :=
  SameKey.cmp (fun a b => M.lt a b) (levelKey_same q M k) (levelKey_same q M k') fun _ => rfl

theorem steady_paired (s : Sys Val Cfg) : Paired (flatTime p q S) s.store (steady p q (lines S) s).store
    ((s.store.filter fun e => decide (e.addr ≠ tempoAddr)).map fun e => (e, levelEntry p q (lines S) e)) where
  left := by rw [List.map_map]; exact List.map_id _
  right := by rw [List.map_map]; rfl
  same x hx := by
    obtain ⟨e, _, rfl⟩ := List.mem_map.mp hx
    exact ⟨rfl, rfl, levelKey_same q M _⟩
  order x hx y hy := by
    obtain ⟨e, _, rfl⟩ := List.mem_map.mp hx
    obtain ⟨e', _, rfl⟩ := List.mem_map.mp hy
    exact levelKey_cmp q M _ _

theorem steady_wellFormed {s : Sys Val Cfg} (hw : s.WellFormed) (hf : ∀ th ∈ s.threads, Fresh p th) :
    (steady p q (lines S) s).WellFormed := by
  have ofT : ∀ th ∈ (steady p q (lines S) s).threads, ∃ x ∈ s.threads,
      th = { x with prog := steadyCfg p q (lines S) x.prog, time := level p q (lines S) x.time } := fun th h => by
    obtain ⟨x, h1, h2⟩ := List.mem_map.mp h; exact ⟨x, h1, h2.symm⟩
  have ofS : ∀ e ∈ (steady p q (lines S) s).store, ∃ x ∈ s.store, e = levelEntry p q (lines S) x := fun e h => by
    obtain ⟨x, h1, h2⟩ := List.mem_map.mp h; exact ⟨x, (List.mem_filter.mp h1).1, h2.symm⟩
  refine ⟨?_, ?_, ?_, ?_, ?_, hw.noReads, ?_, ?_, hw.window⟩
  · show ((s.threads.map _).map _).Nodup
    rw [List.map_map]; exact hw.paths
  · show (((s.store.filter _).map _).map _).Nodup
    have h1 : ((s.store.filter fun e => decide (e.addr ≠ tempoAddr)).map (·.key)).Nodup :=
      List.Pairwise.sublist (List.Sublist.map _ List.filter_sublist) hw.keys
    rw [List.map_map]
    unfold List.Nodup at h1 ⊢
    rw [List.pairwise_map] at h1 ⊢
    refine h1.imp fun {a b} hne heq => hne ?_
    have := levelKey_cmp q M a.key b.key
    change levelKey p q (lines S) a.key = levelKey p q (lines S) b.key at heq
    rw [heq, Std.ReflCmp.compare_self (cmp := Key.cmp)] at this
    exact Std.LawfulEqCmp.eq_of_compare this
  · intro e he th hth hp
    obtain ⟨e, he₁, rfl⟩ := ofS e he
    obtain ⟨x, hx₁, rfl⟩ := ofT th hth
    exact hw.fresh e he₁ x hx₁ hp
  · intro x hx th hth j rest hp
    obtain ⟨x, hx₁, rfl⟩ := ofT x hx
    obtain ⟨y, hy₁, rfl⟩ := ofT th hth
    exact hw.underT x hx₁ y hy₁ j rest hp
  · intro e he th hth j rest hp
    obtain ⟨e, he₁, rfl⟩ := ofS e he
    obtain ⟨x, hx₁, rfl⟩ := ofT th hth
    exact hw.underS e he₁ x hx₁ j rest hp
  · intro th hth e he
    obtain ⟨x, hx₁, rfl⟩ := ofT th hth
    simp only [(hf x hx₁).seen] at he; cases he
  · intro th hth
    obtain ⟨x, hx₁, rfl⟩ := ofT th hth
    have h1 := (hf x hx₁).last
    have h2 := (hf x hx₁).status
    exact ⟨fun k h => (by simp only [h1] at h; cases h), fun as since h => (by simp only [h2] at h; cases h),
      fun as since till h => (by simp only [h2] at h; cases h)⟩

theorem steady_both {s : Sys Val Cfg} (hw : s.WellFormed) (hl : s.lang = eval exact) (hf : ∀ th ∈ s.threads, Fresh p th) :
    ∃ ps ts, Both p q S s (steady p q (lines S) s) ps ts := by
  refine ⟨_, s.threads.map fun th => (th, { th with prog := steadyCfg p q (lines S) th.prog, time := level p q (lines S) th.time }),
    hl, hl, hw.window, hw.window, steady_paired q M s, by rw [List.map_map]; exact List.map_id _, by rw [List.map_map]; rfl, ?_⟩
  intro t ht
  obtain ⟨th, hth, rfl⟩ := List.mem_map.mp ht
  have F := hf th hth
  have e : here th = th.prog := by unfold here; rw [F.seen]; rfl
  have e' : here { th with prog := steadyCfg p q (lines S) th.prog, time := level p q (lines S) th.time } = steadyCfg p q (lines S) th.prog := by
    unfold here; simp only [F.seen]; rfl
  refine ⟨rfl, rfl, rfl, by rw [e]; exact F.own, by rw [e]; exact F.lead, by rw [e]; exact F.first, by simp only [F.seen]; rfl,
    (F.sets (S := S) F.plain.if).step, ⟨?_, ?_, ?_⟩,
    .level F.status F.status rfl rfl (by rw [e, e']) (Or.inl ⟨F.last, F.last⟩)
      (.none F.awaited F.awaited F.heard F.heard) (by rw [e]; exact F.plain.head)⟩
  · show (here _).st.now = _
    rw [e']; simp only [steadyCfg, F.now]
  · intro as since hs; simp only [F.status] at hs; cases hs
  · intro as since till hs; simp only [F.status] at hs; cases hs
end

/-! ## Theorem 16 -/

/-- What each thread did, with its times put through `f`. -/
def deeds (f : Time → Time) (s : Sys Val Cfg) : List (List Nat × List (Time × Did)) :=
  s.threads.map fun th => (th.path, (th.prog.did th.seen).map fun (t, d) => (f t, d))

/-- What is stored, but for the tempo, with its times put through `f`. -/
def held (f : Time → Time) (s : Sys Val Cfg) : List (Addr × Val × Time) :=
  (s.store.filter fun e => decide (e.addr ≠ tempoAddr)).map fun e => (e.addr, e.val, f e.key.time)

/-- **A tempo that moves changes when, never what.** Take any session on Link
that runs to `upTo`, its tempo changed by a DAW, by `set_link_bpm!`, or both.
Take the same session at a steady tempo `q`: no tempo changes, `set_link_bpm!`
doing nothing, and every other input on its beat. It runs to the same beat, and
every thread does the same things in the same order, reads the same values and
plays the same notes, each on the same beat. Time State holds the same entries,
each on the same beat.

A tempo change from outside must keep the rule (`Fits`): it joins the tempo
before it, and moves only beats heard more than a schedule-ahead after it. -/
theorem tempo_moves {p : Per} {s s' : Sys Val Cfg} {upTo : Time} (hw : s.WellFormed) (hl : s.lang = eval exact)
    (hf : ∀ th ∈ s.threads, Fresh p th) (hr : RunsTo upTo s s') (hF : ∀ e ∈ s.store, IsTempo e → Fits p s'.store e) (q : Per) :
    ∃ a, RunsTo (flatTime p q s'.store upTo) (steady p q (lines s'.store) s) a ∧
      deeds id a = deeds (flatTime p q s'.store) s' ∧ held id a = held (flatTime p q s'.store) s' := by
  obtain ⟨ks, hrun⟩ := hr.run
  have hu : KeysUnique s'.store := keys_unique hw hrun
  have hmade := sets_run (code := True) hu hrun rfl hw.inv hl hw.window fun x hx => (hf x hx).sets (hf x hx).plain.if
  have M : Tempos p s'.store := ⟨hu, all_fit (code := True) hu fun e he hea => (hmade e he hea).imp (fun h => hF e h hea) id⟩
  obtain ⟨ps, ts, B⟩ := steady_both q M hw hl hf
  obtain ⟨a, ps', ts', h1, B'⟩ := both_run M hr rfl B hw.inv (steady_wellFormed q M hw hf).inv
  refine ⟨a, h1, ?_, ?_⟩
  · simp only [deeds, ← B'.left, ← B'.right, List.map_map]
    apply List.map_congr_left
    intro t ht
    have R := B'.thr t ht
    simp only [Function.comp, id, R.path, R.did]
    congr 1
    exact List.map_id _
  · have hn : a.store.filter (fun e => decide (e.addr ≠ tempoAddr)) = a.store :=
      List.filter_eq_self.mpr fun e he => by simpa [IsTempo] using B'.store.no_tempo e he
    rw [held, held, hn, ← B'.store.left, ← B'.store.right, List.map_map, List.map_map]
    apply List.map_congr_left
    intro z hz
    obtain ⟨z1, z2, z3⟩ := B'.store.same z hz
    simp only [Function.comp, id, z1, z2, z3.time]

/-- The beat that comes round at `t`. -/
def beatOn (p : Per) (S : Store Val) (t : Time) : Rat := beatAt p (lines S) (t + ahead)

/-- **Any two tempo curves.** Two sessions with the same programs and the same
other inputs on the same beats, whatever each one's tempo does. Run both to the
same beat, and every thread does the same things on the same beats. -/
theorem any_two_tempos {p₁ p₂ : Per} {s₁ s₁' s₂ s₂' : Sys Val Cfg} {u₁ u₂ : Time}
    (hw₁ : s₁.WellFormed) (hl₁ : s₁.lang = eval exact) (hf₁ : ∀ th ∈ s₁.threads, Fresh p₁ th) (hr₁ : RunsTo u₁ s₁ s₁')
    (hF₁ : ∀ e ∈ s₁.store, IsTempo e → Fits p₁ s₁'.store e)
    (hw₂ : s₂.WellFormed) (hl₂ : s₂.lang = eval exact) (hf₂ : ∀ th ∈ s₂.threads, Fresh p₂ th) (hr₂ : RunsTo u₂ s₂ s₂')
    (hF₂ : ∀ e ∈ s₂.store, IsTempo e → Fits p₂ s₂'.store e)
    (same : steady p₁ 1 (lines s₁'.store) s₁ = steady p₂ 1 (lines s₂'.store) s₂) (upTo : beatOn p₁ s₁'.store u₁ = beatOn p₂ s₂'.store u₂) :
    deeds (beatOn p₁ s₁'.store) s₁' = deeds (beatOn p₂ s₂'.store) s₂' ∧ held (beatOn p₁ s₁'.store) s₁' = held (beatOn p₂ s₂'.store) s₂' := by
  have one : ∀ (p : Per) (S : Store Val), flatTime p 1 S = beatOn p S := fun p S => by
    funext t; exact Rat.mul_one _
  obtain ⟨a, h1, h2, h3⟩ := tempo_moves hw₁ hl₁ hf₁ hr₁ hF₁ 1
  obtain ⟨a', h1', h2', h3'⟩ := tempo_moves hw₂ hl₂ hf₂ hr₂ hF₂ 1
  rw [one] at h1 h1' h2 h2' h3 h3'
  rw [same, upTo] at h1
  cases runsTo_unique h1 h1'
  exact ⟨h2.symm.trans h2', h3.symm.trans h3'⟩

/-- A run worked out step by step is a run, once nothing is left to do. -/
theorem runFor_runsTo {V P : Type} {upTo : Time} (n : Nat) : ∀ {s : Sys V P}, (s.runFor upTo n).step? upTo |>.isNone →
    RunsTo upTo s (s.runFor upTo n) := by
  induction n with
  | zero => intro s h; exact .done (Option.isNone_iff_eq_none.mp h)
  | succ n ih =>
    intro s h
    simp only [Sys.runFor] at h ⊢
    cases hs : s.step? upTo with
    | none => rw [hs] at h; exact .done hs
    | some s' => rw [hs] at h; exact .step hs (ih h)

/-! ## A DAW's tempo automation -/

/-- Tempo changes in time order, none before `t`. -/
def Rising : Time → List (Time × Per) → Prop
  | _, [] => True
  | t, (u, _) :: cs => t ≤ u ∧ Rising u cs

theorem curve_mem {p : Per} {cs : List (Time × Per)} : ∀ {i : Nat} {ls : List Line} {t : Time}, Rising t cs →
    ∀ e ∈ curve p i ls cs, IsTempo e ∧ ∃ u j, t ≤ u ∧ i ≤ j ∧ e.key = ⟨u, 0, ⟨-100, [9], j⟩⟩ := by
  induction cs with
  | nil => intro i ls t _ e he; cases he
  | cons c cs ih =>
    intro i ls t hr e he
    obtain ⟨u, per⟩ := c
    rcases List.mem_cons.mp he with rfl | he
    · exact ⟨rfl, u, i, hr.1, Nat.le_refl _, rfl⟩
    · obtain ⟨h1, v, j, h2, h3, h4⟩ := ih hr.2 e he
      exact ⟨h1, v, j, Time.le_trans hr.1 h2, by omega, h4⟩

/-- A curve keeps the rule for tempo changes. `g` is the last change before it. -/
theorem curve_fits {p : Per} {S : Store Val} (hu : KeysUnique S) {cs : List (Time × Per)} : ∀ {i : Nat} {ls : List Line} {t : Time} {g : Option (Entry Val)},
    Rising t cs → Smooth p ls → linesOf g = ls → (∀ e ∈ curve p i ls cs, e ∈ S) →
    (∀ z, g = some z → z ∈ S ∧ IsTempo z ∧ z.key < ⟨t, 0, ⟨-100, [9], i⟩⟩) →
    (∀ e ∈ S, IsTempo e → e ∈ curve p i ls cs ∨ ∃ z, g = some z ∧ e.key ≤ z.key) →
    ∀ e ∈ curve p i ls cs, Fits p S e := by
  induction cs with
  | nil => intro i ls t g _ _ _ _ _ _ e he; cases he
  | cons c cs ih =>
    intro i ls t g hr hs hg hin hz hall e he
    obtain ⟨u, per⟩ := c
    obtain ⟨htu, hr⟩ := hr
    have hfirst : (⟨t, 0, ⟨-100, [9], i⟩⟩ : Key) ≤ ⟨u, 0, ⟨-100, [9], i⟩⟩ := Key.le_of_time_le htu rfl rfl
    have hlater : ∀ e ∈ curve p (i + 1) (change p ls u per) cs, (⟨u, 0, ⟨-100, [9], i⟩⟩ : Key) < e.key := fun e he => by
      obtain ⟨_, v, j, h2, h3, h4⟩ := curve_mem hr e he
      rw [h4]
      rcases Time.lt_or_eq_of_le h2 with h | h
      · exact Key.lt_of_time_lt h
      · exact Key.lt_of_n_lt h rfl rfl rfl (show i < j by omega)
    rcases List.mem_cons.mp he with rfl | he
    · have hget : S.get [tempoAddr] (input u i tempoAddr (.tempo (change p ls u per))).key = g := by
        have notlater : ∀ y ∈ S, IsTempo y → y.key < ⟨u, 0, ⟨-100, [9], i⟩⟩ → ∃ z, g = some z ∧ y.key ≤ z.key := fun y hy hya hlt => by
          rcases hall y hy hya with h | h
          · rcases List.mem_cons.mp h with rfl | h
            · exact absurd hlt (Key.lt_irrefl _)
            · exact absurd (Key.lt_trans hlt (hlater y h)) (Key.lt_irrefl _)
          · exact h
        cases hgz : g with
        | none =>
          rw [get_any_none_iff]
          intro y hy hya hlt
          obtain ⟨z, h, _⟩ := notlater y hy ((isTempo_iff y).mp hya) hlt
          rw [hgz] at h; cases h
        | some z =>
          obtain ⟨h1, h2, h3⟩ := hz z hgz
          refine (get_any_eq_some_iff hu).mpr ⟨h1, (isTempo_iff z).mpr h2, Key.lt_of_lt_of_le h3 hfirst, fun y hy hya hlt => ?_⟩
          obtain ⟨z', h, h'⟩ := notlater y hy ((isTempo_iff y).mp hya) hlt
          rw [hgz] at h; cases h; exact h'
      refine ⟨change_smooth hs u per, fun b => ?_⟩
      rw [hget]
      unfold beatTime
      rw [hg]; exact change_spares hs u per b
    · refine ih (g := some (input u i tempoAddr (.tempo (change p ls u per)))) hr (change_smooth hs u per) rfl
        (fun e he => hin e (List.mem_cons_of_mem _ he)) ?_ ?_ e he
      · intro z hz'; cases hz'
        exact ⟨hin _ List.mem_cons_self, rfl, Key.lt_of_n_lt rfl rfl rfl rfl (Nat.lt_succ_self i)⟩
      · intro y hy hya
        rcases hall y hy hya with h | ⟨z, h, h'⟩
        · rcases List.mem_cons.mp h with rfl | h
          · exact Or.inr ⟨_, rfl, Key.le_refl _⟩
          · exact Or.inl h
        · exact Or.inr ⟨_, rfl, Key.le_of_lt (Key.lt_of_le_of_lt h' (Key.lt_of_lt_of_le (hz z h).2.2 hfirst))⟩

/-- **Tempo automation.** Threads that start together on Link, under any tempo
curve at all. Take the very same session with the curve removed. Every thread
does the same things, reads the same values and plays the same notes, on the
same beats. -/
theorem any_curve {p : Per} {s s' : Sys Val Cfg} {upTo : Time} {cs : List (Time × Per)} (hw : s.WellFormed) (hl : s.lang = eval exact)
    (hf : ∀ th ∈ s.threads, Fresh p th ∧ th.time = 0 ∧ PlainIf False th.prog.todo) (hs : s.store = curve p 0 [] cs) (hc : Rising 0 cs)
    (hr : RunsTo upTo s s') :
    ∃ a, RunsTo (flatTime p p s'.store upTo) { s with store := [] } a ∧ deeds id a = deeds (flatTime p p s'.store) s' ∧
      held id a = held (flatTime p p s'.store) s' := by
  obtain ⟨ks, hrun⟩ := hr.run
  have hu : KeysUnique s'.store := keys_unique hw hrun
  have honly : ∀ e ∈ s'.store, IsTempo e → e ∈ curve p 0 [] cs := fun e he hea => by
    rcases sets_run (code := False) hu hrun rfl hw.inv hl hw.window (fun x hx => (hf x hx).1.sets (hf x hx).2.2) e he hea with h | h
    · exact hs ▸ h
    · exact h.1.elim
  have hfit : ∀ e ∈ curve p 0 [] cs, Fits p s'.store e :=
    curve_fits hu (g := none) hc trivial rfl (fun e he => (Run.store_grows hrun).1 e (hs ▸ he)) (by simp) (fun e he hea => Or.inl (honly e he hea))
  have M : Tempos p s'.store := ⟨hu, fun e he hea => hfit e (honly e he hea)⟩
  -- beat 0 is where it was
  have h0 : flatTime p p s'.store 0 = 0 := by
    have hnone : s'.store.get [tempoAddr] ⟨0, 0, ⟨-100, [9], 0⟩⟩ = none := by
      rw [get_any_none_iff]
      intro e he hea hlt
      obtain ⟨_, u, j, h1, h2, h3⟩ := curve_mem hc e (honly e he ((isTempo_iff e).mp hea))
      rw [h3] at hlt
      rcases Time.lt_or_eq_of_le h1 with h | h
      · exact absurd (Key.lt_trans hlt (Key.lt_of_time_lt h)) (Key.lt_irrefl _)
      · rcases Nat.lt_or_eq_of_le h2 with h' | h'
        · rw [← h] at hlt
          exact absurd (Key.lt_trans hlt (Key.lt_of_n_lt (a := ⟨0, 0, ⟨-100, [9], 0⟩⟩) (b := ⟨0, 0, ⟨-100, [9], j⟩⟩) rfl rfl rfl rfl h')) (Key.lt_irrefl _)
        · rw [← h, ← h'] at hlt; exact absurd hlt (Key.lt_irrefl _)
    have hn := drift hu M.fits (k := ⟨0, 0, ⟨-100, [9], 0⟩⟩) (T := 0) (fun e he hea _ => by
      obtain ⟨_, u, j, h1, _, h3⟩ := curve_mem hc e (honly e he hea)
      rw [h3]; exact h1) 0
    rw [hnone] at hn
    have h1 : beatTime p 0 none = ahead := by simp only [beatTime, linesOf, timeAt, firstLine, Line.timeOf]; time_arith
    rw [h1] at hn
    rcases hn with h | ⟨h, _⟩
    · have := beatAt_timeAt M.smooth.joined 0
      simp only [level]
      rw [show (0 : Rat) + ahead = ahead by time_arith]
      have h2 : timeAt p (lines s'.store) 0 = ahead := h.symm
      rw [h2] at this
      rw [this]; exact Rat.zero_mul _
    · exact absurd h (by rw [show (0 : Rat) + ahead = ahead by time_arith]; exact Time.lt_irrefl _)
  have hsteady : steady p p (lines s'.store) s = { s with store := [] } := by
    have hst : (s.store.filter fun e => decide (e.addr ≠ tempoAddr)) = [] := by
      rw [List.filter_eq_nil_iff]
      intro e he
      have := (curve_mem hc e (hs ▸ he)).1
      simpa [IsTempo] using this
    have hth : s.threads.map (fun th => { th with prog := steadyCfg p p (lines s'.store) th.prog, time := level p p (lines s'.store) th.time }) =
        s.threads := by
      conv => rhs; rw [← List.map_id s.threads]
      apply List.map_congr_left
      intro th hth
      obtain ⟨F, ht, hp⟩ := hf th hth
      have hn := F.now
      have h1 := F.own
      have h2 := F.first
      obtain ⟨path, prio, ⟨⟨now, beat, own, lead, first⟩, todo⟩, seen, time, round, n, kids, status, last⟩ := th
      simp only at ht hn h1 h2 hp
      subst ht; subst hn; subst h1; subst h2
      simp only [steadyCfg, steadyProg_same hp, id, h0]
    unfold steady
    rw [hst, hth]; rfl
  obtain ⟨a, h1, h2⟩ := tempo_moves hw hl (fun th hth => (hf th hth).1) hr (fun e he _ => hfit e (hs ▸ he)) p
  rw [hsteady] at h1
  exact ⟨a, h1, h2⟩

#print axioms tempo_moves
#print axioms any_two_tempos
#print axioms any_curve

/-! ## The players in the computed sessions (`MovingRuns.lean`) -/

open Before

/-- One thread sets `/a` and plays on each beat, one waits for it and plays
twice as fast, and one sleeps a beat and a third and reads it. -/
def parts : List (List Instr) := [
  (List.replicate 3 [.set "/a" 1, .play 60, .sleep 1, .set "/a" 2, .play 62, .sleep 1]).flatten,
  (List.replicate 4 [.sync ["/a"], .play 72, .sleep (len 1 2), .play 74]).flatten,
  (List.replicate 4 [.sleep (len 4 3), .get ["/a"], .play 48]).flatten]
def players : List (Thread Val Cfg) := programs parts

end Tempo
