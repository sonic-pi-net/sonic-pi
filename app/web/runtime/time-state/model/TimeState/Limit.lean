-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Slower

/-
# What a machine can hold

The proofs so far keep every time and beat as an exact fraction. A fraction's
bottom number can grow: each new BPM a thread goes through can multiply it.
A machine has room for only so much.

So there is a limit, `top`. A number whose bottom number is no bigger is kept
exactly. Any other is rounded up to a tick. The rule looks only at the number,
so the same number is rounded the same way everywhere.

* `held_if_it_fits`: while every number a session works out fits, the session is
  the exact one, in every step. So theorems 13 and 14 hold for it.
* `loop_fits`: a loop through the same BPMs never needs a bigger one.
* `never_far`: when some don't fit, a thread at its own BPMs is never early, and
  late by less than a tick for each sleep.
* Soundness, live = reference, and `link_sleep_on_the_beat` hold either way.
-/

set_option linter.unusedVariables false
set_option linter.unusedSimpArgs false
set_option linter.deprecated false

open Store

variable {V P : Type}

/-! ## Two languages that ask for the same things run the same -/

/-- If at every point of a run each thread would ask for the same in `lang'`,
the run in `lang'` is the same run. -/
theorem same_run {lang' : List Nat → P → Seen V → Act V P} (upTo : Time) : ∀ (fuel : Nat) (s : Sys V P),
    (∀ n, n ≤ fuel → ∀ th ∈ (s.runFor upTo n).threads, lang' th.path th.prog th.seen = s.lang th.path th.prog th.seen) →
    ({ s with lang := lang' } : Sys V P).runFor upTo fuel = { s.runFor upTo fuel with lang := lang' } := by
  intro fuel
  induction fuel with
  | zero => intro s _; rfl
  | succ f ih =>
    intro s H
    have hn : ({ s with lang := lang' } : Sys V P).next = s.next := rfl
    simp only [Sys.runFor, Sys.step?, hn]
    cases hs : s.next with
    | none => rfl
    | some x =>
      obtain ⟨th, k⟩ := x
      have hth := (Sys.next_spec hs).1
      have he : th.effect lang' s.store s.window = th.effect s.lang s.store s.window := by
        have := H 0 (Nat.zero_le _) th hth
        simp only [Thread.effect, this]
      have ha : ({ s with lang := lang' } : Sys V P).act th = { s.act th with lang := lang' } := by
        simp only [Sys.act, he]
        cases th.effect s.lang s.store s.window <;> rfl
      by_cases hk : k.time < upTo
      · simp only [if_pos hk, ha]
        refine ih (s.act th) fun n hn' t ht => ?_
        have := H (n + 1) (Nat.succ_le_succ hn') t (by simpa only [Sys.runFor, Sys.step?, hs, if_pos hk] using ht)
        rw [this, (Sys.act_lang s th).1]
      · simp only [if_neg hk]

namespace Tempo

/-! ## The limit -/

/-- `top` is the biggest bottom number there is room for. Past it, numbers are
rounded up to a whole number of `tick`ths. -/
structure Limit where
  top  : Nat
  tick : Nat
  pos  : 0 < tick
  le   : tick ≤ top

variable (m : Limit)

/-- A number as the machine holds it. -/
def Limit.hold (x : Rat) : Rat := if x.den ≤ m.top then x else ((x * m.tick).ceil : Rat) / (m.tick : Rat)

theorem den_part (k : Int) {n : Nat} (hn : 0 < n) : ((k : Rat) / (n : Rat)).den ≤ n := by
  rw [← Rat.mkRat_eq_div, Rat.den_mkRat, if_neg (by omega)]
  exact Nat.div_le_self _ _

theorem Limit.fits {x : Rat} (h : x.den ≤ m.top) : m.hold x = x := by simp only [hold, if_pos h]

/-- Whatever is held fits. -/
theorem Limit.hold_fits (x : Rat) : (m.hold x).den ≤ m.top := by
  unfold hold
  split
  · assumption
  · exact Nat.le_trans (den_part _ m.pos) m.le

theorem Limit.hold_close (x : Rat) : x ≤ m.hold x ∧ m.hold x < x + 1 / m.tick := by
  have hp : (0 : Rat) < m.tick := Rat.natCast_pos.mpr m.pos
  have h1 : (m.tick : Rat) * (1 / m.tick) = 1 := by rw [Rat.mul_comm]; exact Rat.div_mul_cancel (by time_arith)
  have h0 : (0 : Rat) < 1 / m.tick := Time.not_le.mp fun h => by
    have := Rat.mul_le_mul_of_nonneg_left h (Time.le_of_lt hp); rw [h1, Rat.mul_zero] at this; exact absurd this (by decide +kernel)
  unfold hold
  split
  · exact ⟨Time.le_refl _, by time_arith⟩
  · have h2 : x * m.tick ≤ ((x * m.tick).ceil : Rat) := Rat.le_ceil
    have h3 : ((x * m.tick).ceil : Rat) < x * m.tick + 1 := by
      have : (x * m.tick).ceil - 1 < (x * m.tick).ceil := by omega
      have := Rat.lt_ceil_iff.mp this
      rw [Rat.intCast_sub] at this
      have h1 : ((1 : Int) : Rat) = 1 := rfl
      rw [h1] at this
      time_arith
    generalize ((x * m.tick).ceil : Rat) = c at *
    have h4 : c / m.tick * m.tick = c := Rat.div_mul_cancel (by time_arith)
    constructor
    · refine Rat.le_of_mul_le_mul_right ?_ hp
      rw [h4]; exact h2
    · refine Rat.lt_of_mul_lt_mul_right ?_ (Time.le_of_lt hp)
      rw [h4, Rat.add_mul, Rat.mul_comm (1 / _), h1]; exact h3

/-- So it is a rounding theorems 11 and 12 allow. -/
theorem Limit.holds : Holds m.hold := ⟨fun x => (m.hold_close x).1, fun x => m.fits (m.hold_fits x)⟩

/-! ## Theorem 15: while everything fits, nothing changes -/

/-- The numbers a thread works out for its next action. -/
def Cfg.asks (c : Cfg) : List Rat :=
  match c.todo with
  | .sleep b :: _ => match c.st.own with
    | some p => [c.st.now + b.q * p.q]
    | none => []
  | .aim b g :: _ => [timeAt c.st.first (linesOf g) b]
  | .land _ _ b g :: _ => [timeAt c.st.first (linesOf g) b]
  | .landPlaying _ _ b g :: _ => [timeAt c.st.first (linesOf g) b]
  | _ => []

/-- And the ones it works out once it has its answer. -/
def Cfg.learns (c : Cfg) (o : Option (Entry Val)) : List Rat :=
  match c.todo with
  | .sleep b :: _ => [c.st.beat + b.q]
  | .useLink :: _ => [beatAt c.st.first (linesOf o) (c.st.now + c.st.lead)]
  | .setTempo _ :: _ =>
    let b := beatAt c.st.first (linesOf o) (c.st.now + ahead)
    [b, timeAt c.st.first (linesOf o) b]
  | .link _ _ :: _ => match c.st.own with
    | some _ => [beatAt c.st.first (linesOf o) (c.st.now + c.st.lead)]
    | none => []
  | .again _ _ :: _ => [beatAt c.st.first (linesOf o) (c.st.now + c.st.lead)]
  | .reckon _ _ none :: _ => [beatAt c.st.first (linesOf o) (c.st.now + c.st.lead)]
  | .seek q ph b _ :: _ | .seekPlaying q ph b _ :: _ =>
    let z := ph - shiftOf o
    [z, z + ((b - near - z) / q.q).ceil * q.q]
  | _ => []

/-- Every number a thread has worked out so far fits. -/
def Fit (top : Nat) (c : Cfg) : Seen Val → Prop
  | [] => ∀ x ∈ c.asks, x.den ≤ top
  | o :: sn => (∀ x ∈ c.asks, x.den ≤ top) ∧ (∀ x ∈ c.learns o, x.den ≤ top) ∧ Fit top (c.step exact o) sn

variable {m}

theorem fit_act {c : Cfg} (h : ∀ x ∈ c.asks, x.den ≤ m.top) : c.act m.hold = c.act exact := by
  obtain ⟨⟨now, beat, own, lead, first⟩, todo⟩ := c
  cases todo with
  | nil => rfl
  | cons i is =>
    cases i <;> try rfl
    case sleep b =>
      cases own with
      | none => rfl
      | some p =>
        have := m.fits (h _ (List.mem_singleton.mpr rfl))
        simp only [Cfg.act, ownWake, exact, this]
    case aim b g =>
      have := m.fits (h _ (List.mem_singleton.mpr rfl))
      simp only [Cfg.act, due, heardAt, exact, this]
    case land q ph b g =>
      have := m.fits (h _ (List.mem_singleton.mpr rfl))
      simp only [Cfg.act, due, heardAt, exact, this]
    case landPlaying q ph b g =>
      have := m.fits (h _ (List.mem_singleton.mpr rfl))
      simp only [Cfg.act, due, heardAt, exact, this]

theorem fit_step {c : Cfg} {o : Option (Entry Val)} (h : ∀ x ∈ c.asks, x.den ≤ m.top)
    (h' : ∀ x ∈ c.learns o, x.den ≤ m.top) : c.step m.hold o = c.step exact o := by
  obtain ⟨⟨now, beat, own, lead, first⟩, todo⟩ := c
  cases todo with
  | nil => rfl
  | cons i is =>
    cases i <;> try rfl
    case sleep b =>
      cases own with
      | none =>
        have := m.fits (h' _ (List.mem_singleton.mpr rfl))
        simp only [Cfg.step, exact, this]
      | some p =>
        have := m.fits (h _ (List.mem_singleton.mpr rfl))
        simp only [Cfg.step, ownWake, exact, this]
    case useLink =>
      have := m.fits (h' _ (List.mem_singleton.mpr rfl))
      simp only [Cfg.step, exact, this]
    case setTempo p =>
      have h1 := m.fits (h' _ List.mem_cons_self)
      have h2 := m.fits (h' _ (List.mem_cons_of_mem _ (List.mem_singleton.mpr rfl)))
      simp only at h1 h2
      simp only [Cfg.step, heardAt, exact, h1, h2]
    case aim b g =>
      have := m.fits (h _ (List.mem_singleton.mpr rfl))
      cases o <;> simp only [Cfg.step, due, heardAt, exact, this]
    case land q ph b g =>
      have := m.fits (h _ (List.mem_singleton.mpr rfl))
      cases o <;> simp only [Cfg.step, due, heardAt, exact, this]
    case landPlaying q ph b g =>
      have := m.fits (h _ (List.mem_singleton.mpr rfl))
      cases o <;> simp only [Cfg.step, due, heardAt, exact, this]
    case reckon q ph b =>
      cases b with
      | some b => rfl
      | none =>
        have := m.fits (h' _ (List.mem_singleton.mpr rfl))
        simp only [Cfg.step, exact, this]
    case seekPlaying q ph b g =>
      have h1 := m.fits (h' _ List.mem_cons_self)
      have h2 := m.fits (h' _ (List.mem_cons_of_mem _ (List.mem_singleton.mpr rfl)))
      simp only [Cfg.step, barFrom, exact, h1, h2]
    case link q ph =>
      cases own with
      | none => rfl
      | some p =>
        have := m.fits (h' _ (List.mem_singleton.mpr rfl))
        simp only [Cfg.step, exact, this]
    case again q ph =>
      have := m.fits (h' _ (List.mem_singleton.mpr rfl))
      simp only [Cfg.step, exact, this]
    case seek q ph b g =>
      have h1 := m.fits (h' _ List.mem_cons_self)
      have h2 := m.fits (h' _ (List.mem_cons_of_mem _ (List.mem_singleton.mpr rfl)))
      simp only [Cfg.step, barFrom, exact, h1, h2]

theorem fit_eval (path : List Nat) : ∀ (sn : Seen Val) (c : Cfg), Fit m.top c sn → eval m.hold path c sn = eval exact path c sn := by
  intro sn
  induction sn with
  | nil => intro c h; exact fit_act h
  | cons o sn ih =>
    intro c ⟨h1, h2, h3⟩
    show ((c.step m.hold o).walk m.hold sn).act m.hold = ((c.step exact o).walk exact sn).act exact
    rw [fit_step h1 h2]
    exact ih _ h3

/-- **A session in which everything fits is the exact session.** If at every
point of the exact run every number worked out has a bottom number the machine
has room for, the machine's run is that run: every entry, every read and every
time. -/
theorem held_if_it_fits (s : Sys Val Cfg) (hl : s.lang = eval exact) (upTo : Time) (fuel : Nat)
    (H : ∀ n, n ≤ fuel → ∀ th ∈ (s.runFor upTo n).threads, Fit m.top th.prog th.seen) :
    ({ s with lang := eval m.hold } : Sys Val Cfg).runFor upTo fuel = { s.runFor upTo fuel with lang := eval m.hold } :=
  same_run upTo fuel s fun n hn th hth => by rw [hl]; exact fit_eval th.path th.seen th.prog (H n hn th hth)

/-! ### How big they get -/

/-- `x` is a whole number of `N`ths. -/
def InParts (N : Nat) (x : Rat) : Prop := (x * N).den = 1

theorem InParts.den_le {N : Nat} (hN : 0 < N) {x : Rat} (h : InParts N x) : x.den ≤ N := by
  have hN' : (N : Rat) ≠ 0 := by have := Rat.natCast_pos.mpr hN; time_arith
  have h1 : x * N = ((x * N).num : Rat) := Rat.ext rfl h
  have h2 : x = ((x * N).num : Rat) / (N : Rat) := by rw [← h1, Rat.mul_div_cancel hN']
  rw [h2]; exact den_part _ hN

theorem InParts.add {N : Nat} {x y : Rat} (hx : InParts N x) (hy : InParts N y) : InParts N (x + y) := by
  have h1 : x * N = ((x * N).num : Rat) := Rat.ext rfl hx
  have h2 : y * N = ((y * N).num : Rat) := Rat.ext rfl hy
  unfold InParts
  rw [Rat.add_mul, h1, h2, ← Rat.intCast_add]; rfl

/-- Every sleep lasts a whole number of `N`ths. -/
def EachIn (N : Nat) : Per → List Instr → Prop
  | _, [] => True
  | p, .sleep b :: is => InParts N (b.q * p.q) ∧ EachIn N p is
  | _, .useBpm p :: is => EachIn N p is
  | p, _ :: is => EachIn N p is

/-- However long a thread goes on, its time needs no bigger a bottom number than
its start and its sleeps have between them. So a loop through the same BPMs
does not grow. New BPMs do. -/
theorem loop_fits {N : Nat} (hN : 0 < N) (is : List Instr) : ∀ (p : Per) (now : Time), InParts N now → EachIn N p is →
    (now + takes p is).den ≤ N := by
  suffices ∀ (p : Per) (now : Time), InParts N now → EachIn N p is → InParts N (now + takes p is) from
    fun p now h1 h2 => (this p now h1 h2).den_le hN
  induction is with
  | nil => intro p now h _; simp only [takes]; rwa [show now + 0 = now by time_arith]
  | cons i is ih =>
    intro p now h1 h2
    cases i <;> simp only [EachIn] at h2 <;> simp only [takes]
    case sleep b =>
      rw [show now + (b.q * p.q + takes p is) = now + b.q * p.q + takes p is by time_arith]
      exact ih p _ (h1.add h2.1) h2.2
    all_goals exact ih _ now h1 h2

/-- A loop through eight BPMs with awkward sleeps, started by a note timed to a
nanosecond. It fits in 71 bits for good. -/
example : let N := 1811568981651000000000
    N < 2 ^ 71 ∧ InParts N (1234567890123 / 10 ^ 9) ∧
      ((([130, 97, 174, 120, 143, 89, 101, 167] : List Rat).zip [1 / 4, 1 / 10, 12332 / 100000, 1 / 3, 1 / 4, 1 / 10, 12332 / 100000, 1 / 3]).all
        fun (b, l) => (l * (60 / b) * N).den == 1) = true := by
  refine ⟨by decide +kernel, ?_, by decide +kernel⟩
  show _ = _; decide +kernel

/-! ## When something doesn't fit -/

def sleeps : List Instr → Nat
  | [] => 0
  | .sleep _ :: is => sleeps is + 1
  | _ :: is => sleeps is

theorem slept_held (p : Per) (now : Time) (b : Len) :
    now + b.q * p.q ≤ slept now (ownWake m.hold p now b - now) ∧
      slept now (ownWake m.hold p now b - now) ≤ now + b.q * p.q + 1 / m.tick := by
  have h0 := b.time_nonneg p
  obtain ⟨h1, h2⟩ := m.hold_close (now + b.q * p.q)
  unfold slept ownWake
  by_cases hb : b.q = 0
  · simp only [if_pos hb, hb]; split <;> constructor <;> time_arith
  · simp only [if_neg hb]; split <;> constructor <;> time_arith

/-- A thread at its own BPMs is never early, and after `n` sleeps it is late by
no more than `n` ticks. -/
theorem never_far (is : List Instr) : ∀ (p : Per) (c : Cfg) (obs : Seen Val) (rest : List Instr),
    c.todo = is ++ rest → (∀ i ∈ is, Own i) → c.st.own = some p → obs.length = is.length →
    c.st.now + takes p is ≤ (c.walk m.hold obs).st.now ∧
      (c.walk m.hold obs).st.now ≤ c.st.now + takes p is + (sleeps is : Rat) * (1 / m.tick) := by
  induction is with
  | nil =>
    intro p c obs rest h1 _ h3 h4
    rw [List.length_eq_zero_iff.mp h4]
    have : ((sleeps [] : Nat) : Rat) = 0 := rfl
    simp only [Cfg.walk, List.foldl_nil, takes, this]
    constructor <;> time_arith
  | cons i is ih =>
    intro p c obs rest h1 h2 h3 h4
    cases obs with
    | nil => simp at h4
    | cons o obs =>
      have hi := h2 i List.mem_cons_self
      have his : ∀ j ∈ is, Own j := fun j hj => h2 j (List.mem_cons_of_mem _ hj)
      have h5 : obs.length = is.length := by simpa using h4
      obtain ⟨⟨now, beat, own, lead, first⟩, todo⟩ := c
      simp only at h1 h3
      subst h1; subst h3
      show _ ≤ ((Cfg.step m.hold _ o).walk m.hold obs).st.now ∧ ((Cfg.step m.hold _ o).walk m.hold obs).st.now ≤ _
      cases i <;> simp only [Own] at hi
      case sleep b =>
        have h6 := ih p (Cfg.step m.hold ⟨⟨now, beat, some p, lead, first⟩, .sleep b :: (is ++ rest)⟩ o) obs rest rfl his rfl h5
        have h7 := slept_held (m := m) p now b
        have h8 : ((sleeps (.sleep b :: is) : Nat) : Rat) = (sleeps is : Rat) + 1 := by simp only [sleeps]; exact Rat.natCast_add _ _
        simp only [Cfg.step] at h6 ⊢
        simp only [takes, h8]
        constructor <;> time_arith
      case useBpm q => exact ih q (Cfg.step m.hold ⟨⟨now, beat, some p, lead, first⟩, .useBpm q :: (is ++ rest)⟩ o) obs rest rfl his rfl h5
      all_goals exact ih p (Cfg.step m.hold ⟨⟨now, beat, some p, lead, first⟩, _ :: (is ++ rest)⟩ o) obs rest rfl his rfl h5

#print axioms held_if_it_fits
#print axioms never_far
#print axioms loop_fits
#print axioms Limit.holds

end Tempo
