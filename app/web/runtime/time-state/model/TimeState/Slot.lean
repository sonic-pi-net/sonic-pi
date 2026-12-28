-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Lang
import TimeState.Params

/-
# What a param slot has to be told

`Params.lean` compares whole keys. A real slot holds one number next to its
value, and Clockwork knows nothing of rounds, threads or counters. This file
asks what that number has to be for the slot to end up with the same value as
Time State.

The slot's whole rule: a write that arrives replaces what is there unless its
stamp is older. On equal stamps the later arrival wins.

The number is whole, and times are exact fractions, so this is where a time is
rounded. The unit of time here is one tick of the engine's clock.
-/

set_option linter.deprecated false

namespace Slot

/-- The tick a time is in. -/
def tick (t : Time) : Int := t.floor

theorem tick_mono {t t' : Time} (h : t ≤ t') : tick t ≤ tick t' := Rat.floor_monotone h
theorem lt_of_tick {t t' : Time} (h : tick t < tick t') : t < t' :=
  Time.not_le.mp fun h' => absurd (tick_mono h') (Int.not_le.mpr h)
/-- A time on a tick is the first of all the times in that tick. -/
theorem whole_first {t t' : Time} (h : (tick t : Rat) = t) (ht : tick t = tick t') : t ≤ t' := by
  rw [← h, ht]; exact Rat.floor_le t'

/-- A write on its way to one slot. -/
structure Write where
  /-- Its key in Time State. -/
  key   : Key
  /-- The number the slot is told. -/
  stamp : Int
  /-- When it reaches the slot. -/
  lands : Time
  /-- Its place in the order writes were handed to the engine. -/
  sent  : Nat
  val   : Int
deriving DecidableEq, Repr

/-- One write arriving at the slot. -/
def put (cur : Option Write) (w : Write) : Option Write :=
  match cur with
  | none => some w
  | some c => if c.stamp ≤ w.stamp then some w else some c

/-- What the slot holds after these writes, in the order they arrived. -/
def heard (l : List Write) : Option Write := l.foldl put none

/-- What Time State says is newest of the same writes. -/
def newest (l : List Write) : Option Write := best (laterBy (·.key)) (fun _ => True) l

/-- `x` arrived before `y`, and the slot's choice between them is Time State's. -/
def Agree (x y : Write) : Prop := x.stamp ≤ y.stamp ↔ x.key < y.key

variable {l : List Write} {x y w : Write}

/-! ## The exact condition -/

theorem newest_eq_foldl (l : List Write) : newest l = l.foldl (pick (laterBy (·.key))) none := by
  unfold newest best; simp

theorem put_eq_pick (cur : Option Write) (w : Write) (h : ∀ c, cur = some c → Agree c w) :
    put cur w = pick (laterBy (·.key)) cur w := by
  cases cur with
  | none => rfl
  | some c =>
    have hc := h c rfl
    simp only [put, pick]
    by_cases hs : c.stamp ≤ w.stamp
    · rw [if_pos hs, if_pos (show laterBy (·.key) w c from hc.mp hs)]
    · rw [if_neg hs, if_neg (show ¬ laterBy (·.key) w c from fun hk => hs (hc.mpr hk))]

/-- If every two writes agree, the slot holds what Time State says is newest. -/
theorem slot_right (h : l.Pairwise Agree) : heard l = newest l := by
  rw [newest_eq_foldl]
  unfold heard
  suffices ∀ (l : List Write) (init : Option Write), (∀ c, init = some c → ∀ w ∈ l, Agree c w) →
      l.Pairwise Agree → l.foldl put init = l.foldl (pick (laterBy (·.key))) init from
    this l none (by simp) h
  intro l
  induction l with
  | nil => intro _ _ _; rfl
  | cons a l ih =>
    intro init hinit hp
    obtain ⟨ha, hp⟩ := List.pairwise_cons.mp hp
    simp only [List.foldl_cons]
    rw [← put_eq_pick init a (fun c hc => hinit c hc a (List.mem_cons_self ..))]
    apply ih _ _ hp
    intro c hc w hw
    cases init with
    | none => simp only [put, Option.some.injEq] at hc; exact hc ▸ ha w hw
    | some d =>
      simp only [put] at hc
      split at hc
      · simp only [Option.some.injEq] at hc; exact hc ▸ ha w hw
      · simp only [Option.some.injEq] at hc; exact hc ▸ hinit d rfl w (List.mem_cons_of_mem _ hw)

/-- Two writes that do not agree go wrong on their own. -/
theorem pair_wrong (hk : x.key ≠ y.key) (h : heard [x, y] = newest [x, y]) : Agree x y := by
  have hxy : x ≠ y := fun e => hk (by rw [e])
  rw [newest_eq_foldl] at h
  simp only [heard, List.foldl_cons, List.foldl_nil, put, pick] at h
  unfold Agree
  by_cases h1 : x.stamp ≤ y.stamp <;> by_cases h2 : laterBy (·.key) y x
  · exact ⟨fun _ => h2, fun _ => h1⟩
  · rw [if_pos h1, if_neg h2] at h; exact absurd (Option.some.inj h).symm hxy
  · rw [if_neg h1, if_pos h2] at h; exact absurd (Option.some.inj h) hxy
  · exact ⟨fun h => absurd h h1, fun h => absurd h h2⟩

/-- So the condition is exact: the slot is right for these writes, and for
any of them on their own, when and only when every two agree. -/
theorem slot_right_iff (hu : (l.map (·.key)).Nodup) :
    (∀ l', l'.Sublist l → heard l' = newest l') ↔ l.Pairwise Agree := by
  constructor
  · intro h
    rw [List.pairwise_iff_forall_sublist]
    intro a b hs
    refine pair_wrong ?_ (h _ hs)
    have := hu.sublist (hs.map (·.key))
    simp only [List.map_cons, List.map_nil, List.nodup_cons, List.mem_singleton] at this
    exact this.1
  · intro h l' hs
    exact slot_right (h.sublist hs)

/-! ## When the time alone is enough -/

theorem time_agree (hx : x.stamp = tick x.key.time) (hy : y.stamp = tick y.key.time) :
    Agree x y ↔ (tick x.key.time = tick y.key.time → x.key < y.key) := by
  unfold Agree
  rw [hx, hy]
  constructor
  · intro h ht; exact h.mp (Int.le_of_eq ht)
  · intro h
    refine ⟨fun hle => ?_, fun h => tick_mono (Key.time_le_of_lt h)⟩
    rcases Int.lt_or_eq_of_le hle with hlt | heq
    · exact Key.lt_of_time_lt (lt_of_tick hlt)
    · exact h heq

/-- Stamped with the time alone, the slot is right when and only when writes
in the same tick arrive in Time State's order. Writes in different ticks may
arrive in any order. -/
theorem time_enough_iff (hu : (l.map (·.key)).Nodup) (hs : ∀ w ∈ l, w.stamp = tick w.key.time) :
    (∀ l', l'.Sublist l → heard l' = newest l') ↔
      l.Pairwise (fun x y => tick x.key.time = tick y.key.time → x.key < y.key) := by
  rw [slot_right_iff hu]
  constructor <;> intro h
  · exact h.imp_of_mem fun hx hy hxy => (time_agree (hs _ hx) (hs _ hy)).mp hxy
  · exact h.imp_of_mem fun hx hy hxy => (time_agree (hs _ hx) (hs _ hy)).mpr hxy

/-- Outside sources have a priority below any thread's. -/
def Outside (w : Write) : Prop := w.key.step.prio.level < 0

/-- An outside change comes on a tick: its time was rounded on the way in. -/
def OnTick (w : Write) : Prop := (tick w.key.time : Rat) = w.key.time

/-- So it comes before anything code does in the same tick. -/
theorem outside_first (hr : x.key.round = 0) (hx : Outside x) (hw : OnTick x) (hy : ¬ Outside y)
    (ht : tick x.key.time = tick y.key.time) : x.key < y.key := by
  rcases Time.lt_or_eq_of_le (whole_first hw ht) with h | ht
  · exact Key.lt_of_time_lt h
  unfold Outside at hx hy
  rcases Nat.eq_zero_or_pos y.key.round with h0 | hpos
  · rw [Key.lt_def, Key.cmp_unfold, Time.compare_eq_eq.mpr ht, Nat.compare_eq_eq.mpr (hr.trans h0.symm)]
    show (Ordering.eq.then (Ordering.eq.then (Step.cmp x.key.step y.key.step))) = .lt
    have : compare x.key.step.prio y.key.step.prio = .lt := Rank.lt_of_level (by omega)
    simp only [Step.cmp, compareLex, compareOn, this]
    rfl
  · exact Key.lt_of_round_lt ht (by omega)

/-- Writes in the order they reach the slot: by landing time, and those that
land together in the order they were sent, as Clockwork's scheduler does. -/
def Arrives (l : List Write) : Prop :=
  l.Pairwise fun x y => x.lands < y.lands ∨ (x.lands = y.lands ∧ x.sent < y.sent)

/-- The plain case: every outside change takes one route, all code is
scheduled the same distance ahead, and each side sends its own same-time
writes in key order. -/
structure Plain (a b : Rat) (l : List Write) : Prop where
  stamp : ∀ w ∈ l, w.stamp = tick w.key.time
  round : ∀ w ∈ l, Outside w → w.key.round = 0
  whole : ∀ w ∈ l, Outside w → OnTick w
  out   : ∀ w ∈ l, Outside w → w.lands = w.key.time + a
  code  : ∀ w ∈ l, ¬ Outside w → w.lands = w.key.time + b
  le    : a ≤ b
  order : ∀ x ∈ l, ∀ y ∈ l, (Outside x ↔ Outside y) → x.key.time = y.key.time → x.sent < y.sent →
            x.key < y.key
  /-- Needed only when code is not scheduled ahead of outside changes at all. -/
  first : a = b → ∀ x ∈ l, ∀ y ∈ l, Outside x → ¬ Outside y → x.key.time = y.key.time → x.sent < y.sent

/-- In the plain case the time is enough, ties included. -/
theorem plain_right {a b : Rat} (hp : Plain a b l) (ha : Arrives l) : heard l = newest l := by
  apply slot_right
  refine List.Pairwise.imp_of_mem ?_ ha
  intro x y hx hy hxy
  rw [time_agree (hp.stamp x hx) (hp.stamp y hy)]
  intro ht
  have hle := hp.le
  by_cases ox : Outside x <;> by_cases oy : Outside y
  · have h1 := hp.out x hx ox; have h2 := hp.out y hy oy
    rcases hxy with h | h
    · exact Key.lt_of_time_lt (by time_arith)
    · exact hp.order x hx y hy (by simp [ox, oy]) (by time_arith) h.2
  · exact outside_first (hp.round x hx ox) ox (hp.whole x hx ox) oy ht
  · have h1 := hp.code x hx ox; have h2 := hp.out y hy oy
    have h3 := whole_first (hp.whole y hy oy) ht.symm
    have hab : a = b := by rcases hxy with h | h <;> time_arith
    have := hp.first hab y hy x hx oy ox (by rcases hxy with h | h <;> time_arith)
    rcases hxy with h | h
    · time_arith
    · exact absurd h.2 (by omega)
  · have h1 := hp.code x hx ox; have h2 := hp.code y hy oy
    rcases hxy with h | h
    · exact Key.lt_of_time_lt (by time_arith)
    · exact hp.order x hx y hy (by simp [ox, oy]) (by time_arith) h.2

end Slot

/-! ## Code hands its writes over in key order, unless it sets ahead of itself -/

variable {V P : Type}

/-- What a step writes is at the step's own key when the `set` has no
positive `time_warp`. -/
theorem write_at_key {lang : List Nat → P → Seen V → Act V P} {th : Thread V P} {s : Store V} {W : Rat}
    (hl : ∀ p prog seen a v ahead, lang p prog seen = .set a v ahead → ahead = 0) {κ : Key}
    (hk : th.nextKey s = some κ) {th' r c} {e : Entry V} (he : th.effect lang s W = some (th', some e, r, c)) :
    e.key = κ := by
  unfold Thread.effect at he
  unfold Thread.nextKey at hk
  split at he
  · simp only [Option.map_eq_some_iff] at he
    obtain ⟨_, _, h⟩ := he
    simp at h
  · split at he <;> simp at he
  · rename_i hst
    rw [hst] at hk
    simp only [Option.some.injEq] at hk
    split at he
    · rename_i a v ahead hact
      have h0 := hl _ _ _ _ _ _ hact
      simp only [Option.some.injEq, Prod.mk.injEq] at he
      rw [← he.2.1, h0, ← hk]
      simp [Thread.setKey]
    · split at he <;> simp at he
    · split at he <;> simp at he
    · split at he <;> simp at he
    · simp at he
    · simp at he
    · simp at he
  · cases he

/-- With no positive `time_warp` on a `set`, the scheduler makes its writes in
key order. This is the claim that two code writes cannot race. -/
theorem writes_in_key_order {s s' : Sys V P} {ks : List Key} (hw : s.WellFormed) (hr : Run s ks s')
    (hl : ∀ p prog seen a v ahead, s.lang p prog seen = .set a v ahead → ahead = 0) :
    ∃ ws, s'.store = s.store ++ ws ∧ (ws.map (·.key)).Pairwise (· < ·) := by
  suffices ∃ ws, s'.store = s.store ++ ws ∧ (ws.map (·.key)).Sublist ks by
    obtain ⟨ws, h1, h2⟩ := this
    exact ⟨ws, h1, (run_keys_increase hw hr).sublist h2⟩
  clear hw
  induction hr with
  | nil => exact ⟨[], by simp, by simp⟩
  | cons ht _ ih =>
    cases ht with
    | mk hn =>
      rename_i s s₂ ks th κ _
      obtain ⟨ws, h1, h2⟩ := ih (by rw [(Sys.act_lang ..).1]; exact hl)
      have hk := (Sys.next_spec hn).2.1
      unfold Sys.act at h1
      split at h1
      · exact ⟨ws, h1, h2.trans (List.sublist_cons_self ..)⟩
      · rename_i th' w r c he
        cases w with
        | none => exact ⟨ws, by simpa using h1, h2.trans (List.sublist_cons_self ..)⟩
        | some e =>
          refine ⟨e :: ws, by simpa using h1, ?_⟩
          rw [List.map_cons, write_at_key hl hk he]
          exact h2.cons₂ _

namespace Slot

def keyOf (t : Time) (prio : Int) (p : List Nat) (n : Nat) : Key := ⟨t, 0, ⟨prio, p, n⟩⟩

/-- An entry the scheduler wrote, `i`th in the order it wrote them, scheduled
`ahead` on and stamped with its tick. -/
def scheduled {V : Type} (ahead : Rat) (val : V → Int) (s : Store V) : List Write :=
  s.zipIdx.map fun (e, i) => ⟨e.key, tick e.key.time, e.key.time + ahead, i, val e.val⟩

/-- So a param set only by code, all the same distance ahead and with no
positive `time_warp`, is right from the time alone, however many threads set it. -/
theorem code_right {s s' : Sys V P} {ks : List Key} (hw : s.WellFormed) (hr : Run s ks s')
    (hl : ∀ p prog seen a v ahead, s.lang p prog seen = .set a v ahead → ahead = 0) (ahead : Rat) (val : V → Int) :
    ∃ ws, s'.store = s.store ++ ws ∧ Arrives (scheduled ahead val ws) ∧
      heard (scheduled ahead val ws) = newest (scheduled ahead val ws) := by
  obtain ⟨ws, h1, h2⟩ := writes_in_key_order hw hr hl
  have key : (scheduled ahead val ws).Pairwise fun x y =>
      x.key < y.key ∧ x.stamp = tick x.key.time ∧ y.stamp = tick y.key.time ∧
      x.lands = x.key.time + ahead ∧ y.lands = y.key.time + ahead ∧ x.sent < y.sent := by
    rw [List.pairwise_iff_getElem]
    intro i j hi hj hij
    simp only [scheduled, List.length_map, List.length_zipIdx] at hi hj
    simp only [scheduled, List.getElem_map, List.getElem_zipIdx]
    refine ⟨?_, trivial, trivial, trivial, trivial, by omega⟩
    have := List.pairwise_iff_getElem.mp h2 i j (by simpa using hi) (by simpa using hj) hij
    simpa using this
  refine ⟨ws, h1, key.imp ?_, slot_right (key.imp ?_)⟩
  · rintro x y ⟨hk, _, _, h4, h5, h6⟩
    have := Key.time_le_of_lt hk
    rcases Time.lt_or_eq_of_le this with h | h
    · left; time_arith
    · right; exact ⟨by rw [h4, h5, h], h6⟩
  · rintro x y ⟨hk, h2, h3, _⟩
    exact (time_agree h2 h3).mpr fun _ => hk

/-- The plain case does happen: a knob and code at 100, then code at 110. -/
def plainCase : List Write :=
  [⟨keyOf 100 (-100) [9] 0, 100, 100, 0, 2⟩, ⟨keyOf 100 0 [0] 0, 100, 126, 1, 1⟩, ⟨keyOf 110 0 [0] 1, 110, 136, 2, 3⟩]
example : Plain 0 26 plainCase ∧ Arrives plainCase := by
  refine ⟨⟨?_, ?_, ?_, ?_, ?_, by decide +kernel, ?_, fun h => absurd h (by decide +kernel)⟩, ?_⟩ <;>
    simp only [Arrives, Outside, OnTick, plainCase, keyOf] <;> decide +kernel

/-! ## Where the time alone goes wrong

Each of these is two writes, computed by Lean. `ahead` is 26 ticks. -/

def val? (o : Option Write) : Option Int := o.map (·.val)

/-- A knob against code still waiting to be heard: right, at the same time too. -/
example : let l := [⟨keyOf 110 (-100) [9] 0, 110, 110, 1, 2⟩, ⟨keyOf 100 0 [0] 0, 100, 126, 0, 1⟩]
    val? (heard l) = some 2 ∧ val? (newest l) = some 2 := by decide +kernel
example : let l := [⟨keyOf 100 (-100) [9] 0, 100, 100, 1, 2⟩, ⟨keyOf 100 0 [0] 0, 100, 126, 0, 1⟩]
    val? (heard l) = some 1 ∧ val? (newest l) = some 1 := by decide +kernel

/-- Threads 0 and 1 set the param on the same beat, and thread 1 is in real
time, so its write lands first. Time State says thread 1, the slot thread 0. -/
def realTime : List Write := [⟨keyOf 100 0 [1] 0, 100, 100, 1, 2⟩, ⟨keyOf 100 0 [0] 0, 100, 126, 0, 1⟩]
example : val? (heard realTime) = some 1 ∧ val? (newest realTime) = some 2 := by decide +kernel

/-- DAW automation scheduled ahead with the code, and an on-screen knob that is
not: two outside changes at the same time, on two routes. -/
def twoRoutes : List Write := [⟨keyOf 100 (-100) [9] 1, 100, 100, 1, 2⟩, ⟨keyOf 100 (-100) [9] 0, 100, 126, 0, 1⟩]
example : val? (heard twoRoutes) = some 1 ∧ val? (newest twoRoutes) = some 2 := by decide +kernel

/-- Code against code with everything the same distance ahead. Thread 1, at
time 1, sets the param one tick ahead with a positive `time_warp`. Thread 0
sets it at time 2. This runs in the scheduler, so the order is the real one. -/
def warp : Sys Lang.Val (List Lang.Instr) :=
  { lang := fun _ => Lang.eval, store := [], window := 4, reads := [],
    threads := [{ Lang.runner with path := [0], prog := [.sleep 2, .set "/param/x" 1 0] },
                { Lang.runner with path := [1], prog := [.sleep 1, .set "/param/x" 2 1] }] }

def num : Lang.Val → Int | .num n => n | _ => 0

def warped : List Write := scheduled 26 num (warp.runFor 5 20).store
example : warped.map (fun w => (w.val, w.key.time, w.lands)) = [(2, 2, 28), (1, 2, 28)] := by decide +kernel
example : val? (heard warped) = some 1 ∧ val? (newest warped) = some 2 := by decide +kernel

/-- A knob turned at 100, moved to 106 in Time State so a waiting `sync` hears
it, after code wrote at 105. The slot was told 100. -/
def moved (told : Int) : List Write := [⟨keyOf 106 (-100) [9] 0, told, 100, 1, 2⟩, ⟨keyOf 105 0 [0] 0, 105, 131, 0, 1⟩]
example : val? (heard (moved 100)) = some 1 ∧ val? (newest (moved 100)) = some 2 := by decide +kernel
example : val? (heard (moved 106)) = some 2 := by decide +kernel

/-- An outside change that isn't on a tick: code at 100.2 and a knob at 100.9,
both stamped 100. So an outside time has to be rounded to a tick on the way in,
and Time State has to use the rounded one. -/
def rounded : List Write := [⟨keyOf (1009 / 10) (-100) [9] 0, 100, 1009 / 10, 1, 2⟩, ⟨keyOf (1002 / 10) 0 [0] 0, 100, 1262 / 10, 0, 1⟩]
example : val? (heard rounded) = some 1 ∧ val? (newest rounded) = some 2 := by decide +kernel

/-! ## A stamp that is always enough

Still one number, and nothing more in Clockwork: the time, with a little room
below each tick (`M` places) for the order of writes in that tick. An outside source uses
the place its priority gives it, below `base`. Code counts up from `base`, and
a write is not sent at all when Time State already has a newer one for the
same param in the same tick. -/

/-- One write by code, given what was sent before it. -/
def sendOne (M base : Nat) (done : List Write) (w : Write) : List Write :=
  if ∃ d ∈ done, tick d.key.time = tick w.key.time ∧ w.key ≤ d.key then done
  else done ++ [{ w with stamp := tick w.key.time * M + base + (done.filter (tick ·.key.time = tick w.key.time)).length }]

/-- Everything code sends, in the order it was written. -/
def send (M base : Nat) (ws : List Write) : List Write := ws.foldl (sendOne M base) []

/-- What `send` keeps true as it goes. -/
structure Sent (M base : Nat) (ws done : List Write) : Prop where
  up    : done.Pairwise fun x y => tick x.key.time = tick y.key.time → x.key < y.key ∧ x.stamp < y.stamp
  place : ∀ d ∈ done, ∃ r : Nat, d.stamp = tick d.key.time * M + base + r ∧
            r < (done.filter (tick ·.key.time = tick d.key.time)).length
  count : ∀ t, (done.filter (tick ·.key.time = t)).length ≤ (ws.filter (tick ·.key.time = t)).length
  prio  : ∀ d ∈ done, ∃ w ∈ ws, d.key = w.key
  all   : ∀ w ∈ ws, ∃ d ∈ done, tick d.key.time = tick w.key.time ∧ w.key ≤ d.key

theorem Sent.one {M base : Nat} {ws done : List Write} (h : Sent M base ws done) (w : Write) :
    Sent M base (ws ++ [w]) (sendOne M base done w) := by
  unfold sendOne
  split
  · rename_i hex
    refine ⟨h.up, h.place, ?_, ?_, ?_⟩
    · intro t
      have := h.count t
      rw [List.filter_append, List.length_append]; omega
    · intro d hd
      obtain ⟨w', hw', e⟩ := h.prio d hd
      exact ⟨w', List.mem_append_left _ hw', e⟩
    · intro v hv
      rcases List.mem_append.mp hv with hv | hv
      · exact h.all v hv
      · rw [List.mem_singleton.mp hv]
        obtain ⟨d, hd, h1, h2⟩ := hex
        exact ⟨d, hd, h1, h2⟩
  · rename_i hex
    have hnew : ∀ d ∈ done, tick d.key.time = tick w.key.time → d.key < w.key := by
      intro d hd ht
      exact Key.not_le.mp fun hle => hex ⟨d, hd, ht, hle⟩
    refine ⟨?_, ?_, ?_, ?_, ?_⟩
    · rw [List.pairwise_append]
      refine ⟨h.up, List.pairwise_singleton .., ?_⟩
      intro d hd y hy ht
      rw [List.mem_singleton.mp hy] at ht ⊢
      simp only at ht ⊢
      refine ⟨hnew d hd ht, ?_⟩
      obtain ⟨r, hr, hlt⟩ := h.place d hd
      rw [ht] at hr hlt
      rw [hr]; omega
    · intro d hd
      rcases List.mem_append.mp hd with hd | hd
      · obtain ⟨r, hr, hlt⟩ := h.place d hd
        refine ⟨r, hr, ?_⟩
        rw [List.filter_append, List.length_append]; omega
      · rw [List.mem_singleton.mp hd]
        refine ⟨_, rfl, ?_⟩
        simp only [List.filter_append, List.length_append]
        simp
    · intro t
      have := h.count t
      simp only [List.filter_append, List.length_append, List.filter_cons, List.filter_nil]
      split <;> simp_all
    · intro d hd
      rcases List.mem_append.mp hd with hd | hd
      · obtain ⟨w', hw', e⟩ := h.prio d hd
        exact ⟨w', List.mem_append_left _ hw', e⟩
      · rw [List.mem_singleton.mp hd]
        exact ⟨w, List.mem_append_right _ (List.mem_singleton.mpr rfl), rfl⟩
    · intro v hv
      rcases List.mem_append.mp hv with hv | hv
      · obtain ⟨d, hd, h1, h2⟩ := h.all v hv
        exact ⟨d, List.mem_append_left _ hd, h1, h2⟩
      · rw [List.mem_singleton.mp hv]
        exact ⟨_, List.mem_append_right _ (List.mem_singleton.mpr rfl), rfl, Key.le_refl _⟩

theorem send_sent (M base : Nat) (ws : List Write) : Sent M base ws (send M base ws) := by
  unfold send
  suffices ∀ (ws pre done : List Write), Sent M base pre done →
      Sent M base (pre ++ ws) (ws.foldl (sendOne M base) done) by
    simpa using this ws [] [] ⟨List.Pairwise.nil, by simp, by simp, by simp, by simp⟩
  intro ws
  induction ws with
  | nil => intro pre done h; simpa using h
  | cons w ws ih =>
    intro pre done h
    have := ih (pre ++ [w]) _ (h.one w)
    simpa using this

/-- An outside change's stamp: its tick, and the place its priority gives. -/
def OutsideStamp (M base : Nat) (w : Write) : Prop :=
  Outside w ∧ w.key.round = 0 ∧ -(base : Int) ≤ w.key.step.prio.level ∧
    w.stamp = tick w.key.time * M + base + w.key.step.prio.level ∧ OnTick w

/-- Stamps a whole tick apart never overlap. -/
theorem tick_lt {M : Nat} {s t a b : Int} (h : s < t) (ha : a < M) (hb : 0 ≤ b) : s * M + a < t * M + b := by
  have h1 : (s + 1) * (M : Int) ≤ t * M := Int.mul_le_mul_of_nonneg_right (by omega) (by omega)
  rw [Int.add_mul, Int.one_mul] at h1
  omega

/-- With that stamp the slot is right whatever order writes arrive in: any
threads in real time, any `time_warp`, any mix of routes. What is left to ask
is that outside times are rounded to a tick on the way in, that one outside
source's own changes in one tick arrive in order, and that there are enough
places for the writes to one param in one tick. -/
theorem stamp_right {M base : Nat} {ws : List Write} (hcode : ∀ w ∈ ws, ¬ Outside w)
    (hroom : ∀ t, base + (ws.filter (tick ·.key.time = t)).length ≤ M)
    (hl : ∀ w ∈ l, w ∈ send M base ws ∨ OutsideStamp M base w) (hu : (l.map (·.key)).Nodup)
    (own : l.Pairwise fun x y => Outside x → x.key.step.prio.level = y.key.step.prio.level →
             tick x.key.time = tick y.key.time → x.key < y.key) :
    heard l = newest l := by
  have S := send_sent M base ws
  have code : ∀ w ∈ send M base ws, ¬ Outside w ∧
      ∃ r : Int, 0 ≤ r ∧ base + r < M ∧ w.stamp = tick w.key.time * M + (base + r) := by
    intro w hw
    obtain ⟨v, hv, e⟩ := S.prio w hw
    obtain ⟨r, hr, hlt⟩ := S.place w hw
    have h1 := S.count (tick w.key.time)
    have h2 := hroom (tick w.key.time)
    refine ⟨by have := hcode v hv; unfold Outside at *; rwa [e], r, by omega, by omega, by rw [hr]; omega⟩
  have span : ∀ w ∈ l, ∃ p : Int, 0 ≤ p ∧ p < M ∧ w.stamp = tick w.key.time * M + p := by
    intro w hw
    rcases hl w hw with h | ⟨h1, h2, h3, h4, _⟩
    · obtain ⟨_, r, h1, h2, h3⟩ := code w h
      exact ⟨_, by omega, h2, h3⟩
    · have := hroom (tick w.key.time)
      unfold Outside at h1
      exact ⟨base + w.key.step.prio.level, by omega, by omega, by rw [h4]; omega⟩
  apply slot_right
  have hne : l.Pairwise fun x y => x.key ≠ y.key := List.pairwise_map.mp hu
  refine List.Pairwise.imp_of_mem ?_ (hne.and own)
  rintro x y hx hy ⟨hk, hown⟩
  -- Ticks apart: the stamps are too.
  rcases Int.lt_trichotomy (tick x.key.time) (tick y.key.time) with ht | ht | ht
  · obtain ⟨p, _, hp, ex⟩ := span x hx
    obtain ⟨q, hq, _, ey⟩ := span y hy
    have := tick_lt ht hp hq
    exact ⟨fun _ => Key.lt_of_time_lt (lt_of_tick ht), fun _ => by rw [ex, ey]; omega⟩
  · rcases hl x hx with cx | ox <;> rcases hl y hy with cy | oy
    · -- both from code: later key, later stamp, in whichever order they were sent
      have both : ∀ a ∈ send M base ws, ∀ b ∈ send M base ws, tick a.key.time = tick b.key.time → a.key < b.key →
          a.stamp < b.stamp := by
        intro a ha b hb hab hlt
        rcases List.mem_iff_getElem.mp ha with ⟨i, hi, rfl⟩
        rcases List.mem_iff_getElem.mp hb with ⟨j, hj, rfl⟩
        rcases Nat.lt_trichotomy i j with hij | hij | hij
        · exact (List.pairwise_iff_getElem.mp S.up i j hi hj hij hab).2
        · subst hij; exact absurd hlt (Key.lt_irrefl _)
        · exact absurd (List.pairwise_iff_getElem.mp S.up j i hj hi hij hab.symm).1 (Key.lt_asymm hlt)
      rcases Key.lt_trichotomy x.key y.key with h | h | h
      · exact ⟨fun _ => h, fun _ => Int.le_of_lt (both x cx y cy ht h)⟩
      · exact absurd h hk
      · have := both y cy x cx ht.symm h
        exact ⟨fun _ => by omega, fun h' => absurd h (Key.lt_asymm h')⟩
    · -- code arrived first, an outside change after it: the slot keeps the code
      obtain ⟨nx, r, h1, _, h3⟩ := code x cx
      obtain ⟨o1, o2, _, o4, o5⟩ := oy
      have := outside_first o2 o1 o5 nx ht.symm
      unfold Outside at o1
      refine ⟨fun h => ?_, fun h' => absurd this (Key.lt_asymm h')⟩
      rw [h3, o4, ht] at h; omega
    · obtain ⟨ny, r, h1, _, h3⟩ := code y cy
      obtain ⟨o1, o2, _, o4, o5⟩ := ox
      have := outside_first o2 o1 o5 ny ht
      unfold Outside at o1
      exact ⟨fun _ => this, fun _ => by rw [h3, o4, ht]; omega⟩
    · -- both outside: the source's place decides, or its own order
      obtain ⟨o1, o2, _, o4, o5⟩ := ox
      obtain ⟨p1, p2, _, p4, p5⟩ := oy
      have hxy : x.key.time = y.key.time := Time.le_antisymm (whole_first o5 ht) (whole_first p5 ht.symm)
      have byPrio : ∀ a b : Write, a.key.time = b.key.time → a.key.round = 0 → b.key.round = 0 →
          a.key.step.prio.level < b.key.step.prio.level → a.key < b.key := by
        intro a b h1 h2 h3 h4
        rw [Key.lt_def, Key.cmp_unfold, Time.compare_eq_eq.mpr h1, Nat.compare_eq_eq.mpr (h2.trans h3.symm)]
        show (Ordering.eq.then (Ordering.eq.then (Step.cmp a.key.step b.key.step))) = .lt
        simp only [Step.cmp, compareLex, compareOn, Rank.lt_of_level h4]
        rfl
      unfold Agree
      rw [o4, p4, ht]
      rcases Int.lt_trichotomy x.key.step.prio.level y.key.step.prio.level with h | h | h
      · exact ⟨fun _ => byPrio x y hxy o2 p2 h, fun _ => by omega⟩
      · exact ⟨fun _ => hown o1 h ht, fun _ => by omega⟩
      · exact ⟨fun _ => by omega, fun h' => absurd (byPrio y x hxy.symm p2 o2 h) (Key.lt_asymm h')⟩
  · obtain ⟨p, hp, _, ex⟩ := span x hx
    obtain ⟨q, _, hq, ey⟩ := span y hy
    have := tick_lt ht hq hp
    exact ⟨fun h => by rw [ex, ey] at h; omega,
      fun h => absurd (Key.time_le_of_lt h) (Time.not_le.mpr (lt_of_tick ht))⟩

/-- Nothing is lost by the writes that are not sent: each has a newer one, at
the same tick, that is. -/
theorem unsent_shadowed (M base : Nat) (ws : List Write) :
    ∀ w ∈ ws, ∃ d ∈ send M base ws, tick d.key.time = tick w.key.time ∧ w.key ≤ d.key :=
  (send_sent M base ws).all

/-- The two code cases above, put right. -/
example : val? (heard (send 256 100 [⟨keyOf 100 0 [0] 0, 0, 126, 0, 1⟩, ⟨keyOf 100 0 [1] 0, 0, 100, 1, 2⟩]).reverse)
    = some 2 := by decide +kernel
example : val? (heard (send 256 100 warped)) = some 2 := by decide +kernel

/-- Only making the later-sent write's time a little later, and sending
everything, does not fix `time_warp`: there the later-sent write is the older. -/
def nudged (M base : Nat) (ws : List Write) : List Write :=
  ws.zipIdx.map fun (w, i) => { w with stamp := tick w.key.time * M + base + i }
example : val? (heard (nudged 256 100 warped)) = some 1 := by decide +kernel

end Slot

#print axioms Slot.slot_right_iff
#print axioms Slot.time_enough_iff
#print axioms Slot.plain_right
#print axioms writes_in_key_order
#print axioms Slot.code_right
#print axioms Slot.stamp_right
#print axioms Slot.unsent_shadowed
