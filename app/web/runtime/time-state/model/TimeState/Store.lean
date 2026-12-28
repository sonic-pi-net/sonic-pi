-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Best

/-
# The store

Time State is one set of entries. An entry is a value at an address with a
key. State and events are the same thing: a `set`, a `cue`, a MIDI note, a
knob turn and a DAW automation point are all entries.

The store is a list here only because lists are easy to compute with. Nothing
may depend on the list's order, and `get_perm` and `sync_perm` say nothing does.
-/

set_option linter.unusedSectionVars false
set_option linter.deprecated false

abbrev Addr := String

structure Entry (V : Type) where
  addr : Addr
  key  : Key
  val  : V
deriving DecidableEq, Repr

abbrev Store (V : Type) := List (Entry V)

/-- What a `sync` or `get` is after: a test on the address and a test on the
value. The scheduler never looks inside either. A list of addresses is the
simplest one; `/midi*/note_on` with a loud velocity is another. -/
structure Pat (V : Type) where
  addr : Addr → Bool
  val  : Addr → V → Bool := fun _ _ => true

namespace Pat
variable {V : Type}

/-- It might take something at address `a`. -/
def At (p : Pat V) (a : Addr) : Prop := p.addr a = true
instance (p : Pat V) (a : Addr) : Decidable (p.At a) := inferInstanceAs (Decidable (_ = _))

def Fits (p : Pat V) (e : Entry V) : Prop := p.At e.addr ∧ p.val e.addr e.val = true
instance (p : Pat V) (e : Entry V) : Decidable (p.Fits e) := inferInstanceAs (Decidable (_ ∧ _))

/-- Anything at these addresses. -/
def any (as : List Addr) : Pat V := { addr := fun a => decide (a ∈ as) }
instance : Coe (List Addr) (Pat V) := ⟨any⟩

/-- Nothing. -/
def nothing : Pat V := { addr := fun _ => false }

@[simp] theorem at_any {as : List Addr} {a : Addr} : (any as : Pat V).At a ↔ a ∈ as := by simp [At, any]
@[simp] theorem fits_any {as : List Addr} {e : Entry V} : (any as).Fits e ↔ e.addr ∈ as := by simp [Fits, At, any]
@[simp] theorem not_at_nothing {a : Addr} : ¬ (nothing : Pat V).At a := by simp [At, nothing]
end Pat

/-- What a `sync` waits for: an entry that fits `pat`. One at a `late`
address counts only at a later time than the wait began, and one that the
thread at `own` wrote never does. -/
structure Want (V : Type) where
  pat  : Pat V
  late : Addr → Bool := fun _ => false
  own  : Option (List Nat) := none

/-- Anything at these addresses. -/
instance {V : Type} : Coe (List Addr) (Want V) := ⟨fun as => { pat := Pat.any as }⟩

def Want.Takes {V : Type} (w : Want V) (k : Key) (e : Entry V) : Prop :=
  w.pat.Fits e ∧ (w.late e.addr = true → k.time < e.key.time) ∧ w.own ≠ some e.key.step.thread

instance {V : Type} (w : Want V) (k : Key) (e : Entry V) : Decidable (w.Takes k e) :=
  inferInstanceAs (Decidable (w.pat.Fits e ∧ (w.late e.addr = true → k.time < e.key.time) ∧ w.own ≠ some e.key.step.thread))

@[simp] theorem Want.takes_any {V : Type} {as : List Addr} {k : Key} {e : Entry V} :
    (Want.mk (Pat.any as) (fun _ => false) none).Takes k e ↔ e.addr ∈ as := by simp [Want.Takes]

/-- At a later time than the wait began, being `late` makes no difference. -/
theorem Want.Takes.of_time_le {V : Type} {w : Want V} {k k' : Key} {e : Entry V} (h : w.Takes k e) (ht : k'.time ≤ k.time) :
    w.Takes k' e := ⟨h.1, fun hl => Time.lt_of_le_of_lt ht (h.2.1 hl), h.2.2⟩

/-- What a `get` looks for: an entry at an address that passes `addr`. With `own`, what the
other threads did in the very round it looks in doesn't count, only what the
thread at `own` did there itself. Changes from outside always count: they come
before every thread, whatever the order of the threads.

A `get` with a `guard` finds the newest whose value passes. It only looks back
as far as `floor`, and at what each address had just before then: older values
may have been dropped, and nobody must be able to tell if they have. -/
structure Guard (V : Type) where
  val   : Addr → V → Bool
  floor : Time

structure Look (V : Type) where
  addr  : Addr → Bool
  own   : Option (List Nat) := none
  guard : Option (Guard V) := none

/-- Anything at these addresses. -/
instance {V : Type} : Coe (List Addr) (Look V) := ⟨fun as => { addr := fun a => decide (a ∈ as) }⟩

def Look.Sees {V : Type} (l : Look V) (k : Key) (e : Entry V) : Prop :=
  l.addr e.addr = true ∧ (l.own = none ∨ l.own = some e.key.step.thread ∨ e.key.time ≠ k.time ∨ e.key.round ≠ k.round ∨
    e.key.step.prio.level < k.step.prio.level)

instance {V : Type} (l : Look V) (k : Key) (e : Entry V) : Decidable (l.Sees k e) :=
  inferInstanceAs (Decidable (l.addr e.addr = true ∧
    (l.own = none ∨ l.own = some e.key.step.thread ∨ e.key.time ≠ k.time ∨ e.key.round ≠ k.round ∨
    e.key.step.prio.level < k.step.prio.level)))

@[simp] theorem Look.sees_any {V : Type} {as : List Addr} {k : Key} {e : Entry V} :
    (Look.mk (fun a => decide (a ∈ as)) none none).Sees k e ↔ e.addr ∈ as := by simp [Look.Sees]

/-- `e` is from before `g`'s floor, and something newer at its address is too. -/
def Guard.Lost {V : Type} (g : Guard V) (s : Store V) (k : Key) (e : Entry V) : Prop :=
  ∃ e' ∈ s, e'.addr = e.addr ∧ e.key < e'.key ∧ e'.key.time < g.floor ∧ e'.key < k

instance {V : Type} (g : Guard V) (s : Store V) (k : Key) (e : Entry V) : Decidable (g.Lost s k e) :=
  inferInstanceAs (Decidable (∃ e' ∈ s, _))

/-- The guard, if there is one, lets `e` through. -/
def Look.Passes {V : Type} (l : Look V) (s : Store V) (k : Key) (e : Entry V) : Prop :=
  match l.guard with
  | none => True
  | some g => g.val e.addr e.val = true ∧ ¬ g.Lost s k e

instance {V : Type} (l : Look V) (s : Store V) (k : Key) (e : Entry V) : Decidable (l.Passes s k e) := by
  unfold Look.Passes; cases l.guard <;> infer_instance

/-- With the same before `k`, a guard lets the same through. -/
theorem Look.passes_congr {V : Type} {l : Look V} {s s' : Store V} {k : Key} {e : Entry V}
    (h : ∀ x : Entry V, l.addr x.addr = l.addr e.addr → x.key < k → (x ∈ s ↔ x ∈ s')) : l.Passes s k e ↔ l.Passes s' k e := by
  unfold Look.Passes
  cases l.guard with
  | none => exact Iff.rfl
  | some g =>
    refine and_congr_right fun _ => not_congr ⟨?_, ?_⟩ <;> rintro ⟨x, hx, ha, h1, h2, h3⟩
    · exact ⟨x, (h x (by rw [ha]) h3).mp hx, ha, h1, h2, h3⟩
    · exact ⟨x, (h x (by rw [ha]) h3).mpr hx, ha, h1, h2, h3⟩

@[simp] theorem Look.passes_any {V : Type} {at_ : Addr → Bool} {own : Option (List Nat)} {s : Store V} {k : Key} {e : Entry V} :
    (Look.mk at_ own none).Passes s k e := trivial

/-- What was done at another time always counts. -/
theorem Look.sees_of_time_ne {V : Type} {l : Look V} {k : Key} {e : Entry V} (h : l.addr e.addr = true) (ht : e.key.time ≠ k.time) :
    l.Sees k e := ⟨h, .inr (.inr (.inl ht))⟩

namespace Store
variable {V : Type} {s s' : Store V} {addrs : List Addr} {look : Look V} {want : Want V} {heard : List Key} {k j : Key} {e : Entry V}

/-- No two entries share a key. Each thread stamps its writes with its own
path and counter, and each outside source has its own path, so the runtime
meets this by construction (`keys_unique` says the scheduler keeps it). -/
def KeysUnique (s : Store V) : Prop := (s.map (·.key)).Nodup

/-- `get`: the newest entry that `l` sees strictly before `k`.
`get :foo` passes three addresses: `/set/foo`, `/cue/foo` and `/live_loop/foo`. -/
def get (s : Store V) (l : Look V) (k : Key) : Option (Entry V) :=
  best (laterBy (·.key)) (fun e => (l.Sees k e ∧ l.Passes s k e) ∧ e.key < k) s

/-- `sync`: the oldest entry that `w` takes strictly after `k`.
`none` means no such entry is in the store yet, and the thread waits. -/
def sync (s : Store V) (w : Want V) (k : Key) : Option (Entry V) :=
  best (earlierBy (·.key)) (fun e => w.Takes k e ∧ k < e.key) s

/-- What a `sync` at `k` looks for first: the oldest entry of this very moment
that `w` takes, already in the store, and not in `heard`. -/
def missed (s : Store V) (w : Want V) (heard : List Key) (k : Key) : Option (Entry V) :=
  best (earlierBy (·.key)) (fun e => (w.Takes k e ∧ e.key.time = k.time ∧ e.key ∉ heard) ∧ e.key < k) s

/-! ## What `get` and `sync` mean, without the code -/

def NewestBefore (s : Store V) (l : Look V) (k : Key) (e : Entry V) : Prop :=
  e ∈ s ∧ (l.Sees k e ∧ l.Passes s k e) ∧ e.key < k ∧
  ∀ e' ∈ s, l.Sees k e' → l.Passes s k e' → e'.key < k → e'.key ≤ e.key

def OldestAfter (s : Store V) (w : Want V) (k : Key) (e : Entry V) : Prop :=
  e ∈ s ∧ w.Takes k e ∧ k < e.key ∧
  ∀ e' ∈ s, w.Takes k e' → k < e'.key → e.key ≤ e'.key

def OldestMissed (s : Store V) (w : Want V) (heard : List Key) (k : Key) (e : Entry V) : Prop :=
  e ∈ s ∧ (w.Takes k e ∧ e.key.time = k.time ∧ e.key ∉ heard) ∧ e.key < k ∧
  ∀ e' ∈ s, w.Takes k e' → e'.key.time = k.time → e'.key ∉ heard → e'.key < k → e.key ≤ e'.key

theorem isBest_later_iff :
    IsBest (laterBy (·.key)) (fun e : Entry V => (look.Sees k e ∧ look.Passes s k e) ∧ e.key < k) s e ↔
      NewestBefore s look k e := by
  simp only [IsBest, NewestBefore, laterBy, Key.not_lt, and_imp, and_assoc]

theorem isBest_earlier_iff :
    IsBest (earlierBy (·.key)) (fun e : Entry V => want.Takes k e ∧ k < e.key) s e ↔
      OldestAfter s want k e := by
  simp only [IsBest, OldestAfter, earlierBy, Key.not_lt, and_imp, and_assoc]

theorem isBest_missed_iff :
    IsBest (earlierBy (·.key)) (fun e : Entry V => (want.Takes k e ∧ e.key.time = k.time ∧ e.key ∉ heard) ∧ e.key < k) s e ↔
      OldestMissed s want heard k e := by
  simp only [IsBest, OldestMissed, earlierBy, Key.not_lt, and_imp, and_assoc]

/-- `get` returns exactly the newest entry before the key. Any faster
implementation (a sorted list per address, binary search, a cache of the
thread's own writes) has to return the same entry. -/
theorem get_eq_some_iff (hu : KeysUnique s) :
    get s look k = some e ↔ NewestBefore s look k e := by
  rw [get, best_eq_some_iff (laterBy_beats _) hu, isBest_later_iff]

theorem get_eq_none_iff :
    get s look k = none ↔ ∀ e ∈ s, look.Sees k e → look.Passes s k e → ¬ e.key < k := by
  rw [get, best_eq_none_iff]; simp only [not_and, and_imp]

theorem sync_eq_some_iff (hu : KeysUnique s) :
    sync s want k = some e ↔ OldestAfter s want k e := by
  rw [sync, best_eq_some_iff (earlierBy_beats _) hu, isBest_earlier_iff]

theorem sync_eq_none_iff :
    sync s want k = none ↔ ∀ e ∈ s, want.Takes k e → ¬ k < e.key := by
  rw [sync, best_eq_none_iff]; simp only [not_and]

theorem missed_eq_some_iff (hu : KeysUnique s) :
    missed s want heard k = some e ↔ OldestMissed s want heard k e := by
  rw [missed, best_eq_some_iff (earlierBy_beats _) hu, isBest_missed_iff]

theorem missed_eq_none_iff :
    missed s want heard k = none ↔ ∀ e ∈ s, want.Takes k e → e.key.time = k.time → e.key ∉ heard → ¬ e.key < k := by
  rw [missed, best_eq_none_iff]; simp only [not_and, and_imp]

theorem missed_some_mem (h : missed s want heard k = some e) : OldestMissed s want heard k e :=
  isBest_missed_iff.mp (best_isBest (earlierBy_beats _) h)

theorem get_some_mem (h : get s look k = some e) : NewestBefore s look k e :=
  isBest_later_iff.mp (best_isBest (laterBy_beats _) h)

theorem sync_some_mem (h : sync s want k = some e) : OldestAfter s want k e :=
  isBest_earlier_iff.mp (best_isBest (earlierBy_beats _) h)

/-- The same for `get`, seeing anything at `addrs`. -/
theorem get_any_none_iff :
    get s addrs k = none ↔ ∀ e ∈ s, e.addr ∈ addrs → ¬ e.key < k := by
  rw [get_eq_none_iff]; simp only [Look.sees_any, Look.passes_any, true_implies]

theorem get_any_mem (h : get s addrs k = some e) : e ∈ s ∧ e.addr ∈ addrs ∧ e.key < k ∧
    ∀ e' ∈ s, e'.addr ∈ addrs → e'.key < k → e'.key ≤ e.key := by
  simpa only [NewestBefore, Look.sees_any, Look.passes_any, and_true, true_implies] using get_some_mem h

theorem get_any_eq_some_iff (hu : KeysUnique s) :
    get s addrs k = some e ↔ e ∈ s ∧ e.addr ∈ addrs ∧ e.key < k ∧
      ∀ e' ∈ s, e'.addr ∈ addrs → e'.key < k → e'.key ≤ e.key := by
  rw [get_eq_some_iff hu]; simp only [NewestBefore, Look.sees_any, Look.passes_any, and_true, true_implies]

/-- The same for `sync`, waiting for anything at `addrs`. -/
theorem sync_any_none_iff :
    sync s addrs k = none ↔ ∀ e ∈ s, e.addr ∈ addrs → ¬ k < e.key := by
  rw [sync_eq_none_iff]; simp only [Want.takes_any]

theorem sync_any_mem (h : sync s addrs k = some e) : e ∈ s ∧ e.addr ∈ addrs ∧ k < e.key ∧
    ∀ e' ∈ s, e'.addr ∈ addrs → k < e'.key → e.key ≤ e'.key := by
  simpa only [OldestAfter, Want.takes_any] using sync_some_mem h

/-! ## Theorem 1: arrival order does not matter -/

/-- Stores that hold the same candidates give the same `get`. -/
theorem get_congr (hu : KeysUnique s) (hu' : KeysUnique s')
    (h : ∀ e : Entry V, look.addr e.addr = true → e.key < k → (e ∈ s ↔ e ∈ s')) :
    get s look k = get s' look k := by
  have hp : ∀ e : Entry V, look.Sees k e → (look.Passes s k e ↔ look.Passes s' k e) := fun e he =>
    Look.passes_congr fun x hx => h x (hx.trans he.1)
  unfold get
  rw [best_congr_pred (P := fun e => (look.Sees k e ∧ look.Passes s k e) ∧ e.key < k)
    (Q := fun e => (look.Sees k e ∧ look.Passes s' k e) ∧ e.key < k)
    (fun e _ => and_congr_left fun _ => and_congr_right (hp e))]
  exact best_congr (laterBy_beats _) hu hu' fun e he => h e he.1.1.1 he.2

/-- A `get` over a smaller store gives the same answer, if everything the
smaller store lacks is behind something newer at the same address, which is
from before the guard's floor if there is one. -/
theorem get_sub_hidden (hu' : KeysUnique s') (hsub : ∀ e ∈ s', e ∈ s)
    (hid : ∀ e ∈ s, e ∉ s' → look.addr e.addr = true → e.key < k → ∃ e' ∈ s', e'.addr = e.addr ∧ e'.key.time < k.time ∧ e.key < e'.key ∧
      ∀ g, look.guard = some g → e'.key.time < g.floor) :
    get s look k = get s' look k := by
  have hp : ∀ e : Entry V, look.Sees k e → (look.Passes s k e ↔ look.Passes s' k e) := by
    intro e he
    unfold Look.Passes
    cases hg : look.guard with
    | none => exact Iff.rfl
    | some g =>
      refine and_congr_right fun _ => not_congr ⟨?_, ?_⟩ <;> rintro ⟨x, hx, ha, h1, h2, h3⟩
      · by_cases hx' : x ∈ s'
        · exact ⟨x, hx', ha, h1, h2, h3⟩
        · obtain ⟨y, hy, hya, hyt, hyx, hyf⟩ := hid x hx hx' (by rw [ha]; exact he.1) h3
          exact ⟨y, hy, hya.trans ha, Key.lt_trans h1 hyx, hyf g hg, Key.lt_of_time_lt hyt⟩
      · exact ⟨x, hsub x hx, ha, h1, h2, h3⟩
  cases hg : get s look k with
  | none =>
    symm
    rw [get_eq_none_iff] at hg ⊢
    exact fun e he hs h => hg e (hsub e he) hs ((hp e hs).mpr h)
  | some a =>
    symm
    obtain ⟨ha, ⟨haa, hap⟩, hak, hmax⟩ := get_some_mem hg
    have ha' : a ∈ s' := Classical.byContradiction fun hn => by
      obtain ⟨e', he', hea, het, hlt, hf⟩ := hid a ha hn haa.1 hak
      have hek : e'.key < k := Key.lt_of_time_lt het
      unfold Look.Passes at hap hmax
      cases hgd : look.guard with
      | none =>
        simp only [hgd] at hmax
        exact absurd (hmax e' (hsub e' he') (Look.sees_of_time_ne (hea ▸ haa.1) (fun h => Time.lt_irrefl _ (h ▸ het))) trivial hek) (Key.not_le.mpr hlt)
      | some g =>
        simp only [hgd] at hap
        exact hap.2 ⟨e', hsub e' he', hea, hlt, hf g hgd, hek⟩
    rw [get_eq_some_iff hu']
    exact ⟨ha', ⟨haa, (hp a haa).mp hap⟩, hak, fun e he hs h => hmax e (hsub e he) hs ((hp e hs).mpr h)⟩

theorem sync_congr (hu : KeysUnique s) (hu' : KeysUnique s')
    (h : ∀ e : Entry V, want.Takes k e → k < e.key → (e ∈ s ↔ e ∈ s')) :
    sync s want k = sync s' want k :=
  best_congr (earlierBy_beats _) hu hu' fun e he => h e he.1 he.2

/-- A `get` at `k` depends only on the entries before `k`. Two stores that
agree on everything before `k` give the same answer, whatever else they hold
and in whatever order it arrived. This is also why entries that arrive early
(a DAW handing over a whole block, a `time_warp` into the future) are harmless:
they are not before anyone's read until time reaches them. -/
theorem get_congr_past (hu : KeysUnique s) (hu' : KeysUnique s')
    (h : ∀ e : Entry V, e.key < k → (e ∈ s ↔ e ∈ s')) :
    get s look k = get s' look k :=
  get_congr hu hu' fun e _ hk => h e hk

/-- What a `sync` finds of its own moment depends only on the entries before
its key too, as a `get` does. -/
theorem missed_congr_past (hu : KeysUnique s) (hu' : KeysUnique s')
    (h : ∀ e : Entry V, e.key < k → (e ∈ s ↔ e ∈ s')) :
    missed s want heard k = missed s' want heard k :=
  best_congr (earlierBy_beats _) hu hu' fun e he => h e he.2

theorem keysUnique_perm (hu : KeysUnique s) (hp : s.Perm s') : KeysUnique s' :=
  (hp.map _).nodup_iff.mp hu

theorem get_perm (hu : KeysUnique s) (hp : s.Perm s') :
    get s look k = get s' look k :=
  get_congr hu (keysUnique_perm hu hp) fun _ _ _ => hp.mem_iff

/-- A `sync` that found an entry has its final answer once every entry up to
that answer has arrived: nothing later can change it. A `sync` that found
nothing has to wait, because an entry could still come. -/
theorem sync_congr_upto (hu' : KeysUnique s')
    (h : ∀ e : Entry V, e.key ≤ j → (e ∈ s ↔ e ∈ s'))
    (hs : sync s want k = some e) (hj : e.key ≤ j) :
    sync s' want k = some e := by
  obtain ⟨hes, hea, hke, hmin⟩ := sync_some_mem hs
  rw [sync_eq_some_iff hu']
  refine ⟨(h e hj).mp hes, hea, hke, fun e' he' hea' hke' => ?_⟩
  by_cases hj' : e'.key ≤ j
  · exact hmin e' ((h e' hj').mpr he') hea' hke'
  · exact Key.le_of_lt (Key.lt_of_le_of_lt hj (Key.not_lt.mp (fun hh => hj' (Key.le_of_lt hh)) |>
      fun hh => by
        rcases Key.lt_trichotomy j e'.key with h1 | h1 | h1
        · exact h1
        · exact absurd (h1 ▸ Key.le_refl _) hj'
        · exact absurd (Key.le_of_lt h1) hj'))

theorem sync_perm (hu : KeysUnique s) (hp : s.Perm s') :
    sync s want k = sync s' want k :=
  sync_congr hu (keysUnique_perm hu hp) fun _ _ _ => hp.mem_iff

theorem missed_perm (hu : KeysUnique s) (hp : s.Perm s') :
    missed s want heard k = missed s' want heard k :=
  missed_congr_past hu (keysUnique_perm hu hp) fun _ _ => hp.mem_iff

end Store
