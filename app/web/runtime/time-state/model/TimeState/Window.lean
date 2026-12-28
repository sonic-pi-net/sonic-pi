-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Store

/-
# The window

Time State keeps a window of values so a thread can look back: a `get` inside
a negative `time_warp` reads at an earlier time. The window is part of the
language, a fixed number `W` of ticks. A read further back than `W` is an
error, never a quiet `nil`, so whether a look-back works cannot depend on how
much else is stored or on when the store was last trimmed.

The horizon is a time no read now or later can be earlier than. It is the
time the scheduler has reached minus `W` (`Sched.horizon`). Trimming drops
whatever no read at or after the horizon can return.
-/

set_option linter.unusedSectionVars false

namespace Store
variable {V : Type}
variable {s s' more : Store V} {look : Look V} {k j : Key} {e : Entry V} {h : Time}

/-- Drop an entry when a newer entry at the same address is before the
horizon. Per address, that keeps the newest entry before the horizon and
everything after it. -/
def trim (h : Time) (s : Store V) : Store V :=
  s.filter fun e =>
    !(s.any fun e' => e'.addr == e.addr && decide (e.key < e'.key) && decide (e'.key.time < h))

theorem mem_trim : e ∈ trim h s ↔
    e ∈ s ∧ ¬ ∃ e' ∈ s, e'.addr = e.addr ∧ e.key < e'.key ∧ e'.key.time < h := by
  simp [trim, List.mem_filter, List.any_eq_true, and_assoc]

theorem trim_sub : (trim h s).Sublist s := List.filter_sublist

theorem keysUnique_trim (hu : KeysUnique s) : KeysUnique (trim h s) :=
  (trim_sub.map _).nodup hu

/-- An entry trimming dropped is hidden by one it kept: newer, at the same
address, before the horizon. -/
theorem trim_hider {s : Store V} {h : Time} {e : Entry V} (he : e ∈ s) (hd : e ∉ s.trim h) :
    ∃ e' ∈ s.trim h, e'.addr = e.addr ∧ e.key < e'.key ∧ e'.key.time < h := by
  have hd' : ∃ e' ∈ s, e'.addr = e.addr ∧ e.key < e'.key ∧ e'.key.time < h :=
    Classical.byContradiction fun h' => hd (mem_trim.mpr ⟨he, h'⟩)
  obtain ⟨e₁, he₁, ha₁, hlt₁, ht₁⟩ := hd'
  let Q : Entry V → Prop := fun x => x.addr = e.addr ∧ x.key.time < h
  cases hb : best (laterBy (fun x : Entry V => x.key)) Q s with
  | none => exact absurd ⟨ha₁, ht₁⟩ (best_eq_none_iff.mp hb e₁ he₁)
  | some e' =>
    obtain ⟨he', ⟨ha', ht'⟩, hmax⟩ := best_isBest (laterBy_beats (fun x : Entry V => x.key)) hb
    refine ⟨e', mem_trim.mpr ⟨he', ?_⟩, ha', ?_, ht'⟩
    · rintro ⟨e₂, he₂, ha₂, hlt₂, ht₂⟩
      exact hmax e₂ he₂ ⟨ha₂.trans ha', ht₂⟩ hlt₂
    · exact Key.lt_of_lt_of_le hlt₁ (Key.not_lt.mp (hmax e₁ he₁ ⟨ha₁, ht₁⟩))

/-! ## Theorem 3: trimming cannot be seen -/

/-- Every `get` at or after the horizon returns what it would have returned
with nothing trimmed. `get :foo` reads three addresses at once; trimming is
per address and still invisible, because the entry that hides a dropped entry
is at the same address. A guard's floor has to be no earlier than the horizon. -/
theorem trim_get (hu : KeysUnique s) (hk : h ≤ k.time) (hg : ∀ g, look.guard = some g → h ≤ g.floor) :
    get (trim h s) look k = get s look k := by
  refine (get_sub_hidden (keysUnique_trim hu) (fun e he => (mem_trim.mp he).1) fun e he hne _ _ => ?_).symm
  obtain ⟨e', he', ha, hlt, ht⟩ := trim_hider he hne
  exact ⟨e', he', ha, Time.lt_of_lt_of_le ht hk, hlt, fun g h' => Time.lt_of_lt_of_le ht (hg g h')⟩

/-- The same for `sync` from any key at or after the horizon. -/
theorem trim_sync (hu : KeysUnique s) (hk : h ≤ k.time) :
    sync (trim h s) want k = sync s want k := by
  unfold sync
  apply best_sub (earlierBy_beats _) (keysUnique_trim hu) (fun x hx => (mem_trim.mp hx).1)
  intro x hx
  obtain ⟨hxs, _, hkx, _⟩ := sync_some_mem hx
  refine mem_trim.mpr ⟨hxs, ?_⟩
  rintro ⟨e', _, _, hlt, hth⟩
  have h1 : x.key.time < h := Time.lt_of_le_of_lt (Key.time_le_of_lt hlt) hth
  exact Key.lt_asymm (Key.lt_of_time_lt (Time.lt_of_lt_of_le h1 hk)) hkx

/-- And for what it finds of its own moment. -/
theorem trim_missed (hu : KeysUnique s) (hk : h ≤ k.time) :
    missed (trim h s) want heard k = missed s want heard k := by
  unfold missed
  apply best_sub (earlierBy_beats _) (keysUnique_trim hu) (fun x hx => (mem_trim.mp hx).1)
  intro x hx
  obtain ⟨hxs, ⟨_, hxt, _⟩, _, _⟩ := missed_some_mem hx
  refine mem_trim.mpr ⟨hxs, ?_⟩
  rintro ⟨e', _, _, hlt, hth⟩
  have h1 : x.key.time < h := Time.lt_of_le_of_lt (Key.time_le_of_lt hlt) hth
  exact Time.not_lt.mpr hk (hxt ▸ h1)

/-- A thread already waiting on a `sync` does not hold the horizon back, however
old the key it waits from. It is waiting because nothing after its key is
stored at its addresses, so trimming took nothing it could wake on, and
whatever arrives later is untouched. The old scheduler counted waiters in the
horizon, so one thread waiting on a rare cue kept every entry (2000 of 2000
in our check, against 215 with the waiter left out). -/
theorem trim_waiting (hu : KeysUnique (s ++ more)) (hw : sync s want k = none) :
    sync (trim h s ++ more) want k = sync (s ++ more) want k := by
  have hu' : KeysUnique (trim h s ++ more) := ((trim_sub.append_right more).map _).nodup hu
  apply sync_congr hu' hu
  intro e hea hke
  have hns : e ∉ s := fun hs => (sync_eq_none_iff.mp hw) e hs hea hke
  simp only [List.mem_append]
  constructor
  · rintro (h | h)
    · exact absurd (mem_trim.mp h).1 hns
    · exact Or.inr h
  · rintro (h | h)
    · exact absurd h hns
    · exact Or.inr h

/-- What trimming keeps: at most one entry per address from before the
horizon. Storage is bounded by what is inside the window. -/
theorem trim_keeps_one (hu : KeysUnique s) (a : Addr) :
    ((trim h s).filter fun e => e.addr == a && decide (e.key.time < h)).length ≤ 1 := by
  generalize hL : (trim h s).filter (fun e => e.addr == a && decide (e.key.time < h)) = L
  have hmem : ∀ x ∈ L, x ∈ trim h s ∧ x.addr = a ∧ x.key.time < h := by
    intro x hx; rw [← hL] at hx; simpa [List.mem_filter, and_assoc] using hx
  have hnd : L.Nodup := by
    have : (L.map (·.key)).Nodup := by
      rw [← hL]; exact ((List.filter_sublist.trans trim_sub).map _).nodup hu
    exact List.Pairwise.of_map _ (fun a b h hab => h (hab ▸ rfl)) this
  have hall : ∀ x ∈ L, ∀ y ∈ L, x = y := by
    intro x hx y hy
    obtain ⟨hxt, hxa, hxh⟩ := hmem x hx
    obtain ⟨hyt, hya, hyh⟩ := hmem y hy
    have hxs := (mem_trim.mp hxt).1
    have hys := (mem_trim.mp hyt).1
    rcases Key.lt_trichotomy x.key y.key with hl | hl | hl
    · exact absurd ⟨y, hys, hya.trans hxa.symm, hl, hyh⟩ (mem_trim.mp hxt).2
    · exact eq_of_key_eq hu hxs hys hl
    · exact absurd ⟨x, hxs, hxa.trans hya.symm, hl, hxh⟩ (mem_trim.mp hyt).2
  match L, hnd, hall with
  | [], _, _ => simp
  | [_], _, _ => simp
  | x :: y :: _, hnd, hall =>
    exact ((List.nodup_cons.mp hnd).1
      (by rw [hall x (by simp) y (by simp)]; exact List.mem_cons_self ..)).elim

end Store
