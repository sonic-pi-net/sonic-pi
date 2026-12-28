-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Store

/-
# Thinning automation

A DAW sends automation far more often than code reads it: Live sends a VST3
point about every 4.5 ms, and an AU point every 8 samples. Storing every point
fills the window for nothing, so automation is thinned before it goes into
Time State.

Here the thinning is to a fixed grid of `G` ticks. Each grid cell keeps its
last point per address, stamped at the cell's end (the next cell's start), so
nothing is stored before the time it describes has fully arrived.

The grid has to be fixed, the same in every session, and not the host's block
size. Otherwise a bounce at one buffer size reads different values from a
live take at another (`Before.block_size_changes_reads`). That is decision D6.
-/

set_option linter.unusedSectionVars false
set_option linter.unusedVariables false

namespace Store
variable {V : Type}
variable {G : Nat} {es es' es₁ es₂ : Store V} {a : Addr} {k : Key} {e : Entry V}

/-- Which grid cell a time is in, counted down to a whole number. -/
def cell (G : Nat) (t : Time) : Int := (t / G).floor

/-- A newer point at the same address in the same cell hides this one. -/
def hidden (G : Nat) (es : Store V) (e : Entry V) : Bool :=
  es.any fun e' => e'.addr == e.addr && cell G e'.key.time == cell G e.key.time && decide (e.key < e'.key)

/-- Stamp a point at the end of its cell. It keeps its round and step, so
points at one address keep different keys. -/
def restamp (G : Nat) (e : Entry V) : Entry V :=
  { e with key := ⟨(cell G e.key.time + 1) * G, e.key.round, e.key.step⟩ }

/-- Keep the last point per address in each cell, stamped at the cell's end. -/
def thin (G : Nat) (es : Store V) : Store V :=
  es.filterMap fun e => if hidden G es e then none else some (restamp G e)

/-- The newest point at `a` strictly before time `t`. -/
def newestBefore (es : Store V) (a : Addr) (t : Time) : Option (Entry V) :=
  best (laterBy (·.key)) (fun e => e.addr = a ∧ e.key.time < t) es

/-! ## Facts about the pieces -/

theorem hidden_iff : hidden G es e = true ↔
    ∃ e' ∈ es, e'.addr = e.addr ∧ cell G e'.key.time = cell G e.key.time ∧ e.key < e'.key := by
  simp [hidden, List.any_eq_true, and_assoc]

theorem mem_thin {z : Entry V} : z ∈ thin G es ↔ ∃ y ∈ es, hidden G es y = false ∧ restamp G y = z := by
  unfold thin
  rw [List.mem_filterMap]
  constructor
  · rintro ⟨y, hy, h⟩
    split at h
    · cases h
    · rename_i hh; cases h; exact ⟨y, hy, by simpa using hh, rfl⟩
  · rintro ⟨y, hy, hh, rfl⟩
    exact ⟨y, hy, by simp [hh]⟩

theorem cast_lt {a b : Int} (h : a < b) : (a : Rat) + 1 ≤ b := by
  have : ((a + 1 : Int) : Rat) ≤ (b : Int) := Rat.intCast_le_intCast.mpr (by omega)
  simpa [Rat.intCast_add] using this

theorem le_cell_iff (hG : 0 < G) {t : Time} {c : Int} : c ≤ cell G t ↔ (c : Rat) * G ≤ t := by
  have hG' : (0 : Rat) < G := by exact_mod_cast hG
  rw [cell, Rat.le_floor_iff]
  have h : t / G * G = t := Rat.div_mul_cancel (by grind)
  constructor
  · intro hc; have := Rat.mul_le_mul_of_nonneg_right hc (Time.le_of_lt hG'); rwa [h] at this
  · intro hc; rw [← h] at hc; exact Rat.le_of_mul_le_mul_right hc hG'

theorem cell_mul_le (hG : 0 < G) (t : Time) : (cell G t : Rat) * G ≤ t := (le_cell_iff hG).mp (Int.le_refl _)

theorem cell_lt_iff (hG : 0 < G) {t : Time} {c : Int} : cell G t < c ↔ t < (c : Rat) * G := by
  rw [← Int.not_le, le_cell_iff hG, Time.not_le]

theorem lt_cell_succ (hG : 0 < G) (t : Time) : t < ((cell G t : Rat) + 1) * G := by
  have := (cell_lt_iff hG (t := t) (c := cell G t + 1)).mp (by omega)
  simpa [Rat.intCast_add] using this

theorem cell_mono (hG : 0 < G) {t t' : Time} (h : t ≤ t') : cell G t ≤ cell G t' :=
  (le_cell_iff hG).mpr (Time.le_trans (cell_mul_le hG t) h)

theorem filterMap_congr' {α β : Type} {f g : α → Option β} :
    ∀ {l : List α}, (∀ x ∈ l, f x = g x) → l.filterMap f = l.filterMap g
  | [], _ => rfl
  | x :: l, h => by
    rw [List.filterMap_cons, List.filterMap_cons, h x (List.mem_cons_self ..),
      filterMap_congr' (fun y hy => h y (List.mem_cons_of_mem _ hy))]

theorem hidden_other (h : ∀ e' ∈ es', cell G e'.key.time ≠ cell G e.key.time) :
    hidden G es' e = false := by
  cases hh : hidden G es' e with
  | false => rfl
  | true =>
    obtain ⟨e', he', _, hc, _⟩ := hidden_iff.mp hh
    exact absurd hc (h e' he')

/-! ## Theorem 6: what thinning keeps -/

/-- A read anywhere in a cell sees the value the automation had at the
start of that cell: the newest raw point before the cell began. Stated for
one address: a param has its own. `hk` says a point stamped exactly at the
read's time counts as before it. -/
theorem thin_get (hG : 0 < G) (hu : KeysUnique es)
    (hk : ∀ e ∈ thin G es, e.key.time = k.time → e.key < k) :
    (get (thin G es) [a] k).map (·.val) = (newestBefore es a (cell G k.time * G)).map (·.val) := by
  -- a kept point is before the read exactly when it was before the read's cell
  have hbefore : ∀ y ∈ es, hidden G es y = false →
      ((restamp G y).key < k ↔ y.key.time < cell G k.time * G) := by
    intro y hy hh
    have hz : restamp G y ∈ thin G es := mem_thin.mpr ⟨y, hy, hh, rfl⟩
    have h1 := cell_mul_le hG k.time
    have h2 := lt_cell_succ hG k.time
    constructor
    · intro hlt
      have ht : ((cell G y.key.time : Rat) + 1) * G ≤ k.time := Key.time_le_of_lt hlt
      refine (cell_lt_iff hG).mp (Int.not_le.mp fun hle => ?_)
      have := cell_mul_le hG y.key.time
      have h3 : (cell G k.time : Rat) ≤ cell G y.key.time := Rat.intCast_le_intCast.mpr hle
      have h4 := Rat.mul_le_mul_of_nonneg_right h3 (c := (G : Rat)) (by grind)
      grind
    · intro ht
      have hc := (cell_lt_iff hG).mpr ht
      have : ((cell G y.key.time : Rat) + 1) * G ≤ (cell G k.time : Rat) * G :=
        Rat.mul_le_mul_of_nonneg_right (cast_lt hc) (by grind)
      have hle : (restamp G y).key.time ≤ k.time := Time.le_trans this h1
      rcases Time.lt_or_eq_of_le hle with h | h
      · exact Key.lt_of_time_lt h
      · exact hk _ hz h
  cases hn : newestBefore es a (cell G k.time * G) with
  | none =>
    have : get (thin G es) [a] k = none := by
      rw [get_any_none_iff]
      intro z hz hza hzk
      obtain ⟨y, hy, hh, rfl⟩ := mem_thin.mp hz
      exact best_eq_none_iff.mp hn y hy ⟨List.mem_singleton.mp hza, (hbefore y hy hh).mp hzk⟩
    rw [this]
  | some x =>
    obtain ⟨hx, ⟨hxa, hxt⟩, hxmax⟩ := best_isBest (laterBy_beats _) hn
    -- nothing hides x: it would be a newer point before the cell
    have hxh : hidden G es x = false := by
      cases hh : hidden G es x with
      | false => rfl
      | true =>
        obtain ⟨e', he', hea, hec, hlt⟩ := hidden_iff.mp hh
        have hc := (cell_lt_iff hG).mpr hxt
        have : e'.key.time < cell G k.time * G := (cell_lt_iff hG).mp (by rw [hec]; exact hc)
        exact absurd hlt (hxmax e' he' ⟨hea.trans hxa, this⟩)
    have hz : restamp G x ∈ thin G es := mem_thin.mpr ⟨x, hx, hxh, rfl⟩
    have hzk : (restamp G x).key < k := (hbefore x hx hxh).mpr hxt
    cases hg : get (thin G es) [a] k with
    | none => exact absurd hzk (get_any_none_iff.mp hg _ hz (List.mem_singleton.mpr hxa))
    | some z =>
      obtain ⟨hz', hza, hzlt, hzmax⟩ := get_any_mem hg
      obtain ⟨y, hy, hyh, rfl⟩ := mem_thin.mp hz'
      have hya : y.addr = a := List.mem_singleton.mp hza
      have hyt : y.key.time < cell G k.time * G := (hbefore y hy hyh).mp hzlt
      have h1 : (restamp G x).key ≤ (restamp G y).key := hzmax _ hz (List.mem_singleton.mpr hxa) hzk
      have h2 : y.key ≤ x.key := Key.not_lt.mp (hxmax y hy ⟨hya, hyt⟩)
      -- the two are in the same cell, and the older of them would be hidden
      have hcy : cell G y.key.time ≤ cell G x.key.time := cell_mono hG (Key.time_le_of_le h2)
      have hcx : cell G x.key.time ≤ cell G y.key.time := by
        have ht : ((cell G x.key.time : Rat) + 1) * G ≤ ((cell G y.key.time : Rat) + 1) * G := Key.time_le_of_le h1
        refine Classical.byContradiction fun hn => ?_
        have h3 := cast_lt (Int.not_le.mp hn)
        have hG' : (0 : Rat) < G := by exact_mod_cast hG
        have := Rat.mul_le_mul_of_nonneg_right h3 (Time.le_of_lt hG')
        grind
      have hc : cell G y.key.time = cell G x.key.time := by omega
      have hyx : y = x := by
        rcases Key.lt_trichotomy y.key x.key with h | h | h
        · have : hidden G es y = true := hidden_iff.mpr ⟨x, hx, hxa.trans hya.symm, hc.symm, h⟩
          rw [hyh] at this; cases this
        · exact eq_of_key_eq hu hy hx h
        · exact absurd h (Key.not_lt.mpr h2)
      rw [hyx]; rfl

/-- Thinning goes cell by cell, so a cell can be stored as soon as the
input has arrived up to its end. Thinning a live stream cell by cell gives
the same entries as thinning the whole recording at once. -/
theorem thin_append (h : ∀ e₁ ∈ es₁, ∀ e₂ ∈ es₂, cell G e₁.key.time < cell G e₂.key.time) :
    thin G (es₁ ++ es₂) = thin G es₁ ++ thin G es₂ := by
  unfold thin
  rw [List.filterMap_append]
  congr 1
  · apply filterMap_congr'
    intro e he
    have h₂ := hidden_other (G := G) (es' := es₂) (e := e)
      (fun e' he' => by have := h e he e' he'; omega)
    unfold hidden at h₂ ⊢
    rw [List.any_append, h₂, Bool.or_false]
  · apply filterMap_congr'
    intro e he
    have h₁ := hidden_other (G := G) (es' := es₁) (e := e)
      (fun e' he' => by have := h e' he' e he; omega)
    unfold hidden at h₁ ⊢
    rw [List.any_append, h₁, Bool.false_or]

/-- Thinning depends on the points, not the order they came in. -/
theorem thin_perm (hp : es.Perm es') : (thin G es).Perm (thin G es') := by
  unfold thin
  have : (fun e => if hidden G es e then none else some (restamp G e)) =
      (fun e => if hidden G es' e then none else some (restamp G e)) := by
    funext e; unfold hidden; rw [hp.any_eq]
  rw [this]
  exact hp.filterMap _

end Store
