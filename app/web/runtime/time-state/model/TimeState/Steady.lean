-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Curve

/-
# A moving session and a steady one, side by side

The proof behind theorem 16 (`Moving.lean`). Each thread of the moving session
has one in the steady session, and each entry but the tempo has one too.

A step of the moving session is one of two things. Either a tempo change has
woken a sleeper, which looks at the tempo and goes back to sleep: the steady
session does nothing (`one_asleep`). Or it is the next step of the steady
session as well, at the matching time (`one_level`, `one_waits`). `both_step` is
one step of the scheduler, and `both_run` a whole run.

The times match through `flatTime`, worked out from the tempo of the finished
session. `drift` is why that is safe: by the time a thread acts on a beat, no
later tempo change can move it.
-/

set_option linter.unusedVariables false
set_option linter.unusedSimpArgs false
set_option linter.deprecated false
set_option linter.unusedSectionVars false

open Store

namespace Tempo

/-! ## Keys and entries of the two sessions, side by side -/

/-- The same key in the two sessions. The time is `f` of what it was. The
count can differ: a thread woken by a tempo change takes more actions. -/
structure SameKey (f : Time → Time) (k k' : Key) : Prop where
  time  : k'.time = f k.time
  round : k'.round = k.round
  prio  : k'.step.prio = k.step.prio
  path  : k'.step.thread = k.step.thread

theorem SameKey.cmp {f : Time → Time} (hf : ∀ a b, f a < f b ↔ a < b) {a a' b b' : Key} (ha : SameKey f a a') (hb : SameKey f b b')
    (hn : a.step.thread = b.step.thread → compare a.step.n b.step.n = compare a'.step.n b'.step.n) :
    Key.cmp a b = Key.cmp a' b' := by
  have ht : compare (f a.time) (f b.time) = compare a.time b.time := by
    rcases Time.lt_trichotomy a.time b.time with h | h | h
    · rw [Time.compare_eq_lt.mpr h, Time.compare_eq_lt.mpr ((hf _ _).mpr h)]
    · rw [h]; simp
    · rw [Time.compare_eq_gt.mpr h, Time.compare_eq_gt.mpr ((hf _ _).mpr h)]
  have hs : ∀ x y : Step, compare x y = (compare x.prio y.prio).then ((compare x.thread y.thread).then (compare x.n y.n)) :=
    fun _ _ => rfl
  rw [Key.cmp_unfold, Key.cmp_unfold, ha.time, hb.time, ht, ha.round, hb.round, hs a.step, hs a'.step, ha.prio, hb.prio, ha.path, hb.path]
  by_cases h : a.step.thread = b.step.thread
  · rw [hn h]
  · have : compare a.step.thread b.step.thread ≠ .eq := fun h' => h (Std.LawfulEqCmp.eq_of_compare h')
    cases hc : compare a.step.thread b.step.thread <;> simp_all

theorem cmp_swap {a a' b b' : Key} (h : Key.cmp a b = Key.cmp a' b') : Key.cmp b a = Key.cmp b' a' := by
  rw [Std.OrientedCmp.eq_swap (cmp := Key.cmp) (a := b), h, ← Std.OrientedCmp.eq_swap]

theorem cmp_lt {a a' b b' : Key} (h : Key.cmp a b = Key.cmp a' b') : a < b ↔ a' < b' := by
  rw [Key.lt_def, Key.lt_def, h]

abbrev Pairs := List (Entry Val × Entry Val)

/-- Two keys sit in the same place among the entries of the two sessions. -/
def Against (ps : Pairs) (k k' : Key) : Prop := ∀ x ∈ ps, Key.cmp x.1.key k = Key.cmp x.2.key k'

/-- The stores of the two sessions hold the same entries, but for the tempo. -/
structure Paired (f : Time → Time) (s s' : Store Val) (ps : Pairs) : Prop where
  left  : ps.map (·.1) = s.filter (fun e => decide (e.addr ≠ tempoAddr))
  right : ps.map (·.2) = s'
  same  : ∀ x ∈ ps, x.2.addr = x.1.addr ∧ x.2.val = x.1.val ∧ SameKey f x.1.key x.2.key
  order : ∀ x ∈ ps, ∀ y ∈ ps, Key.cmp x.1.key y.1.key = Key.cmp x.2.key y.2.key

theorem best_filter {α : Type} {b : α → α → Prop} [DecidableRel b] {Q : α → Prop} [DecidablePred Q] (r : α → Bool)
    (l : List α) (h : ∀ x ∈ l, Q x → r x = true) : best b Q (l.filter r) = best b Q l := by
  unfold best
  suffices ∀ init, (l.filter r).foldl (fun b₀ x => if Q x then pick b b₀ x else b₀) init =
      l.foldl (fun b₀ x => if Q x then pick b b₀ x else b₀) init from this none
  induction l with
  | nil => intro; rfl
  | cons a l ih =>
    intro init
    have ih := ih fun x hx => h x (List.mem_cons_of_mem _ hx)
    by_cases hr : r a = true
    · simp only [List.filter_cons, hr, if_true, List.foldl_cons, ih]
    · have : ¬ Q a := fun hq => hr (h a List.mem_cons_self hq)
      simp only [List.filter_cons, hr, List.foldl_cons, if_neg this, ih, Bool.false_eq_true, if_false]

section
variable {f : Time → Time} {s s' : Store Val} {ps : Pairs} (H : Paired f s s' ps)
include H

theorem Paired.mem_left {x : Entry Val × Entry Val} (hx : x ∈ ps) : x.1 ∈ s ∧ ¬ IsTempo x.1 := by
  have : x.1 ∈ ps.map (·.1) := List.mem_map.mpr ⟨x, hx, rfl⟩
  rw [H.left, List.mem_filter] at this
  exact ⟨this.1, by simpa [IsTempo] using this.2⟩

theorem Paired.mem_right {x : Entry Val × Entry Val} (hx : x ∈ ps) : x.2 ∈ s' :=
  H.right ▸ List.mem_map.mpr ⟨x, hx, rfl⟩

theorem Paired.of_right {e : Entry Val} (he : e ∈ s') : ∃ x ∈ ps, x.2 = e := by
  rw [← H.right] at he; exact List.mem_map.mp he

theorem Paired.no_tempo : ∀ e ∈ s', ¬ IsTempo e := by
  intro e he
  obtain ⟨x, hx, rfl⟩ := H.of_right he
  have := (H.mem_left hx).2
  unfold IsTempo at this ⊢
  rwa [(H.same x hx).1]

theorem Paired.sees (hf : ∀ a b, f a < f b ↔ a < b) {l : Look Val} {k k' : Key} (hk : SameKey f k k') {x : Entry Val × Entry Val}
    (hx : x ∈ ps) : l.Sees k' x.2 ↔ l.Sees k x.1 := by
  obtain ⟨h1, _, h3⟩ := H.same x hx
  have hinj : f x.1.key.time = f k.time ↔ x.1.key.time = k.time := by
    refine ⟨fun h => ?_, fun h => by rw [h]⟩
    rcases Time.lt_trichotomy x.1.key.time k.time with h' | h' | h'
    · exact absurd (h ▸ (hf _ _).mpr h') (Time.lt_irrefl _)
    · exact h'
    · exact absurd (h ▸ (hf _ _).mpr h') (Time.lt_irrefl _)
  simp only [Look.Sees, h1, h3.time, h3.path, h3.round, h3.prio, hk.time, hk.round, hk.prio, ne_eq, hinj]

theorem Paired.get (hf : ∀ a b, f a < f b ↔ a < b) {l : Look Val} {k k' : Key} (hg : l.guard = none) (has : l.addr tempoAddr ≠ true) (hk : Against ps k k')
    (hs : SameKey f k k') :
    ∃ o : Option (Entry Val × Entry Val), (∀ x, o = some x → x ∈ ps) ∧ s.get l k = o.map (·.1) ∧ s'.get l k' = o.map (·.2) := by
  have plain : ∀ (s : Store Val) (k : Key), s.get l k = best (laterBy (·.key)) (fun e => l.Sees k e ∧ e.key < k) s := fun s k => by
    unfold Store.get; exact best_congr_pred fun e _ => by simp [Look.Passes, hg]
  rw [plain, plain]
  refine ⟨best (fun x y => laterBy (fun e : Entry Val => e.key) x.1 y.1) (fun x => l.Sees k x.1 ∧ x.1.key < k) ps, ?_, ?_, ?_⟩
  · intro x hx
    exact (best_isBest (laterBy_beats (fun x : Entry Val × Entry Val => x.1.key)) hx).1
  · rw [← Slow.best_map (b' := laterBy (fun e : Entry Val => e.key)) (Q' := fun e : Entry Val => l.Sees k e ∧ e.key < k)
      (fun x : Entry Val × Entry Val => x.1) (fun _ _ => Iff.rfl) (fun _ => Iff.rfl), H.left]
    exact (best_filter _ s fun x _ hq => by simp only [decide_eq_true_eq]; intro h; exact has (h ▸ hq.1.1)).symm
  · rw [← H.right, Slow.best_map (b := fun x y => laterBy (fun e : Entry Val => e.key) x.2 y.2)
      (Q := fun x => l.Sees k' x.2 ∧ x.2.key < k') (fun x : Entry Val × Entry Val => x.2) (fun _ _ => Iff.rfl) (fun _ => Iff.rfl)]
    congr 1
    rw [best_congr_pred (Q := fun x : Entry Val × Entry Val => l.Sees k x.1 ∧ x.1.key < k)
      (fun x hx => by rw [H.sees hf hs hx, cmp_lt (hk x hx)])]
    exact best_congr_beats fun x hx y hy => (cmp_lt (H.order y hy x hx)).symm

theorem Paired.takes (hf : ∀ a b, f a < f b ↔ a < b) {w : Want Val} {k k' : Key} (hk : k'.time = f k.time) {x : Entry Val × Entry Val}
    (hx : x ∈ ps) : w.Takes k' x.2 ↔ w.Takes k x.1 := by
  obtain ⟨h1, h2, h3⟩ := H.same x hx
  simp only [Want.Takes, Pat.Fits, h1, h2, h3.time, h3.path, hk, hf]

theorem Paired.sync (hf : ∀ a b, f a < f b ↔ a < b) {as : Want Val} {k k' : Key} (has : ¬ as.pat.At tempoAddr) (hk : Against ps k k')
    (ht : k'.time = f k.time) :
    ∃ o : Option (Entry Val × Entry Val), (∀ x, o = some x → x ∈ ps) ∧ s.sync as k = o.map (·.1) ∧ s'.sync as k' = o.map (·.2) := by
  refine ⟨best (fun x y => earlierBy (fun e : Entry Val => e.key) x.1 y.1) (fun x => as.Takes k x.1 ∧ k < x.1.key) ps, ?_, ?_, ?_⟩
  · intro x hx
    exact (best_isBest (earlierBy_beats (fun x : Entry Val × Entry Val => x.1.key)) hx).1
  · rw [← Slow.best_map (b' := earlierBy (fun e : Entry Val => e.key)) (Q' := fun e : Entry Val => as.Takes k e ∧ k < e.key)
      (fun x : Entry Val × Entry Val => x.1) (fun _ _ => Iff.rfl) (fun _ => Iff.rfl), H.left]
    exact (best_filter _ s fun x _ hq => by simp only [decide_eq_true_eq]; intro h; exact has (h ▸ hq.1.1.1)).symm
  · rw [Store.sync, ← H.right, Slow.best_map (b := fun x y => earlierBy (fun e : Entry Val => e.key) x.2 y.2)
      (Q := fun x => as.Takes k' x.2 ∧ k' < x.2.key) (fun x : Entry Val × Entry Val => x.2) (fun _ _ => Iff.rfl) (fun _ => Iff.rfl)]
    congr 1
    rw [best_congr_pred (Q := fun x : Entry Val × Entry Val => as.Takes k x.1 ∧ k < x.1.key)
      (fun x hx => by rw [H.takes hf ht hx, cmp_lt (cmp_swap (hk x hx))])]
    exact best_congr_beats fun x hx y hy => (cmp_lt (H.order x hx y hy)).symm

theorem Paired.missed (hf : ∀ a b, f a < f b ↔ a < b) {as : Want Val} {k k' : Key} (has : ¬ as.pat.At tempoAddr) (hk : Against ps k k')
    (ht : k'.time = f k.time) {hs : Pairs} (hhs : ∀ z ∈ hs, z ∈ ps) :
    ∃ o : Option (Entry Val × Entry Val), (∀ x, o = some x → x ∈ ps) ∧
      s.missed as (hs.map (·.1.key)) k = o.map (·.1) ∧ s'.missed as (hs.map (·.2.key)) k' = o.map (·.2) := by
  have hmem : ∀ x ∈ ps, x.2.key ∈ hs.map (·.2.key) ↔ x.1.key ∈ hs.map (·.1.key) := by
    intro x hx
    simp only [List.mem_map]
    constructor <;> rintro ⟨z, hz, h⟩ <;> refine ⟨z, hz, ?_⟩ <;> have ho := H.order z (hhs z hz) x hx
    · rw [h, Std.ReflCmp.compare_self (cmp := Key.cmp)] at ho; exact Std.LawfulEqCmp.eq_of_compare ho
    · rw [h, Std.ReflCmp.compare_self (cmp := Key.cmp)] at ho; exact Std.LawfulEqCmp.eq_of_compare ho.symm
  have htime : ∀ x ∈ ps, x.2.key.time = k'.time ↔ x.1.key.time = k.time := by
    intro x hx
    rw [(H.same x hx).2.2.time, ht]
    refine ⟨fun h => ?_, fun h => by rw [h]⟩
    rcases Time.lt_trichotomy x.1.key.time k.time with h' | h' | h'
    · exact absurd (h ▸ (hf _ _).mpr h') (Time.lt_irrefl _)
    · exact h'
    · exact absurd (h ▸ (hf _ _).mpr h') (Time.lt_irrefl _)
  refine ⟨best (fun x y => earlierBy (fun e : Entry Val => e.key) x.1 y.1)
    (fun x => (as.Takes k x.1 ∧ x.1.key.time = k.time ∧ x.1.key ∉ hs.map (·.1.key)) ∧ x.1.key < k) ps, ?_, ?_, ?_⟩
  · intro x hx
    exact (best_isBest (earlierBy_beats (fun x : Entry Val × Entry Val => x.1.key)) hx).1
  · rw [← Slow.best_map (b' := earlierBy (fun e : Entry Val => e.key))
      (Q' := fun e : Entry Val => (as.Takes k e ∧ e.key.time = k.time ∧ e.key ∉ hs.map (·.1.key)) ∧ e.key < k)
      (fun x : Entry Val × Entry Val => x.1) (fun _ _ => Iff.rfl) (fun _ => Iff.rfl), H.left]
    exact (best_filter _ s fun x _ hq => by simp only [decide_eq_true_eq]; intro h; exact has (h ▸ hq.1.1.1.1)).symm
  · rw [Store.missed, ← H.right, Slow.best_map (b := fun x y => earlierBy (fun e : Entry Val => e.key) x.2 y.2)
      (Q := fun x => (as.Takes k' x.2 ∧ x.2.key.time = k'.time ∧ x.2.key ∉ hs.map (·.2.key)) ∧ x.2.key < k')
      (fun x : Entry Val × Entry Val => x.2) (fun _ _ => Iff.rfl) (fun _ => Iff.rfl)]
    congr 1
    rw [best_congr_pred (Q := fun x : Entry Val × Entry Val =>
        (as.Takes k x.1 ∧ x.1.key.time = k.time ∧ x.1.key ∉ hs.map (·.1.key)) ∧ x.1.key < k)
      (fun x hx => by rw [H.takes hf ht hx, htime x hx, hmem x hx, cmp_lt (hk x hx)])]
    exact best_congr_beats fun x hx y hy => (cmp_lt (H.order x hx y hy)).symm

theorem Paired.grow {e e' : Entry Val} (he : ¬ IsTempo e) (h1 : e'.addr = e.addr) (h2 : e'.val = e.val) (h3 : SameKey f e.key e'.key)
    (h4 : Against ps e.key e'.key) : Paired f (s ++ [e]) (s' ++ [e']) (ps ++ [(e, e')]) where
  left := by
    have : decide (e.addr ≠ tempoAddr) = true := by simpa [IsTempo] using he
    rw [List.map_append, List.filter_append, H.left]; simp only [List.map_cons, List.map_nil, List.filter_cons, this, if_true, List.filter_nil]
  right := by rw [List.map_append, H.right]; rfl
  same x hx := by
    rcases List.mem_append.mp hx with hx | hx
    · exact H.same x hx
    · rw [List.mem_singleton.mp hx]; exact ⟨h1, h2, h3⟩
  order x hx y hy := by
    rcases List.mem_append.mp hx with hx | hx <;> rcases List.mem_append.mp hy with hy | hy
    · exact H.order x hx y hy
    · rw [List.mem_singleton.mp hy]; exact h4 x hx
    · rw [List.mem_singleton.mp hx]; exact cmp_swap (h4 y hy)
    · rw [List.mem_singleton.mp hx, List.mem_singleton.mp hy]
      simp only [Std.ReflCmp.compare_self (cmp := Key.cmp)]

theorem Paired.grow_tempo {e : Entry Val} (he : IsTempo e) : Paired f (s ++ [e]) s' ps where
  left := by
    have : decide (e.addr ≠ tempoAddr) = false := by simpa [IsTempo] using he
    rw [List.filter_append, H.left]; simp only [List.filter_cons, this, Bool.false_eq_true, if_false, List.filter_nil, List.append_nil]
  right := H.right
  same := H.same
  order := H.order
end

/-- The key of the last cue, in both sessions. -/
def Lasts (ps : Pairs) (a b : Option Key) : Prop :=
  (a = none ∧ b = none) ∨ ∃ x ∈ ps, a = some x.1.key ∧ b = some x.2.key

/-- What a thread has heard at this moment, and was waiting for as it began, in
both sessions. -/
def Marks (ps : Pairs) (x y : Thread Val Cfg) : Prop :=
  y.awaited = x.awaited ∧ ∃ hs : Pairs, (∀ z ∈ hs, z ∈ ps) ∧ x.heard = hs.map (·.1.key) ∧ y.heard = hs.map (·.2.key)

theorem Marks.none {ps : Pairs} {x y : Thread Val Cfg} (h1 : x.awaited = .nothing) (h2 : y.awaited = .nothing) (h3 : x.heard = []) (h4 : y.heard = []) :
    Marks ps x y := ⟨h2.trans h1.symm, [], by simp, h3, h4⟩

/-! ## What a run writes later is later -/

theorem Run.later {V P : Type} {s s' : Sys V P} {ks : List Key} (hr : Run s ks s') : ∀ {c : Option Key}, Kept s c →
    ∀ e ∈ s'.store, e ∈ s.store ∨ ∀ cc, c = some cc → cc < e.key := by
  induction hr with
  | nil => intro c _ e he; exact Or.inl he
  | @cons s s₁ s₂ κ ks ht hr ih =>
    intro c K e he
    cases ht with
    | mk hn =>
      rename_i t
      obtain ⟨ht, hk, _⟩ := Sys.next_spec hn
      obtain ⟨t', w, r, ch, hef⟩ := Thread.effect_isSome (lang := s.lang) (W := s.window) hk
      have Sp := Thread.effect_spec hk hef (K.placed t ht)
      rcases ih (K.step hn) e he with h | h
      · simp only [Sys.act, hef] at h
        rcases List.mem_append.mp h with h | h
        · exact Or.inl h
        · right; intro cc hc
          cases w with
          | none => simp at h
          | some w =>
            simp at h; subst h
            exact Key.lt_of_lt_of_le (K.lt_next hn cc hc) (Sp.write e rfl).1
      · right; intro cc hc
        exact Key.lt_trans (K.lt_next hn cc hc) (h κ rfl)

/-! ## A thread in the two sessions -/

/-- Where a thread has got to in its program. -/
def here (th : Thread Val Cfg) : Cfg := th.prog.walk exact th.seen

theorem here_snoc {x x' : Thread Val Cfg} {o} (h1 : x'.prog = x.prog) (h2 : x'.seen = x.seen ++ [o]) :
    here x' = (here x).step exact o := by
  unfold here; rw [h1, h2, walk_snoc]

theorem now_snoc {x x' : Thread Val Cfg} {o} {t : Time} (h : (x'.prog.walk exact x'.seen).st.now = t) (h1 : x'.prog = x.prog)
    (h2 : x'.seen = x.seen ++ [o]) : ((here x).step exact o).st.now = t := by
  rw [← here_snoc h1 h2]; exact h

theorem todo_snoc {x x' : Thread Val Cfg} {o} {is : List Instr} (h1 : x'.prog = x.prog) (h2 : x'.seen = x.seen ++ [o])
    (h : ((here x).step exact o).todo = is) : (here x').todo = is := by
  rw [here_snoc h1 h2]; exact h

theorem did_snoc (c : Cfg) (sn : Seen Val) (o : Option (Entry Val)) :
    c.did (sn ++ [o]) = c.did sn ++ ((itemOf (c.walk exact sn).todo o).map fun d => (((c.walk exact sn).step exact o).st.now, d)).toList := by
  induction sn generalizing c with
  | nil => simp [Cfg.did, Cfg.walk]
  | cons a sn ih =>
    simp only [List.cons_append, Cfg.did, ih, List.append_assoc]
    rfl

/-- `g` is the tempo the thread read in its last action. -/
def JustRead (S : Store Val) (x : Thread Val Cfg) (g : Option (Entry Val)) : Prop :=
  ∃ m, x.n = m + 1 ∧ g = S.get [tempoAddr] ⟨x.time, x.round, ⟨x.prio, x.path, m⟩⟩ ∧
    ∀ e ∈ S, e.key ≠ ⟨x.time, x.round, ⟨x.prio, x.path, m⟩⟩

/-- What is left of a program: a plain one, perhaps partway through a `sleep`
or a `set_link_bpm!`. -/
def Head (S : Store Val) (x : Thread Val Cfg) : List Instr → Prop
  | .putTempo _ :: is => Plain is
  | .toBeat _ :: is => Plain is
  | .aim _ g :: is => JustRead S x g ∧ Plain is
  | is => Plain is

/-- A waiting thread looks for cues from its own place, in both sessions. -/
def Since (f : Time → Time) (ps : Pairs) (x : Thread Val Cfg) (k k' : Key) : Prop :=
  SameKey f k k' ∧ k.step.thread = x.path ∧ Against ps k k'

/-- Asleep until beat `b`, and anywhere in the loop a tempo change sends it round. -/
inductive Dozing (p : Per) (S : Store Val) (x : Thread Val Cfg) (b : Rat) (rest : List Instr) : Prop
  | woken : x.status = .running → (here x).todo = .toBeat b :: rest → Dozing p S x b rest
  | read (g : Option (Entry Val)) : x.status = .running → (here x).todo = .aim b g :: rest → JustRead S x g → Dozing p S x b rest
  | waits (g : Option (Entry Val)) (since k : Key) : x.status = .waitingTill [tempoAddr] since (due exact p ahead b g) →
      (here x).todo = .aim b g :: rest → g = S.get [tempoAddr] k →
      (∀ e ∈ S, IsTempo e → ¬ e.key < k → since < e.key) → Dozing p S x b rest

section
variable (p q : Per) (S : Store Val)

/-- The tempo of the finished session. -/
abbrev lines : List Line := linesOf (lastTempo S)
/-- A time in the moving session, in the steady one. -/
abbrev flatTime (t : Time) : Time := level p q (lines S) t

inductive Where (ps : Pairs) (x y : Thread Val Cfg) : Prop
  | level : x.status = .running → y.status = .running → y.time = flatTime p q S x.time → y.round = x.round →
      here y = steadyCfg p q (lines S) (here x) → Lasts ps x.last y.last → Marks ps x y → Head S x (here x).todo → Where ps x y
  | waits {l : List Addr} (as : Want Val) (since since' : Key) (rest : List Instr) : x.status = .waiting as since → y.status = .waiting as since' →
      here y = steadyCfg p q (lines S) (here x) → as.pat = .any l ∧ (here x).todo = .sync l :: rest → tempoAddr ∉ l → Plain rest →
      Since (flatTime p q S) ps x since since' → Marks ps x y → Where ps x y
  | asleep (b : Rat) (rest : List Instr) (since' : Key) : y.status = .waitingTill [tempoAddr] since' (b * q.q) →
      (here y).todo = .aim b none :: steadyProg rest → (here y).st.own = none → (here y).st.lead = ahead → (here y).st.first = q →
      Plain rest → x.time < wakeAt p (lines S) b → Dozing p S x b rest → Where ps x y
  | over : x.status = .stopped → y.status = .stopped → Where ps x y

/-- The same thread in the two sessions. -/
structure Thr (ps : Pairs) (x y : Thread Val Cfg) : Prop where
  path  : y.path = x.path
  prio  : y.prio = x.prio
  kids  : y.kids = x.kids
  own   : (here x).st.own = none
  lead  : (here x).st.lead = ahead
  first : (here x).st.first = p
  did   : y.prog.did y.seen = (x.prog.did x.seen).map fun (t, d) => (flatTime p q S t, d)
  stepX : InStep exact x
  stepY : InStep exact y
  at_   : Where p q S ps x y
end

section
variable {p q : Per} {S : Store Val}

theorem due_eq (b : Rat) (g : Option (Entry Val)) : due exact p ahead b g = beatTime p b g - ahead := rfl
theorem wakeAt_eq (b : Rat) : wakeAt p (lines S) b = beatTime p b (lastTempo S) - ahead := rfl

theorem due_near {T : Time} {b : Rat} {g : Option (Entry Val)} (h : Near T (beatTime p b g) (beatTime p b (lastTempo S))) :
    due exact p ahead b g = wakeAt p (lines S) b ∨ (T < due exact p ahead b g ∧ T < wakeAt p (lines S) b) := by
  rw [due_eq, wakeAt_eq]
  rcases h with h | ⟨h1, h2⟩
  · exact Or.inl (by rw [h])
  · exact Or.inr ⟨by time_arith, by time_arith⟩

/-- Facts about the finished store that hold throughout. -/
structure Tempos (p : Per) (S : Store Val) : Prop where
  keys : KeysUnique S
  fits : ∀ e ∈ S, IsTempo e → Fits p S e

variable (M : Tempos p S)
include M

theorem JustRead.near {x : Thread Val Cfg} {g} (h : JustRead S x g) (b : Rat) :
    Near x.time (beatTime p b g) (beatTime p b (lastTempo S)) := by
  obtain ⟨m, _, rfl, _⟩ := h
  exact drift M.keys M.fits (fun e _ _ hk => Key.time_le_of_le (Key.not_lt.mp hk)) b

theorem Tempos.smooth : Smooth p (lines S) := last_smooth M.fits

theorem Tempos.lt (a b : Time) : flatTime p q S a < flatTime p q S b ↔ a < b := level_lt M.smooth

theorem flat_wake (b : Rat) : flatTime p q S (wakeAt p (lines S) b) = b * q.q := level_wakeAt M.smooth b
theorem flat_lt_beat {t : Time} {b : Rat} : flatTime p q S t < b * q.q ↔ t < wakeAt p (lines S) b := level_lt_beat M.smooth

theorem key_same {ps : Pairs} {x y : Thread Val Cfg} (T : Thr p q S ps x y) (h1 : y.time = flatTime p q S x.time) (h2 : y.round = x.round) :
    SameKey (flatTime p q S) x.key y.key := ⟨h1, h2, T.prio, T.path⟩

/-- With nothing left before `T` in the moving session, nothing is left before
it in the steady one. And a thread that is next to act in both acts at the same
key. -/
theorem other {s s' : Store Val} {ps : Pairs} (H : Paired (flatTime p q S) s s' ps) {x y : Thread Val Cfg} (R : Thr p q S ps x y) {T : Time}
    (hT : ∀ k, x.nextKey s = some k → T ≤ k.time) (hcut : ∀ e ∈ S, IsTempo e → e ∈ s ∨ T ≤ e.key.time) :
    ∀ k', y.nextKey s' = some k' → ∃ k, x.nextKey s = some k ∧ (SameKey (flatTime p q S) k k' ∨ flatTime p q S T < k'.time) := by
  intro k' hk'
  cases R.at_ with
  | level hx hy ht hr _ _ _ _ =>
    simp only [Thread.nextKey, hy, Option.some.injEq] at hk'; subst hk'
    exact ⟨x.key, by simp [Thread.nextKey, hx], Or.inl (key_same M R ht hr)⟩
  | waits as since since' rest hx hy _ hl hat _ hs _ =>
    have has : ¬ as.pat.At tempoAddr := by rw [hl.1, Pat.at_any]; exact hat
    obtain ⟨o, ho, h1, h2⟩ := H.sync (fun a b => M.lt a b) has hs.2.2 hs.1.time
    simp only [Thread.nextKey, hy, h2, Option.map_eq_some_iff] at hk'
    obtain ⟨_, ⟨z, hz, rfl⟩, rfl⟩ := hk'
    subst hz
    have := (H.same z (ho z rfl)).2.2
    exact ⟨⟨z.1.key.time, z.1.key.round + 1, x.step⟩, by simp [Thread.nextKey, hx, h1],
      Or.inl ⟨this.time, by simp [this.round], R.prio, R.path⟩⟩
  | asleep b rest since' hy _ _ _ _ _ hlt hd =>
    have hnone : s'.sync [tempoAddr] since' = none := by
      rw [sync_any_none_iff]
      intro e he hea
      exact absurd ((isTempo_iff e).mp hea) (H.no_tempo e he)
    have hk' : k' = ⟨b * q.q, 0, y.step⟩ := by
      simp only [Thread.nextKey, hy, Store.cueBy, hnone, Option.some.injEq] at hk'; exact hk'.symm
    subst hk'
    have running : x.status = .running → ∃ k, x.nextKey s = some k ∧ (SameKey (flatTime p q S) k ⟨b * q.q, 0, y.step⟩ ∨ flatTime p q S T < b * q.q) := by
      intro hx
      have hk : x.nextKey s = some x.key := by simp [Thread.nextKey, hx]
      exact ⟨_, hk, Or.inr ((flat_lt_beat M).mpr (Time.lt_of_le_of_lt (hT _ hk) hlt))⟩
    cases hd with
    | woken hx _ => exact running hx
    | read g hx _ _ => exact running hx
    | waits g since k hx _ hg hnew =>
      by_cases hlt' : T < wakeAt p (lines S) b
      · have : ∃ k, x.nextKey s = some k := by simp only [Thread.nextKey, hx]; split <;> exact ⟨_, rfl⟩
        obtain ⟨k₁, hk₁⟩ := this
        exact ⟨k₁, hk₁, Or.inr ((flat_lt_beat M).mpr hlt')⟩
      -- every change the thread has not read is at `T` or later
      have late : ∀ e ∈ S, IsTempo e → ¬ e.key < k → T ≤ e.key.time := by
        intro e he hea hk
        rcases hcut e he hea with hes | h
        · cases hsy : s.sync [tempoAddr] since with
          | none => exact absurd (hnew e he hea hk) (sync_any_none_iff.mp hsy e hes ((isTempo_iff e).mpr hea))
          | some e₁ =>
            have hle := Key.time_le_of_le ((sync_any_mem hsy).2.2.2 e hes ((isTempo_iff e).mpr hea) (hnew e he hea hk))
            by_cases hc : e₁.key.time < due exact p ahead b g
            · have := hT _ (by simp only [Thread.nextKey, hx, cueBy_eq_some hsy hc]; rfl)
              exact Time.le_trans this hle
            · have := hT ⟨due exact p ahead b g, 0, x.step⟩ (by
                simp only [Thread.nextKey, hx, Store.cueBy, hsy, if_neg hc])
              simp only at this
              time_arith
        · exact h
      have hdue : due exact p ahead b g = wakeAt p (lines S) b := by
        rcases due_near (hg ▸ drift M.keys M.fits late b) with h | ⟨_, h⟩
        · exact h
        · exact absurd h hlt'
      cases hc : s.cueBy [tempoAddr] since (due exact p ahead b g) with
      | some e₁ =>
        have := hT _ (by simp only [Thread.nextKey, hx, hc]; rfl)
        have h2 := (cueBy_some hc).2
        simp only at this
        rw [hdue] at h2
        exact absurd (Time.lt_of_le_of_lt this h2) hlt'
      | none =>
        refine ⟨⟨due exact p ahead b g, 0, x.step⟩, by simp only [Thread.nextKey, hx, hc], Or.inl ⟨?_, rfl, R.prio, R.path⟩⟩
        simp only [hdue]; exact (flat_wake M b).symm
  | over hx hy => simp [Thread.nextKey, hy] at hk'
end

/-! ## One action, in both sessions -/

section
variable {lang : List Nat → Cfg → Seen Val → Act Val Cfg} {th : Thread Val Cfg} {s : Store Val} {W : Rat}

theorem getKey_zero : th.getKey 0 = th.key := by
  simp only [Thread.getKey, Thread.key]; congr 1; time_arith

theorem effect_set {a v} (h : th.status = .running) (ha : lang th.path th.prog th.seen = .set a v 0) :
    th.effect lang s W = some ({ th with seen := th.seen ++ [none], n := th.n + 1 }, some ⟨a, th.key, v⟩, none, none) := by
  have : th.setKey 0 = th.key := by simp [Thread.setKey]
  simp only [Thread.effect, h, ha, this]

theorem effect_ask {a : Ask Val} (hW : 0 ≤ W) (h : th.status = .running) (ha : lang th.path th.prog th.seen = .get a 0) :
    th.effect lang s W = some ({ th with seen := th.seen ++ [s.get (th.look W a) th.key], n := th.n + 1 }, none,
      some (.get (th.look W a) th.key (s.get (th.look W a) th.key)), none) := by
  simp only [Thread.effect, h, ha, getKey_zero, if_pos (show (0 : Rat) ≤ 0 ∧ 0 ≤ W from ⟨Time.le_refl _, hW⟩)]

theorem effect_get {as : List Addr} (hW : 0 ≤ W) (h : th.status = .running) (ha : lang th.path th.prog th.seen = .get as 0) :
    th.effect lang s W = some ({ th with seen := th.seen ++ [s.get as th.key], n := th.n + 1 }, none,
      some (.get as th.key (s.get as th.key)), none) := by
  have := effect_ask (s := s) hW h ha
  simpa only [Thread.look_any] using this

/-- The `get` of nothing that stands in for a tempo change. -/
theorem effect_nothing (hW : 0 ≤ W) (h : th.status = .running) (ha : lang th.path th.prog th.seen = .get (Ask.of []) 0) :
    th.effect lang s W = some ({ th with seen := th.seen ++ [none], n := th.n + 1 }, none,
      some (.get { addr := (Ask.of [] : Ask Val).addr, own := some th.path } th.key none), none) := by
  have := effect_ask (s := s) hW h ha
  have h0 : s.get { addr := (Ask.of [] : Ask Val).addr, own := some th.path } th.key = none := by rw [get_eq_none_iff]; simp [Look.Sees, Ask.of]
  rw [show th.look W (Ask.of []) = { addr := (Ask.of [] : Ask Val).addr, own := some th.path } from rfl, h0] at this
  exact this

theorem effect_sync {as} (h : th.status = .running) (ha : lang th.path th.prog th.seen = .sync as)
    (hm : s.missed (th.want as) th.heard th.key = none) :
    th.effect lang s W = some ({ th with n := th.n + 1, status := .waiting (th.want as) th.key }, none,
      some (.missed (th.want as) th.heard th.key none), none) := by
  simp only [Thread.effect, h, ha, hm]

theorem effect_hears {as a} (h : th.status = .running) (ha : lang th.path th.prog th.seen = .sync as)
    (hm : s.missed (th.want as) th.heard th.key = some a) :
    th.effect lang s W = some ({
      th with
      seen := th.seen ++ [some a], round := th.roundAfter a.key.round, n := th.n + 1,
      last := if th.round ≤ a.key.round then some a.key else th.last, heard := th.heard ++ [a.key] }, none,
      some (.missed (th.want as) th.heard th.key (some a)), none) := by
  simp only [Thread.effect, h, ha, hm]

theorem effect_sleep {d} (hd : d = 0) (h : th.status = .running) (ha : lang th.path th.prog th.seen = .sleep d) :
    th.effect lang s W = some ({ th with seen := th.seen ++ [none], n := th.n + 1 }, none, none, none) := by
  subst hd; simp only [Thread.effect, h, ha, Time.le_refl, if_true]

theorem effect_spawn {c} (h : th.status = .running) (ha : lang th.path th.prog th.seen = .spawn c) :
    th.effect lang s W = some ({ th with seen := th.seen ++ [none], n := th.n + 1, kids := th.kids + 1 }, none, none, some (th.child c)) := by
  simp only [Thread.effect, h, ha]

theorem effect_stop (h : th.status = .running) (ha : lang th.path th.prog th.seen = .stop) :
    th.effect lang s W = some ({ th with status := .stopped }, none, none, none) := by
  simp only [Thread.effect, h, ha]

theorem effect_on {as till} (ht : till ≤ th.time) (h : th.status = .running) (ha : lang th.path th.prog th.seen = .syncTill as till) :
    th.effect lang s W = some ({ th with seen := th.seen ++ [none], n := th.n + 1 }, none, none, none) := by
  simp only [Thread.effect, h, ha, if_pos ht]

theorem effect_wait {as till} (ht : th.time < till) (h : th.status = .running) (ha : lang th.path th.prog th.seen = .syncTill as till) :
    th.effect lang s W = some ({ th with n := th.n + 1, status := .waitingTill { pat := as } th.syncFrom till }, none, none, none) := by
  simp only [Thread.effect, h, ha, if_neg (Time.not_le.mpr ht)]
end

section
variable {p q : Per} {S : Store Val}

/-- What is known about the store when thread `x` is about to act at `κ`,
writing `w`. -/
structure Now (S s : Store Val) (x : Thread Val Cfg) (κ : Key) (w : Option (Entry Val)) : Prop where
  keys  : KeysUnique s
  fresh : ∀ e ∈ s, e.key.step.thread = x.path → e.key.step.n < x.n
  sub   : ∀ e ∈ s, e ∈ S
  cut   : ∀ e ∈ S, e ∈ s ∨ κ ≤ e.key
  after : ∀ e ∈ S, e ∈ s ++ w.toList ∨ κ < e.key
  placed : x.Placed

/-- Thread `y` of the steady session takes the matching action. -/
def Moves (p q : Per) (S : Store Val) (ps : Pairs) (s' : Store Val) (W' : Rat) (y : Thread Val Cfg) (κ : Key)
    (x' : Thread Val Cfg) (w : Option (Entry Val)) (ch : Option (Thread Val Cfg)) : Prop :=
  ∃ κ' y' w' r' ch', y.nextKey s' = some κ' ∧ SameKey (flatTime p q S) κ κ' ∧
    y.effect (eval exact) s' W' = some (y', w', r', ch') ∧ Thr p q S ps x' y' ∧
    ((ch = none ∧ ch' = none) ∨ ∃ c c', ch = some c ∧ ch' = some c' ∧ Thr p q S ps c c') ∧
    ((w' = none ∧ ∀ e, w = some e → IsTempo e) ∨
      ∃ e e', w = some e ∧ w' = some e' ∧ ¬ IsTempo e ∧ e'.addr = e.addr ∧ e'.val = e.val ∧
        SameKey (flatTime p q S) e.key e'.key ∧ Against ps e.key e'.key ∧ x'.status = .running)

theorem mk_level {ps : Pairs} {x y x' y' : Thread Val Cfg} {o o' : Option (Entry Val)} (R : Thr p q S ps x y)
    (hx' : x'.path = x.path ∧ x'.prio = x.prio ∧ x'.prog = x.prog ∧ x'.seen = x.seen ++ [o] ∧ x'.status = .running)
    (hy' : y'.path = y.path ∧ y'.prio = y.prio ∧ y'.prog = y.prog ∧ y'.seen = y.seen ++ [o'] ∧ y'.status = .running)
    (hk : y'.kids = x'.kids) (ht : y'.time = flatTime p q S x'.time) (hr : y'.round = x'.round) (hl : Lasts ps x'.last y'.last) (hm : Marks ps x' y')
    (hs : (here y).step exact o' = steadyCfg p q (lines S) ((here x).step exact o))
    (hi : itemOf (here y).todo o' = itemOf (here x).todo o)
    (hst : ((here x).step exact o).st.own = none ∧ ((here x).step exact o).st.lead = ahead ∧ ((here x).step exact o).st.first = p)
    (hh : Head S x' ((here x).step exact o).todo) (hsx : InStep exact x') (hsy : InStep exact y') : Thr p q S ps x' y' := by
  obtain ⟨x1, x2, x3, x4, x5⟩ := hx'
  obtain ⟨y1, y2, y3, y4, y5⟩ := hy'
  have ex := here_snoc x3 x4
  have ey := here_snoc y3 y4
  refine ⟨by rw [y1, x1, R.path], by rw [y2, x2, R.prio], hk, by rw [ex]; exact hst.1, by rw [ex]; exact hst.2.1, by rw [ex]; exact hst.2.2,
    ?_, hsx, hsy, .level x5 y5 ht hr (by rw [ey, ex, hs]) hl hm (by rw [ex]; exact hh)⟩
  rw [x3, x4, y3, y4, did_snoc, did_snoc, List.map_append, R.did]
  congr 1
  show ((itemOf (here y).todo o').map fun d => (((here y).step exact o').st.now, d)).toList = _
  rw [hi, hs]
  show _ = List.map _ ((itemOf (here x).todo o).map fun d => (((here x).step exact o).st.now, d)).toList
  cases itemOf (here x).todo o <;> rfl

variable (M : Tempos p S)
include M

theorem against_own {s s' : Store Val} {ps : Pairs} (H : Paired (flatTime p q S) s s' ps) {x y : Thread Val Cfg}
    (hp : y.path = x.path) (fx : ∀ e ∈ s, e.key.step.thread = x.path → e.key.step.n < x.n)
    (fy : ∀ e ∈ s', e.key.step.thread = y.path → e.key.step.n < y.n) (h : SameKey (flatTime p q S) x.key y.key) :
    Against ps x.key y.key := by
  intro z hz
  refine SameKey.cmp (fun a b => M.lt a b) (H.same z hz).2.2 h fun ht => ?_
  have h1 := fx z.1 (H.mem_left hz).1 ht
  have h2 := fy z.2 (H.mem_right hz) (by rw [(H.same z hz).2.2.path, ht, hp]; rfl)
  show compare z.1.key.step.n x.n = compare z.2.key.step.n y.n
  rw [Nat.compare_eq_lt.mpr h1, Nat.compare_eq_lt.mpr h2]

theorem tempo_now {s : Store Val} {x : Thread Val Cfg} {κ : Key} {w} (N : Now S s x κ w) (as : List Addr) : s.get as κ = S.get as κ :=
  get_congr_past N.keys M.keys fun e he => ⟨N.sub e, fun h => (N.cut e h).resolve_right (Key.not_le.mpr he)⟩

/-- Straight after reading the tempo. -/
theorem justRead {s : Store Val} {x : Thread Val Cfg} (N : Now S s x x.key none) (o : Option (Entry Val)) :
    JustRead S { x with seen := x.seen ++ [o], n := x.n + 1 } (s.get [tempoAddr] x.key) := by
  refine ⟨x.n, rfl, tempo_now M N _, fun e he heq => ?_⟩
  change e.key = x.key at heq
  rcases N.after e he with h | h
  · have := N.fresh e (by simpa using h) (by rw [heq]; rfl)
    rw [heq] at this; exact Nat.lt_irrefl _ this
  · rw [heq] at h; exact Key.lt_irrefl _ h

/-- A thread that has just read the tempo and starts to wait will be woken by
every change it has not read. -/
theorem justRead_wakes {s : Store Val} {x : Thread Val Cfg} {g} (N : Now S s x x.key none) (h : JustRead S x g) :
    ∃ k, g = S.get [tempoAddr] k ∧ ∀ e ∈ S, IsTempo e → ¬ e.key < k → x.syncFrom < e.key := by
  obtain ⟨m, hm, hg, hne⟩ := h
  refine ⟨_, hg, fun e he hea hk => ?_⟩
  have h1 : (⟨x.time, x.round, ⟨x.prio, x.path, m⟩⟩ : Key) < e.key := by
    rcases Key.le_iff_lt_or_eq.mp (Key.not_lt.mp hk) with h | h
    · exact h
    · exact absurd h.symm (hne e he)
  have h2 : x.key < e.key := by
    rcases Key.lt_trichotomy x.key e.key with h | h | h
    · exact h
    · exfalso
      rcases N.after e he with h' | h'
      · have := N.fresh e (by simpa using h') (by rw [← h]; rfl)
        rw [← h] at this; exact Nat.lt_irrefl _ this
      · rw [h] at h'; exact Key.lt_irrefl _ h'
    · exact (Key.no_gap h1 (show e.key < ⟨x.time, x.round, ⟨x.prio, x.path, m + 1⟩⟩ by rw [← hm]; exact h)).elim
  unfold Thread.syncFrom
  cases hl : x.last with
  | none => exact h2
  | some k => exact Key.lt_trans (N.placed.last_lt hl) h2
end

section
variable {p q : Per} {S : Store Val} (M : Tempos p S)
include M

theorem level_timeAt (b : Rat) : due exact q ahead b none = b * q.q := by
  simp only [due, heardAt, exact, linesOf, timeAt, Line.timeOf, firstLine]; time_arith

/-- The beat a thread at the session's schedule-ahead is on, read off the tempo
it can see: the same as off the finished session's. -/
theorem beat_now {s : Store Val} {x : Thread Val Cfg} {w} (N : Now S s x x.key w) :
    beatAt p (linesOf (s.get [tempoAddr] x.key)) (x.time + ahead) = beatAt p (lines S) (x.time + ahead) := by
  rw [tempo_now M N]
  have hs := get_smooth M.fits x.key
  have hd := drift M.keys M.fits (k := x.key) (T := x.time) (fun e _ _ hk => Key.time_le_of_le (Key.not_lt.mp hk))
    (beatAt p (linesOf (S.get [tempoAddr] x.key)) (x.time + ahead))
  have h1 : beatTime p (beatAt p (linesOf (S.get [tempoAddr] x.key)) (x.time + ahead)) (S.get [tempoAddr] x.key) = x.time + ahead :=
    timeAt_beatAt hs _
  rcases hd with h | ⟨h, _⟩
  · rw [h1] at h
    have := beatAt_timeAt M.smooth.joined (beatAt p (linesOf (S.get [tempoAddr] x.key)) (x.time + ahead))
    rw [← this]
    show beatAt p (lines S) (beatTime p _ (lastTempo S)) = _
    rw [← h]
  · rw [h1] at h; exact absurd h (Time.lt_irrefl _)

theorem beat_level (t : Time) : beatAt q [] (flatTime p q S t + ahead) = beatAt p (lines S) (t + ahead) := by
  have hp := q.pos
  simp only [beatAt, Line.beatOf, firstLine, level]
  generalize beatAt p (linesOf (lastTempo S)) (t + ahead) = b
  have := Rat.mul_div_cancel (a := b) (b := q.q) (by time_arith)
  rw [show b * q.q + ahead - ahead = b * q.q by time_arith, this]; time_arith

omit M in
theorem Plain.head {x : Thread Val Cfg} {is : List Instr} (h : Plain is) : Head S x is := by
  cases is with
  | nil => trivial
  | cons i is => cases i <;> first | exact h | (simp only [Plain] at h; done)

/-- A thread level in both sessions takes the same action in both. -/
theorem one_level {s s' : Store Val} {ps : Pairs} {W W' : Rat} (hW : 0 ≤ W) (hW' : 0 ≤ W')
    (H : Paired (flatTime p q S) s s' ps) {x y : Thread Val Cfg} (R : Thr p q S ps x y)
    {x' : Thread Val Cfg} {w r ch} (he : x.effect (eval exact) s W = some (x', w, r, ch)) (N : Now S s x x.key w)
    (fy : ∀ e ∈ s', e.key.step.thread = y.path → e.key.step.n < y.n)
    (hx : x.status = .running) (hy : y.status = .running) (ht : y.time = flatTime p q S x.time) (hr : y.round = x.round)
    (hc : here y = steadyCfg p q (lines S) (here x)) (hl : Lasts ps x.last y.last) (hm : Marks ps x y)
    (hh : Head S x (here x).todo) : Moves p q S ps s' W' y x.key x' w ch := by
  have hk := key_same M R ht hr
  have hky : y.nextKey s' = some y.key := by simp [Thread.nextKey, hy]
  have ag := against_own M H R.path N.fresh fy hk
  have hsx := (InStep.effect R.stepX he).1
  have notempo : ∀ k, s'.get [tempoAddr] k = none := fun k => by
    rw [get_any_none_iff]
    intro e he' hea
    exact absurd ((isTempo_iff e).mp hea) (H.no_tempo e he')
  have nothing : ∀ k, s'.get ([] : List Addr) k = none := fun k => by rw [get_any_none_iff]; simp
  -- reading something other than the tempo
  have reads : ∀ as : Look Val, as.guard = none → as.addr tempoAddr ≠ true → ∃ o : Option (Entry Val × Entry Val), s.get as x.key = o.map (·.1) ∧ s'.get as y.key = o.map (·.2) ∧
      (∀ z, o = some z → z.2.addr = z.1.addr ∧ z.2.val = z.1.val) := fun as hg has => by
    obtain ⟨o, h1, h2, h3⟩ := H.get (fun a b => M.lt a b) hg has ag hk
    exact ⟨o, h2, h3, fun z hz => ⟨(H.same z (h1 z hz)).1, (H.same z (h1 z hz)).2.1⟩⟩
  have now := R.stepX.now
  change (here x).st.now = x.time at now
  have own := R.own
  have lead := R.lead
  have first := R.first
  cases hxc : here x with
  | mk st todo =>
    obtain ⟨xnow, beat, xown, xlead, xfirst⟩ := st
    rw [hxc] at hh hc own lead first now
    simp only at hh own lead first now
    subst own; subst lead; subst first; subst now
    have ax : eval exact x.path x.prog x.seen = Cfg.act exact ⟨⟨x.time, beat, none, ahead, xfirst⟩, todo⟩ := by
      show (here x).act exact = _; rw [hxc]
    have ay : eval exact y.path y.prog y.seen =
        Cfg.act exact ⟨⟨flatTime xfirst q S x.time, beat, none, ahead, q⟩, steadyProg todo⟩ := by
      show (here y).act exact = _; rw [hc]; rfl
    -- the ways the two actions can go
    have same : ∀ {o o' : Option (Entry Val)} {kx ky : Nat} {ex : Thread Val Cfg} {ey : Thread Val Cfg},
        ex = { x with seen := x.seen ++ [o], n := x.n + 1, kids := kx } → ey = { y with seen := y.seen ++ [o'], n := y.n + 1, kids := ky } →
        ky = kx →
        (Cfg.step exact ⟨⟨flatTime xfirst q S x.time, beat, none, ahead, q⟩, steadyProg todo⟩ o' =
          steadyCfg xfirst q (lines S) (Cfg.step exact ⟨⟨x.time, beat, none, ahead, xfirst⟩, todo⟩ o)) →
        itemOf (steadyProg todo) o' = itemOf todo o →
        ((Cfg.step exact ⟨⟨x.time, beat, none, ahead, xfirst⟩, todo⟩ o).st.own = none ∧
          (Cfg.step exact ⟨⟨x.time, beat, none, ahead, xfirst⟩, todo⟩ o).st.lead = ahead ∧
          (Cfg.step exact ⟨⟨x.time, beat, none, ahead, xfirst⟩, todo⟩ o).st.first = xfirst) →
        Head S ex (Cfg.step exact ⟨⟨x.time, beat, none, ahead, xfirst⟩, todo⟩ o).todo →
        InStep exact ex → InStep exact ey → Thr xfirst q S ps ex ey := by
      intro o o' kx ky ex ey h1 h2 h3 h4 h5 h6 h7 h8 h9
      subst h1; subst h2
      refine mk_level R ⟨rfl, rfl, rfl, rfl, hx⟩ ⟨rfl, rfl, rfl, rfl, hy⟩ h3 ht hr hl hm ?_ ?_ ?_ ?_ h8 h9
      · rw [hc, hxc]; exact h4
      · rw [hc, hxc]; exact h5
      · rw [hxc]; exact h6
      · rw [hxc]; exact h7
    cases todo with
    | nil =>
      rw [effect_stop hx ax] at he; cases he
      have ey := effect_stop (s := s') (W := W') hy (ay.trans (by simp only [steadyProg, Cfg.act]))
      refine ⟨y.key, _, _, _, _, hky, hk, ey, ?_, Or.inl ⟨rfl, rfl⟩, Or.inl ⟨rfl, by simp⟩⟩
      exact ⟨R.path, R.prio, R.kids, R.own, R.lead, R.first, R.did, hsx, (InStep.effect R.stepY ey).1, .over rfl rfl⟩
    | cons i is =>
      cases i <;> simp only [steadyProg] at ay hc same
      case useBpm => change Plain _ at hh; simp only [Plain] at hh
      case useRealTime => change Plain _ at hh; simp only [Plain] at hh
      case link => change Plain _ at hh; simp only [Plain] at hh
      case setLinkBpm => change Plain _ at hh; simp only [Plain] at hh
      case seek => change Plain _ at hh; simp only [Plain] at hh
      case land => change Plain _ at hh; simp only [Plain] at hh
      case again => change Plain _ at hh; simp only [Plain] at hh
      case linkSync => change Plain _ at hh; simp only [Plain] at hh
      case awaitPlay => change Plain _ at hh; simp only [Plain] at hh
      case reckon => change Plain _ at hh; simp only [Plain] at hh
      case seekPlaying => change Plain _ at hh; simp only [Plain] at hh
      case landPlaying => change Plain _ at hh; simp only [Plain] at hh
      case set a n =>
        obtain ⟨ha, hp⟩ : a ≠ tempoAddr ∧ Plain is := by change Plain _ at hh; simpa only [Plain] using hh
        rw [effect_set hx ax] at he; cases he
        have ey := effect_set (s := s') (W := W') hy ay
        refine ⟨y.key, _, _, _, _, hky, hk, ey, ?_, Or.inl ⟨rfl, rfl⟩, Or.inr ⟨_, _, rfl, rfl, ha, rfl, rfl, hk, ag, hx⟩⟩
        exact same rfl rfl R.kids (by simp only [Cfg.step, steadyCfg, steadyProg]) rfl ⟨rfl, rfl, rfl⟩ hp.head hsx (InStep.effect R.stepY ey).1
      case get as =>
        obtain ⟨ha, hp⟩ : tempoAddr ∉ as ∧ Plain is := by change Plain _ at hh; simpa only [Plain] using hh
        obtain ⟨o, h1, h2, h3⟩ := reads { addr := (Ask.of as : Ask Val).addr, own := some x.path } rfl (by simpa [Ask.of] using ha)
        have lx : x.look W (Ask.of as) = { addr := (Ask.of as : Ask Val).addr, own := some x.path } := rfl
        have ly : y.look W' (Ask.of as) = { addr := (Ask.of as : Ask Val).addr, own := some x.path } := by rw [← R.path]; rfl
        have hex := effect_ask (s := s) hW hx ax
        rw [lx] at hex
        rw [hex] at he; cases he
        have ey := effect_ask (s := s') hW' hy ay
        rw [ly] at ey
        refine ⟨y.key, _, _, _, _, hky, hk, ey, ?_, Or.inl ⟨rfl, rfl⟩, Or.inl ⟨rfl, by simp⟩⟩
        refine same rfl rfl R.kids (by simp only [Cfg.step, steadyCfg, steadyProg]) ?_ ⟨rfl, rfl, rfl⟩ hp.head hsx (InStep.effect R.stepY ey).1
        rw [h1, h2]
        cases as with
        | nil => rfl
        | cons _ _ => cases o with
          | none => rfl
          | some z => simp only [itemOf, Option.map_some, (h3 z rfl).1, (h3 z rfl).2]
      case play n =>
        have hp : Plain is := by change Plain _ at hh; simpa only [Plain] using hh
        obtain ⟨o, h1, h2, h3⟩ := reads ([warpAddr] : List Addr) rfl (by decide)
        rw [effect_get hW hx ax] at he; cases he
        have ey := effect_get (s := s') hW' hy ay
        refine ⟨y.key, _, _, _, _, hky, hk, ey, ?_, Or.inl ⟨rfl, rfl⟩, Or.inl ⟨rfl, by simp⟩⟩
        refine same rfl rfl R.kids (by simp only [Cfg.step, steadyCfg, steadyProg]) ?_ ⟨rfl, rfl, rfl⟩ hp.head hsx (InStep.effect R.stepY ey).1
        rw [h1, h2]
        cases o with
        | none => rfl
        | some z =>
          obtain ⟨⟨a, k, v⟩, ⟨a', k', v'⟩⟩ := z
          have := (h3 _ rfl).2
          simp only at this; subst this
          cases v' <;> rfl
      case sleep b =>
        have hp : Plain is := by change Plain _ at hh; simpa only [Plain] using hh
        rw [effect_sleep rfl hx ax] at he; cases he
        have ey := effect_sleep (s := s') (W := W') rfl hy ay
        refine ⟨y.key, _, _, _, _, hky, hk, ey, ?_, Or.inl ⟨rfl, rfl⟩, Or.inl ⟨rfl, by simp⟩⟩
        exact same rfl rfl R.kids (by simp only [Cfg.step, steadyCfg, steadyProg]) rfl ⟨rfl, rfl, rfl⟩ hp hsx (InStep.effect R.stepY ey).1
      case toBeat b =>
        have hp : Plain is := hh
        rw [effect_get hW hx ax] at he; cases he
        have ey := effect_get (s := s') hW' hy ay
        refine ⟨y.key, _, _, _, _, hky, hk, ey, ?_, Or.inl ⟨rfl, rfl⟩, Or.inl ⟨rfl, by simp⟩⟩
        refine same rfl rfl R.kids ?_ rfl ⟨rfl, rfl, rfl⟩ ⟨justRead M N _, hp⟩ hsx (InStep.effect R.stepY ey).1
        rw [notempo]; simp only [Cfg.step, steadyCfg, steadyProg]
      case useLink =>
        have hp : Plain is := by change Plain _ at hh; simpa only [Plain] using hh
        have hb := beat_now M N
        rw [effect_get hW hx ax] at he; cases he
        have ey := effect_get (s := s') hW' hy ay
        refine ⟨y.key, _, _, _, _, hky, hk, ey, ?_, Or.inl ⟨rfl, rfl⟩, Or.inl ⟨rfl, by simp⟩⟩
        refine same rfl rfl R.kids ?_ rfl ⟨rfl, rfl, rfl⟩ hp.head hsx (InStep.effect R.stepY ey).1
        have hb' := beat_level (q := q) M x.time
        have h0 : linesOf none = [] := rfl
        simp only [notempo, Cfg.step, steadyCfg, exact, h0, hb, hb']
      case setTempo per =>
        have hp : Plain is := by change Plain _ at hh; simpa only [Plain] using hh
        rw [effect_get hW hx ax] at he; cases he
        have ey := effect_nothing (s := s') hW' hy ay
        refine ⟨y.key, _, _, _, _, hky, hk, ey, ?_, Or.inl ⟨rfl, rfl⟩, Or.inl ⟨rfl, by simp⟩⟩
        exact same rfl rfl R.kids (by simp only [Cfg.step, steadyCfg, steadyProg]) rfl ⟨rfl, rfl, rfl⟩ hp hsx (InStep.effect R.stepY ey).1
      case putTempo ls =>
        have hp : Plain is := hh
        rw [effect_set hx ax] at he; cases he
        have ey := effect_nothing (s := s') hW' hy ay
        refine ⟨y.key, _, _, _, _, hky, hk, ey, ?_, Or.inl ⟨rfl, rfl⟩, Or.inl ⟨rfl, by intro e h; cases h; rfl⟩⟩
        exact same rfl rfl R.kids (by simp only [Cfg.step, steadyCfg, steadyProg]) rfl ⟨rfl, rfl, rfl⟩ hp.head hsx (InStep.effect R.stepY ey).1
      case sync as =>
        obtain ⟨ha, hp⟩ : tempoAddr ∉ as ∧ Plain is := by change Plain _ at hh; simpa only [Plain] using hh
        obtain ⟨haw, hs, hhs, hhx, hhy⟩ := hm
        have hwant : y.want as = x.want as := by simp only [Thread.want, haw, R.path]
        obtain ⟨o, ho, h1, h2⟩ := H.missed (as := x.want as) (fun a b => M.lt a b) (by show ¬ (Pat.any as : Pat Val).At tempoAddr; simpa using ha) ag hk.time hhs
        rw [← hhx] at h1; rw [← hhy, ← hwant] at h2
        cases o with
        | some z =>
          -- something of this moment, and the same thing in both
          obtain ⟨z1, z2, z3⟩ := H.same z (ho z rfl)
          rw [effect_hears hx ax h1] at he; cases he
          have ey := effect_hears (W := W') hy ay h2
          refine ⟨y.key, _, _, _, _, hky, hk, ey, ?_, Or.inl ⟨rfl, rfl⟩, Or.inl ⟨rfl, by simp⟩⟩
          refine mk_level (o := some z.1) (o' := some z.2) R ⟨rfl, rfl, rfl, rfl, hx⟩ ⟨rfl, rfl, rfl, rfl, hy⟩ R.kids ht
            (by simp only [Thread.roundAfter, hr, z3.round]) ?_ ⟨haw, hs ++ [z], ?_, by simp [hhx], by simp [hhy]⟩ ?_ ?_ ?_ ?_ hsx (InStep.effect R.stepY ey).1
          · simp only [hr, z3.round]
            split
            · exact Or.inr ⟨z, ho z rfl, rfl, rfl⟩
            · exact hl
          · intro w hw
            rcases List.mem_append.mp hw with hw | hw
            · exact hhs w hw
            · rw [List.mem_singleton.mp hw]; exact ho z rfl
          · rw [hc, hxc]
            simp only [Cfg.step, steadyCfg, steadyProg, Option.map_some, Option.getD_some, z3.time]
          · rw [hc, hxc]
            simp only [steadyCfg, steadyProg, itemOf, Option.map_some, z1, z2]
          · rw [hxc]; exact ⟨rfl, rfl, rfl⟩
          · rw [hxc]; show Plain _; simpa only [Plain] using hp
        | none =>
          rw [effect_sync hx ax h1] at he; cases he
          have ey := effect_sync (W := W') hy ay h2
          refine ⟨y.key, _, _, _, _, hky, hk, ey, ?_, Or.inl ⟨rfl, rfl⟩, Or.inl ⟨rfl, by simp⟩⟩
          refine ⟨R.path, R.prio, R.kids, R.own, R.lead, R.first, R.did, hsx, (InStep.effect R.stepY ey).1, ?_⟩
          refine .waits (x.want as) x.key y.key is rfl (by rw [hwant]) ?_ ?_ ha hp ⟨hk, rfl, ag⟩ ⟨haw, hs, hhs, hhx, hhy⟩
          · show here y = steadyCfg _ _ _ (here x)
            rw [hc, hxc]
          · refine ⟨rfl, ?_⟩
            show (here x).todo = _
            rw [hxc]
      case inThread body =>
        obtain ⟨hb, hp⟩ : Plain body ∧ Plain is := by change Plain _ at hh; simpa only [Plain] using hh
        rw [effect_spawn hx ax] at he
        have hsc := (InStep.effect R.stepX (effect_spawn (s := s) (W := W) hx ax)).2 _ rfl
        cases he
        have ey := effect_spawn (s := s') (W := W') hy ay
        have hsc' := (InStep.effect R.stepY ey).2 _ rfl
        refine ⟨y.key, _, _, _, _, hky, hk, ey, ?_, Or.inr ⟨_, _, rfl, rfl, ?_⟩, Or.inl ⟨rfl, by simp⟩⟩
        · exact same rfl rfl (by rw [R.kids]) (by simp only [Cfg.step, steadyCfg, steadyProg]) rfl ⟨rfl, rfl, rfl⟩ hp.head hsx (InStep.effect R.stepY ey).1
        · exact ⟨by simp [Thread.child, R.path, R.kids], R.prio, rfl, rfl, rfl, rfl, rfl, hsc, hsc',
            .level rfl rfl ht (by simp only [Thread.child, hr]) rfl (Or.inl ⟨rfl, rfl⟩) (.none rfl rfl rfl rfl) hb.head⟩
      case aim b g =>
        obtain ⟨hj, hp⟩ : JustRead S x g ∧ Plain is := hh
        have hby := level_timeAt M (q := q) b
        have hd := due_near (hj.near M b)
        by_cases hle : due exact xfirst ahead b g ≤ x.time
        · have hw : wakeAt xfirst (lines S) b ≤ x.time := by
            rcases hd with h | ⟨h, _⟩
            · rw [← h]; exact hle
            · exact absurd h (Time.not_lt.mpr hle)
          have hle' : due exact q ahead b none ≤ y.time := by
            rw [hby, ht]; exact Time.not_lt.mp fun h => Time.not_lt.mpr hw ((flat_lt_beat M).mp h)
          rw [effect_on hle hx ax] at he; cases he
          have ey := effect_on (s := s') (W := W') hle' hy ay
          refine ⟨y.key, _, _, _, _, hky, hk, ey, ?_, Or.inl ⟨rfl, rfl⟩, Or.inl ⟨rfl, by simp⟩⟩
          rw [ht] at hle'
          refine same rfl rfl R.kids ?_ rfl ⟨rfl, rfl, rfl⟩ hp.head hsx (InStep.effect R.stepY ey).1
          simp only [Cfg.step, after, steadyCfg, if_pos hle, if_pos hle']
        · have hlt := Time.not_le.mp hle
          have hw : x.time < wakeAt xfirst (lines S) b := by
            rcases hd with h | ⟨_, h⟩
            · rw [← h]; exact hlt
            · exact h
          have hlt' : y.time < due exact q ahead b none := by
            rw [hby, ht]; exact (flat_lt_beat M).mpr hw
          rw [effect_wait hlt hx ax] at he; cases he
          have ey := effect_wait (s := s') (W := W') hlt' hy ay
          obtain ⟨k, hg, hnew⟩ := justRead_wakes M N hj
          refine ⟨y.key, _, _, _, _, hky, hk, ey, ?_, Or.inl ⟨rfl, rfl⟩, Or.inl ⟨rfl, by simp⟩⟩
          refine ⟨R.path, R.prio, R.kids, R.own, R.lead, R.first, R.did, hsx, (InStep.effect R.stepY ey).1, ?_⟩
          have hy' : here { y with n := y.n + 1, status := Status.waitingTill [tempoAddr] y.syncFrom (due exact q ahead b none) } = here y := rfl
          refine .asleep b is y.syncFrom (by rw [hby]) ?_ ?_ ?_ ?_ hp hw (.waits g x.syncFrom k rfl ?_ hg hnew)
          · rw [hy', hc]; simp only [steadyCfg, steadyProg]
          · rw [hy', hc]; rfl
          · rw [hy', hc]; rfl
          · rw [hy', hc]; rfl
          · show (here x).todo = _
            rw [hxc]

/-- A thread woken by a cue is woken by it in both. -/
theorem one_waits {s s' : Store Val} {ps : Pairs} {W W' : Rat}
    (H : Paired (flatTime p q S) s s' ps) {x y : Thread Val Cfg} {κ : Key} (R : Thr p q S ps x y)
    {x' : Thread Val Cfg} {w r ch} (hn : x.nextKey s = some κ) (he : x.effect (eval exact) s W = some (x', w, r, ch))
    {as : Want Val} {since since' : Key} {rest : List Instr}
    (hx : x.status = .waiting as since) (hy : y.status = .waiting as since')
    (hc : here y = steadyCfg p q (lines S) (here x)) {l : List Addr} (hl : as.pat = .any l ∧ (here x).todo = .sync l :: rest) (hat : tempoAddr ∉ l)
    (hp : Plain rest) (hs : Since (flatTime p q S) ps x since since') (hm : Marks ps x y) (hnx : since.time = x.time) (hny : since'.time = y.time) :
    Moves p q S ps s' W' y κ x' w ch := by
  obtain ⟨hpat, htodo⟩ := hl
  have has : ¬ as.pat.At tempoAddr := by rw [hpat, Pat.at_any]; exact hat
  obtain ⟨o, ho, h1, h2⟩ := H.sync (fun a b => M.lt a b) has hs.2.2 hs.1.time
  simp only [Thread.nextKey, hx, h1, Option.map_eq_some_iff] at hn
  obtain ⟨_, ⟨z, hz, rfl⟩, rfl⟩ := hn
  subst hz
  obtain ⟨z1, z2, z3⟩ := H.same z (ho z rfl)
  have hsx := (InStep.effect R.stepX he).1
  have ey : y.effect (eval exact) s' W' = some ({ y with seen := y.seen ++ [some z.2], time := z.2.key.time, round := z.2.key.round + 1, n := y.n + 1, status := .running, last := some z.2.key, heard := (if z.2.key.time = y.time then y.heard else []) ++ [z.2.key], awaited := if z.2.key.time = y.time then y.awaited else as.pat }, none, some (.sync as since' z.2), none) := by
    simp only [Thread.effect, hy, h2, Option.map_some]
  simp only [Thread.effect, hx, h1, Option.map_some] at he; cases he
  refine ⟨⟨z.2.key.time, z.2.key.round + 1, y.step⟩, _, _, _, _, by simp only [Thread.nextKey, hy, h2, Option.map_some],
    ⟨z3.time, by simp [z3.round], R.prio, R.path⟩, ey, ?_, Or.inl ⟨rfl, rfl⟩, Or.inl ⟨rfl, by simp⟩⟩
  have own := R.own
  have lead := R.lead
  have first := R.first
  cases hxc : here x with
  | mk st todo =>
    obtain ⟨xnow, beat, xown, xlead, xfirst⟩ := st
    rw [hxc] at hc own lead first htodo
    simp only at own lead first htodo
    subst own; subst lead; subst first; subst htodo
    refine mk_level (o := some z.1) (o' := some z.2) R ⟨rfl, rfl, rfl, rfl, rfl⟩ ⟨rfl, rfl, rfl, rfl, rfl⟩ R.kids z3.time (by simp [z3.round])
      (Or.inr ⟨z, ho z rfl, rfl, rfl⟩) ?_ ?_ ?_ ?_ ?_ hsx (InStep.effect R.stepY ey).1
    · obtain ⟨haw, hs', hhs, hhx, hhy⟩ := hm
      have hsame : z.2.key.time = y.time ↔ z.1.key.time = x.time := by
        rw [← hnx, ← hny, z3.time, hs.1.time]
        refine ⟨fun h => ?_, fun h => by rw [h]⟩
        rcases Time.lt_trichotomy z.1.key.time since.time with h' | h' | h'
        · exact absurd (h ▸ (M.lt _ _).mpr h') (Time.lt_irrefl _)
        · exact h'
        · exact absurd (h ▸ (M.lt _ _).mpr h') (Time.lt_irrefl _)
      by_cases h : z.1.key.time = x.time
      · refine ⟨by simp only [if_pos h, if_pos (hsame.mpr h), haw], hs' ++ [z], ?_, by simp [if_pos h, hhx], by simp [if_pos (hsame.mpr h), hhy]⟩
        intro w hw
        rcases List.mem_append.mp hw with hw | hw
        · exact hhs w hw
        · rw [List.mem_singleton.mp hw]; exact ho z rfl
      · have h' := fun h'' => h (hsame.mp h'')
        refine ⟨by simp only [if_neg h, if_neg h'], [z], ?_, by simp [if_neg h], by simp [if_neg h']⟩
        intro w hw
        rw [List.mem_singleton.mp hw]; exact ho z rfl
    · rw [hc, hxc]
      simp only [Cfg.step, steadyCfg, steadyProg, Option.map_some, Option.getD_some, z3.time]
    · rw [hc, hxc]
      simp only [steadyCfg, steadyProg, itemOf, Option.map_some, z1, z2]
    · rw [hxc]; exact ⟨rfl, rfl, rfl⟩
    · rw [hxc]; show Plain _; simpa only [Plain] using hp

/-- A thread asleep until a beat either goes once more round the loop, and the
steady session doesn't notice, or wakes on its beat in both. -/
theorem one_asleep {s s' : Store Val} {ps : Pairs} {W W' : Rat} (hW : 0 ≤ W)
    (H : Paired (flatTime p q S) s s' ps) {x y : Thread Val Cfg} {κ : Key} (R : Thr p q S ps x y)
    {x' : Thread Val Cfg} {w r ch} (hn : x.nextKey s = some κ) (he : x.effect (eval exact) s W = some (x', w, r, ch)) (N : Now S s x κ w)
    {b : Rat} {rest : List Instr} {since' : Key} (hy : y.status = .waitingTill [tempoAddr] since' (b * q.q))
    (hty : (here y).todo = .aim b none :: steadyProg rest) (hoy : (here y).st.own = none) (hly : (here y).st.lead = ahead)
    (hfy : (here y).st.first = q) (hp : Plain rest) (hlt : x.time < wakeAt p (lines S) b) (hd : Dozing p S x b rest) :
    (w = none ∧ ch = none ∧ Thr p q S ps x' y) ∨ Moves p q S ps s' W' y κ x' w ch := by
  have hsx := (InStep.effect R.stepX he).1
  have own := R.own
  have lead := R.lead
  have first := R.first
  -- once more round: nothing is written, and it is still asleep
  have round : ∀ (x' : Thread Val Cfg) (o : Option (Entry Val)), x'.path = x.path → x'.prio = x.prio → x'.kids = x.kids → x'.prog = x.prog →
      x'.seen = x.seen ++ [o] → itemOf (here x).todo o = none →
      ((here x).step exact o).st.own = none ∧ ((here x).step exact o).st.lead = ahead ∧ ((here x).step exact o).st.first = p →
      InStep exact x' → x'.time < wakeAt p (lines S) b → Dozing p S x' b rest → Thr p q S ps x' y := by
    intro x' o h1 h2 h3 h4 h5 h6 h7 h8 h9 h10
    have e := here_snoc h4 h5
    refine ⟨by rw [h1, R.path], by rw [h2, R.prio], by rw [h3, R.kids], by rw [e]; exact h7.1, by rw [e]; exact h7.2.1, by rw [e]; exact h7.2.2,
      ?_, h8, R.stepY, .asleep b rest since' hy hty hoy hly hfy hp h9 h10⟩
    rw [h4, h5, did_snoc]
    show _ = List.map _ (_ ++ (Option.map _ (itemOf (here x).todo o)).toList)
    rw [h6, R.did]; simp
  cases hd with
  | woken hx htodo =>
    left
    have hκ : κ = x.key := by simp only [Thread.nextKey, hx, Option.some.injEq] at hn; exact hn.symm
    subst hκ
    have ax : eval exact x.path x.prog x.seen = .get [tempoAddr] 0 := by
      show (here x).act exact = _; simp only [Cfg.act, htodo]
    rw [effect_get hW hx ax] at he; cases he
    refine ⟨rfl, rfl, round _ _ rfl rfl rfl rfl rfl (by rw [htodo]; rfl) ?_ hsx hlt (.read (s.get [tempoAddr] x.key) hx ?_ (justRead M N _))⟩
    · simp only [Cfg.step, htodo]; exact ⟨own, lead, first⟩
    · exact todo_snoc (x := x) (o := s.get [tempoAddr] x.key) rfl rfl (by simp only [Cfg.step, htodo])
  | read g hx htodo hj =>
    left
    have hκ : κ = x.key := by simp only [Thread.nextKey, hx, Option.some.injEq] at hn; exact hn.symm
    subst hκ
    have ax : eval exact x.path x.prog x.seen = .syncTill [tempoAddr] (due exact p ahead b g) := by
      show (here x).act exact = _; simp only [Cfg.act, htodo, lead, first]
    have hdue : x.time < due exact p ahead b g := by
      rcases due_near (hj.near M b) with h | ⟨h, _⟩
      · rw [h]; exact hlt
      · exact h
    rw [effect_wait hdue hx ax] at he; cases he
    obtain ⟨k, hg, hnew⟩ := justRead_wakes M N hj
    exact ⟨rfl, rfl, R.path, R.prio, R.kids, own, lead, first, R.did, hsx, R.stepY,
      .asleep b rest since' hy hty hoy hly hfy hp hlt (.waits g x.syncFrom k rfl htodo hg hnew)⟩
  | waits g since k hx htodo hg hnew =>
    -- every change the thread has not read is at `κ` or later
    have late : ∀ e ∈ S, IsTempo e → ¬ e.key < k → κ.time ≤ e.key.time := by
      intro e he' hea hk
      rcases N.cut e he' with hes | h
      · cases hsy : s.sync [tempoAddr] since with
        | none => exact absurd (hnew e he' hea hk) (sync_any_none_iff.mp hsy e hes ((isTempo_iff e).mpr hea))
        | some e₁ =>
          have hle := Key.time_le_of_le ((sync_any_mem hsy).2.2.2 e hes ((isTempo_iff e).mpr hea) (hnew e he' hea hk))
          by_cases hc : e₁.key.time < due exact p ahead b g
          · simp only [Thread.nextKey, hx, cueBy_eq_some hsy hc, Option.some.injEq] at hn
            rw [← hn]; exact hle
          · simp only [Thread.nextKey, hx, Store.cueBy, hsy, if_neg hc, Option.some.injEq] at hn
            rw [← hn]; show due exact p ahead b g ≤ _; time_arith
      · exact Key.time_le_of_le h
    have hnear := due_near (hg ▸ drift M.keys M.fits late b)
    cases hcue : s.cueBy [tempoAddr] since (due exact p ahead b g) with
    | some e₁ =>
      -- the tempo changed
      left
      have hlt₁ := (cueBy_some hcue).2
      simp only [Thread.nextKey, hx, hcue, Option.some.injEq] at hn
      have hw : e₁.key.time < wakeAt p (lines S) b := by
        rw [← hn] at hnear
        rcases hnear with h | ⟨_, h⟩
        · rw [← h]; exact hlt₁
        · exact h
      simp only [Thread.effect, hx, hcue] at he; cases he
      refine ⟨rfl, rfl, round _ (some e₁) rfl rfl rfl rfl rfl (by rw [htodo]; rfl) ?_ hsx hw (.woken rfl ?_)⟩
      · simp only [Cfg.step, htodo]; exact ⟨own, lead, first⟩
      · exact todo_snoc (x := x) (o := some e₁) rfl rfl (by simp only [Cfg.step, htodo])
    | none =>
      -- the beat is due
      right
      simp only [Thread.nextKey, hx, hcue, Option.some.injEq] at hn
      have hdue : due exact p ahead b g = wakeAt p (lines S) b := by
        rw [← hn] at hnear
        rcases hnear with h | ⟨h, _⟩
        · exact h
        · exact absurd h (Time.lt_irrefl _)
      have hflat : b * q.q = flatTime p q S (due exact p ahead b g) := by rw [hdue]; exact (flat_wake M b).symm
      have hnone : s'.cueBy [tempoAddr] since' (b * q.q) = none := by
        have : s'.sync [tempoAddr] since' = none := by
          rw [sync_any_none_iff]
          intro e he hea
          exact absurd ((isTempo_iff e).mp hea) (H.no_tempo e he)
        simp only [Store.cueBy, this]
      have ey : y.effect (eval exact) s' W' = some ({ y with seen := y.seen ++ [none], time := b * q.q, round := 0, n := y.n + 1, status := .running, last := none, heard := [], awaited := .nothing }, none, some (.quiet [tempoAddr] since' ⟨b * q.q, 0, y.step⟩), none) := by
        simp only [Thread.effect, hy, hnone]
      have hsy := (InStep.effect R.stepY ey).1
      subst hn
      simp only [Thread.effect, hx, hcue] at he; cases he
      refine ⟨⟨b * q.q, 0, y.step⟩, _, _, _, _, by simp only [Thread.nextKey, hy, hnone], ⟨hflat, rfl, R.prio, R.path⟩, ey, ?_,
        Or.inl ⟨rfl, rfl⟩, Or.inl ⟨rfl, by simp⟩⟩
      have nx := now_snoc (x := x) (o := none) hsx.now rfl rfl
      have ny := now_snoc (x := y) (o := none) hsy.now rfl rfl
      refine mk_level (o := none) (o' := none) R ⟨rfl, rfl, rfl, rfl, rfl⟩ ⟨rfl, rfl, rfl, rfl, rfl⟩ R.kids hflat rfl
        (Or.inl ⟨rfl, rfl⟩) (.none rfl rfl rfl rfl) ?_ ?_ ?_ ?_ hsx hsy
      · simp only at nx ny
        generalize hcx : here x = cx at *
        generalize hcy : here y = cy at *
        obtain ⟨⟨xnow, beat, xown, xlead, xfirst⟩, xtodo⟩ := cx
        obtain ⟨⟨ynow, ybeat, yown, ylead, yfirst⟩, ytodo⟩ := cy
        simp only at own lead first htodo hty hoy hly hfy
        subst own; subst lead; subst first; subst htodo; subst hty; subst hoy; subst hly; subst hfy
        simp only [Cfg.step] at nx ny
        simp only [Cfg.step, steadyCfg, nx, ny, hflat]
      · rw [hty, htodo]; rfl
      · simp only [Cfg.step, htodo]; exact ⟨own, lead, first⟩
      · simp only [Cfg.step, htodo]; exact hp.head
end

/-! ## The whole run -/

/-- The scheduler picks the thread whose next key is least. -/
theorem next_of_least {V P : Type} {s : Sys V P} (hp : (s.threads.map (·.path)).Nodup) {th : Thread V P} {κ : Key} (hth : th ∈ s.threads)
    (hk : th.nextKey s.store = some κ) (hmin : ∀ z ∈ s.threads, ∀ k, z.nextKey s.store = some k → ¬ k < κ) : s.next = some (th, κ) := by
  unfold Sys.next
  rw [best_eq_some_iff (earlierBy_beats (fun x : Thread V P × Key => x.2)) (Sys.cands_keys_nodup hp)]
  refine ⟨?_, trivial, ?_⟩
  · simp only [Sys.cands, List.mem_filterMap, Option.map_eq_some_iff]
    exact ⟨th, hth, κ, hk, rfl⟩
  · intro y hy _
    simp only [Sys.cands, List.mem_filterMap, Option.map_eq_some_iff] at hy
    obtain ⟨z, hz, k, hzk, rfl⟩ := hy
    exact hmin z hz k hzk

section
variable {p q : Per} {S : Store Val}

/-- The two sessions partway through. -/
structure Both (p q : Per) (S : Store Val) (s a : Sys Val Cfg) (ps : Pairs) (ts : List (Thread Val Cfg × Thread Val Cfg)) : Prop where
  langS : s.lang = eval exact
  langA : a.lang = eval exact
  winS  : 0 ≤ s.window
  winA  : 0 ≤ a.window
  store : Paired (flatTime p q S) s.store a.store ps
  left  : ts.map (·.1) = s.threads
  right : ts.map (·.2) = a.threads
  thr   : ∀ t ∈ ts, Thr p q S ps t.1 t.2

variable (M : Tempos p S)
include M

/-- What a thread has seen stays right when another thread writes. -/
theorem Thr.grow {ps : Pairs} {x y : Thread Val Cfg} (R : Thr p q S ps x y) {z : Entry Val × Entry Val}
    (hz : SameKey (flatTime p q S) z.1.key z.2.key) (h : z.1.key.step.thread = x.path → x.status = .running) : Thr p q S (ps ++ [z]) x y := by
  refine { R with at_ := ?_ }
  have marks : Marks ps x y → Marks (ps ++ [z]) x y := fun ⟨h1, hs, h2, h3⟩ =>
    ⟨h1, hs, fun w hw => List.mem_append_left _ (h2 w hw), h3⟩
  cases R.at_ with
  | level a b c d e l m g =>
    refine .level a b c d e ?_ (marks m) g
    rcases l with l | ⟨w, hw, h1⟩
    · exact Or.inl l
    · exact Or.inr ⟨w, List.mem_append_left _ hw, h1⟩
  | waits as since since' rest a b c d e g l m =>
    obtain ⟨h1, h2, h3⟩ := l
    refine .waits as since since' rest a b c d e g ⟨h1, h2, fun w hw => ?_⟩ (marks m)
    rcases List.mem_append.mp hw with hw | hw
    · exact h3 w hw
    · rw [List.mem_singleton.mp hw]
      refine SameKey.cmp (fun a b => M.lt a b) hz h1 fun ht => ?_
      rw [h (ht.trans h2)] at a; cases a
  | asleep b rest since' a b' c d e g l m => exact .asleep b rest since' a b' c d e g l m
  | over a b => exact .over a b

/-- One step of the moving session is one step of the steady one, or none. -/
theorem both_step {s a : Sys Val Cfg} {ps ts} {c c' : Option Key} (B : Both p q S s a ps ts) (K : Kept s c) (K' : Kept a c')
    {x : Thread Val Cfg} {κ : Key} (hn : s.next = some (x, κ)) (hsub : ∀ e ∈ (s.act x).store, e ∈ S)
    (hafter : ∀ e ∈ S, e ∈ (s.act x).store ∨ κ < e.key) :
    ∃ ps' ts', Both p q S (s.act x) a ps' ts' ∨
      ∃ y κ', a.next = some (y, κ') ∧ κ'.time = flatTime p q S κ.time ∧ Both p q S (s.act x) (a.act y) ps' ts' := by
  obtain ⟨hx, hk, hmin⟩ := Sys.next_spec hn
  obtain ⟨x', w, r, ch, he⟩ := Thread.effect_isSome (lang := s.lang) (W := s.window) hk
  have Sp := Thread.effect_spec hk he (K.placed x hx)
  have hst : (s.act x).store = s.store ++ w.toList := by simp only [Sys.act, he]
  have hths : (s.act x).threads = (s.threads.map fun z => if z.path = x.path then x' else z) ++ ch.toList := by simp only [Sys.act, he]
  rw [hst] at hsub
  simp only [hst] at hafter
  have hcut : ∀ e ∈ S, e ∈ s.store ∨ κ ≤ e.key := fun e hes => by
    rcases hafter e hes with h | h
    · rcases List.mem_append.mp h with h | h
      · exact Or.inl h
      · right
        cases hw : w with
        | none => simp [hw] at h
        | some w₀ => simp [hw] at h; subst h; exact (Sp.write e hw).1
    · exact Or.inr (Key.le_of_lt h)
  have N : Now S s.store x κ w := ⟨K.keys, fun e hes => K.fresh e hes x hx, fun e hes => hsub e (List.mem_append_left _ hes), hcut, hafter, K.placed x hx⟩
  obtain ⟨⟨x₀, y⟩, ht, hx₀⟩ := List.mem_map.mp (B.left ▸ hx)
  simp only at hx₀; subst hx₀
  have R := B.thr _ ht
  simp only at R
  have hy : y ∈ a.threads := B.right ▸ List.mem_map.mpr ⟨_, ht, rfl⟩
  -- the pair with that path is that thread
  have only : ∀ t ∈ ts, t.1.path = x₀.path → t.1 = x₀ ∧ t.2 = y := fun t ht' hp => by
    have h1 : t.1 ∈ s.threads := B.left ▸ List.mem_map.mpr ⟨t, ht', rfl⟩
    have h2 : t.2 ∈ a.threads := B.right ▸ List.mem_map.mpr ⟨t, ht', rfl⟩
    exact ⟨path_inj K.paths h1 hx hp, path_inj K'.paths h2 hy (by rw [(B.thr t ht').path, R.path, hp])⟩
  have he' : x₀.effect (eval exact) s.store s.window = some (x', w, r, ch) := B.langS ▸ he
  have fy : ∀ e ∈ a.store, e.key.step.thread = y.path → e.key.step.n < y.n := fun e hea => K'.fresh e hea y hy
  have one : (w = none ∧ ch = none ∧ Thr p q S ps x' y) ∨ Moves p q S ps a.store a.window y κ x' w ch := by
    cases R.at_ with
    | level h1 h2 h3 h4 h5 h6 hm h7 =>
      have hκ : κ = x₀.key := by simp only [Thread.nextKey, h1, Option.some.injEq] at hk; exact hk.symm
      subst hκ
      exact Or.inr (one_level M B.winS B.winA B.store R he' N fy h1 h2 h3 h4 h5 h6 hm h7)
    | waits as since since' rest h1 h2 h3 h4 h5 h6 h7 h8 =>
      exact Or.inr (one_waits M B.store R hk he' h1 h2 h3 h4 h5 h6 h7 h8 ((K.placed x₀ hx).wait as since h1).1 ((K'.placed y hy).wait as since' h2).1)
    | asleep b rest since' h1 h2 h3 h4 h5 h6 h7 h8 => exact one_asleep M B.winS B.store R hk he' N h1 h2 h3 h4 h5 h6 h7 h8
    | over h1 h2 => simp [Thread.nextKey, h1] at hk
  rcases one with ⟨rfl, rfl, R'⟩ | ⟨κ', y', w', r', ch', hky, hκ, hey, R', hkid, hwr⟩
  · -- a tempo change sent a sleeper round again
    refine ⟨ps, ts.map fun t => if t.1.path = x₀.path then (x', t.2) else t, Or.inl
      ⟨(Sys.act_lang s x₀).1.trans B.langS, B.langA, by rw [(Sys.act_lang s x₀).2]; exact B.winS, B.winA, by rw [hst]; simpa using B.store, ?_, ?_, ?_⟩⟩
    · rw [hths, ← B.left, List.map_map, List.map_map]
      simp only [Option.toList_none, List.append_nil]
      apply List.map_congr_left
      intro t _; simp only [Function.comp]; split <;> rfl
    · rw [← B.right, List.map_map]
      apply List.map_congr_left
      intro t _; simp only [Function.comp]; split <;> rfl
    · intro t ht'
      obtain ⟨t₀, h1, rfl⟩ := List.mem_map.mp ht'
      split
      · rename_i hp; rw [(only t₀ h1 hp).2]; exact R'
      · exact B.thr t₀ h1
  · -- both sessions take the step
    have hnA : a.next = some (y, κ') := by
      refine next_of_least K'.paths hy hky ?_
      intro z hz k' hk'
      obtain ⟨t, ht', rfl⟩ := List.mem_map.mp (B.right ▸ hz)
      have ht1 : t.1 ∈ s.threads := B.left ▸ List.mem_map.mpr ⟨t, ht', rfl⟩
      by_cases hp : t.1.path = x₀.path
      · rw [(only t ht' hp).2, hky] at hk'; cases hk'; exact Key.lt_irrefl _
      obtain ⟨k, hzk, h⟩ := other M B.store (B.thr t ht') (T := κ.time) (fun k hzk => Key.time_le_of_le (hmin t.1 ht1 k hzk))
        (fun e hes _ => (hcut e hes).imp id Key.time_le_of_le) k' hk'
      rcases h with h | h
      · have hcmp := SameKey.cmp (fun a b => M.lt a b) h hκ (fun hth => by
          exfalso; apply hp
          rw [Thread.nextKey_step hzk, Thread.nextKey_step hk] at hth; exact hth)
        rw [← cmp_lt hcmp]
        exact Key.not_lt.mpr (hmin t.1 ht1 k hzk)
      · intro hlt
        have := Key.time_le_of_lt hlt
        rw [hκ.time] at this
        exact Time.not_lt.mpr this h
    have hstA : (a.act y).store = a.store ++ w'.toList := by simp only [Sys.act, B.langA, hey]
    have hthsA : (a.act y).threads = (a.threads.map fun z => if z.path = y.path then y' else z) ++ ch'.toList := by
      simp only [Sys.act, B.langA, hey]
    -- the entry it wrote, if any, in both stores
    have grown : ∃ ps', Paired (flatTime p q S) (s.act x₀).store (a.act y).store ps' ∧ Thr p q S ps' x' y' ∧
        (∀ t ∈ ts, t.1.path ≠ x₀.path → Thr p q S ps' t.1 t.2) ∧ (ch ≠ none → ps' = ps) := by
      rw [hst, hstA]
      rcases hwr with ⟨rfl, h⟩ | ⟨e, e', rfl, rfl, h1, h2, h3, h4, h5, h6⟩
      · refine ⟨ps, ?_, R', fun t ht' _ => B.thr t ht', fun _ => rfl⟩
        cases hw : w with
        | none => simpa using B.store
        | some e => simpa using B.store.grow_tempo (h e hw)
      · refine ⟨ps ++ [(e, e')], by simpa using B.store.grow h1 h2 h3 h4 h5, R'.grow M h4 fun _ => h6, fun t ht' hp => (B.thr t ht').grow M h4 ?_, ?_⟩
        · intro h; exact absurd (h.symm.trans (Sp.write e rfl).2.1) hp
        · intro h
          cases hc : ch with
          | none => exact absurd hc h
          | some c => have := (Sp.child c hc).2.2.2.2.2.2; cases this
    obtain ⟨ps', hP, hR', hO, hC⟩ := grown
    have kids : ∃ ks : List (Thread Val Cfg × Thread Val Cfg), ks.map (·.1) = ch.toList ∧ ks.map (·.2) = ch'.toList ∧ ∀ t ∈ ks, Thr p q S ps' t.1 t.2 := by
      rcases hkid with ⟨rfl, rfl⟩ | ⟨c₁, c₂, rfl, rfl, h⟩
      · exact ⟨[], rfl, rfl, by simp⟩
      · refine ⟨[(c₁, c₂)], rfl, rfl, ?_⟩
        rw [hC (by simp)]
        intro t ht'; rw [List.mem_singleton.mp ht']; exact h
    obtain ⟨ks, hk1, hk2, hk3⟩ := kids
    refine ⟨ps', (ts.map fun t => if t.1.path = x₀.path then (x', y') else t) ++ ks, Or.inr ⟨y, κ', hnA, hκ.time,
      (Sys.act_lang s x₀).1.trans B.langS, (Sys.act_lang a y).1.trans B.langA, by rw [(Sys.act_lang s x₀).2]; exact B.winS,
      by rw [(Sys.act_lang a y).2]; exact B.winA, hP, ?_, ?_, ?_⟩⟩
    · rw [hths, ← B.left, List.map_append, List.map_map, List.map_map, hk1]
      congr 1
      apply List.map_congr_left
      intro t _; simp only [Function.comp]; split <;> rfl
    · rw [hthsA, ← B.right, List.map_append, List.map_map, List.map_map, hk2]
      congr 1
      apply List.map_congr_left
      intro t ht'; simp only [Function.comp, (B.thr t ht').path, R.path]; split <;> rfl
    · intro t ht'
      rcases List.mem_append.mp ht' with h | h
      · obtain ⟨t₀, h1, rfl⟩ := List.mem_map.mp h
        split
        · exact hR'
        · rename_i hp; exact hO t₀ h1 hp
      · exact hk3 t h

theorem both_run {upTo : Time} {s s' : Sys Val Cfg} (hr : RunsTo upTo s s') (hS : s'.store = S) :
    ∀ {a : Sys Val Cfg} {ps ts} {c c' : Option Key}, Both p q S s a ps ts → Kept s c → Kept a c' →
      ∃ a' ps' ts', RunsTo (flatTime p q S upTo) a a' ∧ Both p q S s' a' ps' ts' := by
  induction hr with
  | @done s hd =>
    intro a ps ts c c' B K K'
    refine ⟨a, ps, ts, .done ?_, B⟩
    rw [Sys.step?_eq_none] at hd ⊢
    intro z hz k' hk'
    obtain ⟨t, ht', rfl⟩ := List.mem_map.mp (B.right ▸ hz)
    have ht1 : t.1 ∈ s.threads := B.left ▸ List.mem_map.mpr ⟨t, ht', rfl⟩
    obtain ⟨k, hzk, h⟩ := other M B.store (B.thr t ht') (T := upTo) (hd t.1 ht1) (fun e hes _ => Or.inl (hS ▸ hes)) k' hk'
    rcases h with h | h
    · rw [h.time]; exact (level_le M.smooth).mpr (hd t.1 ht1 k hzk)
    · exact Time.le_of_lt h
  | @step s s₁ s₂ hs hrest ih =>
    intro a ps ts c c' B K K'
    obtain ⟨x, κ, hn, hκ, rfl⟩ := Sys.step?_eq_some hs
    obtain ⟨ks, hrun⟩ := hrest.run
    have K₁ := K.step hn
    have hafter : ∀ e ∈ S, e ∈ (s.act x).store ∨ κ < e.key := fun e he =>
      (Run.later hrun K₁ e (hS ▸ he)).imp id fun h => h κ rfl
    have hsub : ∀ e ∈ (s.act x).store, e ∈ S := fun e he => hS ▸ (Run.store_grows hrun).1 e he
    obtain ⟨ps₁, ts₁, h | ⟨y, κ', hnA, hκ', B'⟩⟩ := both_step M B K K' hn hsub hafter
    · exact ih hS h K₁ K'
    · obtain ⟨a', ps', ts', h1, h2⟩ := ih hS B' K₁ (K'.step hnA)
      exact ⟨a', ps', ts', .step (Sys.step?_of_next hnA (by rw [hκ']; exact (M.lt _ _).mpr hκ)) h1, h2⟩
end

end Tempo
