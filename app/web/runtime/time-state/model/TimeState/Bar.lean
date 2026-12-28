-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Daw

/-
# A DAW's bars, and its playhead

A DAW counts beats too, and `link` waits for one of its bar lines. Its playhead
can jump at any moment: someone clicks in the song, or a loop comes round. Our
count never jumps. How far the DAW's is ahead of ours is an entry in Time State
of its own, `/link/bar`, and a jump changes that and nothing else.

`playhead_moves_nobody`: where no program uses `link` or `set_link_bpm!`, a DAW
can jump about as it likes. Every thread does exactly the same things at exactly
the same times.

`link_lands`: `link` ends on a bar line of the DAW's, as the DAW is at that
moment, on the first there was. If the playhead jumps or the tempo changes while
it waits, it looks again.

`loops_of_whole_bars`: a DAW going round a loop of whole bars moves no bar line.

`always_the_daws`: a DAW says only where it is and how fast. `heed` works out
from that whether its playhead jumped or its tempo moved, and our count and the
entry together give its beat from then on.
-/

set_option linter.unusedVariables false
set_option linter.unusedSectionVars false
set_option linter.unusedSimpArgs false
set_option linter.deprecated false

open Store

/-! ## Entries nobody reads -/

variable {V P : Type}

/-- The store without what is at `a`. -/
def Store.without (s : Store V) (a : Addr) : Store V := s.filter fun e => decide (e.addr ≠ a)

theorem best_filter {α : Type} {b : α → α → Prop} [DecidableRel b] {Q : α → Prop} [DecidablePred Q] (f : α → Bool)
    (h : ∀ x, Q x → f x = true) (l : List α) : best b Q (l.filter f) = best b Q l := by
  unfold best
  suffices H : ∀ init : Option α, (l.filter f).foldl (fun b₀ x => if Q x then pick b b₀ x else b₀) init =
      l.foldl (fun b₀ x => if Q x then pick b b₀ x else b₀) init from H none
  induction l with
  | nil => intro init; rfl
  | cons x l ih =>
    intro init
    simp only [List.filter_cons]
    by_cases hf : f x = true
    · simp only [hf, if_true, List.foldl_cons]; exact ih _
    · have hq : ¬ Q x := fun hq => hf (h x hq)
      simp only [hf, if_false, List.foldl_cons, hq, Bool.false_eq_true]
      exact ih _

section Unread
variable {a : Addr} {as : List Addr}

theorem Store.get_without {look : Look V} (s : Store V) (h : look.addr a ≠ true) (k : Key) : (s.without a).get look k = s.get look k := by
  have hp : ∀ e : Entry V, look.Sees k e → (look.Passes (s.without a) k e ↔ look.Passes s k e) := fun e he =>
    Look.passes_congr fun x hx _ => by
      have : x.addr ≠ a := fun hxa => h (by rw [← hxa, hx]; exact he.1)
      simp [Store.without, this]
  unfold Store.get
  rw [best_congr_pred (Q := fun e => (look.Sees k e ∧ look.Passes s k e) ∧ e.key < k)
    fun e _ => and_congr_left fun _ => and_congr_right (hp e)]
  exact best_filter _ (fun x hx => decide_eq_true fun he : x.addr = a => h (he ▸ hx.1.1.1)) s

theorem Store.sync_without {as : Want V} (s : Store V) (h : ¬ as.pat.At a) (k : Key) : (s.without a).sync as k = s.sync as k :=
  best_filter _ (fun x hx => decide_eq_true fun he : x.addr = a => h (he ▸ hx.1.1.1)) s

theorem Store.missed_without {as : Want V} (s : Store V) (h : ¬ as.pat.At a) (hd : List Key) (k : Key) :
    (s.without a).missed as hd k = s.missed as hd k :=
  best_filter _ (fun x hx => decide_eq_true fun he : x.addr = a => h (he ▸ hx.1.1.1.1)) s

theorem Store.cueBy_without {as : Want V} (s : Store V) (h : ¬ as.pat.At a) (k : Key) (t : Time) : (s.without a).cueBy as k t = s.cueBy as k t := by
  unfold Store.cueBy; rw [s.sync_without h]

/-- What an action reads is not at `a`. -/
def Act.Leaves (a : Addr) : Act V P → Prop
  | .get ask _ => ask.addr a ≠ true
  | .sync as => ¬ as.At a
  | .syncTill as _ => ¬ as.At a
  | _ => True

/-- No program here ever reads `a`. -/
structure Ignores (lang : List Nat → P → Seen V → Act V P) (a : Addr) (Good : P → Prop) : Prop where
  act   : ∀ path p sn, Good p → (lang path p sn).Leaves a
  child : ∀ path p sn q, Good p → lang path p sn = .spawn q → Good q.prog

/-- Nor is it waiting there. -/
structure Thread.Clear (a : Addr) (Good : P → Prop) (th : Thread V P) : Prop where
  good  : Good th.prog
  wait  : ∀ as since, th.status = .waiting as since → ¬ as.pat.At a
  waitT : ∀ as since till, th.status = .waitingTill as since till → ¬ as.pat.At a

variable {Good : P → Prop} {lang : List Nat → P → Seen V → Act V P}

theorem Thread.Clear.nextKey {th : Thread V P} (h : th.Clear a Good) (s : Store V) : th.nextKey (s.without a) = th.nextKey s := by
  unfold Thread.nextKey
  cases hs : th.status with
  | waiting as since => simp only [s.sync_without (h.wait as since hs)]
  | waitingTill as since till => simp only [s.cueBy_without (h.waitT as since till hs)]
  | _ => rfl

theorem Thread.Clear.effect (H : Ignores lang a Good) {th : Thread V P} (h : th.Clear a Good) (s : Store V) (W : Rat) :
    th.effect lang (s.without a) W = th.effect lang s W ∧
    ∀ th' w r ch, th.effect lang s W = some (th', w, r, ch) → th'.Clear a Good ∧ ∀ c, ch = some c → c.Clear a Good := by
  have ha := H.act th.path th.prog th.seen h.good
  have hg := h.good
  unfold Thread.effect
  cases hs : th.status with
  | waiting as since =>
    simp only [s.sync_without (h.wait as since hs), true_and, Option.map_eq_some_iff]
    rintro th' w r ch ⟨_, _, he⟩
    cases he; exact ⟨⟨hg, by simp, by simp⟩, by simp⟩
  | waitingTill as since till =>
    simp only [s.cueBy_without (h.waitT as since till hs), true_and]
    intro th' w r ch he
    split at he <;> cases he <;> exact ⟨⟨hg, by simp, by simp⟩, by simp⟩
  | running =>
    simp only
    cases hc : lang th.path th.prog th.seen with
    | set b v d => refine ⟨rfl, fun th' w r ch he => ?_⟩; cases he; exact ⟨⟨hg, by simp [hs], by simp [hs]⟩, by simp⟩
    | get as back =>
      rw [hc] at ha
      simp only [s.get_without (look := th.look W as) ha, true_and]
      intro th' w r ch he
      split at he <;> cases he
      · exact ⟨⟨hg, by simp [hs], by simp [hs]⟩, by simp⟩
      · exact ⟨⟨hg, by simp, by simp⟩, by simp⟩
    | sync as =>
      rw [hc] at ha
      simp only [s.missed_without (as := th.want as) ha, true_and]
      intro th' w r ch he
      split at he <;> cases he
      · exact ⟨⟨hg, by simp [hs], by simp [hs]⟩, by simp⟩
      · refine ⟨⟨hg, fun as' since e => ?_, by simp⟩, by simp⟩
        simp only [Status.waiting.injEq] at e; rw [← e.1]; exact ha
    | syncTill as till =>
      rw [hc] at ha
      refine ⟨rfl, fun th' w r ch he => ?_⟩
      simp only at he
      split at he <;> cases he
      · exact ⟨⟨hg, by simp [hs], by simp [hs]⟩, by simp⟩
      · refine ⟨⟨hg, by simp, fun as' since till' e => ?_⟩, by simp⟩
        simp only [Status.waitingTill.injEq] at e; rw [← e.1]; exact ha
    | sleep d => refine ⟨rfl, fun th' w r ch he => ?_⟩; cases he; exact ⟨⟨hg, by simp [hs], by simp [hs]⟩, by simp⟩
    | spawn q =>
      refine ⟨rfl, fun th' w r ch he => ?_⟩
      cases he
      refine ⟨⟨hg, by simp [hs], by simp [hs]⟩, fun c hc' => ?_⟩
      cases hc'
      exact ⟨H.child _ _ _ _ hg hc, by simp [Thread.child], by simp [Thread.child]⟩
    | stop => refine ⟨rfl, fun th' w r ch he => ?_⟩; cases he; exact ⟨⟨hg, by simp, by simp⟩, by simp⟩
  | stopped => exact ⟨rfl, by simp⟩
  | failed => exact ⟨rfl, by simp⟩

/-- The same session, but for what is at `a`. -/
structure Sys.But (a : Addr) (s s' : Sys V P) : Prop where
  lang    : s'.lang = s.lang
  threads : s'.threads = s.threads
  window  : s'.window = s.window
  reads   : s'.reads = s.reads
  store   : s'.store.without a = s.store.without a

theorem filterMap_same {α β : Type} {f g : α → Option β} : ∀ {l : List α}, (∀ x ∈ l, f x = g x) → l.filterMap f = l.filterMap g
  | [], _ => rfl
  | x :: l, h => by
    rw [List.filterMap_cons, List.filterMap_cons, h x List.mem_cons_self, filterMap_same fun y hy => h y (List.mem_cons_of_mem _ hy)]

theorem Sys.But.next {s s' : Sys V P} (B : s.But a s') (h : ∀ th ∈ s.threads, th.Clear a Good) : s'.next = s.next := by
  have : s'.cands = s.cands := by
    unfold Sys.cands
    rw [B.threads]
    exact filterMap_same fun th hth => by
      rw [← (h th hth).nextKey s'.store, B.store, (h th hth).nextKey]
  unfold Sys.next; rw [this]

theorem Sys.But.act {s s' : Sys V P} (B : s.But a s') (H : Ignores s.lang a Good) (h : ∀ th ∈ s.threads, th.Clear a Good)
    {th : Thread V P} (hth : th ∈ s.threads) : (s.act th).But a (s'.act th) ∧ ∀ x ∈ (s.act th).threads, x.Clear a Good := by
  have C := h th hth
  have he : th.effect s'.lang s'.store s'.window = th.effect s.lang s.store s.window := by
    rw [B.lang, B.window, ← (C.effect H s'.store s.window).1, B.store, (C.effect H s.store s.window).1]
  have hnew := (C.effect H s.store s.window).2
  unfold Sys.act
  rw [he]
  cases hf : th.effect s.lang s.store s.window with
  | none => exact ⟨B, h⟩
  | some x =>
    obtain ⟨t, w, r, ch⟩ := x
    obtain ⟨h1, h2⟩ := hnew t w r ch hf
    refine ⟨⟨B.lang, by simp only [B.threads], B.window, by simp only [B.reads], ?_⟩, fun x hx => ?_⟩
    · have := B.store
      simp only [Store.without, List.filter_append] at this ⊢
      rw [this]
    · rcases Sys.mem_after x hx with rfl | ⟨hx, _⟩ | hc
      · exact h1
      · exact h x hx
      · exact h2 x hc

/-- **Entries nobody reads change nothing.** Two sessions that differ only in
what is at `a`, where no program reads `a`: every thread does the same, at the
same times, and everything else in Time State is the same. -/
theorem unread {upTo : Time} (n : Nat) : ∀ {s s' : Sys V P}, s.But a s' → Ignores s.lang a Good → (∀ th ∈ s.threads, th.Clear a Good) →
    (s.runFor upTo n).But a (s'.runFor upTo n) := by
  induction n with
  | zero => intro s s' B _ _; exact B
  | succ n ih =>
    intro s s' B H h
    simp only [Sys.runFor, Sys.step?, B.next h]
    cases hn : s.next with
    | none => exact B
    | some x =>
      obtain ⟨th, k⟩ := x
      simp only
      by_cases hk : k.time < upTo
      · simp only [if_pos hk]
        obtain ⟨h1, h2⟩ := B.act H h (Sys.next_spec hn).1
        exact ih h1 ((Sys.act_lang s th).1 ▸ H) h2
      · simp only [if_neg hk]; exact B

end Unread

namespace Tempo

/-! ## A playhead that jumps moves nobody -/

/-- A program with no `link` or `set_link_bpm!`, and that doesn't read
`/link/bar` itself. -/
def Barless : List Instr → Prop
  | [] => True
  | .get as :: is => barAddr ∉ as ∧ Barless is
  | .sync as :: is => barAddr ∉ as ∧ Barless is
  | .inThread body :: is => Barless body ∧ Barless is
  | .link .. :: _ | .setLinkBpm _ :: _ | .seek .. :: _ | .land .. :: _ | .again .. :: _ => False
  | .linkSync .. :: _ | .awaitPlay .. :: _ | .reckon .. :: _ | .seekPlaying .. :: _ | .landPlaying .. :: _ => False
  | _ :: is => Barless is

theorem Barless.step {h : Rat → Rat} {c : Cfg} (hc : Barless c.todo) (o : Option (Entry Val)) : Barless (c.step h o).todo := by
  obtain ⟨⟨now, beat, own, lead, first⟩, todo⟩ := c
  cases todo with
  | nil => exact hc
  | cons i is => cases i <;> cases own <;> cases o <;> simp_all [Cfg.step, Barless]

theorem Barless.walk {h : Rat → Rat} {c : Cfg} (hc : Barless c.todo) (sn : Seen Val) : Barless (c.walk h sn).todo := by
  induction sn generalizing c with
  | nil => exact hc
  | cons o sn ih => exact ih (hc.step o)

theorem barless_ignores (h : Rat → Rat) : Ignores (eval h) barAddr (fun c => Barless c.todo) where
  act path c sn hc := by
    have := hc.walk (h := h) sn
    show ((c.walk h sn).act h).Leaves barAddr
    generalize c.walk h sn = d at this
    obtain ⟨⟨now, beat, own, lead, first⟩, todo⟩ := d
    have h1 : barAddr ∉ [tempoAddr] := by decide
    have h2 : barAddr ∉ [warpAddr] := by decide
    cases todo with
    | nil => trivial
    | cons i is => cases i <;> cases own <;> first
        | trivial
        | (simp only [Barless] at this; done)
        | (simp only [Cfg.act, Act.Leaves, Pat.at_any]; first | exact h1 | exact h2)
        | (show ¬ decide _ = true; rw [decide_eq_true_eq]; exact h2)
        | (show ¬ decide _ = true; rw [decide_eq_true_eq]; decide)
        | (show ¬ Pat.At (Pat.any _) _; rw [Pat.at_any]; first | exact h1 | decide)
        | (simp only [Barless] at this; show ¬ decide _ = true; rw [decide_eq_true_eq]; exact this.1)
  child path c sn q hc hq := by
    have := hc.walk (h := h) sn
    change (c.walk h sn).act h = .spawn q at hq
    generalize c.walk h sn = d at this hq
    obtain ⟨⟨now, beat, own, lead, first⟩, todo⟩ := d
    cases todo with
    | nil => cases hq
    | cons i is => cases i <;> cases own <;> cases hq <;> (simp only [Barless] at this; exact this.1)

/-- **A jumping playhead moves nobody.** Where no program uses `link` or
`set_link_bpm!`, whatever a DAW's playhead does, every thread does the same at
the same times. It holds however numbers are rounded. -/
theorem playhead_moves_nobody {h : Rat → Rat} {s s' : Sys Val Cfg} (B : s.But barAddr s') (hl : s.lang = eval h)
    (hp : ∀ th ∈ s.threads, th.status = .running ∧ Barless th.prog.todo) (upTo : Time) (n : Nat) :
    (s'.runFor upTo n).threads = (s.runFor upTo n).threads ∧
      (s'.runFor upTo n).store.without barAddr = (s.runFor upTo n).store.without barAddr := by
  have := unread (upTo := upTo) n B (hl ▸ barless_ignores h) fun th hth =>
    ⟨(hp th hth).2, by simp [(hp th hth).1], by simp [(hp th hth).1]⟩
  exact ⟨this.threads, this.store⟩

/-! ## The bar line `link` picks -/

section
variable {q ph s b : Rat}

/-- It is one of the DAW's. -/
theorem barFrom_on : ∃ n : Int, barFrom exact q ph s b + s = ph + n * q :=
  ⟨((b - near - (ph - s)) / q).ceil, by simp only [barFrom, exact]; time_arith⟩

theorem le_mul_of_div_le {x y : Rat} (hq : 0 < q) (h : x / q ≤ y) : x ≤ y * q := by
  have := Rat.mul_le_mul_of_nonneg_right h (Time.le_of_lt hq)
  rwa [Rat.div_mul_cancel (by time_arith)] at this
theorem div_le_of_le_mul {x y : Rat} (hq : 0 < q) (h : x ≤ y * q) : x / q ≤ y := by
  refine Rat.le_of_mul_le_mul_right ?_ hq
  rwa [Rat.div_mul_cancel (by time_arith)]

/-- It isn't behind the thread, by more than `near`. -/
theorem barFrom_ge (hq : 0 < q) : b - near ≤ barFrom exact q ph s b := by
  have := le_mul_of_div_le hq (Rat.le_ceil (x := (b - near - (ph - s)) / q))
  simp only [barFrom, exact]; time_arith

/-- And it is the first of them. -/
theorem barFrom_first (hq : 0 < q) (n : Int) (h : b - near ≤ ph + n * q - s) : barFrom exact q ph s b ≤ ph + n * q - s := by
  have h1 : ((b - near - (ph - s)) / q).ceil ≤ n := Rat.ceil_le_iff.mpr (div_le_of_le_mul hq (by time_arith))
  have h2 := Rat.mul_le_mul_of_nonneg_right (Rat.intCast_le_intCast.mpr h1) (Time.le_of_lt hq)
  simp only [barFrom, exact]; time_arith

/-- **Loops of whole bars move no bar line.** -/
theorem loops_of_whole_bars (hq : 0 < q) (k : Int) : barFrom exact q ph (s + k * q) b = barFrom exact q ph s b := by
  have e : (b - near - (ph - (s + k * q))) / q = (b - near - (ph - s)) / q + k := by
    have hq' : q * q⁻¹ = 1 := Rat.mul_inv_cancel _ (by time_arith)
    rw [Rat.div_def, Rat.div_def]
    generalize q⁻¹ = r at hq'
    grind
  simp only [barFrom, exact, e, Rat.ceil_add_intCast, Rat.intCast_add]
  time_arith
end

/-! ## `link` lands on a bar line of the DAW's, as it is by then -/

/-- One look: some reads, then a wait for a time worked out from them, or for any
of it to change. If it wasn't cut short, what it read is what holds all the way
to when it wakes. -/
theorem _root_.looks_land {lang : List Nat → P → Seen V → Act V P} {S : Store V} {W : Rat} (hu : KeysUnique S) (hW : 0 ≤ W)
    {th th' : Thread V P} {m : Nat} {asks : Nat → List Addr} {C : List Addr} {due : Time} (hal : Alone lang S W th th')
    (hrun : th.status = .running) (hrun' : th'.status = .running)
    (hC : ∀ i, i < m → ∀ x ∈ asks i, x ∈ C)
    {sn : Seen V} (h1 : ∀ i, i < m → lang th.path th.prog (th.seen ++ sn.take i) = .get (asks i) 0)
    (h2 : lang th.path th.prog (th.seen ++ sn) = .syncTill C due) (hlen : sn.length = m) (hseen : th'.seen = th.seen ++ (sn ++ [none]))
    (hlast : ∀ k, th.last = some k → k.time = th.time ∧ k < th.key)
    (hown : ∀ e ∈ S, e.addr ∈ C → e.key.step.thread = th.path → e.key.step.n < th.n ∨ th'.n ≤ e.key.step.n) :
    th'.time = (if due ≤ th.time then th.time else due) ∧
      ∀ T, th.time < T → T ≤ th'.time → ∀ i (hi : i < sn.length), Into S (asks i) T sn[i] := by
  have key0 : ∀ x : Thread V P, x.getKey 0 = x.key := fun x => by
    simp only [Thread.getKey, Thread.key]; congr 1; time_arith
  -- the reads, one after another
  have reads : ∀ i, i ≤ m → Alone lang S W { th with seen := th.seen ++ sn.take i, n := th.n + i, status := .running } th' ∧
      ∀ j (hj : j < sn.length), j < i → S.get (asks j) ({ th with n := th.n + j } : Thread V P).key = sn[j] := by
    intro i
    induction i with
    | zero =>
      intro _
      refine ⟨?_, fun j _ h => absurd h (Nat.not_lt_zero _)⟩
      have : ({ th with seen := th.seen ++ sn.take 0, n := th.n + 0, status := .running } : Thread V P) = th := by
        cases th; simp only at hrun; subst hrun; simp
      rw [this]; exact hal
    | succ i ih =>
      intro hi
      have hi' : i < sn.length := by omega
      obtain ⟨hal, hb⟩ := ih (by omega)
      rcases hal.inv with h | ⟨_, _, _, _, he, hal⟩
      · have h := congrArg (fun x => x.seen.length) h
        simp only [hseen, List.length_append, List.length_take, List.length_cons, List.length_nil] at h; omega
      simp only [Thread.effect, Thread.look_any, h1 i (by omega), Rat.le_refl, hW, and_self, if_true,
        Option.some.injEq, Prod.mk.injEq] at he
      obtain ⟨rfl, _⟩ := he
      rw [key0] at hal
      have hg : S.get (asks i) ({ th with n := th.n + i } : Thread V P).key = sn[i] := by
        obtain ⟨r, hr⟩ := hal.seen.2.2
        rw [hseen] at hr
        simp only [List.append_assoc, List.append_cancel_left_eq] at hr
        have h3 := congrArg (fun l => l[i]?) hr
        simp only [List.getElem?_append, List.length_take, Nat.min_eq_left (Nat.le_of_lt hi'), Nat.lt_irrefl, if_false, Nat.sub_self,
          List.cons_append, List.getElem?_cons_zero, hi', if_true, List.getElem?_eq_getElem hi'] at h3
        exact Option.some.inj h3
      have hg' : S.get (asks i) ({ th with seen := th.seen ++ sn.take i, n := th.n + i, status := .running } : Thread V P).key = sn[i] := hg
      rw [hg'] at hal
      refine ⟨?_, fun j hj hji => ?_⟩
      · rw [List.take_succ_eq_append_getElem hi', ← List.append_assoc]; exact hal
      · rcases Nat.lt_succ_iff_lt_or_eq.mp hji with h | rfl
        · exact hb j hj h
        · exact hg
  obtain ⟨hal, hread⟩ := reads m (Nat.le_refl _)
  rw [List.take_of_length_le (Nat.le_of_eq hlen)] at hal
  have hnm : th.n + m < th'.n := by
    cases hal with
    | refl => simp at hseen
    | step he hal =>
      have h4 := hal.n_le
      simp only [Thread.effect, h2] at he
      split at he <;> (simp only [Option.some.injEq, Prod.mk.injEq] at he; obtain ⟨rfl, _⟩ := he; simp only at h4; omega)
  -- a change the first read didn't see is still in front of the wait
  have hfront : ∀ e ∈ S, e.addr ∈ C → ¬ e.key < th.key →
      ({ th with seen := th.seen ++ sn, n := th.n + m, status := .running } : Thread V P).syncFrom < e.key := by
    intro e he hea hnlt
    have hle := Key.not_lt.mp hnlt
    cases hl : th.last with
    | some k => simp only [Thread.syncFrom, hl, Option.getD_some]; exact Key.lt_of_lt_of_le (hlast k hl).2 hle
    | none =>
      simp only [Thread.syncFrom, hl, Option.getD_none]
      have mine : ∀ i, i ≤ m → e.key ≠ ({ th with n := th.n + i } : Thread V P).key := fun i hi h => by
        have a1 : e.key.step.thread = th.path := by rw [h]; rfl
        have a2 : e.key.step.n = th.n + i := by rw [h]; rfl
        rcases hown e he hea a1 with h' | h' <;> omega
      have up : ∀ i, i ≤ m → ({ th with n := th.n + i } : Thread V P).key < e.key := by
        intro i
        induction i with
        | zero =>
          intro hi
          rcases Key.le_iff_lt_or_eq.mp hle with h | h
          · exact h
          · exact absurd h.symm (mine 0 hi)
        | succ i ih =>
          intro hi
          have h := ih (by omega)
          rcases Key.lt_trichotomy ({ th with n := th.n + (i + 1) } : Thread V P).key e.key with h' | h' | h'
          · exact h'
          · exact absurd h'.symm (mine (i + 1) hi)
          · exact (Key.no_gap h h').elim
      exact up m (Nat.le_refl _)
  -- the wait
  rcases hal.inv with h | ⟨_, _, _, _, he, hal⟩
  · rw [h] at hseen; have := congrArg List.length hseen; simp at this
  simp only [Thread.effect, h2] at he
  by_cases hdue : due ≤ th.time
  · simp only [if_pos hdue, Option.some.injEq, Prod.mk.injEq] at he
    obtain ⟨rfl, _⟩ := he
    rw [hal.same rfl hrun' (by rw [hseen, ← List.append_assoc]; exact Nat.le_refl _), if_pos hdue]
    exact ⟨rfl, fun T h1 h2 => absurd (Time.lt_of_lt_of_le h1 h2) (Time.lt_irrefl _)⟩
  · simp only [if_neg hdue, Option.some.injEq, Prod.mk.injEq] at he
    obtain ⟨rfl, _⟩ := he
    rcases hal.inv with h | ⟨_, _, _, _, he, hal⟩
    · rw [h] at hrun'; simp at hrun'
    simp only [Thread.effect] at he
    split at he
    · simp only [Option.some.injEq, Prod.mk.injEq] at he
      obtain ⟨rfl, _⟩ := he
      obtain ⟨r, hr⟩ := hal.seen.2.2
      rw [hseen] at hr
      simp at hr
    · rename_i ha
      simp only [Option.some.injEq, Prod.mk.injEq] at he
      obtain ⟨rfl, _⟩ := he
      rw [hal.same rfl hrun' (by rw [hseen, ← List.append_assoc]; exact Nat.le_refl _), if_neg hdue]
      refine ⟨rfl, fun T h1 h2 i hi => ?_⟩
      simp only at h2
      have quiet : ∀ e ∈ S, e.addr ∈ C → ¬ e.key < th.key → T ≤ e.key.time := by
        intro e he hea hnlt
        have hlt := hfront e he hea hnlt
        cases hy : S.sync C ({ th with seen := th.seen ++ sn, n := th.n + m, status := .running } : Thread V P).syncFrom with
        | none => exact absurd hlt (sync_any_none_iff.mp hy e he hea)
        | some b =>
          have h3 := cueBy_none ha b hy
          have h4 := Key.time_le_of_le ((sync_any_mem hy).2.2.2 e he hea hlt)
          time_arith
      -- newest before a key at this moment, and nothing since
      have hle : th.key ≤ ({ th with n := th.n + i } : Thread V P).key := by
        clear hi hread
        induction i with
        | zero => exact Key.le_refl _
        | succ i ih => exact Key.le_trans ih (Key.le_of_lt (Thread.lt_succ_key (th := ({ th with n := th.n + i } : Thread V P))))
      have ho := hread i hi (hlen ▸ hi)
      have hsub := hC i (hlen ▸ hi)
      generalize sn[i] = o at ho
      cases o with
      | none =>
        intro e he hea
        exact quiet e he (hsub _ hea) fun h => get_any_none_iff.mp ho e he hea (Key.lt_of_lt_of_le h hle)
      | some o =>
        obtain ⟨a1, a2, a3, a4⟩ := get_any_mem ho
        refine ⟨a1, a2, Time.lt_of_le_of_lt (Key.time_le_of_lt a3) h1, fun e he hea het => ?_⟩
        by_cases h : e.key < ({ th with n := th.n + i } : Thread V P).key
        · exact a4 e he hea h
        · exact absurd (quiet e he (hsub _ hea) fun h' => h (Key.lt_of_lt_of_le h' hle)) (Time.not_le.mpr het)

/-- With two reads, as `link` has. -/
theorem _root_.look_lands {lang : List Nat → P → Seen V → Act V P} {S : Store V} {W : Rat} (hu : KeysUnique S) (hW : 0 ≤ W)
    {th th' : Thread V P} {A B : List Addr} {due : Option (Entry V) → Option (Entry V) → Time} (hal : Alone lang S W th th')
    (hrun : th.status = .running) (hrun' : th'.status = .running)
    (h1 : lang th.path th.prog th.seen = .get A 0) (h2 : ∀ g, lang th.path th.prog (th.seen ++ [g]) = .get B 0)
    (h3 : ∀ g s, lang th.path th.prog (th.seen ++ [g] ++ [s]) = .syncTill (A ++ B) (due g s))
    {g s : Option (Entry V)} (hseen : th'.seen = th.seen ++ [g] ++ [s] ++ [none])
    (hlast : ∀ k, th.last = some k → k.time = th.time ∧ k < th.key)
    (hown : ∀ e ∈ S, e.addr ∈ A ++ B → e.key.step.thread = th.path → e.key.step.n < th.n ∨ th'.n ≤ e.key.step.n) :
    th'.time = (if due g s ≤ th.time then th.time else due g s) ∧
      ∀ T, th.time < T → T ≤ th'.time → Into S A T g ∧ Into S B T s := by
  obtain ⟨r1, r2⟩ := looks_land (m := 2) (asks := fun | 0 => A | _ => B) (due := due g s) (sn := [g, s])
    hu hW hal hrun hrun'
    (fun i hi x hx => match i, hi with
      | 0, _ => List.mem_append_left _ hx
      | 1, _ => List.mem_append_right _ hx)
    (fun i hi => match i, hi with
      | 0, _ => by simpa using h1
      | 1, _ => by simpa using h2 g)
    (by have := h3 g s; rwa [List.append_assoc] at this)
    rfl (by rw [hseen]; simp) hlast hown
  exact ⟨r1, fun T a b => ⟨r2 T a b 0 (by simp), r2 T a b 1 (by simp)⟩⟩

/-- The beat a `link` looks from, once it has read the tempo: the thread's own
on Link, and otherwise the session's now. -/
def Cfg.lookFrom (c : Cfg) (g : Option (Entry Val)) : Rat :=
  match c.todo, c.st.own with
  | .link _ _ :: _, none => c.st.beat
  | _, _ => beatAt c.st.first (linesOf g) (c.st.now + c.st.lead)

theorem look_step {c : Cfg} {q : Per} {ph : Rat} {rest : List Instr} (h : c.todo = .link q ph :: rest ∨ c.todo = .again q ph :: rest)
    (g : Option (Entry Val)) : c.step exact g = ⟨c.st, .seek q ph (c.lookFrom g) g :: rest⟩ := by
  obtain ⟨⟨now, beat, own, lead, first⟩, todo⟩ := c
  rcases h with h | h <;> (simp only at h; subst h; cases own <;> simp [Cfg.step, Cfg.lookFrom, exact])

/-- **`link` lands on the DAW's bar.** In any run, take a thread as it starts a
`link`, or as it looks again after a change, and take it once it has gone on.
It is on Link, and its beat is a bar line of the DAW's: the first since it
looked. If it waited, that is by the DAW's position and tempo as they are when
it wakes, out of every one in the finished Time State, and its sounds are heard
as that bar line is. -/
theorem link_lands {s₀ s₁ s₂ s₃ : Sys Val Cfg} {k₀ k₁ k₂ : List Key} (hw : s₀.WellFormed)
    (hr₀ : Run s₀ k₀ s₁) (hr₁ : Run s₁ k₁ s₂) (hr₂ : Run s₂ k₂ s₃) (hl : s₁.lang = eval exact)
    {th th' : Thread Val Cfg} {q : Per} {ph : Rat} {rest : List Instr} (hth : th ∈ s₁.threads) (hrun : th.status = .running)
    (htodo : (here th).todo = .link q ph :: rest ∨ (here th).todo = .again q ph :: rest)
    (hth' : th' ∈ s₂.threads) (hp : th'.path = th.path) (hrun' : th'.status = .running)
    {g s : Option (Entry Val)} (hseen : th'.seen = th.seen ++ [g] ++ [s] ++ [none]) :
    (here th').todo = rest ∧ (here th').st.own = none ∧
    (∃ n : Int, (here th').st.beat + shiftOf s = ph + n * q.q) ∧
    (∀ n : Int, (here th).lookFrom g - near ≤ ph + n * q.q - shiftOf s → (here th').st.beat ≤ ph + n * q.q - shiftOf s) ∧
    (th.time < th'.time → Into s₃.store [barAddr] th'.time s ∧ Into s₃.store [tempoAddr] th'.time g ∧
      th'.time + (here th).st.lead = timeAt (here th).st.first (linesOf g) (here th').st.beat) := by
  obtain ⟨⟨c₁, K₁⟩, _⟩ := hw.inv.run hr₀
  obtain ⟨⟨c₂, K₂⟩, _⟩ := K₁.run hr₁
  obtain ⟨⟨c₃, K₃⟩, _⟩ := K₂.run hr₂
  obtain ⟨hal, hwr⟩ := hr₁.alone K₁ (fun x hx => K₃.reads x (hr₂.reads_grow x hx)) th hth th' hth' hp
  have hW : 0 ≤ s₁.window := by rw [hr₀.store_grows.2.2]; exact hw.window
  have hprog : th'.prog = th.prog := hal.seen.2.1
  -- what it does at each step
  generalize hc : here th = c at *
  have w1 : ∀ o, th.prog.walk exact (th.seen ++ [o]) = c.step exact o := fun o => by rw [walk_snoc, ← hc]; rfl
  have w2 : ∀ o o', th.prog.walk exact (th.seen ++ [o] ++ [o']) = (c.step exact o).step exact o' := fun o o' => by rw [walk_snoc, w1]
  have w3 : here th' = ((c.step exact g).step exact s).step exact none := by
    show th'.prog.walk exact th'.seen = _
    rw [hprog, hseen, walk_snoc, w2]
  have a1 := look_step htodo
  have e1 : ∀ o, th.prog.walk exact (th.seen ++ [o]) = ⟨c.st, .seek q ph (c.lookFrom o) o :: rest⟩ := fun o => (w1 o).trans (a1 o)
  have e2 : ∀ o o', th.prog.walk exact (th.seen ++ [o] ++ [o']) =
      ⟨c.st, .land q ph (barFrom exact q.q ph (shiftOf o') (c.lookFrom o)) o :: rest⟩ := fun o o' => by rw [w2, a1]; rfl
  have l1 : eval exact th.path th.prog th.seen = .get [tempoAddr] 0 := by
    show (here th).act exact = _
    rw [hc]; rcases htodo with h | h <;> simp only [Cfg.act, h]
  have l2 : ∀ o, eval exact th.path th.prog (th.seen ++ [o]) = .get [barAddr] 0 := fun o => by
    show (th.prog.walk exact (th.seen ++ [o])).act exact = _; rw [e1]; rfl
  have l3 : ∀ o o', eval exact th.path th.prog (th.seen ++ [o] ++ [o']) =
      .syncTill ([tempoAddr] ++ [barAddr]) (due exact c.st.first c.st.lead (barFrom exact q.q ph (shiftOf o') (c.lookFrom o)) o) := fun o o' => by
    show (th.prog.walk exact (th.seen ++ [o] ++ [o'])).act exact = _; rw [e2]; rfl
  -- it wrote nothing on the way
  have hown : ∀ e ∈ s₃.store, e.addr ∈ [tempoAddr] ++ [barAddr] → e.key.step.thread = th.path → e.key.step.n < th.n ∨ th'.n ≤ e.key.step.n := by
    intro e he hea hpath
    obtain ⟨x', hx', hxp'⟩ := hr₂.still_there K₂ th' hth'
    rcases (hr₂.alone K₂ K₃.reads th' hth' x' hx' hxp').2 e he (hpath.trans hp.symm) with h | ⟨X, h1, _, _, _, h2⟩
    · rcases hwr e h hpath with h | ⟨X, hX1, hX2, hX3, ⟨a, v, d, hX4⟩, hX5⟩
      · exact Or.inl (K₁.fresh e h th hth hpath)
      · right
        obtain ⟨p1, p2, ⟨r, hr⟩⟩ := hX1.seen
        have p3 := hX2.seen.2.2
        rw [p1, p2, hl, ← hr] at hX4
        rw [← hr, hseen] at p3
        simp only [List.append_assoc, List.prefix_append_right_inj, List.cons_append, List.nil_append] at p3
        match r, p3 with
        | [], _ => rw [List.append_nil, l1] at hX4; cases hX4
        | [x], _ => rw [l2] at hX4; cases hX4
        | [x, y], _ =>
          rw [show th.seen ++ [x, y] = th.seen ++ [x] ++ [y] by simp, l3] at hX4; cases hX4
        | x :: y :: z :: r, p3 =>
          rw [hX2.same hX3 hrun' (by rw [← hr, hseen]; simp), hX5]; exact Nat.le_refl _
    · right; rw [h2]; exact h1.n_le
  rw [hl] at hal
  obtain ⟨htime, hinto⟩ := look_lands K₃.keys hW hal hrun hrun' l1 l2 l3 hseen
    (fun k hk => ⟨((K₁.placed th hth).last k hk).1, (K₁.placed th hth).last_lt hk⟩) hown
  have hq := q.pos
  rw [w3, a1]
  refine ⟨rfl, rfl, barFrom_on, fun n hn => barFrom_first hq n hn, fun hlt => ?_⟩
  obtain ⟨i1, i2⟩ := hinto th'.time hlt (Time.le_refl _)
  refine ⟨i2, i1, ?_⟩
  by_cases hd : due exact c.st.first c.st.lead (barFrom exact q.q ph (shiftOf s) (c.lookFrom g)) g ≤ th.time
  · rw [if_pos hd] at htime; rw [htime] at hlt; exact absurd hlt (Time.lt_irrefl _)
  · rw [if_neg hd] at htime
    rw [htime]
    show timeAt c.st.first (linesOf g) (barFrom exact q.q ph (shiftOf s) (c.lookFrom g)) - c.st.lead + c.st.lead = _
    exact Rat.sub_add_cancel

/-- The beat a `link_sync` looks from, once it has read whether the DAW plays, and
the tempo. If it started at this very moment, the beat it started on. -/
def Cfg.playFrom (c : Cfg) (first : Bool) (o g : Option (Entry Val)) : Rat :=
  match startedOf c.st.now o, first, c.st.own with
  | some b, _, _ => b
  | none, true, none => c.st.beat
  | none, _, _ => beatAt c.st.first (linesOf g) (c.st.now + c.st.lead)

theorem sync_step {c : Cfg} {q : Per} {ph : Rat} {first : Bool} {rest : List Instr} (h : c.todo = .linkSync q ph first :: rest)
    {o : Option (Entry Val)} (ho : stoppedOf o = false) :
    ∃ b, c.step exact o = ⟨c.st, .reckon q ph b :: rest⟩ ∧
      ∀ g, b.getD (exact (beatAt c.st.first (linesOf g) (c.st.now + c.st.lead))) = c.playFrom first o g := by
  simp only [Cfg.step, h, ho, Cfg.playFrom, Bool.false_eq_true, if_false]
  cases startedOf c.st.now o <;> cases first <;> cases c.st.own <;> exact ⟨_, rfl, fun _ => rfl⟩

/-- **`link_sync` starts with the DAW.** Take a thread as it looks for whether the
DAW plays (`first`: it has only now called `link_sync`), and as it goes on after,
not cut short. Then the DAW hadn't stopped: not when it looked, and if it waited
for the bar line, not by the time it wakes either. It is on the first of the DAW's
bar lines from where it looked, as `link_lands` has it: if the DAW started at that
very moment, from the beat it started on, so a bar line it started on counts. Its
time never goes back. -/
theorem link_sync_lands {s₀ s₁ s₂ s₃ : Sys Val Cfg} {k₀ k₁ k₂ : List Key} (hw : s₀.WellFormed)
    (hr₀ : Run s₀ k₀ s₁) (hr₁ : Run s₁ k₁ s₂) (hr₂ : Run s₂ k₂ s₃) (hl : s₁.lang = eval exact)
    {th th' : Thread Val Cfg} {q : Per} {ph : Rat} {first : Bool} {rest : List Instr} (hth : th ∈ s₁.threads) (hrun : th.status = .running)
    (htodo : (here th).todo = .linkSync q ph first :: rest)
    (hth' : th' ∈ s₂.threads) (hp : th'.path = th.path) (hrun' : th'.status = .running)
    {o g s : Option (Entry Val)} (hplays : stoppedOf o = false) (hseen : th'.seen = th.seen ++ ([o, g, s] ++ [none])) :
    (here th').todo = rest ∧ (here th').st.own = none ∧ th.time ≤ th'.time ∧
    (∃ n : Int, (here th').st.beat + shiftOf s = ph + n * q.q) ∧
    (∀ n : Int, (here th).playFrom first o g - near ≤ ph + n * q.q - shiftOf s → (here th').st.beat ≤ ph + n * q.q - shiftOf s) ∧
    (th.time < th'.time → Into s₃.store playAddrs th'.time o ∧ Into s₃.store [barAddr] th'.time s ∧ Into s₃.store [tempoAddr] th'.time g ∧
      th'.time + (here th).st.lead = timeAt (here th).st.first (linesOf g) (here th').st.beat) := by
  obtain ⟨⟨c₁, K₁⟩, _⟩ := hw.inv.run hr₀
  obtain ⟨⟨c₂, K₂⟩, _⟩ := K₁.run hr₁
  obtain ⟨⟨c₃, K₃⟩, _⟩ := K₂.run hr₂
  obtain ⟨hal, hwr⟩ := hr₁.alone K₁ (fun x hx => K₃.reads x (hr₂.reads_grow x hx)) th hth th' hth' hp
  have hW : 0 ≤ s₁.window := by rw [hr₀.store_grows.2.2]; exact hw.window
  have hprog : th'.prog = th.prog := hal.seen.2.1
  -- what it does at each step
  generalize hc : here th = c at *
  have walk : ∀ sn, th.prog.walk exact (th.seen ++ sn) = c.walk exact sn := fun sn => by rw [walk_append, ← hc]; rfl
  obtain ⟨b, hb, hfrom⟩ := sync_step htodo hplays
  have e1 : c.walk exact [o] = ⟨c.st, .reckon q ph b :: rest⟩ := hb
  have e2 : ∀ g, c.walk exact [o, g] = ⟨c.st, .seekPlaying q ph (c.playFrom first o g) g :: rest⟩ := fun g => by
    show (c.step exact o).step exact g = _
    rw [hb, ← hfrom g]; rfl
  have e3 : ∀ g s, c.walk exact [o, g, s] = ⟨c.st, .landPlaying q ph (barFrom exact q.q ph (shiftOf s) (c.playFrom first o g)) g :: rest⟩ :=
    fun g s => by
      have := congrArg (fun c => Cfg.step exact c s) (e2 g)
      exact this
  have w3 : here th' = (c.walk exact [o, g, s]).step exact none := by
    show th'.prog.walk exact th'.seen = _
    rw [hprog, hseen, walk]; rfl
  have act : ∀ sn, eval exact th.path th.prog (th.seen ++ sn) = (c.walk exact sn).act exact := fun sn => by
    show (th.prog.walk exact (th.seen ++ sn)).act exact = _; rw [walk]
  have l0 : eval exact th.path th.prog (th.seen ++ []) = .get playAddrs 0 := by
    rw [act]; show c.act exact = _; simp only [Cfg.act, htodo]
  have l1 : eval exact th.path th.prog (th.seen ++ [o]) = .get [tempoAddr] 0 := by rw [act, e1]; rfl
  have l2 : eval exact th.path th.prog (th.seen ++ [o, g]) = .get [barAddr] 0 := by rw [act, e2]; rfl
  have l3 : eval exact th.path th.prog (th.seen ++ [o, g, s]) = .syncTill (tempoAddr :: barAddr :: playAddrs)
      (due exact c.st.first c.st.lead (barFrom exact q.q ph (shiftOf s) (c.playFrom first o g)) g) := by rw [act, e3]; rfl
  -- it wrote nothing on the way
  have hown : ∀ e ∈ s₃.store, e.addr ∈ tempoAddr :: barAddr :: playAddrs → e.key.step.thread = th.path →
      e.key.step.n < th.n ∨ th'.n ≤ e.key.step.n := by
    intro e he hea hpath
    obtain ⟨x', hx', hxp'⟩ := hr₂.still_there K₂ th' hth'
    rcases (hr₂.alone K₂ K₃.reads th' hth' x' hx' hxp').2 e he (hpath.trans hp.symm) with h | ⟨X, h1, _, _, _, h2⟩
    · rcases hwr e h hpath with h | ⟨X, hX1, hX2, hX3, ⟨a, v, d, hX4⟩, hX5⟩
      · exact Or.inl (K₁.fresh e h th hth hpath)
      · right
        obtain ⟨p1, p2, ⟨r, hr⟩⟩ := hX1.seen
        have p3 := hX2.seen.2.2
        rw [p1, p2, hl, ← hr] at hX4
        rw [← hr, hseen] at p3
        simp only [List.prefix_append_right_inj, List.cons_append, List.nil_append] at p3
        by_cases hlen : r.length < 4
        · have hr4 := List.prefix_iff_eq_take.mp p3
          match hrl : r.length, hlen with
          | 0, _ => rw [hrl] at hr4; rw [hr4] at hX4; have := l0.symm.trans hX4; cases this
          | 1, _ => rw [hrl] at hr4; rw [hr4] at hX4; have := l1.symm.trans hX4; cases this
          | 2, _ => rw [hrl] at hr4; rw [hr4] at hX4; have := l2.symm.trans hX4; cases this
          | 3, _ => rw [hrl] at hr4; rw [hr4] at hX4; have := l3.symm.trans hX4; cases this
        · rw [hX2.same hX3 hrun' (by rw [← hr, hseen]; simp only [List.length_append, List.length_cons, List.length_nil]; omega), hX5]
          exact Nat.le_refl _
    · right; rw [h2]; exact h1.n_le
  rw [hl] at hal
  obtain ⟨htime, hinto⟩ := looks_land (m := 3) (asks := fun | 0 => playAddrs | 1 => [tempoAddr] | _ => [barAddr]) (sn := [o, g, s])
    K₃.keys hW hal hrun hrun'
    (fun i hi x hx => match i, hi with
      | 0, _ => List.mem_cons_of_mem _ (List.mem_cons_of_mem _ hx)
      | 1, _ => by simp only [List.mem_singleton] at hx; subst hx; exact List.mem_cons_self
      | 2, _ => by simp only [List.mem_singleton] at hx; subst hx; exact List.mem_cons_of_mem _ List.mem_cons_self)
    (fun i hi => match i, hi with | 0, _ => l0 | 1, _ => l1 | 2, _ => l2)
    l3 rfl hseen
    (fun k hk => ⟨((K₁.placed th hth).last k hk).1, (K₁.placed th hth).last_lt hk⟩) hown
  have hq := q.pos
  rw [w3, e3]
  refine ⟨rfl, rfl, ?_, barFrom_on, fun n hn => barFrom_first hq n hn, fun hlt => ?_⟩
  · rw [htime]; split
    · exact Time.le_refl _
    · rename_i h; exact Time.le_of_lt (Time.not_le.mp h)
  have hi := hinto th'.time hlt (Time.le_refl _)
  refine ⟨hi 0 (by simp), hi 2 (by simp), hi 1 (by simp), ?_⟩
  by_cases hd : due exact c.st.first c.st.lead (barFrom exact q.q ph (shiftOf s) (c.playFrom first o g)) g ≤ th.time
  · rw [if_pos hd] at htime; rw [htime] at hlt; exact absurd hlt (Time.lt_irrefl _)
  · rw [if_neg hd] at htime
    rw [htime]
    show timeAt c.st.first (linesOf g) (barFrom exact q.q ph (shiftOf s) (c.playFrom first o g)) - c.st.lead + c.st.lead = _
    exact Rat.sub_add_cancel

/-! ## What to make of a DAW's word -/

/-- The line our count is on, or is about to be. -/
def newest (p : Per) (ls : List Line) : Line := ls.headD (firstLine p)

/-- Further out than this, in beats, and the playhead jumped. Closer, and it is
what is left over from a change of tempo, so it is followed. -/
def small : Rat := 1 / 8

/-- How far the DAW, which says it is on line `d`, is from where we had it. -/
def slip (p : Per) (ls : List Line) (s : Rat) (d : Line) : Rat := d.beat - s - (newest p ls).beatOf d.at_

def Within (x r : Rat) : Prop := -r ≤ x ∧ x ≤ r
instance (x r : Rat) : Decidable (Within x r) := inferInstanceAs (Decidable (_ ∧ _))

/-- Its playhead jumped, or it has only now begun to lead, so there is no place
it could have slipped from. `s` is how far ahead it was, if it was leading. -/
def Moved (p : Per) (ls : List Line) (s : Option Rat) (d : Line) : Prop :=
  s = none ∨ ¬ Within (slip p ls (s.getD 0) d) small
instance (p : Per) (ls : List Line) (s : Option Rat) (d : Line) : Decidable (Moved p ls s d) := inferInstanceAs (Decidable (_ ∨ _))

/-- How far it is ahead of our count from now on. When it moved, all of that goes
here. If its tempo changed too, its line is put through our beat at the first
moment we can change, `t + ahead`, so there is nothing to catch up. -/
def shiftBy (p : Per) (ls : List Line) (s : Option Rat) (t : Time) (d : Line) : Rat :=
  if Moved p ls s d then
    if d.per = (newest p ls).per then s.getD 0 + slip p ls (s.getD 0) d
    else d.beatOf (t + ahead) - beatAt p ls (t + ahead)
  else s.getD 0
/-- Its line, in our count. -/
def ours (p : Per) (ls : List Line) (s : Option Rat) (t : Time) (d : Line) : Line := { d with beat := d.beat - shiftBy p ls s t d }

/-- Only its place changed, or nothing did. -/
def Settled (p : Per) (ls : List Line) (s : Option Rat) (d : Line) : Prop :=
  d.per = (newest p ls).per ∧ (Moved p ls s d ∨ Within (slip p ls (s.getD 0) d) near)
instance (p : Per) (ls : List Line) (s : Option Rat) (d : Line) : Decidable (Settled p ls s d) := inferInstanceAs (Decidable (_ ∧ _))

/-- When we can be on line `d` by, `soon` after the first chance. -/
def meetAt (p : Per) (ls : List Line) (t : Time) (d : Line) (soon : Rat) : Time :=
  max (t + ahead) (d.timeOf (beatAt p ls (t + ahead))) + soon

theorem canMeet {p : Per} {ls : List Line} {t : Time} {d : Line} {soon : Rat} (h : 0 < soon) : CanMeet p ls t d (meetAt p ls t d soon) := by
  unfold meetAt
  constructor
  · have : t + ahead ≤ max (t + ahead) (d.timeOf (beatAt p ls (t + ahead))) := by grind
    time_arith
  · have : d.timeOf (beatAt p ls (t + ahead)) ≤ max (t + ahead) (d.timeOf (beatAt p ls (t + ahead))) := by grind
    time_arith

/-- The tempo and the shift after a DAW's word at `t` that it is on line `d`. -/
def heed (p : Per) (ls : List Line) (s : Option Rat) (t : Time) (d : Line) (soon : Rat) (h : 0 < soon) : List Line × Rat :=
  (if Settled p ls s d then ls else follow p ls t (ours p ls s t d) (meetAt p ls t (ours p ls s t d) soon) (canMeet h), shiftBy p ls s t d)

theorem beatAt_newest {p : Per} {ls : List Line} {τ : Time} (h : ls = [] ∨ (newest p ls).at_ ≤ τ) : beatAt p ls τ = (newest p ls).beatOf τ := by
  cases ls with
  | nil => rfl
  | cons l ls =>
    have : l.at_ ≤ τ := h.resolve_left (by simp)
    show (if l.at_ ≤ τ then _ else _) = _
    rw [if_pos this]; rfl

/-- **Our count and the shift are the DAW's beat.** Whatever it says, whether it
jumped, changed tempo or both, once we have met it our beat and the shift make
its beat. They can differ by `near` when it has moved less than that, which is
let be. -/
theorem always_the_daws (p : Per) (ls : List Line) (s : Option Rat) (t : Time) (d : Line) {soon : Rat} (h : 0 < soon) {τ : Time}
    (hτ : if Settled p ls s d then ls = [] ∨ (newest p ls).at_ ≤ τ else meetAt p ls t (ours p ls s t d) soon ≤ τ) :
    Within (d.beatOf τ - (beatAt p (heed p ls s t d soon h).1 τ + (heed p ls s t d soon h).2)) near := by
  simp only [heed]
  split at hτ
  · rename_i hset
    obtain ⟨hper, hw⟩ := hset
    rw [if_pos ⟨hper, hw⟩, beatAt_newest hτ]
    -- both lines go at one pace, so they are as far apart at `τ` as at `d.at_`
    have e : d.beatOf τ - (newest p ls).beatOf τ = slip p ls (s.getD 0) d + s.getD 0 := by
      simp only [slip, Line.beatOf, hper, Rat.div_def]
      grind
    have h0 : 0 < near := by decide +kernel
    unfold shiftBy
    by_cases hm : Moved p ls s d
    · rw [if_pos hm, if_pos hper]
      constructor <;> time_arith
    · rw [if_neg hm]
      obtain ⟨h1, h2⟩ := hw.resolve_left hm
      constructor <;> time_arith
  · rename_i hset
    rw [if_neg hset, follow_is_the_daws _ hτ]
    have e : d.beatOf τ - ((ours p ls s t d).beatOf τ + shiftBy p ls s t d) = 0 := by
      simp only [ours, Line.beatOf]; time_arith
    rw [e]
    constructor <;> decide +kernel

/-- **Nothing to catch up after a jump, or when it begins to lead.** From the
first moment we can change, our beat and the shift are the DAW's, exactly, even
if its tempo changed as well. -/
theorem moved_is_exact {p : Per} {ls : List Line} {s : Option Rat} {t : Time} {d : Line} {soon : Rat} (h : 0 < soon)
    (hm : Moved p ls s d) (hper : d.per ≠ (newest p ls).per) :
    (ours p ls s t d).beatOf (t + ahead) = beatAt p ls (t + ahead) := by
  simp only [ours, shiftBy, if_pos hm, if_neg hper, Line.beatOf]
  time_arith

/-- A jump alone writes no tempo, so nobody asleep on Link even stirs. -/
theorem jump_alone {p : Per} {ls : List Line} {s : Option Rat} {t : Time} {d : Line} {soon : Rat} (h : 0 < soon)
    (hper : d.per = (newest p ls).per) (hm : Moved p ls s d) : (heed p ls s t d soon h).1 = ls :=
  if_pos (⟨hper, Or.inl hm⟩ : Settled p ls s d)

/-! ## Computed

A beat lasts 20 and the first is heard at 20, so beat `b` is heard at
`20 b + 20`, and a thread plays it at `20 b`. -/

section Examples
open Before

/-- The DAW is `s` beats ahead of us from `t` on. -/
def says (t : Time) (i : Nat) (s : Rat) : Entry Val := input t i barAddr (.bar s true)
def linker : List (Thread Val Cfg) := programs [[.link 4 0, .play 60], notes 6 1]
def run (ins : Store Val) (ths : List (Thread Val Cfg) := linker) : List (List Time) := heard ((session ths ins).runFor 2000 2000)

/-- The DAW starts a beat and a half ahead of us, so its first bar line is at our
beat 2½, heard at 70. The other thread plays on its own beats. -/
example : run [says 0 0 (3 / 2)] = [[70], [20, 40, 60, 80, 100, 120]] := by decide +kernel

/-- At 30 its playhead jumps, to be 3¼ beats ahead of us. `link` is waiting, and
gets the new bar line, our beat 4¾. The other thread is left alone. -/
example : run [says 0 0 (3 / 2), says 30 1 (13 / 4)] = [[115], [20, 40, 60, 80, 100, 120]] := by decide +kernel

/-- `link; sleep 4` plays every bar, and misses none. -/
example : run [says 0 0 (3 / 2)] (programs [[.link 4 0, .play 60, .sleep 4, .link 4 0, .play 60, .sleep 4, .link 4 0, .play 60]]) =
    [[70, 150, 230]] := by decide +kernel

/-- Round and round four beats, `link` gets the bar line it would have anyway. -/
example : run [says 0 0 (3 / 2), says 10 1 (-5 / 2), says 40 2 (-13 / 2)] = run [says 0 0 (3 / 2)] := by decide +kernel

/-- Round and round four beats, a bar line every eight never comes. -/
def around : Store Val := (List.range 10).map fun i => says ((80 * i : Nat) : Rat) i (1 - ((4 * i : Nat) : Rat))
example : heard ((session (programs [[.link 8 0, .play 60]]) around).runFor 800 1000) = [[]] := by decide +kernel

/-- `set_link_bpm!` does nothing while a DAW sets the tempo, and works when none does. -/
def faster10 : List (Thread Val Cfg) := programs [.setLinkBpm 10 :: notes 4 1]
example : run [says 0 0 0] faster10 = [[20, 40, 60, 80]] ∧ run [] faster10 = [[20, 30, 40, 50]] := by decide +kernel

/-- A DAW, stopped, that starts at 50 on a bar line, or half a beat before one,
and what it says then. Our beat 1½ is heard at 50. -/
def stops (t : Time) (i : Nat) : Entry Val := input t i "/link/stop" (.play none)
def starts (t : Time) (i : Nat) (b : Rat) : Entry Val := input t i "/link/start" (.play (some b))
def syncer : List (Thread Val Cfg) := programs [[.linkSync 4 0 true, .play 60, .sleep 2, .play 61, .sleep 2, .play 62]]

/-- Nothing until it starts. It starts on a bar line, at our beat 1½, and the notes
after the first are on the DAW's beats 2 and 4. With `link` alone the first would
have been a whole bar later, on beat 4. When the first is heard is in `Ahead.lean`
(`starts_with_it`), which knows how late a thread is. Here no thread does. -/
example : (run [stops 0 0, says 50 1 (-3 / 2), starts 50 2 (3 / 2)] syncer).map (·.drop 1) = [[90, 130]] := by decide +kernel
example : run [stops 0 0] syncer = [[]] := by decide +kernel
example : run [stops 0 0, says 50 1 (-3 / 2), starts 50 2 (3 / 2)] (programs [[.sync ["/link/start"], .link 4 0, .play 60]]) = [[130]] := by decide +kernel

/-- It starts on beat 1, and stops before the bar line. `link_sync` goes back to
waiting, until it starts again at 200 on beat 3 (our beat 9), and gets beat 4. -/
example : run [stops 0 0, says 50 1 (-1 / 2), starts 50 2 (3 / 2), stops 80 3, says 200 4 (-6), starts 200 5 9] syncer =
    [[220, 260, 300]] := by decide +kernel

/-- With a DAW that is already playing, or with none, it is `link`. -/
example : run [says 0 0 (3 / 2), starts 0 1 0] syncer = run [says 0 0 (3 / 2)] (programs [[.link 4 0, .play 60, .sleep 2, .play 61, .sleep 2, .play 62]]) ∧
    run [] syncer = run [] (programs [[.link 4 0, .play 60, .sleep 2, .play 61, .sleep 2, .play 62]]) := by decide +kernel

end Examples

#print axioms link_sync_lands
#print axioms looks_land
#print axioms always_the_daws
#print axioms jump_alone
#print axioms moved_is_exact
#print axioms unread
#print axioms playhead_moves_nobody
#print axioms barFrom_first
#print axioms link_lands
#print axioms loops_of_whole_bars
end Tempo
