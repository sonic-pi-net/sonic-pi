-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Hear

/-
# The same session, slower

Take a session and multiply every time in it by `c`, any fraction above zero: every sleep, every
outside input, the window. `scaled_run`: it runs the same way. The same
threads act in the same order and see the same values, and every time in the
result is `c` times what it was.

This is for any language, given that its programs ask for `c` times the time
(`Stretches`). `Tempo.lean` shows that a slower tempo does exactly that.
-/

set_option linter.unusedSectionVars false
set_option linter.deprecated false
set_option linter.unusedVariables false
set_option linter.unusedSimpArgs false

variable {V P : Type}

/-- How a session is slowed: by `c`, with a slower version of each program
and of each value (a tempo is a value). `unval` gives a value back as it was,
for the test in a pattern to look at. -/
structure Slow (V P : Type) where
  c    : Rat
  pos  : 0 < c
  prog : P → P
  val  : V → V
  unval : V → V
  unval_val : ∀ v, unval (val v) = v

namespace Slow
variable (z : Slow V P)

def key (k : Key) : Key := { k with time := z.c * k.time }
def entry (e : Entry V) : Entry V := ⟨e.addr, z.key e.key, z.val e.val⟩
def seen (s : Seen V) : Seen V := s.map (Option.map z.entry)

/-- The same test, of a slower value. -/
def pat (p : Pat V) : Pat V := { addr := p.addr, val := fun a v => p.val a (z.unval v) }
def want (w : Want V) : Want V := { w with pat := z.pat w.pat }

/-- With no test on values it is the same pattern. -/
@[simp] theorem pat_any (as : List Addr) : z.pat (.any as) = .any as := rfl

/-- The same for a guard, whose floor is slowed as every time is. -/
def look (l : Look V) : Look V :=
  { l with guard := l.guard.map fun g => { val := fun a v => g.val a (z.unval v), floor := z.c * g.floor } }
def ask (a : Ask V) : Ask V := { a with guard := a.guard.map fun g a v => g a (z.unval v) }

def act : Act V P → Act V P
  | .set a v d => .set a (z.val v) (z.c * d)
  | .get as b => .get (z.ask as) (z.c * b)
  | .sync as => .sync (z.pat as)
  | .syncTill as t => .syncTill (z.pat as) (z.c * t)
  | .sleep d => .sleep (z.c * d)
  | .spawn p => .spawn ⟨z.prog p.prog, p.name, p.level⟩
  | .stop => .stop

def status : Status V → Status V
  | .waiting as k => .waiting (z.want as) (z.key k)
  | .waitingTill as k t => .waitingTill (z.want as) (z.key k) (z.c * t)
  | s => s

def thread (th : Thread V P) : Thread V P :=
  { th with prog := z.prog th.prog, seen := z.seen th.seen, time := z.c * th.time,
            status := z.status th.status, last := th.last.map z.key, heard := th.heard.map z.key, awaited := z.pat th.awaited }

def read : Read V → Read V
  | .get as k a => .get (z.look as) (z.key k) (a.map z.entry)
  | .missed w hd k a => .missed (z.want w) (hd.map z.key) (z.key k) (a.map z.entry)
  | .sync as k a => .sync (z.want as) (z.key k) (z.entry a)
  | .quiet as k k' => .quiet (z.want as) (z.key k) (z.key k')

/-- The slower session, in language `lang'`. -/
def sys (lang' : List Nat → P → Seen V → Act V P) (s : Sys V P) : Sys V P :=
  { lang := lang', store := s.store.map z.entry, threads := s.threads.map z.thread,
    window := z.c * s.window, reads := s.reads.map z.read }

/-! ## Slowing keeps every comparison -/

theorem mul_lt {a b : Time} : z.c * a < z.c * b ↔ a < b :=
  Rat.mul_lt_mul_left z.pos
theorem mul_le {a b : Time} : z.c * a ≤ z.c * b ↔ a ≤ b :=
  by rw [← Time.not_lt, z.mul_lt, Time.not_lt]

theorem key_lt {a b : Key} : z.key a < z.key b ↔ a < b := by
  have : compare (z.c * a.time) (z.c * b.time) = compare a.time b.time := by
    rcases Time.lt_trichotomy a.time b.time with h | h | h
    · rw [Time.compare_eq_lt.mpr h, Time.compare_eq_lt.mpr (z.mul_lt.mpr h)]
    · rw [h]; simp
    · rw [Time.compare_eq_gt.mpr h, Time.compare_eq_gt.mpr (z.mul_lt.mpr h)]
  rw [Key.lt_def, Key.lt_def, Key.cmp_unfold, Key.cmp_unfold]
  simp only [key]
  rw [this]

theorem best_map {α β : Type} {b : α → α → Prop} {b' : β → β → Prop} [DecidableRel b] [DecidableRel b']
    {Q : α → Prop} {Q' : β → Prop} [DecidablePred Q] [DecidablePred Q'] (f : α → β)
    (hb : ∀ x y, b' (f x) (f y) ↔ b x y) (hQ : ∀ x, Q' (f x) ↔ Q x) (l : List α) :
    best b' Q' (l.map f) = (best b Q l).map f := by
  unfold best
  suffices h : ∀ init : Option α, (l.map f).foldl (fun b x => if Q' x then pick b' b x else b) (init.map f) =
      (l.foldl (fun b₀ x => if Q x then pick b b₀ x else b₀) init).map f from h none
  induction l with
  | nil => intro init; rfl
  | cons x l ih =>
    intro init
    simp only [List.map_cons, List.foldl_cons]
    rw [← ih]
    congr 1
    by_cases hx : Q x
    · simp only [hx, (hQ x).mpr hx, if_true]
      cases init with
      | none => rfl
      | some y =>
        simp only [Option.map_some, pick]
        by_cases hy : b x y
        · simp [hy, (hb x y).mpr hy]
        · rw [if_neg hy, if_neg (fun h => hy ((hb x y).mp h))]; rfl
    · rw [if_neg hx, if_neg (fun h => hx ((hQ x).mp h))]

theorem time_inj {a b : Time} : z.c * a = z.c * b ↔ a = b := by
  constructor
  · intro h
    exact Rat.le_antisymm (z.mul_le.mp (Time.le_of_eq h)) (z.mul_le.mp (Time.le_of_eq h.symm))
  · rintro rfl; rfl

theorem get (s : Store V) (as : Look V) (k : Key) :
    Store.get (s.map z.entry) (z.look as) (z.key k) = (s.get as k).map z.entry :=
  best_map z.entry (fun x y => by simp only [laterBy, entry]; exact z.key_lt)
    (fun x => by
      refine and_congr (and_congr ?_ ?_) z.key_lt
      · simp only [Look.Sees, look, entry]; simp only [key, ne_eq, z.time_inj]
      · cases hg : as.guard with
        | none => simp [Look.Passes, look, hg]
        | some g =>
          simp only [Look.Passes, look, hg, Option.map_some, entry, z.unval_val, Guard.Lost, List.mem_map]
          refine and_congr_right fun _ => not_congr ⟨?_, ?_⟩
          · rintro ⟨_, ⟨y, hy, rfl⟩, h1, h2, h3, h4⟩
            exact ⟨y, hy, h1, z.key_lt.mp h2, z.mul_lt.mp h3, z.key_lt.mp h4⟩
          · rintro ⟨y, hy, h1, h2, h3, h4⟩
            exact ⟨_, ⟨y, hy, rfl⟩, h1, z.key_lt.mpr h2, z.mul_lt.mpr h3, z.key_lt.mpr h4⟩) s

theorem key_inj {a b : Key} : z.key a = z.key b ↔ a = b := by
  constructor
  · intro h
    rcases Key.lt_trichotomy a b with h' | h' | h'
    · exact absurd (h ▸ z.key_lt.mpr h') (Key.lt_irrefl _)
    · exact h'
    · exact absurd (h ▸ z.key_lt.mpr h') (Key.lt_irrefl _)
  · rintro rfl; rfl

theorem mem_keys {k : Key} {ks : List Key} : z.key k ∈ ks.map z.key ↔ k ∈ ks := by
  simp only [List.mem_map, z.key_inj, exists_eq_right]

theorem takes (w : Want V) (k : Key) (e : Entry V) : (z.want w).Takes (z.key k) (z.entry e) ↔ w.Takes k e := by
  simp only [Want.Takes, Pat.Fits, Pat.At, want, pat, entry, key, z.mul_lt, z.unval_val]

theorem sync (s : Store V) (as : Want V) (k : Key) :
    Store.sync (s.map z.entry) (z.want as) (z.key k) = (s.sync as k).map z.entry :=
  best_map z.entry (fun x y => by simp only [earlierBy, entry]; exact z.key_lt)
    (fun x => by rw [z.takes]; simp only [entry]; rw [z.key_lt]) s

theorem missed (s : Store V) (w : Want V) (hd : List Key) (k : Key) :
    Store.missed (s.map z.entry) (z.want w) (hd.map z.key) (z.key k) = (s.missed w hd k).map z.entry :=
  best_map z.entry (fun x y => by simp only [earlierBy, entry]; exact z.key_lt)
    (fun x => by
      rw [z.takes]; simp only [entry]; rw [z.key_lt, z.mem_keys]
      have : (z.key x.key).time = (z.key k).time ↔ x.key.time = k.time := z.time_inj
      rw [this]) s

theorem cueBy (s : Store V) (as : Want V) (k : Key) (t : Time) :
    Store.cueBy (s.map z.entry) (z.want as) (z.key k) (z.c * t) = (s.cueBy as k t).map z.entry := by
  unfold Store.cueBy
  rw [z.sync]
  cases s.sync as k with
  | none => rfl
  | some a =>
    simp only [Option.map_some, entry, key, z.mul_lt]
    split <;> rfl

theorem nextKey (th : Thread V P) (s : Store V) :
    (z.thread th).nextKey (s.map z.entry) = (th.nextKey s).map z.key := by
  unfold Thread.nextKey
  cases h : th.status <;> simp only [thread, status, h]
  · rfl
  · rw [z.sync]; cases s.sync _ _ <;> rfl
  · rw [z.cueBy]; cases s.cueBy _ _ _ <;> rfl
  · rfl
  · rfl

/-! ## One action, then a whole run -/

/-- In `lang'` the slower program asks for the slower action. `Good` is any
condition on programs that the threads they start keep. -/
structure Stretches (lang lang' : List Nat → P → Seen V → Act V P) (Good : P → Prop) : Prop where
  act   : ∀ path p sn, Good p → lang' path (z.prog p) (z.seen sn) = z.act (lang path p sn)
  child : ∀ path p sn q, Good p → lang path p sn = .spawn q → Good q.prog

theorem seen_snoc (sn : Seen V) (o : Option (Entry V)) : z.seen sn ++ [o.map z.entry] = z.seen (sn ++ [o]) := by
  simp [seen]

theorem syncFrom (th : Thread V P) : (z.thread th).syncFrom = z.key th.syncFrom := by
  unfold Thread.syncFrom
  simp only [thread]
  cases th.last <;> rfl

variable {lang lang' : List Nat → P → Seen V → Act V P} {Good : P → Prop}

theorem effect (H : z.Stretches lang lang' Good) (th : Thread V P) (hg : Good th.prog) (s : Store V) (W : Rat) :
    (z.thread th).effect lang' (s.map z.entry) (z.c * W) =
      (th.effect lang s W).map fun (t, w, r, ch) => (z.thread t, w.map z.entry, r.map z.read, ch.map z.thread) := by
  have hc := z.pos
  have zero : ∀ d : Rat, z.c * d ≤ 0 ↔ d ≤ 0 := fun d => by have := z.mul_le (a := d) (b := 0); rwa [Rat.mul_zero] at this
  have nonneg : ∀ d : Rat, 0 ≤ z.c * d ↔ 0 ≤ d := fun d => by have := z.mul_le (a := 0) (b := d); rwa [Rat.mul_zero] at this
  unfold Thread.effect
  cases hst : th.status with
  | waiting as k =>
    simp only [thread, status, hst]
    rw [z.sync]
    cases s.sync as k with
    | none => rfl
    | some a => simp only [Option.map_some, entry, key, z.time_inj]; split <;> simp [entry, key, seen, read, thread, status, want]
  | waitingTill as k t =>
    simp only [thread, status, hst]
    rw [z.cueBy]
    cases s.cueBy as k t with
    | none => simp [entry, key, seen, read, thread, status, Thread.step, want, pat, Pat.nothing]
    | some a => simp only [Option.map_some, entry, key, z.time_inj]; split <;> simp [entry, key, seen, read, thread, status, Thread.step, pat, Pat.nothing]
  | running =>
    have hl := H.act th.path th.prog th.seen hg
    have h1 : (z.thread th).status = .running := by simp [thread, status, hst]
    have h2 : lang' (z.thread th).path (z.thread th).prog (z.thread th).seen = z.act (lang th.path th.prog th.seen) := hl
    simp only [h1, h2]
    cases ha : lang th.path th.prog th.seen with
    | set a v d =>
      simp only [Slow.act, Option.map_some, Option.some.injEq, Prod.mk.injEq]
      refine ⟨by simp [thread, status, hst, seen], ?_, rfl, rfl⟩
      simp only [entry, Thread.setKey, zero]
      split
      · rfl
      · simp only [thread, key, Thread.step, Rat.mul_add]
    | get as b =>
      have hk : (z.thread th).getKey (z.c * b) = z.key (th.getKey b) := by
        simp only [Thread.getKey, thread, key, Thread.step]
        congr 1; time_arith
      have hw : (z.thread th).look (z.c * W) (z.ask as) = z.look (th.look W as) := by
        cases hg : as.guard with
        | none => simp [Thread.look, look, ask, hg, thread]
        | some g => simp only [Thread.look, look, ask, hg, thread, Option.map_some]; congr 3; time_arith
      simp only [Slow.act, nonneg, z.mul_le, hk, hw, z.get]
      split
      · simp [thread, status, hst, seen, read]
      · simp [thread, status]
    | sync as =>
      have hm : Store.missed (s.map z.entry) (z.want (th.want as)) (z.thread th).heard (z.thread th).key =
          (s.missed (th.want as) th.heard th.key).map z.entry := z.missed s (th.want as) th.heard th.key
      have hw : (z.thread th).want (z.pat as) = z.want (th.want as) := rfl
      simp only [Slow.act, hm, hw]
      cases s.missed (th.want as) th.heard th.key with
      | none => simp [thread, status, read, Thread.key, Thread.step, key]
      | some a =>
        have hr : (z.thread th).roundAfter a.key.round = th.roundAfter a.key.round := rfl
        have hl : (if th.round ≤ a.key.round then some (z.key a.key) else th.last.map z.key) =
            (if th.round ≤ a.key.round then some a.key else th.last).map z.key := by split <;> rfl
        simp [thread, status, hst, seen, entry, read, Thread.key, Thread.step, Thread.roundAfter] at hl ⊢
        simp [key] at hl ⊢
        exact ⟨rfl, hl⟩
    | syncTill as t =>
      have ht : (z.c * t ≤ (z.thread th).time) ↔ t ≤ th.time := z.mul_le
      simp only [Slow.act, z.syncFrom, ht]
      split
      · simp [thread, status, hst, seen]
      · simp [thread, status, want]
    | sleep d =>
      simp only [Slow.act, zero, Option.map_some]
      by_cases hd : d ≤ 0
      · simp [hd, thread, status, hst, seen]
      · simp [hd, thread, status, hst, seen, Rat.mul_add, pat, Pat.nothing]
    | spawn q =>
      simp only [Slow.act, Option.map_some]
      simp [thread, status, hst, seen, Thread.child, pat, Pat.nothing]
    | stop => simp [Slow.act, thread, status]
  | stopped => simp [thread, status, hst]
  | failed => simp [thread, status, hst]

theorem next (s : Sys V P) : (z.sys lang' s).next = s.next.map fun (th, k) => (z.thread th, z.key k) := by
  have hc : (z.sys lang' s).cands = s.cands.map fun (th, k) => (z.thread th, z.key k) := by
    simp only [Sys.cands, sys]
    induction s.threads with
    | nil => rfl
    | cons th l ih =>
      simp only [List.map_cons, List.filterMap_cons, z.nextKey]
      cases th.nextKey s.store <;> simp [ih]
  unfold Sys.next
  rw [hc]
  exact best_map _ (fun x y => by simp only [earlierBy]; exact z.key_lt) (fun _ => Iff.rfl) s.cands

theorem sys_act (s : Sys V P) (H : z.Stretches s.lang lang' Good) (th : Thread V P) (hg : Good th.prog) :
    (z.sys lang' s).act (z.thread th) = z.sys lang' (s.act th) := by
  unfold Sys.act
  have := z.effect H th hg s.store s.window
  simp only [sys] at this ⊢
  rw [this]
  cases th.effect s.lang s.store s.window with
  | none => rfl
  | some x =>
    obtain ⟨t, w, r, ch⟩ := x
    simp only [Option.map_some]
    congr 1
    · cases w <;> simp
    · simp only [List.map_append, List.map_map]
      congr 1
      · apply List.map_congr_left
        intro x _
        simp only [Function.comp]
        by_cases h : x.path = th.path <;> simp [h, thread]
      · cases ch <;> simp
    · cases r <;> simp

theorem good_act {s : Sys V P} (H : z.Stretches s.lang lang' Good) (hg : ∀ th ∈ s.threads, Good th.prog)
    {th : Thread V P} (hth : th ∈ s.threads) : ∀ x ∈ (s.act th).threads, Good x.prog := by
  intro x hx
  cases he : th.effect s.lang s.store s.window with
  | none => simp only [Sys.act, he] at hx; exact hg x hx
  | some y =>
    obtain ⟨t, w, r, ch⟩ := y
    simp only [Sys.act, he] at hx
    have ht : t.prog = th.prog := (Thread.effect_seen he).2.1
    rcases Sys.mem_after x hx with rfl | ⟨hx, _⟩ | hc
    · rw [ht]; exact hg th hth
    · exact hg x hx
    · unfold Thread.effect at he
      split at he
      · simp only [Option.map_eq_some_iff] at he; obtain ⟨_, _, he⟩ := he; cases he; cases hc
      · split at he <;> cases he <;> cases hc
      · split at he
        · cases he; cases hc
        · split at he <;> cases he <;> cases hc
        · split at he <;> cases he <;> cases hc
        · split at he <;> cases he <;> cases hc
        · cases he; cases hc
        · rename_i q hq; cases he; cases hc; exact H.child _ _ _ _ (hg th hth) hq
        · cases he; cases hc
      · cases he

/-- Slowing a session and running it is running it and slowing the result. -/
theorem scaled_run (upTo : Time) (fuel : Nat) : ∀ s : Sys V P, z.Stretches s.lang lang' Good →
    (∀ th ∈ s.threads, Good th.prog) →
    (z.sys lang' s).runFor (z.c * upTo) fuel = z.sys lang' (s.runFor upTo fuel) := by
  induction fuel with
  | zero => intro s _ _; rfl
  | succ f ih =>
    intro s H hg
    simp only [Sys.runFor, Sys.step?, z.next]
    cases hn : s.next with
    | none => rfl
    | some x =>
      obtain ⟨th, k⟩ := x
      have hth := (Sys.next_spec hn).1
      simp only [Option.map_some, key, z.mul_lt]
      by_cases hk : k.time < upTo
      · simp only [if_pos hk]
        rw [z.sys_act s H th (hg th hth)]
        exact ih _ ((Sys.act_lang s th).1 ▸ H) (z.good_act H hg hth)
      · simp only [if_neg hk]

end Slow

#print axioms Slow.scaled_run
