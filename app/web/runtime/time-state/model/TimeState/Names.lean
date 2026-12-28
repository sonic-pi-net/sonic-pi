-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Fail
import TimeState.Scale
import TimeState.Tempo

/-
# Names settle ties, not the order things were started in

Two threads due at the same moment are put in order by the names of their
`live_loop`s, and only then by their paths, which say in what order threads
were started (decision D24). So the order the loops are written in changes
nothing, as long as each name belongs to one of them: `loops_in_any_order`.

The proof moves a session: every path goes through `f`, and the whole run comes
out the same but for the paths. It needs `f` to keep the order only of paths
that share a rank, because a path is compared only when the ranks are the same.
-/

set_option linter.unusedVariables false
set_option linter.unusedSectionVars false

variable {V P : Type}

open Store

/-- A way to move threads' paths. `U` is the ranks and paths there are. -/
structure Move (U : Rank → List Nat → Prop) where
  f     : List Nat → List Nat
  inj   : ∀ {p q}, f p = f q ↔ p = q
  child : ∀ {r p} k, U r p → f (p ++ [k]) = f p ++ [k]
  order : ∀ {r p q}, U r p → U r q → compare (f p) (f q) = compare p q

namespace Move
variable {U : Rank → List Nat → Prop} (z : Move U)

def key (k : Key) : Key := { k with step := { k.step with thread := z.f k.step.thread } }
def entry (e : Entry V) : Entry V := { e with key := z.key e.key }
def seen (s : Seen V) : Seen V := s.map (Option.map z.entry)
def look (l : Look V) : Look V := { l with own := l.own.map z.f }
def want (w : Want V) : Want V := { w with own := w.own.map z.f }

def status : Status V → Status V
  | .waiting w k => .waiting (z.want w) (z.key k)
  | .waitingTill w k t => .waitingTill (z.want w) (z.key k) t
  | s => s

def thread (th : Thread V P) : Thread V P :=
  { th with path := z.f th.path, seen := z.seen th.seen, status := z.status th.status,
            last := th.last.map z.key, heard := th.heard.map z.key }

def read : Read V → Read V
  | .get l k a => .get (z.look l) (z.key k) (a.map z.entry)
  | .missed w hd k a => .missed (z.want w) (hd.map z.key) (z.key k) (a.map z.entry)
  | .sync w k a => .sync (z.want w) (z.key k) (z.entry a)
  | .quiet w k k' => .quiet (z.want w) (z.key k) (z.key k')

def sys (s : Sys V P) : Sys V P :=
  { s with store := s.store.map z.entry, threads := s.threads.map z.thread, reads := s.reads.map z.read }

/-- A key whose step is one there is. -/
def Known (U : Rank → List Nat → Prop) (k : Key) : Prop := U k.step.prio k.step.thread

theorem key_inj {a b : Key} : z.key a = z.key b ↔ a = b := by
  obtain ⟨ta, ra, ⟨pa, tha, na⟩⟩ := a
  obtain ⟨tb, rb, ⟨pb, thb, nb⟩⟩ := b
  simp [key, z.inj]

theorem key_lt {a b : Key} (ha : Known U a) (hb : Known U b) : z.key a < z.key b ↔ a < b := by
  have step (x y : Step) : compare x y = (compare x.prio y.prio).then ((compare x.thread y.thread).then (compare x.n y.n)) := rfl
  have : compare (z.key a).step (z.key b).step = compare a.step b.step := by
    rw [step, step]
    simp only [key]
    by_cases h : a.step.prio = b.step.prio
    · rw [z.order (r := a.step.prio) ha (h ▸ hb)]
    · have : compare a.step.prio b.step.prio ≠ .eq := fun e => h (Std.LawfulEqOrd.eq_of_compare e)
      revert this
      cases compare a.step.prio b.step.prio <;> simp [Ordering.then]
  rw [Key.lt_def, Key.lt_def, Key.cmp_unfold, Key.cmp_unfold, this]
  rfl

/-- The best of the moved list is the best moved, if the two tests agree on what is there. -/
theorem best_moved {α β : Type} {b : α → α → Prop} {b' : β → β → Prop} [DecidableRel b] [DecidableRel b']
    {Q : α → Prop} {Q' : β → Prop} [DecidablePred Q] [DecidablePred Q'] (g : α → β) (l : List α)
    (hb : ∀ x ∈ l, ∀ y ∈ l, b' (g x) (g y) ↔ b x y) (hQ : ∀ x ∈ l, Q' (g x) ↔ Q x) :
    best b' Q' (l.map g) = (best b Q l).map g := by
  have : ∀ x y, Decidable (b' (g x) (g y)) := fun x y => inferInstance
  rw [Slow.best_map (b := fun x y => b' (g x) (g y)) (Q := fun x => Q' (g x)) g (fun _ _ => Iff.rfl) (fun _ => Iff.rfl) l,
    best_congr_beats hb, best_congr_pred hQ]

theorem sees {l : Look V} {k : Key} {e : Entry V} : (z.look l).Sees (z.key k) (z.entry e) ↔ l.Sees k e := by
  obtain ⟨as, own, _⟩ := l
  cases own <;> simp [Look.Sees, look, entry, key, z.inj]

theorem takes {w : Want V} {k : Key} {e : Entry V} : (z.want w).Takes (z.key k) (z.entry e) ↔ w.Takes k e := by
  obtain ⟨as, late, own⟩ := w
  cases own <;> simp [Want.Takes, Pat.Fits, want, entry, key, z.inj]

section reads
variable {s : Store V} (hs : ∀ e ∈ s, Known U e.key) {k : Key} (hk : Known U k)
include hs hk

theorem passes (l : Look V) {x : Entry V} (hx : x ∈ s) :
    (z.look l).Passes (s.map z.entry) (z.key k) (z.entry x) ↔ l.Passes s k x := by
  unfold Look.Passes
  cases hg : l.guard with
  | none => simp [look, hg]
  | some g =>
    simp only [look, hg, Guard.Lost, List.mem_map]
    refine and_congr_right fun _ => not_congr ⟨?_, ?_⟩
    · rintro ⟨_, ⟨y, hy, rfl⟩, h1, h2, h3, h4⟩
      exact ⟨y, hy, h1, (z.key_lt (hs x hx) (hs y hy)).mp h2, h3, (z.key_lt (hs y hy) hk).mp h4⟩
    · rintro ⟨y, hy, h1, h2, h3, h4⟩
      exact ⟨_, ⟨y, hy, rfl⟩, h1, (z.key_lt (hs x hx) (hs y hy)).mpr h2, h3, (z.key_lt (hs y hy) hk).mpr h4⟩

theorem get (l : Look V) : Store.get (s.map z.entry) (z.look l) (z.key k) = (s.get l k).map z.entry :=
  best_moved z.entry s (fun x hx y hy => z.key_lt (hs y hy) (hs x hx))
    (fun x hx => and_congr (and_congr z.sees (z.passes hs hk l hx)) (z.key_lt (hs x hx) hk))

theorem sync (w : Want V) : Store.sync (s.map z.entry) (z.want w) (z.key k) = (s.sync w k).map z.entry :=
  best_moved z.entry s (fun x hx y hy => z.key_lt (hs x hx) (hs y hy))
    (fun x hx => and_congr z.takes (z.key_lt hk (hs x hx)))

theorem missed (w : Want V) (heard : List Key) :
    Store.missed (s.map z.entry) (z.want w) (heard.map z.key) (z.key k) = (s.missed w heard k).map z.entry :=
  best_moved z.entry s (fun x hx y hy => z.key_lt (hs x hx) (hs y hy)) (fun x hx => by
    have h : (z.entry x).key ∉ heard.map z.key ↔ x.key ∉ heard := by
      show z.key x.key ∉ _ ↔ _
      simp only [List.mem_map, z.key_inj, exists_eq_right]
    exact and_congr (and_congr z.takes (and_congr Iff.rfl h)) (z.key_lt (hs x hx) hk))

theorem cueBy (w : Want V) (t : Time) :
    Store.cueBy (s.map z.entry) (z.want w) (z.key k) t = (s.cueBy w k t).map z.entry := by
  unfold Store.cueBy
  rw [z.sync hs hk]
  cases s.sync w k with
  | none => rfl
  | some a => simp only [Option.map_some, entry, key]; split <;> rfl
end reads

/-- What a thread is at, and the keys it holds on to, are ones there are. -/
structure Fine (U : Rank → List Nat → Prop) (th : Thread V P) : Prop where
  me   : U th.prio th.path
  last : ∀ k, th.last = some k → Known U k
  wait : ∀ w k, th.status = .waiting w k → Known U k
  till : ∀ w k t, th.status = .waitingTill w k t → Known U k

theorem Fine.from_ {th : Thread V P} (h : Fine U th) : Known U th.syncFrom := by
  unfold Thread.syncFrom
  cases hl : th.last with
  | none => exact h.me
  | some k => exact h.last k hl

theorem syncFrom (th : Thread V P) : (z.thread th).syncFrom = z.key th.syncFrom := by
  unfold Thread.syncFrom
  simp only [thread]
  cases th.last <;> rfl

theorem nextKey {th : Thread V P} (h : Fine U th) {s : Store V} (hs : ∀ e ∈ s, Known U e.key) :
    (z.thread th).nextKey (s.map z.entry) = (th.nextKey s).map z.key := by
  unfold Thread.nextKey
  cases hst : th.status with
  | running => simp only [thread, status, hst]; rfl
  | waiting w k => simp only [thread, status, hst]; rw [z.sync hs (h.wait w k hst)]; cases s.sync _ _ <;> rfl
  | waitingTill w k t => simp only [thread, status, hst]; rw [z.cueBy hs (h.till w k t hst)]; cases s.cueBy _ _ _ <;> rfl
  | stopped => simp only [thread, status, hst]; rfl
  | failed => simp only [thread, status, hst]; rfl

/-- The language doesn't look at where a thread is, or at the paths in what it saw. -/
def Blind (lang : List Nat → P → Seen V → Act V P) : Prop :=
  ∀ p pr sn, lang (z.f p) pr (z.seen sn) = lang p pr sn

theorem effect {lang : List Nat → P → Seen V → Act V P} (H : z.Blind lang) {th : Thread V P} (h : Fine U th)
    {s : Store V} (hs : ∀ e ∈ s, Known U e.key) (W : Rat) :
    (z.thread th).effect lang (s.map z.entry) W =
      (th.effect lang s W).map fun (t, w, r, ch) => (z.thread t, w.map z.entry, r.map z.read, ch.map z.thread) := by
  unfold Thread.effect
  cases hst : th.status with
  | waiting w k =>
    simp only [thread, status, hst]
    rw [z.sync hs (h.wait w k hst)]
    cases s.sync w k with
    | none => rfl
    | some a => simp only [Option.map_some, entry, key]; split <;> simp [entry, key, seen, read, thread, status, want]
  | waitingTill w k t =>
    simp only [thread, status, hst]
    rw [z.cueBy hs (h.till w k t hst)]
    cases s.cueBy w k t with
    | none => simp [entry, key, seen, read, thread, status, Thread.step]
    | some a => simp only [Option.map_some, entry, key]; split <;> simp [entry, key, seen, read, thread, status]
  | running =>
    have h1 : (z.thread th).status = .running := by simp [thread, status, hst]
    have h2 : lang (z.thread th).path (z.thread th).prog (z.thread th).seen = lang th.path th.prog th.seen :=
      H th.path th.prog th.seen
    simp only [h1, h2]
    cases ha : lang th.path th.prog th.seen with
    | set a v d =>
      simp only [Option.map_some, Option.some.injEq, Prod.mk.injEq]
      refine ⟨by simp [thread, status, hst, seen], ?_, rfl, rfl⟩
      simp only [entry, Thread.setKey]
      split <;> rfl
    | get as b =>
      have hk : (z.thread th).getKey b = z.key (th.getKey b) := rfl
      have hl : (z.thread th).look W as = z.look (th.look W as) := by
        simp only [Thread.look, look, thread]; split <;> rfl
      simp only [hk, hl, z.get hs (k := th.getKey b) h.me]
      split
      · simp [thread, status, hst, seen, read]
      · simp [thread, status]
    | sync as =>
      have hw : (z.thread th).want as = z.want (th.want as) := rfl
      have hk : (z.thread th).key = z.key th.key := rfl
      have hh : (z.thread th).heard = th.heard.map z.key := rfl
      simp only [hw, hk, hh, z.missed hs (k := th.key) h.me]
      cases s.missed (th.want as) th.heard th.key with
      | none => simp [thread, status, read]
      | some a =>
        have hl : (if th.round ≤ a.key.round then some (z.key a.key) else th.last.map z.key) =
            (if th.round ≤ a.key.round then some a.key else th.last).map z.key := by split <;> rfl
        simp only [Option.map_some, Option.some.injEq, Prod.mk.injEq]
        refine ⟨?_, rfl, rfl, rfl⟩
        simp only [thread, status, hst, seen, List.map_append, List.map_cons, List.map_nil, Option.map_some, ← hl]
        rfl
    | syncTill as t =>
      simp only [z.syncFrom]
      split
      · rename_i ht; rw [if_pos (show t ≤ th.time from ht)]; simp [thread, status, hst, seen]
      · rename_i ht; rw [if_neg (show ¬ t ≤ th.time from ht)]; simp [thread, status, want]
    | sleep d =>
      simp only [Option.map_some]
      by_cases hd : d ≤ 0 <;> simp [hd, thread, status, hst, seen]
    | spawn q =>
      simp only [Option.map_some]
      simp [thread, status, hst, seen, Thread.child, z.child _ h.me]
    | stop => simp [thread, status]
  | stopped => simp [thread, status, hst]
  | failed => simp [thread, status, hst]

/-- Every thread and entry there is, is one there is, and so are the keys the threads hold. -/
structure Good (U : Rank → List Nat → Prop) (s : Sys V P) : Prop where
  store : ∀ e ∈ s.store, Known U e.key
  threads : ∀ th ∈ s.threads, Fine U th

theorem next {s : Sys V P} (g : Good U s) : (z.sys s).next = s.next.map fun (th, k) => (z.thread th, z.key k) := by
  have hc : (z.sys s).cands = s.cands.map fun (th, k) => (z.thread th, z.key k) := by
    have ht := g.threads
    simp only [Sys.cands, sys]
    generalize s.threads = l at ht
    induction l with
    | nil => rfl
    | cons th l ih =>
      simp only [List.map_cons, List.filterMap_cons, z.nextKey (ht th (by simp)) g.store]
      have := ih fun x hx => ht x (List.mem_cons_of_mem _ hx)
      cases th.nextKey s.store <;> simp [this]
  have hk : ∀ x ∈ s.cands, Known U x.2 := by
    intro x hx
    simp only [Sys.cands, List.mem_filterMap, Option.map_eq_some_iff] at hx
    obtain ⟨th, hth, k, hk, rfl⟩ := hx
    simp only [Known, Thread.nextKey_step hk]
    exact (g.threads th hth).me
  unfold Sys.next
  rw [hc]
  exact best_moved _ s.cands (fun x hx y hy => z.key_lt (hk x hx) (hk y hy)) (fun _ _ => Iff.rfl)

theorem sys_act {s : Sys V P} (H : z.Blind s.lang) (g : Good U s) {th : Thread V P} (hth : th ∈ s.threads) :
    (z.sys s).act (z.thread th) = z.sys (s.act th) := by
  unfold Sys.act
  have := z.effect H (g.threads th hth) g.store s.window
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
        by_cases h : x.path = th.path
        · simp [h, thread]
        · have : z.f x.path ≠ z.f th.path := fun e => h (z.inj.mp e)
          simp [h, thread, this]
      · cases ch <;> simp
    · cases r <;> simp

/-- A step keeps hold only of keys there are, if every thread and entry after it is one there is. -/
theorem Good.act {s : Sys V P} (g : Good U s) {th : Thread V P} {κ : Key} (hth : th ∈ s.threads)
    (hst : ∀ e ∈ (s.act th).store, Known U e.key) (hme : ∀ x ∈ (s.act th).threads, U x.prio x.path) : Good U (s.act th) := by
  refine ⟨hst, fun x hx => ?_⟩
  have me := hme x hx
  have F := g.threads th hth
  cases he : th.effect s.lang s.store s.window with
  | none => simp only [Sys.act, he] at hx; exact g.threads x hx
  | some y =>
    obtain ⟨t, w, r, ch⟩ := y
    simp only [Sys.act, he] at hx
    suffices h : (∀ k, t.last = some k → Known U k) ∧ (∀ w k, t.status = .waiting w k → Known U k) ∧
        (∀ w k u, t.status = .waitingTill w k u → Known U k) ∧ ∀ c, ch = some c → c.last = none ∧ c.status = .running by
      obtain ⟨h1, h2, h3, h4⟩ := h
      rcases Sys.mem_after x hx with rfl | ⟨hx, _⟩ | hc
      · exact ⟨me, h1, h2, h3⟩
      · exact g.threads x hx
      · obtain ⟨c1, c2⟩ := h4 x hc
        exact ⟨me, by simp [c1], by simp [c2], by simp [c2]⟩
    unfold Thread.effect at he
    split at he
    · simp only [Option.map_eq_some_iff] at he
      obtain ⟨a, ha, he⟩ := he; cases he
      exact ⟨fun k h => by cases h; exact g.store a (sync_some_mem ha).1, by simp, by simp, by simp⟩
    · split at he <;> cases he
      · rename_i a ha
        exact ⟨fun k h => by cases h; exact g.store a (sync_some_mem (cueBy_some ha).1).1, by simp, by simp, by simp⟩
      · exact ⟨by simp, by simp, by simp, by simp⟩
    · rename_i hst
      split at he
      · cases he; exact ⟨F.last, by simp [hst], by simp [hst], by simp⟩
      · split at he <;> cases he
        · exact ⟨F.last, by simp [hst], by simp [hst], by simp⟩
        · exact ⟨F.last, by simp, by simp, by simp⟩
      · split at he <;> cases he
        · rename_i a ha
          refine ⟨fun k h => ?_, by simp [hst], by simp [hst], by simp⟩
          simp only at h
          split at h
          · cases h; exact g.store a (missed_some_mem ha).1
          · exact F.last k h
        · exact ⟨F.last, fun w k h => by cases h; exact F.me, by simp, by simp⟩
      · split at he <;> cases he
        · exact ⟨F.last, by simp [hst], by simp [hst], by simp⟩
        · exact ⟨F.last, by simp, fun w k u h => by cases h; exact F.from_, by simp⟩
      · cases he
        refine ⟨fun k h => ?_, by simp [hst], by simp [hst], by simp⟩
        simp only at h
        split at h
        · exact F.last k h
        · cases h
      · cases he; exact ⟨F.last, by simp [hst], by simp [hst], fun c h => by cases h; exact ⟨rfl, rfl⟩⟩
      · cases he; exact ⟨F.last, by simp, by simp, by simp⟩
    · cases he

theorem _root_.Thread.effect_prio {lang : List Nat → P → Seen V → Act V P} {th th' : Thread V P} {s : Store V} {W w r ch}
    (h : th.effect lang s W = some (th', w, r, ch)) : th'.prio = th.prio := by
  unfold Thread.effect at h
  split at h
  · simp only [Option.map_eq_some_iff] at h; obtain ⟨_, _, h⟩ := h; cases h; rfl
  · split at h <;> cases h <;> rfl
  · split at h <;> first | (cases h; rfl) | (split at h <;> cases h <;> rfl)
  · cases h

/-- What is there after a step was there before, or the step made it. -/
theorem known_back {s : Sys V P} {c : Option Key} (K : Kept s c) {th : Thread V P} (hth : th ∈ s.threads)
    (hst : ∀ e ∈ (s.act th).store, Known U e.key) (hme : ∀ x ∈ (s.act th).threads, U x.prio x.path) :
    (∀ e ∈ s.store, Known U e.key) ∧ ∀ x ∈ s.threads, U x.prio x.path := by
  cases he : th.effect s.lang s.store s.window with
  | none => simp only [Sys.act, he] at hst hme; exact ⟨hst, hme⟩
  | some y =>
    obtain ⟨t, w, r, ch⟩ := y
    simp only [Sys.act, he] at hst hme
    refine ⟨fun e h => hst e (List.mem_append_left _ h), fun x hx => ?_⟩
    have := hme _ (List.mem_append_left _ (List.mem_map.mpr ⟨x, hx, rfl⟩))
    split at this
    · rename_i hp
      cases path_inj K.paths hx hth hp
      rwa [Thread.effect_prio he, (Thread.effect_seen he).1] at this
    · exact this

/-- **Moving the paths moves nothing else.** -/
theorem moved_run {upTo : Time} {s r : Sys V P} (hr : RunsTo upTo s r) : ∀ {c : Option Key}, Kept s c → z.Blind s.lang →
    (∀ e ∈ r.store, Known U e.key) → (∀ x ∈ r.threads, U x.prio x.path) →
    ((∀ e ∈ s.store, Known U e.key) ∧ ∀ x ∈ s.threads, U x.prio x.path) ∧ (Good U s → RunsTo upTo (z.sys s) (z.sys r)) := by
  induction hr with
  | @done s hn =>
    intro c K H hs ht
    refine ⟨⟨hs, ht⟩, fun g => .done ?_⟩
    simp only [Sys.step?, z.next g] at hn ⊢
    cases hx : s.next with
    | none => rfl
    | some x =>
      simp only [hx] at hn
      simp only [Option.map_some, key]
      split at hn
      · cases hn
      · rename_i h; rw [if_neg h]
  | @step s s₁ r hs' hr ih =>
    intro c K H hs ht
    unfold Sys.step? at hs'
    split at hs'
    · rename_i th k hn
      split at hs'
      · rename_i hk
        cases hs'
        obtain ⟨hth, _, _⟩ := Sys.next_spec hn
        have hl := (Sys.act_lang s th).1
        obtain ⟨⟨b1, b2⟩, h⟩ := ih (K.step hn) (by unfold Blind; rw [hl]; exact H) hs ht
        refine ⟨known_back K hth b1 b2, fun g => .step (s₁ := z.sys (s.act th)) ?_ (h (g.act (κ := k) hth b1 b2))⟩
        simp only [Sys.step?, z.next g, hn, Option.map_some, key, if_pos hk, z.sys_act H g hth]
      · cases hs'
    · cases hs'

end Move

/-! ## The list of threads has no order that matters -/

theorem Sys.next_perm {s t : Sys V P} {c : Option Key} (K : Kept s c) (hp : s.threads.Perm t.threads) (hs : t.store = s.store) :
    t.next = s.next := by
  have hc : s.cands.Perm t.cands := by
    simp only [Sys.cands, hs]; exact hp.filterMap _
  have key : ∀ x ∈ s.cands, ∀ y ∈ s.cands, x.2 = y.2 → x = y := by
    intro x hx y hy h
    simp only [Sys.cands, List.mem_filterMap, Option.map_eq_some_iff] at hx hy
    obtain ⟨a, ha, k, hk, rfl⟩ := hx
    obtain ⟨b, hb, k', hk', rfl⟩ := hy
    simp only at h
    subst h
    have : a.path = b.path := by
      have := (Thread.nextKey_step hk).symm.trans (Thread.nextKey_step hk')
      exact congrArg Step.thread this
    cases path_inj K.paths ha hb this
    rfl
  have B := earlierBy_beats (fun x : Thread V P × Key => x.2)
  show best (earlierBy _) (fun _ => True) t.cands = best (earlierBy _) (fun _ => True) s.cands
  cases h : best (earlierBy (fun x : Thread V P × Key => x.2)) (fun _ => True) s.cands with
  | none =>
    rw [best_eq_none_iff] at h ⊢
    exact fun x hx => h x (hc.mem_iff.mpr hx)
  | some x =>
    obtain ⟨hx, _, hmin⟩ := best_isBest B h
    cases h' : best (earlierBy (fun x : Thread V P × Key => x.2)) (fun _ => True) t.cands with
    | none => exact absurd trivial (best_eq_none_iff.mp h' x (hc.mem_iff.mp hx))
    | some y =>
      obtain ⟨hy, _, hmin'⟩ := best_isBest B h'
      have hy := hc.mem_iff.mpr hy
      have := Key.le_antisymm (Key.not_lt.mp (hmin y hy trivial)) (Key.not_lt.mp (hmin' x (hc.mem_iff.mp hx) trivial))
      rw [key x hx y hy this]

theorem Kept.perm {s : Sys V P} {c : Option Key} (K : Kept s c) {l : List (Thread V P)} (hp : s.threads.Perm l) :
    Kept { s with threads := l } c := by
  have m : ∀ x, x ∈ l → x ∈ s.threads := fun x h => hp.mem_iff.mpr h
  exact { paths := (hp.map _).nodup_iff.mp K.paths, keys := K.keys, fresh := fun e he th h => K.fresh e he th (m th h),
          underT := fun x hx th h => K.underT x (m x hx) th (m th h), underS := fun e he th h => K.underS e he th (m th h),
          reads := K.reads, dep := K.dep, later := fun th h => K.later th (m th h), seen := fun th h => K.seen th (m th h),
          placed := fun th h => K.placed th (m th h) }

/-- Threads listed in another order run the same. -/
theorem listed_in_any_order {upTo : Time} {s r : Sys V P} (hr : RunsTo upTo s r) : ∀ {c : Option Key}, Kept s c → ∀ {l},
    s.threads.Perm l → ∃ l', RunsTo upTo { s with threads := l } { r with threads := l' } ∧ r.threads.Perm l' := by
  induction hr with
  | @done s hn =>
    intro c K l hp
    refine ⟨l, .done ?_, hp⟩
    have := Sys.next_perm (t := { s with threads := l }) K hp rfl
    simp only [Sys.step?, this] at hn ⊢
    cases h : s.next with
    | none => rfl
    | some x =>
      simp only [h] at hn ⊢
      split at hn
      · cases hn
      · rename_i h'; rw [if_neg h']
  | @step s s₁ r hs' hr ih =>
    intro c K l hp
    unfold Sys.step? at hs'
    split at hs'
    · rename_i th k hn
      split at hs'
      · rename_i hk
        cases hs'
        have hnext := Sys.next_perm (t := { s with threads := l }) K hp rfl
        obtain ⟨t', w, rd, ch, he⟩ := Thread.effect_isSome (lang := s.lang) (W := s.window) (Sys.next_spec hn).2.1
        obtain ⟨l', h1, h2⟩ := ih (K.step hn) (l := (l.map fun x => if x.path = th.path then t' else x) ++ ch.toList) (by
          simp only [Sys.act, he]
          exact (hp.map _).append_right _)
        refine ⟨l', .step ?_ h1, h2⟩
        simp only [Sys.step?, hnext, hn, if_pos hk, Sys.act, he]
      · cases hs'
    · cases hs'

/-! ## Loops in any order -/

/-- Renumbering the top-level threads. -/
def renumber (π : Nat → Nat) : List Nat → List Nat
  | [] => []
  | i :: p => π i :: p

/-- Each name belongs to one top-level thread. What comes from outside keeps its
own number. -/
def Roots (π : Nat → Nat) (root : Rank → Nat) (r : Rank) (p : List Nat) : Prop :=
  ∃ i, p.head? = some i ∧ (i = root r ∨ (r.level < 0 ∧ π i = i))

/-- Renumbering, where each name has its own top-level thread. -/
def Move.renumber {π : Nat → Nat} (hπ : ∀ i j, π i = π j → i = j) (root : Rank → Nat)
    (hroot : ∀ r : Rank, r.level < 0 → π (root r) = root r) : Move (Roots π root) where
  f := _root_.renumber π
  inj {p q} := by
    constructor
    · intro h
      cases p <;> cases q <;> simp only [_root_.renumber, List.cons.injEq, reduceCtorEq] at h ⊢
      exact ⟨hπ _ _ h.1, h.2⟩
    · rintro rfl; rfl
  child {r p} k h := by
    cases p with
    | nil => simp [Roots] at h
    | cons i p => rfl
  order {r p q} hp hq := by
    obtain ⟨i, hi, hi'⟩ := hp
    obtain ⟨j, hj, hj'⟩ := hq
    cases p with
    | nil => cases hi
    | cons a p =>
      cases q with
      | nil => cases hj
      | cons b q =>
        cases hi; cases hj
        have : compare (π i) (π j) = compare i j := by
          rcases hi' with rfl | ⟨h, hi'⟩
          · rcases hj' with rfl | ⟨h, hj'⟩
            · simp only [Std.ReflCmp.compare_self]
            · rw [hroot r h, hj']
          · rcases hj' with rfl | ⟨_, hj'⟩
            · rw [hroot r h, hi']
            · rw [hi', hj']
        show List.compareLex compare _ _ = List.compareLex compare _ _
        simp only [_root_.renumber, List.compareLex_cons_cons, this]

/-- **The order the loops are written in changes nothing.** `s` starts some
threads, and `r` is where that gets to. Number the top-level threads another way
with `π`, and list them in any order. If each name belongs to one top-level
thread, and what comes from outside keeps its number, the session does just the same: every entry has the same address, time,
round and value, and every thread saw the same, with only the paths moved. -/
theorem loops_in_any_order {upTo : Time} {s r : Sys V P} (hw : s.WellFormed) (hr : RunsTo upTo s r)
    {π : Nat → Nat} (hπ : ∀ i j, π i = π j → i = j) {root : Rank → Nat} (hroot : ∀ r : Rank, r.level < 0 → π (root r) = root r)
    (new : ∀ th ∈ s.threads, th.last = none ∧ th.status = .running)
    (hs : ∀ e ∈ r.store, Roots π root e.key.step.prio e.key.step.thread) (ht : ∀ x ∈ r.threads, Roots π root x.prio x.path)
    (blind : (Move.renumber hπ root hroot).Blind s.lang) {l : List (Thread V P)} (hl : s.threads.Perm l) :
    ∃ l', r.threads.Perm l' ∧
      RunsTo upTo ((Move.renumber hπ root hroot).sys { s with threads := l }) ((Move.renumber hπ root hroot).sys { r with threads := l' }) := by
  obtain ⟨l', h1, h2⟩ := listed_in_any_order hr hw.inv hl
  have K : Kept { s with threads := l } none := hw.inv.perm hl
  obtain ⟨⟨a1, a2⟩, h3⟩ := (Move.renumber hπ root hroot).moved_run h1 K blind hs (fun x hx => ht x (h2.mem_iff.mpr hx))
  refine ⟨l', h2, h3 ⟨a1, fun th hth => ?_⟩⟩
  obtain ⟨a, b⟩ := new th (hl.mem_iff.mpr hth)
  exact ⟨a2 th hth, by simp [a], by simp [b], by simp [b]⟩

/-! ## A `get` doesn't depend on whose turn it is -/

/-- **What a thread of a higher priority does at this moment is seen.** Not only
that one: the newest there is, so nothing older than it. Its round must be no
later than the `get`'s: one woken by a cue comes after all that slept to this
moment, whatever its priority. -/
theorem get_sees_higher_priority {s : Store V} (hu : KeysUnique s) {at_ : Addr → Bool} {p : List Nat} {k : Key} {e : Entry V} (he : e ∈ s)
    (ha : at_ e.addr = true) (ht : e.key.time = k.time) (hr : e.key.round = k.round) (hl : e.key.step.prio.level < k.step.prio.level) :
    ∃ x, s.get { addr := at_, own := some p } k = some x ∧ e.key ≤ x.key := by
  have hk : e.key < k := by
    have h : compare e.key.step k.step = .lt := by
      change Step.cmp e.key.step k.step = .lt
      simp only [Step.cmp, compareLex, compareOn, Rank.lt_of_level hl]
      rfl
    change Key.cmp e.key k = .lt
    rw [Key.cmp_unfold, ht, hr, h]; simp [Std.ReflCmp.compare_self]
  have sees : (Look.mk at_ (some p) none).Sees k e := ⟨ha, .inr (.inr (.inr (.inr hl)))⟩
  have pass : (Look.mk at_ (some p) none).Passes s k e := by simp [Look.Passes]
  cases h : s.get { addr := at_, own := some p } k with
  | none => exact absurd ⟨sees, pass⟩ (fun h' => best_eq_none_iff.mp h e he ⟨h', hk⟩)
  | some x => exact ⟨x, rfl, ((get_eq_some_iff hu).mp h).2.2.2 e he sees pass hk⟩

/-- **A `get` in a program sees the same wherever its thread comes in the round**
(decision D25). `k` and `k'` are two places the same `get` might be made from,
at one time and in one round: with another name, say. All they must agree on is
what the thread has done itself. A guard changes nothing about that, as its
floor is before now. -/
theorem get_same_in_any_place {s : Store V} {at_ : Addr → Bool} {g : Option (Guard V)} {p : List Nat} {k k' : Key} (hg : ∀ x, g = some x → x.floor ≤ k.time) (ht : k.time = k'.time)
    (hr : k.round = k'.round) (hl : k.step.prio.level = k'.step.prio.level)
    (own : ∀ e ∈ s, e.key.step.thread = p → (e.key < k ↔ e.key < k')) :
    s.get { addr := at_, own := some p, guard := g } k = s.get { addr := at_, own := some p, guard := g } k' := by
  refine best_congr_pred fun e he => ?_
  have hs : (Look.mk at_ (some p) g).Sees k e ↔ (Look.mk at_ (some p) g).Sees k' e := by simp only [Look.Sees, ht, hr, hl]
  have hp : (Look.mk at_ (some p) g).Passes s k e ↔ (Look.mk at_ (some p) g).Passes s k' e := by
    unfold Look.Passes
    cases g with
    | none => exact Iff.rfl
    | some x =>
      have := hg x rfl
      refine and_congr_right fun _ => not_congr (exists_congr fun y => and_congr_right fun _ => and_congr_right fun _ => and_congr_right fun _ =>
        and_congr_right fun hy => ?_)
      exact ⟨fun _ => Key.lt_of_time_lt (ht ▸ Time.lt_of_lt_of_le hy this), fun _ => Key.lt_of_time_lt (Time.lt_of_lt_of_le hy this)⟩
  rw [← hs, ← hp]
  refine and_congr_right fun ⟨h, _⟩ => ?_
  rcases h.2 with h | h | h | h | h
  · cases h
  · cases h; exact own e he rfl
  · have g : ∀ q : Key, q.time = k.time → (e.key < q ↔ e.key.time < k.time) := fun q hq =>
      ⟨fun x => (Time.lt_or_eq_of_le (hq ▸ Key.time_le_of_lt x)).resolve_right h, fun x => Key.lt_of_time_lt (hq.symm ▸ x)⟩
    rw [g k rfl, g k' ht.symm]
  · by_cases h' : e.key.time = k.time
    · have g : ∀ q : Key, q.time = k.time → q.round = k.round → (e.key < q ↔ e.key.round < k.round) := fun q hq hq' =>
        ⟨fun x => Nat.lt_of_le_of_ne (hq' ▸ Key.round_le_of_lt x (h'.trans hq.symm)) h,
          fun x => Key.lt_of_round_lt (h'.trans hq.symm) (hq'.symm ▸ x)⟩
      rw [g k rfl rfl, g k' ht.symm hr.symm]
    · have g : ∀ q : Key, q.time = k.time → (e.key < q ↔ e.key.time < k.time) := fun q hq =>
        ⟨fun x => (Time.lt_or_eq_of_le (hq ▸ Key.time_le_of_lt x)).resolve_right h', fun x => Key.lt_of_time_lt (hq.symm ▸ x)⟩
      rw [g k rfl, g k' ht.symm]
  · have g : ∀ q : Key, q.time = k.time → q.round = k.round → q.step.prio.level = k.step.prio.level →
        (e.key < q ↔ e.key.time < k.time ∨ (e.key.time = k.time ∧ e.key.round ≤ k.round)) := by
      intro q h1 h2 h3
      constructor
      · intro x
        rcases Time.lt_or_eq_of_le (Key.time_le_of_lt x) with y | y
        · exact Or.inl (h1 ▸ y)
        · exact Or.inr ⟨h1 ▸ y, h2 ▸ Key.round_le_of_lt x y⟩
      · rintro (y | ⟨y, z⟩)
        · exact Key.lt_of_time_lt (h1.symm ▸ y)
        · rcases Nat.lt_or_eq_of_le z with z | z
          · exact Key.lt_of_round_lt (y.trans h1.symm) (h2.symm ▸ z)
          · rw [Key.lt_def, Key.cmp_unfold, Time.compare_eq_eq.mpr (y.trans h1.symm), Nat.compare_eq_eq.mpr (z.trans h2.symm)]
            show (Ordering.eq.then (Ordering.eq.then (Step.cmp e.key.step q.step))) = .lt
            simp only [Step.cmp, compareLex, compareOn, Rank.lt_of_level (h3.symm ▸ h)]
            rfl
    rw [g k rfl rfl rfl, g k' ht.symm hr.symm hl.symm]

#print axioms get_same_in_any_place
#print axioms get_sees_higher_priority
#print axioms Move.moved_run
#print axioms listed_in_any_order
#print axioms loops_in_any_order

/-! ## The two small languages don't look at paths -/

namespace Move
variable {U : Rank → List Nat → Prop} (z : Move U)

theorem blind_lang : z.Blind (fun _ => Lang.eval) := by
  intro p pr sn
  show Lang.walk none pr (sn.map (Option.map z.entry)) = Lang.walk none pr sn
  generalize (none : Option (String × Lang.Val)) = c
  induction sn generalizing pr c with
  | nil => cases c <;> cases pr <;> rfl
  | cons o sn ih =>
    cases c with
    | some nm => exact ih _ _
    | none =>
      cases pr with
      | nil => rfl
      | cons i is =>
        simp only [List.map_cons, Lang.walk, ih]
        cases o with
        | none => rfl
        | some e => obtain ⟨a, k, v⟩ := e; cases i <;> rcases v with (_ | _ | n) | b | _ | _ | _ | _ <;> rfl

open Tempo in
/-- The same instruction, but that the tempo it has just read has its path moved. -/
inductive Same : Tempo.Instr → Tempo.Instr → Prop
  | refl i : Same i i
  | aim b g : Same (.aim b (g.map z.entry)) (.aim b g)
  | seek q ph b g : Same (.seek q ph b (g.map z.entry)) (.seek q ph b g)
  | land q ph b g : Same (.land q ph b (g.map z.entry)) (.land q ph b g)
  | seekPlaying q ph b g : Same (.seekPlaying q ph b (g.map z.entry)) (.seekPlaying q ph b g)
  | landPlaying q ph b g : Same (.landPlaying q ph b (g.map z.entry)) (.landPlaying q ph b g)

/-- The same place in the same program, but for that. Only the instruction in hand can hold one. -/
def Alike : Tempo.Cfg → Tempo.Cfg → Prop
  | ⟨st, []⟩, ⟨st', []⟩ => st = st'
  | ⟨st, i :: is⟩, ⟨st', j :: js⟩ => st = st' ∧ z.Same i j ∧ is = js
  | _, _ => False

theorem Alike.refl (c : Tempo.Cfg) : z.Alike c c := by
  obtain ⟨st, todo⟩ := c
  cases todo with
  | nil => rfl
  | cons i is => exact ⟨rfl, .refl i, rfl⟩

theorem lines_moved (o : Option (Entry Tempo.Val)) : Tempo.linesOf (o.map z.entry) = Tempo.linesOf o := by
  cases o with | none => rfl | some e => obtain ⟨a, k, v⟩ := e; cases v <;> rfl
theorem due_moved (h : Rat → Rat) (p : Tempo.Per) (lead b : Rat) (o : Option (Entry Tempo.Val)) :
    Tempo.due h p lead b (o.map z.entry) = Tempo.due h p lead b o := by
  unfold Tempo.due Tempo.heardAt; rw [z.lines_moved]

theorem shift_moved (o : Option (Entry Tempo.Val)) : Tempo.shiftOf (o.map z.entry) = Tempo.shiftOf o := by
  cases o with | none => rfl | some e => obtain ⟨a, k, v⟩ := e; cases v <;> rfl
theorem led_moved (o : Option (Entry Tempo.Val)) : Tempo.ledOf (o.map z.entry) = Tempo.ledOf o := by
  cases o with | none => rfl | some e => obtain ⟨a, k, v⟩ := e; cases v <;> rfl
theorem stopped_moved (o : Option (Entry Tempo.Val)) : Tempo.stoppedOf (o.map z.entry) = Tempo.stoppedOf o := by
  cases o with | none => rfl | some e => obtain ⟨a, k, v⟩ := e; rcases v with _ | _ | _ | _ | _ | (_ | _) <;> rfl
theorem started_moved (now : Time) (o : Option (Entry Tempo.Val)) : Tempo.startedOf now (o.map z.entry) = Tempo.startedOf now o := by
  cases o with | none => rfl | some e => obtain ⟨a, k, v⟩ := e; rcases v with _ | _ | _ | _ | _ | (_ | _) <;> rfl
theorem time_moved (o : Option (Entry Tempo.Val)) : (o.map z.entry).map (·.key.time) = o.map (·.key.time) := by
  cases o <;> rfl

theorem alike_act (h : Rat → Rat) {c c' : Tempo.Cfg} (H : z.Alike c c') : c.act h = c'.act h := by
  obtain ⟨st, todo⟩ := c
  obtain ⟨st', todo'⟩ := c'
  cases todo <;> cases todo' <;> simp only [Alike] at H
  · rw [H]
  · obtain ⟨rfl, hs, rfl⟩ := H
    cases hs <;> simp only [Tempo.Cfg.act, z.due_moved]

theorem alike_step (h : Rat → Rat) {c c' : Tempo.Cfg} (H : z.Alike c c') (o : Option (Entry Tempo.Val)) :
    z.Alike (c.step h (o.map z.entry)) (c'.step h o) := by
  obtain ⟨st, todo⟩ := c
  obtain ⟨st', todo'⟩ := c'
  cases todo <;> cases todo' <;> simp only [Alike] at H
  · rw [H]; exact .refl z _
  · obtain ⟨rfl, hs, rfl⟩ := H
    obtain ⟨now, beat, own, lead, first⟩ := st
    have look {c c' : Tempo.Cfg} (h : c = c') : z.Alike c c' := h ▸ .refl z c
    cases hs with
    | refl =>
      rename_i i _
      cases i
      case toBeat => exact ⟨rfl, .aim _ _, rfl⟩
      case link => cases own <;> (simp only [Tempo.Cfg.step, z.lines_moved]; exact ⟨rfl, .seek _ _ _ _, rfl⟩)
      case again => simp only [Tempo.Cfg.step, z.lines_moved]; exact ⟨rfl, .seek _ _ _ _, rfl⟩
      case reckon => simp only [Tempo.Cfg.step, z.lines_moved]; exact ⟨rfl, .seekPlaying _ _ _ _, rfl⟩
      case seek => simp only [Tempo.Cfg.step, z.shift_moved]; exact look rfl
      case seekPlaying => simp only [Tempo.Cfg.step, z.shift_moved]; exact look rfl
      case aim => cases o <;> exact look rfl
      case land => cases o <;> exact look rfl
      case landPlaying => cases o <;> exact look rfl
      all_goals
        refine look ?_
        simp only [Tempo.Cfg.step, Tempo.heardAt, z.lines_moved, z.led_moved, z.stopped_moved, z.started_moved, z.time_moved]
    | aim b g => cases o <;> (simp only [Tempo.Cfg.step, Option.map_none, Option.map_some, z.due_moved]; exact look rfl)
    | seek q ph b g => simp only [Tempo.Cfg.step, z.shift_moved]; exact ⟨rfl, .land _ _ _ _, rfl⟩
    | land q ph b g => cases o <;> (simp only [Tempo.Cfg.step, Option.map_none, Option.map_some, z.due_moved]; exact look rfl)
    | seekPlaying q ph b g => simp only [Tempo.Cfg.step, z.shift_moved]; exact ⟨rfl, .landPlaying _ _ _ _, rfl⟩
    | landPlaying q ph b g => cases o <;> (simp only [Tempo.Cfg.step, Option.map_none, Option.map_some, z.due_moved]; exact look rfl)

theorem blind_tempo (h : Rat → Rat) : z.Blind (Tempo.eval h) := by
  intro p pr sn
  show ((pr.walk h (sn.map (Option.map z.entry))).act h) = (pr.walk h sn).act h
  refine z.alike_act h ?_
  suffices ∀ c c', z.Alike c c' → z.Alike (c.walk h (sn.map (Option.map z.entry))) (c'.walk h sn) from this _ _ (.refl z _)
  induction sn with
  | nil => exact fun _ _ H => H
  | cons o sn ih => exact fun _ _ H => ih _ _ (z.alike_step h H o)
end Move

#print axioms Move.blind_lang
#print axioms Move.blind_tempo
