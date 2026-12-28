-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Sound

/-
# Determinism: a live session equals the reference

The live runtime cannot run the reference directly: inputs arrive while it
runs, it runs in batches whenever the audio clock says so, and it trims the
store as it goes. `live_eq_reference` says none of that changes what any
thread sees, as long as two rules are kept:

* no input is delivered at a time the scheduler has already run past;
* nothing is trimmed less than a window behind the scheduler.

So when batches end, how big they are, and when inputs arrive (on time) change
nothing: a DAW bounce, a live take and a re-run see the same thing.

The proof runs the live session and the reference side by side (`Sim`). They
differ only in entries no thread can read yet (inputs not delivered, all later
than anything run so far) and entries no thread can read any more (trimmed,
each hidden by a newer entry at the same address before the horizon).
-/

set_option linter.unusedSectionVars false
set_option linter.deprecated false
set_option linter.unusedVariables false

variable {V P : Type}

open Store

/-- What happens in a live session, in order. -/
inductive Op (V : Type) where
  /-- Input arrives: MIDI, OSC, a knob, DAW automation, a block's worth at once. -/
  | deliver (es : Store V)
  /-- The scheduler runs everything before `upTo`. -/
  | run (upTo : Time)
  /-- Drop what the window no longer needs. -/
  | trim (h : Time)

def Op.inputs : List (Op V) → Store V
  | [] => []
  | .deliver es :: ops => es ++ Op.inputs ops
  | _ :: ops => Op.inputs ops

/-- The two rules a live session keeps. `f` is how far the scheduler has run.
Inputs are delivered at or after `f`. Trims stay a window behind `f`. -/
def Keeps (W : Rat) : Time → List (Op V) → Prop
  | _, [] => True
  | f, .deliver es :: ops => (∀ e ∈ es, f ≤ e.key.time) ∧ Keeps W f ops
  | f, .run upTo :: ops => Keeps W (max f upTo) ops
  | f, .trim h :: ops => h + W ≤ f ∧ Keeps W f ops

inductive Live : Sys V P → List (Op V) → Sys V P → Prop
  | nil {s : Sys V P} : Live s [] s
  | deliver {s s' : Sys V P} {es ops} :
      Live { s with store := s.store ++ es } ops s' → Live s (.deliver es :: ops) s'
  | run {s s₁ s' : Sys V P} {upTo ops} :
      RunsTo upTo s s₁ → Live s₁ ops s' → Live s (.run upTo :: ops) s'
  | trim {s s' : Sys V P} {h ops} :
      Live { s with store := s.store.trim h } ops s' → Live s (.trim h :: ops) s'

/-- What a run produces that anyone can hear or see: what each thread saw
and how it ended. (Sound comes from what threads saw, so it follows.) -/
def Sys.observed (s : Sys V P) : List (Seen V × Status V) :=
  s.threads.map fun th => (th.seen, th.status)

/-! ## Facts about the pieces -/

theorem Keeps.inputs_ge {W : Rat} : ∀ {f : Time} {ops : List (Op V)}, Keeps W f ops →
    ∀ e ∈ Op.inputs ops, f ≤ e.key.time
  | _, [], _ => by simp [Op.inputs]
  | f, .deliver es :: ops, ⟨hes, hk⟩ => by
    intro e he
    simp only [Op.inputs, List.mem_append] at he
    rcases he with he | he
    · exact hes e he
    · exact hk.inputs_ge e he
  | f, .run u :: ops, hk => by
    intro e he
    exact Time.le_trans (Time.le_max_left _ _) ((show Keeps W (max f u) ops from hk).inputs_ge e he)
  | f, .trim h :: ops, ⟨_, hk⟩ => by
    intro e he
    exact hk.inputs_ge e he

namespace Sys

theorem act_window (s : Sys V P) (th : Thread V P) : (s.act th).window = s.window := by
  unfold act; split <;> rfl

theorem step?_eq_some {s s' : Sys V P} {u : Time} (h : s.step? u = some s') :
    ∃ th κ, s.next = some (th, κ) ∧ κ.time < u ∧ s' = s.act th := by
  unfold step? at h
  split at h
  · rename_i th κ hn
    split at h
    · cases h; exact ⟨th, κ, hn, by assumption, rfl⟩
    · cases h
  · cases h

theorem step?_of_next {s : Sys V P} {u : Time} {th : Thread V P} {κ : Key}
    (hn : s.next = some (th, κ)) (hu : κ.time < u) : s.step? u = some (s.act th) := by
  simp [step?, hn, hu]

/-- The scheduler stops at `u` exactly when nothing can act before `u`. -/
theorem step?_eq_none {s : Sys V P} {u : Time} :
    s.step? u = none ↔ ∀ th ∈ s.threads, ∀ k, th.nextKey s.store = some k → u ≤ k.time := by
  constructor
  · intro h th hth k hk
    cases hn : s.next with
    | none =>
      have : (th, k) ∈ s.cands := by
        simp only [cands, List.mem_filterMap, Option.map_eq_some_iff]; exact ⟨th, hth, k, hk, rfl⟩
      exact absurd (best_eq_none_iff.mp hn _ this) (by simp)
    | some p =>
      obtain ⟨th₀, κ₀⟩ := p
      obtain ⟨_, _, hmin⟩ := next_spec hn
      have hge : u ≤ κ₀.time := by
        simp only [step?, hn] at h
        split at h
        · cases h
        · exact Time.not_lt.mp ‹_›
      exact Time.le_trans hge (Key.time_le_of_le (hmin th hth k hk))
  · intro h
    cases hn : s.next with
    | none => simp [step?, hn]
    | some p =>
      obtain ⟨th₀, κ₀⟩ := p
      obtain ⟨hth₀, hk₀, _⟩ := next_spec hn
      have := h th₀ hth₀ κ₀ hk₀
      simp only [step?, hn]
      split
      · exact absurd ‹κ₀.time < u› (Time.not_lt.mpr this)
      · rfl

/-- Different threads never want the same key. -/
theorem cands_keys_nodup {s : Sys V P} (hp : (s.threads.map (·.path)).Nodup) :
    (s.cands.map (·.2)).Nodup := by
  unfold cands
  generalize s.threads = ths at hp ⊢
  induction ths with
  | nil => simp
  | cons th ths ih =>
    rw [List.map_cons, List.nodup_cons] at hp
    rw [List.filterMap_cons]
    cases hk : th.nextKey s.store with
    | none => simpa using ih hp.2
    | some k =>
      simp only [Option.map_some, List.map_cons, List.nodup_cons]
      refine ⟨?_, ih hp.2⟩
      intro hmem
      obtain ⟨p, hp₁, hp₂⟩ := List.mem_map.mp hmem
      obtain ⟨th₃, hth₃, hp₃⟩ := List.mem_filterMap.mp hp₁
      obtain ⟨k₃, hk₃, heq⟩ := Option.map_eq_some_iff.mp hp₃
      subst heq
      simp only at hp₂
      subst hp₂
      have h1 := Thread.nextKey_step hk
      have h2 := Thread.nextKey_step hk₃
      have : th₃.path = th.path := by
        have := congrArg Step.thread (h2.symm.trans h1)
        exact this
      exact hp.1 (List.mem_map.mpr ⟨th₃, hth₃, this⟩)

end Sys

/-- Running to `T` can be cut at any earlier time. -/
theorem RunsTo.split {u T : Time} {s s₂ : Sys V P} (h : RunsTo T s s₂) (hu : u ≤ T) :
    ∃ s₁, RunsTo u s s₁ ∧ RunsTo T s₁ s₂ := by
  induction h with
  | done hn =>
    rename_i s
    refine ⟨s, .done ?_, .done hn⟩
    rw [Sys.step?_eq_none] at hn ⊢
    intro th hth k hk
    exact Time.le_trans hu (hn th hth k hk)
  | step hs hrest ih =>
    rename_i s s₁ s₂
    obtain ⟨th, κ, hn, hκ, rfl⟩ := Sys.step?_eq_some hs
    by_cases hκu : κ.time < u
    · obtain ⟨s₃, h₁, h₂⟩ := ih
      exact ⟨s₃, .step (Sys.step?_of_next hn hκu) h₁, h₂⟩
    · refine ⟨s, .done ?_, .step hs hrest⟩
      simp only [Sys.step?, hn]
      split
      · exact absurd ‹κ.time < u› hκu
      · rfl

theorem RunsTo.window {u : Time} {s s' : Sys V P} (h : RunsTo u s s') : s'.window = s.window := by
  induction h with
  | done _ => rfl
  | step hs _ ih =>
    obtain ⟨th, κ, _, _, rfl⟩ := Sys.step?_eq_some hs
    rw [ih, Sys.act_window]

theorem RunsTo.trans {u u' : Time} {s s₁ s₂ : Sys V P} (h₁ : RunsTo u s s₁) (h₂ : RunsTo u' s₁ s₂)
    (hu : u ≤ u') : RunsTo u' s s₂ := by
  revert h₂
  induction h₁ with
  | done _ => exact id
  | step hs _ ih =>
    intro h₂
    obtain ⟨th, κ, hn, hκ, rfl⟩ := Sys.step?_eq_some hs
    exact .step (Sys.step?_of_next hn (by time_arith)) (ih h₂)

/-- How far a session runs. -/
def Op.reach : Time → List (Op V) → Time
  | f, [] => f
  | f, .deliver _ :: ops => Op.reach f ops
  | f, .run u :: ops => Op.reach (max f u) ops
  | f, .trim _ :: ops => Op.reach f ops

theorem Op.le_reach : ∀ (f : Time) (ops : List (Op V)), f ≤ Op.reach f ops
  | f, [] => Time.le_refl f
  | f, .deliver _ :: ops => Op.le_reach f ops
  | f, .run u :: ops => Time.le_trans (Time.le_max_left f u) (Op.le_reach (max f u) ops)
  | f, .trim _ :: ops => Op.le_reach f ops

/-- The reference starts with every input of the session already stored. -/
def Sys.withInputs (s : Sys V P) (ops : List (Op V)) : Sys V P :=
  { s with store := s.store ++ Op.inputs ops }

/-! ## Hidden entries do not change a `get` -/

/-! ## Running side by side -/

/-- How a live session `L` and the reference `R` stand while they run side
by side. Both have run everything before `f`. `Q` is input not yet delivered
to the live session. The live store lacks only `Q` and entries it trimmed,
each hidden behind a newer live entry at the same address, more than a window
before `f`. -/
structure Sim (W : Rat) (f : Time) (Q : Store V) (L R : Sys V P) : Prop where
  threads : L.threads = R.threads
  windowL : L.window = W
  windowR : R.window = W
  windowPos : 0 ≤ W
  lang    : L.lang = R.lang
  kept    : ∃ c, Kept R c
  keysLP  : KeysUnique (L.store ++ Q)
  sub     : ∀ e ∈ L.store ++ Q, e ∈ R.store
  hidden  : ∀ e ∈ R.store, e ∉ L.store → e ∉ Q →
              ∃ e' ∈ L.store, e'.addr = e.addr ∧ e.key < e'.key ∧ e'.key.time + W < f
  done    : ∀ th ∈ R.threads, ∀ k, th.nextKey R.store = some k → f ≤ k.time

namespace Sim

variable {W : Rat} {f u : Time} {Q : Store V} {L R : Sys V P}

theorem keysR (S : Sim W f Q L R) : KeysUnique R.store := S.kept.elim fun _ K => K.keys

theorem keysL (S : Sim W f Q L R) : KeysUnique L.store := keysUnique_of_append S.keysLP

theorem memL (S : Sim W f Q L R) {e : Entry V} (he : e ∈ L.store) : e ∈ R.store :=
  S.sub e (List.mem_append_left _ he)

/-- A trimmed entry is never something a waiting thread is waiting for: it
would have woken the thread before `f` already. -/
theorem no_dropped_sync (S : Sim W f Q L R) {th : Thread V P} (hth : th ∈ R.threads)
    {addrs : Want V} {since : Key}
    (hst : th.status = .waiting addrs since ∨ ∃ till, th.status = .waitingTill addrs since till)
    {d : Entry V} (hd : d ∈ R.store) (hda : addrs.Takes since d) (hdk : since < d.key) :
    d ∈ L.store ∨ d ∈ Q := by
  refine Classical.byContradiction fun hn => ?_
  obtain ⟨e', _, _, hlt, ht⟩ := S.hidden d hd (fun h => hn (Or.inl h)) (fun h => hn (Or.inr h))
  have hW := S.windowPos
  cases hs : R.store.sync addrs since with
  | none => exact absurd hdk (sync_eq_none_iff.mp hs d hd hda)
  | some a =>
    obtain ⟨_, _, _, hmin⟩ := sync_some_mem hs
    have h2 := Key.time_le_of_le (hmin d hd hda hdk)
    have h3 := Key.time_le_of_lt hlt
    rcases hst with hst | ⟨till, hst⟩
    · have hk : th.nextKey R.store = some ⟨a.key.time, a.key.round + 1, th.step⟩ := by
        simp [Thread.nextKey, hst, hs]
      have h1 := S.done th hth _ hk
      simp only at h1
      time_arith
    · by_cases ht : a.key.time < till
      · have hk : th.nextKey R.store = some ⟨a.key.time, a.key.round + 1, th.step⟩ := by
          simp [Thread.nextKey, hst, cueBy_eq_some hs ht]
        have h1 := S.done th hth _ hk
        simp only at h1
        time_arith
      · have hk : th.nextKey R.store = some ⟨till, 0, th.step⟩ := by
          have : R.store.cueBy addrs since till = none :=
            cueBy_eq_none fun x hx => by rw [hs] at hx; cases hx; exact Time.not_lt.mp ht
          simp [Thread.nextKey, hst, this]
        have h1 := S.done th hth _ hk
        simp only at h1
        time_arith

/-- Before `u`, a waiting thread finds the same entry in both stores. -/
theorem sync_below (S : Sim W f Q L R) (hP : ∀ e ∈ Q, u ≤ e.key.time)
    {th : Thread V P} (hth : th ∈ R.threads) {addrs : Want V} {since : Key}
    (hst : th.status = .waiting addrs since ∨ ∃ till, th.status = .waitingTill addrs since till)
    {a : Entry V} (ha : a.key.time < u) :
    R.store.sync addrs since = some a ↔ L.store.sync addrs since = some a := by
  constructor
  · intro hs
    obtain ⟨haR, haa, hak, hmin⟩ := sync_some_mem hs
    have haL : a ∈ L.store := by
      rcases S.no_dropped_sync hth hst haR haa hak with h | h
      · exact h
      · have := hP a h; exact absurd ha (by time_arith)
    rw [sync_eq_some_iff S.keysL]
    exact ⟨haL, haa, hak, fun e he => hmin e (S.memL he)⟩
  · intro hs
    obtain ⟨haL, haa, hak, hmin⟩ := sync_some_mem hs
    rw [sync_eq_some_iff S.keysR]
    refine ⟨S.memL haL, haa, hak, fun e he hea hek => ?_⟩
    rcases S.no_dropped_sync hth hst he hea hek with h | h
    · exact hmin e h hea hek
    · have := hP e h
      exact Key.le_of_lt (Key.lt_of_time_lt (by time_arith))

/-- The same for a `sync` with a time to give up at, whether it finds
something before `u` or gives up before `u`. -/
theorem cueBy_below (S : Sim W f Q L R) (hP : ∀ e ∈ Q, u ≤ e.key.time)
    {th : Thread V P} (hth : th ∈ R.threads) {addrs : Want V} {since : Key} {till : Time}
    (hst : th.status = .waitingTill addrs since till) :
    (∀ a, a.key.time < u → (R.store.cueBy addrs since till = some a ↔ L.store.cueBy addrs since till = some a)) ∧
    (till < u → (R.store.cueBy addrs since till = none ↔ L.store.cueBy addrs since till = none)) := by
  have both := fun a ha => S.sync_below (a := a) hP hth (.inr ⟨till, hst⟩) ha
  have some_iff : ∀ a, a.key.time < u →
      (R.store.cueBy addrs since till = some a ↔ L.store.cueBy addrs since till = some a) := by
    intro a ha
    constructor
    · intro h; obtain ⟨h1, h2⟩ := cueBy_some h; exact cueBy_eq_some ((both a ha).mp h1) h2
    · intro h; obtain ⟨h1, h2⟩ := cueBy_some h; exact cueBy_eq_some ((both a ha).mpr h1) h2
  refine ⟨some_iff, fun ht => ?_⟩
  constructor
  · intro h
    cases hL : L.store.cueBy addrs since till with
    | none => rfl
    | some a =>
      have := (some_iff a (Time.lt_trans (cueBy_some hL).2 ht)).mpr hL
      rw [h] at this; cases this
  · intro h
    cases hR : R.store.cueBy addrs since till with
    | none => rfl
    | some a =>
      have := (some_iff a (Time.lt_trans (cueBy_some hR).2 ht)).mp hR
      rw [h] at this; cases this

/-- Before `u`, every thread wants the same key in both. -/
theorem nextKey_below (S : Sim W f Q L R) (hP : ∀ e ∈ Q, u ≤ e.key.time)
    {th : Thread V P} (hth : th ∈ R.threads) {k : Key} (hk : k.time < u) :
    th.nextKey R.store = some k ↔ th.nextKey L.store = some k := by
  cases hst : th.status with
  | running => simp [Thread.nextKey, hst]
  | waiting addrs since =>
    simp only [Thread.nextKey, hst, Option.map_eq_some_iff]
    constructor
    · rintro ⟨a, ha, rfl⟩
      exact ⟨a, (S.sync_below hP hth (.inl hst) hk).mp ha, rfl⟩
    · rintro ⟨a, ha, rfl⟩
      exact ⟨a, (S.sync_below hP hth (.inl hst) hk).mpr ha, rfl⟩
  | waitingTill addrs since till =>
    obtain ⟨hs, hn⟩ := S.cueBy_below hP hth hst
    simp only [Thread.nextKey, hst]
    constructor
    · intro h
      split at h
      · rename_i a ha; cases h; rw [(hs a hk).mp ha]
      · rename_i ha; cases h; rw [(hn hk).mp ha]
    · intro h
      split at h
      · rename_i a ha; cases h; rw [(hs a hk).mpr ha]
      · rename_i ha; cases h; rw [(hn hk).mpr ha]
  | stopped => simp [Thread.nextKey, hst]
  | failed => simp [Thread.nextKey, hst]

/-- A `get` made at or after `f` and before `u` gets the same answer in both:
pending input is all later, and a trimmed entry is hidden behind a newer one
that is still inside the window. -/
theorem get_agree (S : Sim W f Q L R) (hP : ∀ e ∈ Q, u ≤ e.key.time)
    {th : Thread V P} (hf : f ≤ th.time) (hu : th.time < u) {ask : Ask V} {back : Rat}
    (hb : 0 ≤ back ∧ back ≤ W) :
    R.store.get (th.look W ask) (th.getKey back) = L.store.get (th.look W ask) (th.getKey back) := by
  apply Store.get_sub_hidden S.keysL (fun e he => S.memL he)
  intro e he heL hea hek
  have hgk : (th.getKey back).time = th.time - back := rfl
  by_cases heP : e ∈ Q
  · have h1 := hP e heP
    have h2 := Key.time_le_of_lt hek
    rw [hgk] at h2
    exact absurd h1 (by time_arith)
  · obtain ⟨e', he', hea', hlt, ht⟩ := S.hidden e he heL heP
    have hlt' : e'.key.time < (th.getKey back).time := by rw [hgk]; time_arith
    exact ⟨e', he', hea', hlt', hlt, fun g hg => by rw [Thread.look_floor hg]; time_arith⟩

/-- So does a `sync` looking at its own moment. -/
theorem missed_agree (S : Sim W f Q L R) (hP : ∀ e ∈ Q, u ≤ e.key.time)
    {th : Thread V P} (hf : f ≤ th.time) (hu : th.time < u) (want : Want V) (heard : List Key) :
    R.store.missed want heard th.key = L.store.missed want heard th.key := by
  refine best_congr (earlierBy_beats _) S.keysR S.keysL fun e ⟨⟨_, het, _⟩, _⟩ => ⟨fun he => ?_, fun he => S.memL he⟩
  have het : e.key.time = th.time := het
  refine Classical.byContradiction fun heL => ?_
  by_cases heP : e ∈ Q
  · have := hP e heP; time_arith
  · obtain ⟨e', _, _, hlt, ht⟩ := S.hidden e he heL heP
    have h1 := Key.time_le_of_lt hlt
    have h2 := S.windowPos
    time_arith

end Sim

/-- A thread's action depends on the store only through the `get` it makes,
what its `sync` finds of its own moment, and the `sync` it waits on. -/
theorem Thread.effect_congr {lang : List Nat → P → Seen V → Act V P} {th : Thread V P} {s s' : Store V} {W : Rat}
    (hg : th.status = .running → ∀ ask back, 0 ≤ back ∧ back ≤ W →
      s.get (th.look W ask) (th.getKey back) = s'.get (th.look W ask) (th.getKey back))
    (hm : th.status = .running → ∀ want heard, s.missed want heard th.key = s'.missed want heard th.key)
    (hs : ∀ addrs since, th.status = .waiting addrs since → s.sync addrs since = s'.sync addrs since)
    (hst' : ∀ addrs since till, th.status = .waitingTill addrs since till →
      s.cueBy addrs since till = s'.cueBy addrs since till) :
    th.effect lang s W = th.effect lang s' W := by
  unfold Thread.effect
  cases hst : th.status with
  | waiting addrs since => dsimp only; rw [hs addrs since hst]
  | waitingTill addrs since till => dsimp only; rw [hst' addrs since till hst]
  | running =>
    dsimp only
    cases hc : lang th.path th.prog th.seen with
    | get addrs back =>
      dsimp only
      by_cases hb : 0 ≤ back ∧ back ≤ W
      · rw [if_pos hb, if_pos hb, hg hst addrs back hb]
      · rw [if_neg hb, if_neg hb]
    | sync addrs => dsimp only; rw [hm hst]
    | _ => rfl
  | _ => rfl

namespace Sim

variable {W : Rat} {f u : Time} {Q : Store V} {L R : Sys V P}

/-- One step of the live run is the same step in the reference. -/
theorem step (S : Sim W f Q L R) (hP : ∀ e ∈ Q, u ≤ e.key.time)
    {L' : Sys V P} (hs : L.step? u = some L') :
    ∃ R', R.step? u = some R' ∧ Sim W f Q L' R' := by
  obtain ⟨th, κ, hn, hκ, rfl⟩ := Sys.step?_eq_some hs
  obtain ⟨c, K⟩ := S.kept
  obtain ⟨hthL, hkL, hminL⟩ := Sys.next_spec hn
  have hth : th ∈ R.threads := by rw [← S.threads]; exact hthL
  have hkR : th.nextKey R.store = some κ := (S.nextKey_below hP hth hκ).mpr hkL
  -- the reference picks the same thread
  have hnR : R.next = some (th, κ) := by
    unfold Sys.next
    rw [best_eq_some_iff (earlierBy_beats (fun x : Thread V P × Key => x.2)) (Sys.cands_keys_nodup K.paths)]
    refine ⟨?_, trivial, fun y hy _ => ?_⟩
    · simp only [Sys.cands, List.mem_filterMap, Option.map_eq_some_iff]
      exact ⟨th, hth, κ, hkR, rfl⟩
    · obtain ⟨th₃, hth₃, hp₃⟩ := List.mem_filterMap.mp hy
      obtain ⟨k₃, hk₃, heq⟩ := Option.map_eq_some_iff.mp hp₃
      subst heq
      show ¬ k₃ < κ
      by_cases hk₃u : k₃.time < u
      · have := (S.nextKey_below hP hth₃ hk₃u).mp hk₃
        exact Key.not_lt.mpr (hminL th₃ (by rw [S.threads]; exact hth₃) k₃ this)
      · intro hlt
        have := Key.time_le_of_lt hlt
        time_arith
  have hfκ : f ≤ κ.time := S.done th hth κ hkR
  -- and the thread does the same thing in both
  have heff : th.effect R.lang R.store R.window = th.effect L.lang L.store L.window := by
    rw [S.windowR, S.windowL, S.lang]
    apply Thread.effect_congr
    · intro hst addrs back hb
      have hκeq : th.key = κ := by simpa [Thread.nextKey, hst] using hkR
      subst hκeq
      exact S.get_agree hP hfκ hκ hb
    · intro hst want heard
      have hκeq : th.key = κ := by simpa [Thread.nextKey, hst] using hkR
      subst hκeq
      exact S.missed_agree hP hfκ hκ want heard
    · intro addrs since hst
      simp only [Thread.nextKey, hst, Option.map_eq_some_iff] at hkR
      obtain ⟨a, ha, rfl⟩ := hkR
      rw [ha, (S.sync_below hP hth (.inl hst) hκ).mp ha]
    · intro addrs since till hst
      obtain ⟨hcue, hquiet⟩ := S.cueBy_below hP hth hst
      simp only [Thread.nextKey, hst] at hkR
      split at hkR
      · rename_i a ha; cases hkR; rw [ha, (hcue a hκ).mp ha]
      · rename_i ha; cases hkR; rw [ha, (hquiet hκ).mp ha]
  obtain ⟨th', w, r, ch, he⟩ := Thread.effect_isSome (lang := R.lang) (W := R.window) hkR
  have heL : th.effect L.lang L.store L.window = some (th', w, r, ch) := heff ▸ he
  refine ⟨R.act th, Sys.step?_of_next hnR hκ, ?_⟩
  have hactR : R.act th = { R with store := R.store ++ w.toList, reads := R.reads ++ r.toList, threads := (R.threads.map fun x => if x.path = th.path then th' else x) ++ ch.toList } := by
    simp [Sys.act, he]
  have hactL : L.act th = { L with store := L.store ++ w.toList, reads := L.reads ++ r.toList, threads := (L.threads.map fun x => if x.path = th.path then th' else x) ++ ch.toList } := by
    simp [Sys.act, heL]
  have K' := K.step hnR
  rw [hactR] at K'
  rw [hactR, hactL]
  have hkeys' : KeysUnique (R.store ++ w.toList) := K'.keys
  refine ⟨by dsimp only; rw [S.threads], S.windowL, S.windowR, S.windowPos, S.lang, ⟨_, K'⟩, ?_, ?_, ?_, ?_⟩
  · -- keys stay unique: the new entry's key is new to the reference
    have hperm : ((L.store ++ Q) ++ w.toList).Perm ((L.store ++ w.toList) ++ Q) := by
      rw [List.append_assoc, List.append_assoc]
      exact List.Perm.append_left _ List.perm_append_comm
    apply keysUnique_perm _ hperm
    unfold KeysUnique
    rw [List.map_append, List.nodup_append]
    refine ⟨S.keysLP, by cases w <;> simp, ?_⟩
    intro a ha b hb heq
    obtain ⟨x, hx, rfl⟩ := List.mem_map.mp ha
    obtain ⟨e, he', rfl⟩ := List.mem_map.mp hb
    unfold KeysUnique at hkeys'
    rw [List.map_append, List.nodup_append] at hkeys'
    exact hkeys'.2.2 _ (List.mem_map.mpr ⟨x, S.sub x hx, rfl⟩) _ (List.mem_map.mpr ⟨e, he', rfl⟩) heq
  · intro e he
    simp only [List.mem_append] at he ⊢
    rcases he with (he | he) | he
    · exact Or.inl (S.sub e (List.mem_append_left _ he))
    · exact Or.inr he
    · exact Or.inl (S.sub e (List.mem_append_right _ he))
  · intro e he heL heP
    rcases List.mem_append.mp he with he | he
    · obtain ⟨e', he', h1, h2, h3⟩ := S.hidden e he (fun h => heL (List.mem_append_left _ h)) heP
      exact ⟨e', List.mem_append_left _ he', h1, h2, h3⟩
    · exact absurd (List.mem_append_right _ he) heL
  · intro th₂ hth₂ k hk
    exact Time.le_trans hfκ (Key.time_le_of_lt (K'.later th₂ hth₂ k hk κ rfl))

/-- When the live run stops at `u`, so does the reference. -/
theorem stop (S : Sim W f Q L R) (hP : ∀ e ∈ Q, u ≤ e.key.time) (hs : L.step? u = none) :
    R.step? u = none := by
  rw [Sys.step?_eq_none] at hs ⊢
  intro th hth k hk
  refine Classical.byContradiction fun hlt => ?_
  have hk' : k.time < u := by time_arith
  exact hlt (hs th (by rw [S.threads]; exact hth) k ((S.nextKey_below hP hth hk').mp hk))

/-- Running both to `u` keeps them side by side. -/
theorem run (S : Sim W f Q L R) (hP : ∀ e ∈ Q, u ≤ e.key.time) (hfu : f ≤ u)
    {L₁ : Sys V P} (hl : RunsTo u L L₁) : ∃ R₁, RunsTo u R R₁ ∧ Sim W u Q L₁ R₁ := by
  induction hl generalizing R with
  | done hs =>
    rename_i L
    have hR := S.stop hP hs
    refine ⟨R, .done hR, ⟨S.threads, S.windowL, S.windowR, S.windowPos, S.lang, S.kept, S.keysLP, S.sub, ?_,
      Sys.step?_eq_none.mp hR⟩⟩
    intro e he h1 h2
    obtain ⟨e', he', a, b, c⟩ := S.hidden e he h1 h2
    exact ⟨e', he', a, b, by time_arith⟩
  | step hs _ ih =>
    obtain ⟨R', hR', S'⟩ := S.step hP hs
    obtain ⟨R₁, h₁, S₁⟩ := ih S'
    exact ⟨R₁, .step hR' h₁, S₁⟩

theorem deliver {es : Store V} (S : Sim W f (es ++ Q) L R) :
    Sim W f Q { L with store := L.store ++ es } R where
  threads := S.threads
  windowL := S.windowL
  windowR := S.windowR
  windowPos := S.windowPos
  lang := S.lang
  kept := S.kept
  keysLP := by show KeysUnique ((L.store ++ es) ++ Q); rw [List.append_assoc]; exact S.keysLP
  sub := fun e he => S.sub e (by rw [← List.append_assoc]; exact he)
  hidden := fun e he h1 h2 => by
    obtain ⟨e', he', a, b, c⟩ := S.hidden e he (fun h => h1 (List.mem_append_left _ h)) (by
      intro h
      rcases List.mem_append.mp h with h | h
      · exact h1 (List.mem_append_right _ h)
      · exact h2 h)
    exact ⟨e', List.mem_append_left _ he', a, b, c⟩
  done := S.done

theorem trim {h : Time} (S : Sim W f Q L R) (hh : h + W ≤ f) :
    Sim W f Q { L with store := L.store.trim h } R where
  threads := S.threads
  windowL := S.windowL
  windowR := S.windowR
  windowPos := S.windowPos
  lang := S.lang
  kept := S.kept
  keysLP := by
    unfold KeysUnique
    exact ((trim_sub.append_right Q).map _).nodup S.keysLP
  sub := fun e he => S.sub e (by
    rcases List.mem_append.mp he with he | he
    · exact List.mem_append_left _ (trim_sub.subset he)
    · exact List.mem_append_right _ he)
  hidden := fun e he h1 h2 => by
    by_cases heL : e ∈ L.store
    · obtain ⟨e', he', a, b, c⟩ := trim_hider heL h1
      exact ⟨e', he', a, b, by time_arith⟩
    · obtain ⟨e₁, he₁, a₁, b₁, c₁⟩ := S.hidden e he heL h2
      by_cases hk₁ : e₁ ∈ L.store.trim h
      · exact ⟨e₁, hk₁, a₁, b₁, c₁⟩
      · obtain ⟨e₂, he₂, a₂, b₂, c₂⟩ := trim_hider he₁ hk₁
        exact ⟨e₂, he₂, a₂.trans a₁, Key.lt_trans b₁ b₂, by time_arith⟩
  done := S.done

/-- A whole live session, side by side with the reference. -/
theorem live {L L' : Sys V P} {ops : List (Op V)} (hl : Live L ops L') :
    ∀ {f : Time} {R : Sys V P}, Sim W f (Op.inputs ops) L R → Keeps W f ops →
      ∃ r, RunsTo (Op.reach f ops) R r ∧ L'.threads = r.threads := by
  induction hl with
  | nil =>
    intro f R S _
    exact ⟨R, .done (Sys.step?_eq_none.mpr S.done), S.threads⟩
  | deliver _ ih =>
    intro f R S hk
    exact ih (Sim.deliver S) hk.2
  | trim _ ih =>
    intro f R S hk
    exact ih (Sim.trim S hk.1) hk.2
  | run hrun hlive ih =>
    rename_i s s₁ s' u ops
    intro f R S hk
    have S : Sim W f (Op.inputs ops) s R := S
    have hk : Keeps W (max f u) ops := hk
    have hP : ∀ e ∈ Op.inputs ops, max f u ≤ e.key.time := hk.inputs_ge
    show ∃ r, RunsTo (Op.reach (max f u) ops) R r ∧ s'.threads = r.threads
    by_cases hfu : f ≤ u
    · have hmax : max f u = u := Time.max_eq_right hfu
      rw [hmax] at hP hk ⊢
      obtain ⟨R₁, hR₁, S₁⟩ := S.run hP hfu hrun
      obtain ⟨r, hr, heq⟩ := ih S₁ hk
      exact ⟨r, hR₁.trans hr (Op.le_reach u ops), heq⟩
    · -- running to a time already passed does nothing
      have hmax : max f u = f := Time.max_eq_left (by time_arith)
      rw [hmax] at hP hk ⊢
      have hstop : s.step? u = none := by
        rw [Sys.step?_eq_none]
        intro th hth k hk'
        refine Classical.byContradiction fun hlt => ?_
        have hku : k.time < u := by time_arith
        have hthR : th ∈ R.threads := by rw [← S.threads]; exact hth
        have hP' : ∀ e ∈ Op.inputs ops, u ≤ e.key.time := fun e he => by
          have := hP e he; time_arith
        have := S.done th hthR k ((S.nextKey_below hP' hthR hku).mpr hk')
        time_arith
      have : s₁ = s := runsTo_unique hrun (.done hstop)
      subst this
      exact ih S hk

end Sim

theorem sim_start {s : Sys V P} {ops : List (Op V)} {f₀ : Time}
    (hw : (s.withInputs ops).WellFormed) (hf : ∀ th ∈ s.threads, f₀ ≤ th.time) :
    Sim s.window f₀ (Op.inputs ops) s (s.withInputs ops) where
  threads := rfl
  windowL := rfl
  windowR := rfl
  windowPos := hw.window
  lang := rfl
  kept := ⟨none, hw.inv⟩
  keysLP := hw.keys
  sub := fun e he => he
  hidden := fun e he h1 h2 => absurd he (fun h => (List.mem_append.mp h).elim h1 h2)
  done := by
    intro th hth k hk
    have hft := hf th hth
    unfold Thread.nextKey at hk
    split at hk
    · cases hk; exact hft
    · rename_i addrs since hst
      simp only [Option.map_eq_some_iff] at hk
      obtain ⟨a, ha, rfl⟩ := hk
      obtain ⟨_, _, hsa, _⟩ := sync_some_mem ha
      obtain ⟨hwt, _⟩ := (hw.placed th hth).wait addrs since hst
      have := Key.time_le_of_lt hsa
      show f₀ ≤ a.key.time
      time_arith
    · rename_i addrs since till hst
      obtain ⟨hwt, _, htill⟩ := (hw.placed th hth).waitTill addrs since till hst
      split at hk
      · rename_i a ha
        cases hk
        have := Key.time_le_of_lt (sync_some_mem (cueBy_some ha).1).2.2.1
        show f₀ ≤ a.key.time
        time_arith
      · cases hk; show f₀ ≤ till; time_arith
    · cases hk

/-! ## Theorem 3: determinism -/

/-- A live session that keeps the two rules sees exactly what the reference
sees with every input known from the start and run as far as the session ran.
The reference also always finishes when the live session does. -/
theorem live_eq_reference {s s' r : Sys V P} {ops : List (Op V)} {f₀ : Time}
    (hw : (s.withInputs ops).WellFormed)
    (hf : ∀ th ∈ s.threads, f₀ ≤ th.time)
    (hk : Keeps s.window f₀ ops)
    (hl : Live s ops s')
    (hr : RunsTo (Op.reach f₀ ops) (s.withInputs ops) r) :
    s'.observed = r.observed := by
  obtain ⟨r', hr', heq⟩ := Sim.live hl (sim_start hw hf) hk
  rw [runsTo_unique hr hr']
  simp [Sys.observed, heq]

theorem live_has_reference {s s' : Sys V P} {ops : List (Op V)} {f₀ : Time}
    (hw : (s.withInputs ops).WellFormed)
    (hf : ∀ th ∈ s.threads, f₀ ≤ th.time)
    (hk : Keeps s.window f₀ ops)
    (hl : Live s ops s') :
    ∃ r, RunsTo (Op.reach f₀ ops) (s.withInputs ops) r ∧ s'.observed = r.observed := by
  obtain ⟨r, hr, heq⟩ := Sim.live hl (sim_start hw hf) hk
  exact ⟨r, hr, by simp [Sys.observed, heq]⟩

/-- Two live sessions with the same inputs, delivered in different chunks
and at different moments, run in different batches, and trimmed differently,
see the same thing, as long as both keep the rules and run as far. This is
what a DAW bounce needs: buffer size and when the plugin gets its blocks
change nothing. -/
theorem live_eq_live {s s₁ s₂ : Sys V P} {ops₁ ops₂ : List (Op V)} {f₀ : Time}
    (hin : (Op.inputs ops₁).Perm (Op.inputs ops₂))
    (hw : (s.withInputs ops₁).WellFormed)
    (hf : ∀ th ∈ s.threads, f₀ ≤ th.time)
    (hreach : Op.reach f₀ ops₁ = Op.reach f₀ ops₂)
    (hk₁ : Keeps s.window f₀ ops₁) (hk₂ : Keeps s.window f₀ ops₂)
    (hl₁ : Live s ops₁ s₁) (hl₂ : Live s ops₂ s₂) :
    s₁.observed = s₂.observed := by
  have hp : (s.withInputs ops₁).store.Perm (s.withInputs ops₂).store :=
    List.Perm.append_left _ hin
  have hw₂ : (s.withInputs ops₂).WellFormed :=
    { paths := hw.paths
      keys := keysUnique_perm hw.keys hp
      fresh := fun e he => hw.fresh e (hp.mem_iff.mpr he)
      underT := hw.underT
      underS := fun e he => hw.underS e (hp.mem_iff.mpr he)
      noReads := hw.noReads
      seen := hw.seen
      placed := hw.placed
      window := hw.window }
  obtain ⟨r₁, hr₁, h₁⟩ := Sim.live hl₁ (sim_start hw hf) hk₁
  obtain ⟨r₂, hr₂, h₂⟩ := Sim.live hl₂ (sim_start hw₂ hf) hk₂
  -- the second reference, run as a live session against the first
  have S : Sim s.window f₀ [] (s.withInputs ops₂) (s.withInputs ops₁) :=
    { threads := rfl
      windowL := rfl
      windowR := rfl
      windowPos := hw.window
      lang := rfl
      kept := ⟨none, hw.inv⟩
      keysLP := by rw [List.append_nil]; exact hw₂.keys
      sub := fun e he => hp.mem_iff.mpr (by simpa using he)
      hidden := fun e he h1 _ => absurd (hp.mem_iff.mp he) h1
      done := (sim_start hw hf).done }
  have hl : Live (s.withInputs ops₂) [.run (Op.reach f₀ ops₂)] r₂ := .run hr₂ .nil
  obtain ⟨r₁', hr₁', h₁'⟩ := Sim.live hl S trivial
  have hF : Op.reach f₀ [(Op.run (Op.reach f₀ ops₂) : Op V)] = Op.reach f₀ ops₁ := by
    simp only [Op.reach]; rw [hreach]; exact Time.max_eq_right (Op.le_reach f₀ ops₂)
  rw [hF] at hr₁'
  have := runsTo_unique hr₁ hr₁'
  subst this
  simp [Sys.observed, h₁, h₂, h₁']

/-! Which axioms the determinism theorems rest on. -/
#print axioms live_eq_reference
#print axioms live_eq_live
