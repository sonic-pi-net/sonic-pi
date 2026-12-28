-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Beat
import TimeState.Before
import TimeState.Walk

/-
# Beats, `use_bpm`, Link and the global time warp

A second small Sonic Pi, with the parts of the language that turn beats into
time. (`Lang.lean` has functions and `live_loop`.) It is one more choice of
`Sys.lang`, so soundness, determinism and the rest hold for it as they stand.

* The tempo is an entry at `/link/tempo`: a list of lines, newest first, each
  saying that from the time `at_` the beat is `beat` and each beat lasts `per`.
  A change adds a line and leaves the old ones, so a beat from before the
  change keeps its time. `set_link_bpm!` and a DAW both write one.
* A thread is on Link, or at a BPM of its own (`use_bpm`). On Link, `sleep`
  waits for a beat (`Beat.lean`). At its own BPM it lasts that many beats.
* A thread's sounds go out `ahead` after its own time: 20, or none after
  `use_real_time`.
* A DAW's bars are an entry at `/link/bar`: how far its count of beats is ahead
  of ours, and whether it sets the tempo. When its playhead jumps, that changes
  and our count doesn't. `link` waits for one of its bar lines (`Bar.lean`).
* The global time warp is an entry at `/warp`. Each `play` reads the newest
  one before its own key.

Beats and times are exact fractions. A machine can't hold every fraction, so
every number a thread works out goes through `h`, which may round it. `exact`
rounds nothing. `Limit.lean` has the one that rounds.

A thread keeps track of its own time from what it has seen: `clock_right` says
it is never wrong, whatever `h` does.
-/

set_option linter.unusedVariables false
set_option linter.unusedSimpArgs false
set_option linter.deprecated false

open Store

namespace Tempo

/-- How long a beat lasts. -/
structure Per where
  q   : Rat
  pos : 0 < q
deriving DecidableEq, Repr
instance (n : Nat) : OfNat Per (n + 1) := ⟨⟨((n + 1 : Nat) : Rat), Rat.natCast_pos.mpr (Nat.succ_pos n)⟩⟩

/-- How many beats to sleep. -/
structure Len where
  q      : Rat
  nonneg : 0 ≤ q
deriving DecidableEq, Repr
instance (n : Nat) : OfNat Len n := ⟨⟨(n : Rat), Rat.natCast_nonneg⟩⟩

/-- From the time `at_`, as heard, the beat is `beat`, and each lasts `per`. -/
structure Line where
  at_  : Time
  beat : Rat
  per  : Per
deriving DecidableEq, Repr

inductive Val where
  | num   (n : Nat)
  /-- What a thread `set`, with its BPM then, for `sync_bpm`. `none`: it was on Link. -/
  | cued  (n : Nat) (own : Option Per) (on : Nat := 0)
  | tempo (ls : List Line)
  | warp  (by_ : Rat)
  /-- The DAW's beat is ours and `shift`. `led` if it sets the tempo. -/
  | bar   (shift : Rat) (led : Bool)
  /-- The DAW started, at this beat of ours. `none`: it stopped. -/
  | play  (from_ : Option Rat)
  /-- The session's schedule-ahead, and when everything sent before it was set has
  been heard. -/
  | lead  (l : Rat) (heard : Time)
deriving DecidableEq, Repr

/-- The session's schedule-ahead. -/
def ahead : Rat := 20

def tempoAddr : Addr := "/link/tempo"
def warpAddr : Addr := "/warp"
def barAddr : Addr := "/link/bar"
/-- Where a DAW starting is told, and where it stopping is. The newest of the
two says which it did last. -/
def playAddrs : List Addr := ["/link/start", "/link/stop"]

/-- Nothing is rounded. -/
def exact (x : Rat) : Rat := x

/-- When beat `b` is heard. -/
def Line.timeOf (l : Line) (b : Rat) : Time := l.at_ + (b - l.beat) * l.per.q
/-- The beat heard at `t`. -/
def Line.beatOf (l : Line) (t : Time) : Rat := l.beat + (t - l.at_) / l.per.q

/-- When a thread at `now` that sleeps `b` beats at its own BPM wakes. -/
def ownWake (h : Rat → Rat) (p : Per) (now : Time) (b : Len) : Time :=
  if b.q = 0 then now else h (now + b.q * p.q)

/-- Before any tempo change: beat 0 at the first sound. -/
def firstLine (p : Per) : Line := ⟨ahead, 0, p⟩

/-- When beat `b` is heard, by the newest line that has reached it. `p` is
the tempo the session began at. -/
def timeAt (p : Per) : List Line → Rat → Time
  | [], b => (firstLine p).timeOf b
  | l :: ls, b => if l.beat ≤ b then l.timeOf b else timeAt p ls b
/-- The beat heard at `t`. -/
def beatAt (p : Per) : List Line → Time → Rat
  | [], t => (firstLine p).beatOf t
  | l :: ls, t => if l.at_ ≤ t then l.beatOf t else beatAt p ls t

def linesOf : Option (Entry Val) → List Line
  | some ⟨_, _, .tempo ls⟩ => ls
  | _ => []
def warpOf : Option (Entry Val) → Rat
  | some ⟨_, _, .warp w⟩ => w
  | _ => 0

def shiftOf : Option (Entry Val) → Rat
  | some ⟨_, _, .bar s _⟩ => s
  | _ => 0
def ledOf : Option (Entry Val) → Bool
  | some ⟨_, _, .bar _ led⟩ => led
  | _ => false

/-- The last a DAW said was that it stopped. With no word from one, there is
nothing to wait for. -/
def stoppedOf : Option (Entry Val) → Bool
  | some ⟨_, _, .play none⟩ => true
  | _ => false
/-- Our beat as the DAW started, if it did at this very moment. -/
def startedOf (now : Time) : Option (Entry Val) → Option Rat
  | some ⟨_, k, .play (some b)⟩ => if k.time = now then some b else none
  | _ => none

/-- A thread this little past a bar line, in beats, is on it. A DAW's beats
come as decimals, so they are never quite even. -/
def near : Rat := 1 / 10000

/-- The bar line `link` waits for from beat `b`: the first in our count where
the DAW's, which is `s` ahead, is `ph` past a multiple of `q`. -/
def barFrom (h : Rat → Rat) (q ph s b : Rat) : Rat :=
  h (h (ph - s) + ((b - near - h (ph - s)) / q).ceil * q)

/-- When beat `b` is heard, under the tempo a thread read, as held. -/
def heardAt (h : Rat → Rat) (p : Per) (b : Rat) (g : Option (Entry Val)) : Time := h (timeAt p (linesOf g) b)
/-- When a thread on Link whose sounds go out `a` ahead must wake for `b`. -/
def due (h : Rat → Rat) (p : Per) (a : Rat) (b : Rat) (g : Option (Entry Val)) : Time := heardAt h p b g - a

inductive Instr where
  | set (addr : Addr) (n : Nat)
  | get (addrs : List Addr)
  | sync (addrs : List Addr)
  | play (note : Nat)
  /-- In beats. -/
  | sleep (b : Len)
  | useBpm (per : Per)
  | useLink
  | useRealTime
  /-- `set_link_bpm!`. -/
  | setTempo (per : Per)
  | inThread (body : List Instr)
  /-- `link`: wait for a DAW's bar line, `ph` past a multiple of `q`. -/
  | link (q : Per) (ph : Rat)
  /-- `set_link_bpm!`, which does nothing while a DAW sets the tempo. -/
  | setLinkBpm (per : Per)
  -- the steps inside a `sleep` on Link and a `set_link_bpm!`
  | toBeat (b : Rat)
  | aim (b : Rat) (g : Option (Entry Val))
  | putTempo (ls : List Line)
  -- and inside a `link`
  | seek (q : Per) (ph b : Rat) (g : Option (Entry Val))
  | land (q : Per) (ph b : Rat) (g : Option (Entry Val))
  | again (q : Per) (ph : Rat)
  /-- `link_sync`: wait until a DAW plays, then for its bar line. `first` until
  it has waited. -/
  | linkSync (q : Per) (ph : Rat) (first : Bool)
  -- the steps inside it: wait for the DAW to start; read the tempo, to look from
  -- `b` or from the session's beat; read the bars; wait for the bar line
  | awaitPlay (q : Per) (ph : Rat)
  | reckon (q : Per) (ph : Rat) (b : Option Rat)
  | seekPlaying (q : Per) (ph b : Rat) (g : Option (Entry Val))
  | landPlaying (q : Per) (ph b : Rat) (g : Option (Entry Val))

/-- Where a thread is. `own` is its own BPM, if it has one. `lead` is how far
ahead of its own time its sounds go out. -/
structure St where
  now  : Time
  beat : Rat := 0
  own  : Option Per := none
  lead : Rat := ahead
  /-- The tempo the session began at. -/
  first : Per := 20

structure Cfg where
  st   : St
  todo : List Instr

/-- What a thread asks the scheduler to do. -/
def Cfg.act (h : Rat → Rat) (c : Cfg) : Act Val Cfg :=
  match c.todo with
  | [] => .stop
  | .set a n :: _ => .set a (.num n) 0
  | .get as :: _ => .get (Ask.of as) 0
  | .sync as :: _ => .sync as
  | .play _ :: _ => .get [warpAddr] 0
  | .sleep b :: _ =>
    match c.st.own with
    | some p => .sleep (ownWake h p c.st.now b - c.st.now)
    | none => .sleep 0
  | .useBpm _ :: _ => .sleep 0
  | .useLink :: _ => .get [tempoAddr] 0
  | .useRealTime :: _ => .sleep 0
  | .setTempo _ :: _ => .get [tempoAddr] 0
  | .inThread body :: _ => .spawn { prog := ⟨c.st, body⟩ }
  | .toBeat _ :: _ => .get [tempoAddr] 0
  | .aim b g :: _ => .syncTill [tempoAddr] (due h c.st.first c.st.lead b g)
  | .putTempo ls :: _ => .set tempoAddr (.tempo ls) 0
  | .link _ _ :: _ => .get [tempoAddr] 0
  | .setLinkBpm _ :: _ => .get [barAddr] 0
  | .seek _ _ _ _ :: _ => .get [barAddr] 0
  | .land _ _ b g :: _ => .syncTill [tempoAddr, barAddr] (due h c.st.first c.st.lead b g)
  | .again _ _ :: _ => .get [tempoAddr] 0
  | .linkSync _ _ _ :: _ => .get playAddrs 0
  | .awaitPlay _ _ :: _ => .sync playAddrs
  | .reckon _ _ _ :: _ => .get [tempoAddr] 0
  | .seekPlaying _ _ _ _ :: _ => .get [barAddr] 0
  | .landPlaying _ _ b g :: _ => .syncTill (tempoAddr :: barAddr :: playAddrs) (due h c.st.first c.st.lead b g)

/-- Where it is once its action has given it `o`. -/
def Cfg.step (h : Rat → Rat) (c : Cfg) (o : Option (Entry Val)) : Cfg :=
  match c.todo with
  | [] => c
  | .sync _ :: rest =>
    let now := (o.map (·.key.time)).getD c.st.now
    -- on Link the beat is the session's when it wakes
    match c.st.own with
    | none => ⟨{ c.st with now := now }, .useLink :: rest⟩
    | some _ => ⟨{ c.st with now := now }, rest⟩
  | .sleep b :: rest =>
    match c.st.own with
    | some p => ⟨{ c.st with now := slept c.st.now (ownWake h p c.st.now b - c.st.now) }, rest⟩
    | none => ⟨c.st, .toBeat (h (c.st.beat + b.q)) :: rest⟩
  | .useBpm per :: rest => ⟨{ c.st with own := some per }, rest⟩
  | .useLink :: rest => ⟨{ c.st with own := none, beat := h (beatAt c.st.first (linesOf o) (c.st.now + c.st.lead)) }, rest⟩
  | .useRealTime :: rest => ⟨{ c.st with lead := 0 }, rest⟩
  | .setTempo per :: rest =>
    -- from `ahead` on: no thread can have woken yet for a beat after that
    let b := h (beatAt c.st.first (linesOf o) (c.st.now + ahead))
    ⟨c.st, .putTempo (⟨heardAt h c.st.first b o, b, per⟩ :: linesOf o) :: rest⟩
  | .toBeat b :: rest => ⟨c.st, .aim b o :: rest⟩
  | .aim b g :: rest =>
    match o with
    | some e => ⟨{ c.st with now := after c.st.now (due h c.st.first c.st.lead b g) o }, .toBeat b :: rest⟩
    | none => ⟨{ c.st with now := after c.st.now (due h c.st.first c.st.lead b g) o, beat := b }, rest⟩
  | .setLinkBpm per :: rest => ⟨c.st, if ledOf o then rest else .setTempo per :: rest⟩
  | .link q ph :: rest =>
    match c.st.own with
    | none => ⟨c.st, .seek q ph c.st.beat o :: rest⟩
    | some _ => ⟨c.st, .seek q ph (h (beatAt c.st.first (linesOf o) (c.st.now + c.st.lead))) o :: rest⟩
  | .seek q ph b g :: rest => ⟨c.st, .land q ph (barFrom h q.q ph (shiftOf o) b) g :: rest⟩
  | .land q ph b g :: rest =>
    match o with
    -- the tempo changed or the playhead jumped: look again
    | some e => ⟨{ c.st with now := after c.st.now (due h c.st.first c.st.lead b g) o }, .again q ph :: rest⟩
    | none => ⟨{ c.st with now := after c.st.now (due h c.st.first c.st.lead b g) o, own := none, beat := b }, rest⟩
  | .again q ph :: rest => ⟨c.st, .seek q ph (h (beatAt c.st.first (linesOf o) (c.st.now + c.st.lead))) o :: rest⟩
  | .linkSync q ph first :: rest =>
    if stoppedOf o then ⟨c.st, .awaitPlay q ph :: rest⟩ else
    -- it hears of a start as it happens, and the bar line it started on still
    -- counts. What it plays there is for that moment, but this small language
    -- doesn't keep how late a thread is: `Ahead.lean` does.
    match startedOf c.st.now o, first, c.st.own with
    | some b, _, _ => ⟨c.st, .reckon q ph (some b) :: rest⟩
    | none, true, none => ⟨c.st, .reckon q ph (some c.st.beat) :: rest⟩
    | none, _, _ => ⟨c.st, .reckon q ph none :: rest⟩
  | .awaitPlay q ph :: rest => ⟨{ c.st with now := (o.map (·.key.time)).getD c.st.now }, .linkSync q ph false :: rest⟩
  | .reckon q ph b :: rest => ⟨c.st, .seekPlaying q ph (b.getD (h (beatAt c.st.first (linesOf o) (c.st.now + c.st.lead)))) o :: rest⟩
  | .seekPlaying q ph b g :: rest => ⟨c.st, .landPlaying q ph (barFrom h q.q ph (shiftOf o) b) g :: rest⟩
  | .landPlaying q ph b g :: rest =>
    match o with
    -- or the DAW stopped: look again
    | some e => ⟨{ c.st with now := after c.st.now (due h c.st.first c.st.lead b g) o }, .linkSync q ph false :: rest⟩
    | none => ⟨{ c.st with now := after c.st.now (due h c.st.first c.st.lead b g) o, own := none, beat := b }, rest⟩
  | _ :: rest => ⟨c.st, rest⟩

/-- Where a thread that started at `c` is, given all it has seen. -/
def Cfg.walk (h : Rat → Rat) (c : Cfg) (seen : Seen Val) : Cfg := seen.foldl (Cfg.step h) c

/-- The language. -/
def eval (h : Rat → Rat) : List Nat → Cfg → Seen Val → Act Val Cfg := fun _ c seen => (c.walk h seen).act h

/-- What a thread plays: each note and when it is heard. -/
def Cfg.sounds (h : Rat → Rat) (c : Cfg) : Seen Val → List (Time × Nat)
  | [] => []
  | o :: seen =>
    (match c.todo with
      | .play n :: _ => [(c.st.now + c.st.lead + warpOf o, n)]
      | _ => []) ++ (c.step h o).sounds h seen

variable {h : Rat → Rat}

theorem walk_append (c : Cfg) (a b : Seen Val) : c.walk h (a ++ b) = (c.walk h a).walk h b := by
  simp [Cfg.walk]

/-! ## A thread is never wrong about the time -/

/-- A thread's own idea of the time is right, and what it waits for is what
its program asked for. -/
abbrev InStep (h : Rat → Rat) : Thread Val Cfg → Prop := Clocked (Cfg.act h) (Cfg.walk h) (·.st.now)

theorem walk_snoc (c : Cfg) (seen : Seen Val) (o : Option (Entry Val)) : c.walk h (seen ++ [o]) = (c.walk h seen).step h o := by
  simp [Cfg.walk]

/-- A step moves a thread's idea of the time as its action says. -/
theorem step_now (c : Cfg) (o : Option (Entry Val)) :
    (c.step h o).st.now = told c.st.now o (c.act h) := by
  obtain ⟨⟨now, beat, own, lead, first⟩, todo⟩ := c
  cases todo with
  | nil => rfl
  | cons i rest =>
    cases i <;> try (cases own <;> cases o <;> simp [Cfg.step, Cfg.act, told, after, slept]; done)
    simp only [Cfg.step, Cfg.act, told]
    split
    · rfl
    · split <;> rfl

theorem steps (h : Rat → Rat) : Steps (Cfg.act h) (Cfg.step h) (Cfg.walk h) (·.st.now) where
  nil _ := rfl
  snoc := walk_snoc
  time := step_now
  child c s hact := by
    have : s.prog.st = c.st := by
      unfold Cfg.act at hact
      split at hact <;> first | (cases hact; rfl) | (split at hact <;> cases hact) | cases hact
    simp only [this]

theorem InStep.effect {th th' : Thread Val Cfg} {s : Store Val} {W : Rat} {w r ch}
    (H : InStep h th) (he : th.effect (eval h) s W = some (th', w, r, ch)) :
    InStep h th' ∧ ∀ x, ch = some x → InStep h x := Clocked.effect (steps h) H he

/-- In any run, every thread knows what time it is. So when it works out how
long to sleep, or when a note is heard, it is right. -/
theorem clock_right {s s' : Sys Val Cfg} {ks : List Key} (hr : Run s ks s') (hl : s.lang = eval h)
    (H : ∀ th ∈ s.threads, InStep h th) : ∀ th ∈ s'.threads, InStep h th := Clocked.run (steps h) hr hl H

/-! ## Beats to time and back -/

theorem Line.timeOf_start (l : Line) : l.timeOf l.beat = l.at_ := by simp only [Line.timeOf]; time_arith

theorem Line.timeOf_lt (l : Line) {b b' : Rat} (h : b < b') : l.timeOf b < l.timeOf b' := by
  have := Rat.mul_lt_mul_of_pos_right (show b - l.beat < b' - l.beat by time_arith) l.per.pos
  simp only [Line.timeOf]
  time_arith

theorem Line.timeOf_mono (l : Line) {b b' : Rat} (h : b ≤ b') : l.timeOf b ≤ l.timeOf b' := by
  rcases Time.lt_or_eq_of_le h with h | h
  · exact Time.le_of_lt (l.timeOf_lt h)
  · rw [h]; exact Time.le_refl _

theorem Line.timeOf_beatOf (l : Line) (t : Time) : l.timeOf (l.beatOf t) = t := by
  have hp := l.per.pos
  have := Rat.div_mul_cancel (a := t - l.at_) (b := l.per.q) (by time_arith)
  simp only [Line.timeOf, Line.beatOf]
  rw [show l.beat + (t - l.at_) / l.per.q - l.beat = (t - l.at_) / l.per.q by time_arith, this]
  time_arith

/-- **Nothing is lost going to time and back.** -/
theorem Line.beatOf_timeOf (l : Line) (b : Rat) : l.beatOf (l.timeOf b) = b := by
  have hp := l.per.pos
  have := Rat.mul_div_cancel (a := b - l.beat) (b := l.per.q) (by time_arith)
  simp only [Line.timeOf, Line.beatOf]
  rw [show l.at_ + (b - l.beat) * l.per.q - l.at_ = (b - l.beat) * l.per.q by time_arith, this]
  time_arith

theorem Line.beatOf_from (l : Line) {t : Time} (h : l.at_ ≤ t) : l.beat ≤ l.beatOf t := by
  apply Time.not_lt.mp
  intro hn
  have h1 := l.timeOf_lt hn
  rw [l.timeOf_start, l.timeOf_beatOf] at h1
  exact Time.not_lt.mpr h h1

/-! ## Theorem 14: threads that sleep as long meet, at any BPMs -/

/-- What a thread at its own BPMs may do between two moments: sleep, change its
BPM, and anything that takes no time. Not wait, and not go on Link. -/
def Own : Instr → Prop
  | .sleep _ | .set .. | .get _ | .play _ | .inThread _ | .useBpm _ | .useRealTime => True
  | _ => False

/-- How long that takes, for a thread that starts at BPM `p`: the beats of each
sleep, at the BPM it is at by then. -/
def takes : Per → List Instr → Rat
  | _, [] => 0
  | p, .sleep b :: is => b.q * p.q + takes p is
  | _, .useBpm p :: is => takes p is
  | p, _ :: is => takes p is

theorem Len.time_nonneg (b : Len) (p : Per) : 0 ≤ b.q * p.q := Rat.mul_nonneg b.nonneg (Time.le_of_lt p.pos)

theorem slept_exact (p : Per) (now : Time) (b : Len) : slept now (ownWake exact p now b - now) = now + b.q * p.q := by
  have := b.time_nonneg p
  unfold slept ownWake exact
  by_cases hb : b.q = 0
  · simp only [if_pos hb, hb]; split <;> time_arith
  · simp only [if_neg hb]; split <;> time_arith

/-- After any mix of these, whatever it does and sees on the way, a thread is
exactly that much later. -/
theorem own_adds_up (rest : List Instr) (is : List Instr) : ∀ (p : Per) (c : Cfg) (obs : Seen Val),
    c.todo = is ++ rest → (∀ i ∈ is, Own i) → c.st.own = some p → obs.length = is.length →
    (c.walk exact obs).st.now = c.st.now + takes p is ∧ (c.walk exact obs).todo = rest := by
  induction is with
  | nil =>
    intro p c obs h1 _ h3 h4
    rw [List.length_eq_zero_iff.mp h4]
    exact ⟨by simp only [Cfg.walk, List.foldl_nil, takes]; time_arith, h1⟩
  | cons i is ih =>
    intro p c obs h1 h2 h3 h4
    cases obs with
    | nil => simp at h4
    | cons o obs =>
      have hi := h2 i List.mem_cons_self
      have his : ∀ j ∈ is, Own j := fun j hj => h2 j (List.mem_cons_of_mem _ hj)
      have h5 : obs.length = is.length := by simpa using h4
      obtain ⟨⟨now, beat, own, lead, first⟩, todo⟩ := c
      simp only at h1 h3
      subst h1; subst h3
      show ((Cfg.step exact _ o).walk exact obs).st.now = _ ∧ ((Cfg.step exact _ o).walk exact obs).todo = _
      cases i <;> simp only [Own] at hi
      case sleep b =>
        have := ih p (Cfg.step exact ⟨⟨now, beat, some p, lead, first⟩, .sleep b :: (is ++ rest)⟩ o) obs rfl his rfl h5
        refine ⟨this.1.trans ?_, this.2⟩
        simp only [Cfg.step, takes, slept_exact]
        time_arith
      case useBpm q => exact ih q (Cfg.step exact ⟨⟨now, beat, some p, lead, first⟩, .useBpm q :: (is ++ rest)⟩ o) obs rfl his rfl h5
      all_goals exact ih p (Cfg.step exact ⟨⟨now, beat, some p, lead, first⟩, _ :: (is ++ rest)⟩ o) obs rfl his rfl h5

/-- **Threads that sleep as long meet.** Take two threads at the same time at
some point of any run: started together, or one just woken by the other's cue,
or both by a note from outside. Each then sleeps at its own BPMs, as many and as
different as it likes. If the two take as long, they are at the same time again,
exactly. -/
theorem threads_meet {s s₁ s₂ : Sys Val Cfg} {k₁ k₂ : List Key} (hr₁ : Run s k₁ s₁) (hr₂ : Run s₁ k₂ s₂)
    (hl : s.lang = eval exact) (h0 : ∀ th ∈ s.threads, InStep exact th) {p q : Per} {a b a' b' : Thread Val Cfg}
    (ha : a ∈ s₁.threads) (hb : b ∈ s₁.threads) (ha' : a' ∈ s₂.threads) (hb' : b' ∈ s₂.threads) (ht : a.time = b.time)
    (hpa : (a.prog.walk exact a.seen).st.own = some p) (hpb : (b.prog.walk exact b.seen).st.own = some q)
    {is js ra rb : List Instr} {oa ob : Seen Val}
    (hta : (a.prog.walk exact a.seen).todo = is ++ ra) (htb : (b.prog.walk exact b.seen).todo = js ++ rb)
    (hsa : ∀ i ∈ is, Own i) (hsb : ∀ i ∈ js, Own i)
    (ea : a'.prog = a.prog ∧ a'.seen = a.seen ++ oa ∧ oa.length = is.length)
    (eb : b'.prog = b.prog ∧ b'.seen = b.seen ++ ob ∧ ob.length = js.length)
    (hlong : takes p is = takes q js) : a'.time = b'.time := by
  have C₁ := clock_right hr₁ hl h0
  have hl₁ : s₁.lang = eval exact := (Run.store_grows hr₁).2.1.trans hl
  have C₂ := clock_right hr₂ hl₁ C₁
  have h1 := (own_adds_up ra is p _ oa hta hsa hpa ea.2.2).1
  have h2 := (own_adds_up rb js q _ ob htb hsb hpb eb.2.2).1
  rw [← walk_append, ← ea.1, ← ea.2.1, (C₂ a' ha').now, ea.1, (C₁ a ha).now] at h1
  rw [← walk_append, ← eb.1, ← eb.2.1, (C₂ b' hb').now, eb.1, (C₁ b hb).now] at h2
  rw [h1, h2, ht, hlong]

/-! ## `sleep` on Link is the sleep of `Beat.lean` -/

theorem toBeat_sleeps (p : List Nat) (c : Cfg) (σ : Seen Val) (b : Rat) (rest : List Instr)
    (H : (c.walk h σ).todo = .toBeat b :: rest) :
    Sleeps (eval h p c) [tempoAddr] (due h (c.walk h σ).st.first (c.walk h σ).st.lead b) σ := by
  have loop : ∀ ρ, (c.walk h (σ ++ flat ρ)).todo = .toBeat b :: rest ∧
      (c.walk h (σ ++ flat ρ)).st.lead = (c.walk h σ).st.lead ∧ (c.walk h (σ ++ flat ρ)).st.first = (c.walk h σ).st.first := by
    intro ρ
    rw [walk_append]
    generalize c.walk h σ = d at H
    induction ρ generalizing d with
    | nil => simpa [flat, Cfg.walk] using H
    | cons ge ρ ih =>
      obtain ⟨g, e⟩ := ge
      have h1 : ((d.step h g).step h (some e)).todo = .toBeat b :: rest := by simp [Cfg.step, H]
      have h2 : ((d.step h g).step h (some e)).st.lead = d.st.lead := by simp [Cfg.step, H]
      have h3 : ((d.step h g).step h (some e)).st.first = d.st.first := by simp [Cfg.step, H]
      obtain ⟨h4, h5, h6⟩ := ih _ h1
      exact ⟨h4, h5.trans h2, h6.trans h3⟩
  refine ⟨fun ρ => ?_, fun ρ g => ?_⟩
  · simp [eval, Cfg.act, (loop ρ).1]
  · obtain ⟨h1, h2, h3⟩ := loop ρ
    show (c.walk h (σ ++ flat ρ ++ [g])).act h = _
    rw [walk_snoc, ← h2, ← h3]
    simp [Cfg.step, Cfg.act, h1]

/-! ## A tempo change here keeps the rule of theorem 12 -/

/-- What rounding may do: only up, and once is enough. -/
structure Holds (h : Rat → Rat) : Prop where
  up   : ∀ x, x ≤ h x
  once : ∀ x, h (h x) = h x

theorem exact_holds : Holds exact := ⟨fun x => Time.le_refl x, fun _ => rfl⟩

/-- Lines that join up: none starts before the one under it had got there. With
nothing rounded it starts exactly there. -/
def Joined (p : Per) : List Line → Prop
  | [] => True
  | l :: ls => timeAt p ls l.beat ≤ l.at_ ∧ Joined p ls

theorem timeAt_lt {p : Per} {ls : List Line} (hj : Joined p ls) {b b' : Rat} (H : b < b') : timeAt p ls b < timeAt p ls b' := by
  induction ls generalizing b b' with
  | nil => exact (firstLine p).timeOf_lt H
  | cons l ls ih =>
    obtain ⟨ha, hj⟩ := hj
    simp only [timeAt]
    split <;> split
    · exact l.timeOf_lt H
    · time_arith
    · rename_i h1 h2
      have h3 := ih hj (Time.not_le.mp h1)
      have h4 := l.timeOf_mono h2
      rw [l.timeOf_start] at h4
      time_arith
    · exact ih hj H

theorem timeAt_mono {p : Per} {ls : List Line} (hj : Joined p ls) {b b' : Rat} (H : b ≤ b') : timeAt p ls b ≤ timeAt p ls b' := by
  rcases Time.lt_or_eq_of_le H with H | H
  · exact Time.le_of_lt (timeAt_lt hj H)
  · rw [H]; exact Time.le_refl _

/-- On Link too, a time says which beat it is. So a thread that wakes on a
cue and reads the beat off the tempo gets the one the cuer is at. -/
theorem beatAt_timeAt {p : Per} {ls : List Line} (hj : Joined p ls) (b : Rat) : beatAt p ls (timeAt p ls b) = b := by
  induction ls with
  | nil => exact (firstLine p).beatOf_timeOf b
  | cons l ls ih =>
    obtain ⟨ha, hj⟩ := hj
    simp only [timeAt, beatAt]
    by_cases H : l.beat ≤ b
    · have := l.timeOf_mono H
      rw [l.timeOf_start] at this
      simp only [if_pos H, if_pos this, l.beatOf_timeOf]
    · have := timeAt_lt hj (Time.not_le.mp H)
      have : ¬ l.at_ ≤ timeAt p ls b := by time_arith
      simp only [if_neg H, if_neg this, ih hj]

theorem beatAt_ge {p : Per} {ls : List Line} (hj : Joined p ls) (t : Time) : t ≤ timeAt p ls (beatAt p ls t) := by
  induction ls with
  | nil => exact Time.le_of_eq ((firstLine p).timeOf_beatOf t).symm
  | cons l ls ih =>
    obtain ⟨ha, hj⟩ := hj
    simp only [timeAt, beatAt]
    split
    · rename_i hle
      rw [if_pos (l.beatOf_from hle)]
      exact Time.le_of_eq (l.timeOf_beatOf t).symm
    · split
      · rename_i h1 h2
        have := l.timeOf_mono h2
        rw [l.timeOf_start] at this
        time_arith
      · exact ih hj

/-- `set_link_bpm!` reads the tempo and adds a line. The new lines join up,
and a beat is heard at the same time as before the change unless both times
are more than `ahead` after it. That is `Spares`, the rule theorem 12 needs. -/
theorem setTempo_spares (hh : Holds h) (c : Cfg) (o : Option (Entry Val)) (per : Per) (rest : List Instr)
    (H : c.todo = .setTempo per :: rest) (hj : Joined c.st.first (linesOf o)) :
    ∃ ls, (c.step h o).todo = .putTempo ls :: rest ∧ Joined c.st.first ls ∧
      ∀ b, h (timeAt c.st.first ls b) = h (timeAt c.st.first (linesOf o) b) ∨
        (c.st.now + ahead < h (timeAt c.st.first ls b) ∧ c.st.now + ahead < h (timeAt c.st.first (linesOf o) b)) := by
  generalize hp : c.st.first = p at *
  generalize hls : linesOf o = ls at *
  generalize hn : h (beatAt p ls (c.st.now + ahead)) = n
  refine ⟨⟨h (timeAt p ls n), n, per⟩ :: ls, by simp only [Cfg.step, H, hp, hls, hn, heardAt], ⟨hh.up _, hj⟩, fun b => ?_⟩
  have hge : c.st.now + ahead ≤ timeAt p ls n :=
    Time.le_trans (beatAt_ge hj _) (timeAt_mono hj (hn ▸ hh.up _))
  have hup := hh.up (timeAt p ls n)
  simp only [timeAt]
  split
  · rename_i hle
    rcases Time.lt_or_eq_of_le hle with hlt | rfl
    · right
      have h1 := Line.timeOf_lt ⟨h (timeAt p ls n), n, per⟩ hlt
      have h2 := timeAt_lt hj hlt
      have h3 : Line.timeOf ⟨h (timeAt p ls n), n, per⟩ n = h (timeAt p ls n) := Line.timeOf_start _
      have h4 := hh.up (timeAt p ls b)
      have h5 := hh.up (Line.timeOf ⟨h (timeAt p ls n), n, per⟩ b)
      constructor <;> time_arith
    · left
      have h3 : Line.timeOf ⟨h (timeAt p ls n), n, per⟩ n = h (timeAt p ls n) := Line.timeOf_start _
      rw [h3, hh.once]
  · exact Or.inl rfl

/-- Theorems 11 and 12 for this language. In any run, a thread on Link that
goes to sleep until beat `b` before it is due wakes `lead` before the time `b`
has in the tempo at any later time `T`. The rule for tempo changes from outside
is `Spares`. It holds however times are rounded, so threads on Link meet even
when the machine has to round. -/
theorem link_sleep_on_the_beat {s₀ s₁ s₂ s₃ : Sys Val Cfg} {k₀ k₁ k₂ : List Key} (hw : s₀.WellFormed)
    (hr₀ : Run s₀ k₀ s₁) (hr₁ : Run s₁ k₁ s₂) (hr₂ : Run s₂ k₂ s₃) (hl : s₁.lang = eval h)
    (one : ∀ e ∈ s₃.store, ∀ e' ∈ s₃.store, e.addr ∈ [tempoAddr] → e'.addr ∈ [tempoAddr] → e.key.time = e'.key.time → e = e')
    {th th' : Thread Val Cfg} {b : Rat} {rest : List Instr} {p : Per}
    (hS : Spares s₃.store [tempoAddr] (heardAt h p b) ahead) (hfirst : (th.prog.walk h th.seen).st.first = p)
    (hth : th ∈ s₁.threads) (hrun : th.status = .running)
    (htodo : (th.prog.walk h th.seen).todo = .toBeat b :: rest) (hlead : (th.prog.walk h th.seen).st.lead ≤ ahead)
    (hth' : th' ∈ s₂.threads) (hp : th'.path = th.path) (harr : Arrived th.seen th')
    {T : Time} {G : Option (Entry Val)} (hG : Into s₃.store [tempoAddr] T G) (hT : th'.time ≤ T)
    (hin : th.time + (th.prog.walk h th.seen).st.lead < heardAt h p b G) :
    th'.time + (th.prog.walk h th.seen).st.lead = heardAt h p b G := by
  subst hfirst
  have L := wakes_first_due hw hr₀ hr₁ hr₂ one hth hrun (hl ▸ toBeat_sleeps th.path th.prog th.seen b rest htodo) hth' hp harr
  obtain ⟨⟨c₁, K₁⟩, _⟩ := hw.inv.run hr₀
  obtain ⟨⟨c₂, K₂⟩, _⟩ := K₁.run hr₁
  obtain ⟨⟨c₃, K₃⟩, _⟩ := K₂.run hr₂
  exact link_plays_together (beatTime := heardAt h _ b) K₃.keys one hS hlead L hG hT hin

#print axioms clock_right
#print axioms own_adds_up
#print axioms threads_meet
#print axioms beatAt_timeAt
#print axioms toBeat_sleeps
#print axioms setTempo_spares
#print axioms link_sleep_on_the_beat

/-! ## Computed sessions

A beat lasts 20 to begin with, and the first sound is at 20. -/

section Examples
open Before

def thread (i : Nat) (is : List Instr) : Thread Val Cfg :=
  { path := [i], prio := 0, prog := ⟨{ now := 0 }, is⟩, seen := [], time := 0, round := 0, n := 0, kids := 0, status := .running }
def session (ths : List (Thread Val Cfg)) (ins : Store Val) : Sys Val Cfg :=
  { lang := eval exact, store := ins, threads := ths, window := 1000, reads := [] }

/-- An outside input. -/
def input (t : Time) (i : Nat) (a : Addr) (v : Val) : Entry Val := ⟨a, ⟨t, 0, ⟨-100, [9], i⟩⟩, v⟩

/-- When each thread's notes are heard. -/
def heard (s : Sys Val Cfg) : List (List Time) := s.threads.map fun th => (th.prog.sounds exact th.seen).map (·.1)

def notes (k : Nat) (b : Len) : List Instr := (List.replicate k [.play 60, .sleep b]).flatten

/-- One thread on Link, one at its own BPM, one on Link in real time. -/
def band : List (Thread Val Cfg) :=
  [thread 0 (notes 4 4), thread 1 (.useBpm 15 :: notes 4 4), thread 2 (.useRealTime :: notes 5 4)]

example : heard ((session band []).runFor 1000 500) =
    [[20, 100, 180, 260], [20, 80, 140, 200], [0, 100, 180, 260, 340]] := by decide +kernel

/-- At 120 a DAW doubles the tempo, from beat 6, heard at 140. -/
def faster : Entry Val := input 120 0 tempoAddr (.tempo [⟨140, 6, 10⟩])

/-- The two threads on Link follow it and stay together. The one at its own BPM
doesn't notice. -/
example : heard ((session band [faster]).runFor 1000 500) =
    [[20, 100, 160, 200], [20, 80, 140, 200], [0, 100, 160, 200, 240]] := by decide +kernel

/-- Live, with the change arriving at the last moment, while both are asleep. -/
example : heard (liveRun (session band []) [.run 40, .run 120, .deliver [faster], .run 1000]) =
    heard ((session band [faster]).runFor 1000 500) := by decide +kernel

/-- A thread sets the tempo. -/
def setter : List (Thread Val Cfg) := [thread 0 (notes 4 4), thread 1 [.sleep 6, .setTempo 10]]
example : heard ((session setter []).runFor 1000 500) = [[20, 100, 160, 200], []] := by decide +kernel

/-- The global time warp slider: 30 later from 120, then 10 sooner from 200.
Every thread's sounds move, and none of their own times do. -/
def slide : Store Val := [input 120 1 warpAddr (.warp 30), input 200 2 warpAddr (.warp (-10))]
example : heard ((session band slide).runFor 1000 500) =
    [[20, 100, 210, 250], [20, 80, 170, 230], [0, 100, 210, 250, 330]] := by decide +kernel

/-! ### Keeping only the newest tempo line

The old scheduler kept one line, the newest, and worked out every
beat from it, also a beat from before the change. A real-time thread is still
playing up to `ahead` before the change is heard. Its next beat is worked out
from the new line run backwards, so it is wrong until the change is heard. -/

/-- The tempo halves, heard from beat 6 at 140. Beat 5 is heard at 120,
before the change. From the new line alone it comes out at 100. -/
example : timeAt 20 [⟨140, 6, 40⟩] 5 = 120 ∧ (⟨140, 6, 40⟩ : Line).timeOf 5 = 100 := by decide +kernel

/-! ### Real BPMs

Times in seconds. -/

def bpm (n : Nat) (h : 0 < (60 : Rat) / n := by decide +kernel) : Per := ⟨60 / n, h⟩
/-- `n / d` beats. -/
def len (n d : Nat) (h : 0 ≤ (n : Rat) / d := by decide +kernel) : Len := ⟨n / d, h⟩

def times (s : Sys Val Cfg) : List Time := s.threads.map (·.time)
def programs (is : List (List Instr)) : List (Thread Val Cfg) := is.zipIdx.map fun (p, i) => thread i p

/-- At 130 BPM: ten sleeps of 0.12332, one of 1.2332, one of 0.12332 then a cue
and the rest, and a thread that waits for that cue and sleeps the rest. All four
end at the same time, 1.2332 beats in. -/
example : times ((session (programs [
      .useBpm (bpm 130) :: List.replicate 10 (.sleep (len 12332 100000)),
      [.useBpm (bpm 130), .sleep (len 12332 10000)],
      [.useBpm (bpm 130), .sleep (len 12332 100000), .set "/a" 1, .useBpm (bpm 130), .sleep (len 110988 100000)],
      [.sync ["/a"], .useBpm (bpm 130), .sleep (len 110988 100000)]]) []).runFor 100 1000) =
    [9249 / 16250, 9249 / 16250, 9249 / 16250, 9249 / 16250] := by decide +kernel

/-- A note from outside wakes three threads. One beat at 130, two at 260, and
half a beat at 97 with the rest at 130: as long as each other, so they meet. -/
example : let s := (session (programs [
      [.sync ["/m"], .useBpm (bpm 130), .sleep 1],
      [.sync ["/m"], .useBpm (bpm 260), .sleep 2],
      [.sync ["/m"], .useBpm (bpm 97), .sleep (len 97 260), .useBpm (bpm 130), .sleep (len 1 2)]])
        [input (1234567890123 / 10 ^ 12) 0 "/m" (.num 1)]).runFor 100 1000
    (times s).eraseDups.length = 1 := by decide +kernel

/-- A thread on Link and one with `use_bpm` at the same tempo meet too. -/
example : let s := (session (programs [
      .useRealTime :: List.replicate 10 (.sleep (len 12332 100000)),
      [.useBpm 20, .sleep (len 12332 10000)]]) []).runFor 100 1000
    times s = [20 + 12332 / 500, 12332 / 500] := by decide +kernel

end Examples

end Tempo
