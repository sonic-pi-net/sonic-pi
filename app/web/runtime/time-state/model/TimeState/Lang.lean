-- SPDX-License-Identifier: AGPL-3.0-or-later
import TimeState.Hear

/-
# A small Sonic Pi

The scheduler is proved for any language: a thread's next action can be any
function of its program and what it has seen (`Sys.lang`). This file gives
one, small enough to read, with the parts of Sonic Pi that define functions
and start threads. Every theorem holds for it, because it is just one choice
of `lang`.

* `define :foo` is a `set` of the function's body at `/def/foo`.
* Calling `foo` is a `get` of `/def/foo` at the caller's key, so a call runs
  the newest definition before it, whichever thread made it and whenever it
  arrived (decision D9). On the desktop a definition takes effect at the moment the
  Ruby runs, with no time on it.
* `in_thread` starts a thread. It acts once its parent is done with that
  moment (decision D8).
* `live_loop :foo` defines `live_loop_foo`, then starts a thread that goes
  round cueing `/live_loop/foo` and calling `live_loop_foo`, unless a thread
  already holds the name. The name is held in Time State at `/thread/foo`
  (decision D10), and let go when the thread ends or has an error. Redefining the loop is defining the function again: the
  thread picks up the new body on its first time round after the definition.
  Its `delay:` and `sync:` are the first things its thread does, in that order.
* `defonce :foo` runs its block in the thread that calls it, and then defines
  `foo` as what the block gave (decision D32). Until then `/once/foo` is
  `running`, so another thread that comes to it waits. If the block has an
  error, the name is let go, and the next to come runs its own. `Once.lean` has
  the proof that it runs once.
* Run is an outside input at `/run` whose value is the program. A runner
  thread waits on `/run` and starts each program as a thread of its own, so a
  Run is timed like any other input and the live rules cover it (C6).

Not here yet: a call's arguments and return value, and stopping a run.
-/

namespace Lang

inductive Instr where
  | set (addr : Addr) (n : Nat) (ahead : Nat)
  | get (addrs : List Addr) (back : Nat)
  | sync (addrs : List Addr)
  | sleep (d : Nat)
  | inThread (body : List Instr)
  /-- Start the thread of the `live_loop` called `name`. -/
  | loopThread (name : String) (body : List Instr)
  | define (name : String) (body : List Instr)
  | call (name : String)
  /-- A `live_loop`'s thread, going round: cue the loop's name, then call its body. -/
  | loopCue (name : String)
  | loopCall (name : String)
  /-- `in_thread name:`: start `body` unless a thread already holds the name. -/
  | startNamed (name : String) (body : List Instr)
  /-- A named thread letting go of its name as it ends. -/
  | release (name : String)
  /-- `defonce name do body end`, where calling `name` then runs `gives`. -/
  | defonce (name : String) (body gives : List Instr)
  /-- The same with `override: true`: it runs even if it has been run before. -/
  | redo (name : String) (body gives : List Instr)
  -- its parts: see if anyone has begun it, wait for whoever has, and the end of it
  | onceLook (name : String) (body gives : List Instr)
  | onceWait (name : String)
  | onceDone (name : String) (gives : List Instr)
  | onceSay (name : String)
  | onceFree (name : String)
  /-- The runner: wait for a Run, start it, wait again. -/
  | serve

/-- A value: a number, a function's body, or how a `defonce` is getting on. -/
inductive Val where
  | num (n : Nat)
  | body (b : List Instr)
  | running
  /-- Again, for an `override: true`. -/
  | rerunning
  | done
  | free

def defAddr (name : String) : Addr := "/def/" ++ name
def holdAddr (name : String) : Addr := "/thread/" ++ name
def onceAddr (name : String) : Addr := "/once/" ++ name
def loopFn (name : String) : String := "live_loop_" ++ name

/-- A name as a thread's rank has it. -/
def letters (name : String) : List Nat := name.toList.map (·.toNat)

/-- What an instruction asks the scheduler to do. Each takes one action. -/
def Instr.act : Instr → Act Val (List Instr)
  | .set a n ahead => .set a (.num n) ahead
  | .get as back => .get (Ask.of as) back
  | .sync as => .sync as
  | .sleep d => .sleep d
  | .inThread b => .spawn { prog := b }
  | .loopThread nm b => .spawn { prog := b, name := some (letters nm) }
  | .define nm b => .set (defAddr nm) (.body b) 0
  | .call nm => .get (Ask.of [defAddr nm]) 0
  | .loopCue nm => .set ("/live_loop/" ++ nm) (.num 0) 0
  | .loopCall nm => .get (Ask.of [defAddr (loopFn nm)]) 0
  -- not settled: of two that start one name at the same moment, the first gets it
  | .startNamed nm _ => .get [holdAddr nm] 0
  | .release nm => .set (holdAddr nm) (.num 0) 0
  | .defonce nm _ _ => .get (Ask.of [defAddr nm]) 0
  -- this sees what every thread before it has done, as taking a name does
  | .onceLook nm _ _ => .get [onceAddr nm] 0
  | .redo nm _ _ => .get [onceAddr nm] 0
  | .onceWait nm => .sync [onceAddr nm]
  | .onceDone nm r => .set (defAddr nm) (.body r) 0
  | .onceSay nm => .set (onceAddr nm) .done 0
  | .onceFree nm => .set (onceAddr nm) .free 0
  | .serve => .sync ["/run"]

/-- What is left to do after an error ends a thread: let go of its name, and of
any `defonce` it was in. -/
def onError (rest : List Instr) : List Instr :=
  rest.filterMap fun i => match i with | .release nm => some (.release nm) | .onceDone nm _ => some (.onceFree nm) | _ => none

/-- In the block of the `defonce` called `nm`. -/
def inside (nm : String) (rest : List Instr) : Bool :=
  rest.any fun i => match i with | .onceDone nm' _ => nm' == nm | _ => false

/-- Nobody has begun the `defonce`, or whoever did had an error. -/
def Unclaimed : Option (Entry Val) → Bool
  | none => true
  | some ⟨_, _, .free⟩ => true
  | _ => false

/-- Nobody is in the block. -/
def Idle : Option (Entry Val) → Bool
  | some ⟨_, _, .running⟩ => false
  | some ⟨_, _, .rerunning⟩ => false
  | _ => true

/-- What runs after an instruction, given what its action found. A name is
held while `/thread/name` is 1, and free when it is 0 or was never set. -/
def Instr.next : Instr → Option (Entry Val) → List Instr → List Instr
  -- a call runs the body it found; an undefined function stops the thread, as Sonic Pi's error does
  | .call _, some ⟨_, _, .body b⟩, rest => b ++ rest
  | .call _, _, rest => onError rest
  | .loopCue nm, _, rest => .loopCall nm :: rest
  | .loopCall nm, some ⟨_, _, .body b⟩, rest => b ++ .loopCue nm :: rest
  | .loopCall _, _, rest => onError rest
  | .startNamed _ _, some ⟨_, _, .num 1⟩, rest => rest
  | .startNamed nm b, _, rest => .set (holdAddr nm) 1 0 :: .loopThread nm (b ++ [.release nm]) :: rest
  | .defonce _ _ _, some _, rest => rest
  | .defonce nm b r, none, rest => if inside nm rest then rest else .onceLook nm b r :: rest
  | .onceLook nm b r, o, rest => if Unclaimed o then b ++ .onceDone nm r :: rest else .onceWait nm :: .defonce nm b r :: rest
  | .redo nm b r, o, rest =>
    if inside nm rest then rest else if Idle o then b ++ .onceDone nm r :: rest else .onceWait nm :: .redo nm b r :: rest
  | .onceDone nm _, _, rest => .onceSay nm :: rest
  | .serve, some ⟨_, _, .body b⟩, rest => .inThread b :: .serve :: rest
  | .serve, _, rest => .serve :: rest
  | _, _, rest => rest

/-- The `defonce` a thread takes, once it has found that nobody has, and what it
writes to say so. -/
def Instr.claims : Instr → Option (Entry Val) → Option (String × Val)
  | .onceLook nm _ _, o => if Unclaimed o then some (nm, .running) else none
  | .redo nm _ _, o => if Idle o then some (nm, .rerunning) else none
  | _, _ => none

/-- Walk the program, one instruction for each thing the thread has seen, and ask
for the next instruction's action. First it writes down that it has taken a
`defonce`, if it just did. That isn't an instruction, so no program can say it
without looking first. -/
def walk : Option (String × Val) → List Instr → Seen Val → Act Val (List Instr)
  | some (nm, v), _, [] => .set (onceAddr nm) v 0
  | some _, todo, _ :: seen => walk none todo seen
  | none, [], _ => .stop
  | none, i :: _, [] => i.act
  | none, i :: rest, o :: seen => walk (i.claims o) (i.next o rest) seen

/-- The language. -/
def eval : List Instr → Seen Val → Act Val (List Instr) := walk none

/-- What a `live_loop`'s thread does: its `delay:`, its `sync:`, and round it goes. -/
def loopBody (name : String) (delay : Option Nat := none) (sync : Option Addr := none) : List Instr :=
  (delay.map Instr.sleep).toList ++ (sync.map fun a => Instr.sync [a]).toList ++ [.loopCue name]

/-- `live_loop name, delay:, sync: do body end`. -/
def liveLoop (name : String) (body : List Instr) (delay : Option Nat := none) (sync : Option Addr := none) : List Instr :=
  [.define (loopFn name) body, .startNamed name (loopBody name delay sync)]

/-- The runner, at path `[0]`, waiting for Runs from time 0. -/
def runner : Thread Val (List Instr) :=
  { path := [0], prio := 0, prog := [.serve], seen := [], time := 0, round := 0, n := 0, kids := 0,
    status := .running }

/-- The machine reporting that the thread called `name` failed: an outside
input like any other, which frees the name. -/
def failedInput (name : String) (t : Time) (i : Nat) : Entry Val :=
  ⟨holdAddr name, ⟨t, 0, ⟨-100, [9], i⟩⟩, .num 0⟩

/-- A Run of `prog` at time `t`, the `i`th outside input. -/
def run (t : Time) (i : Nat) (prog : List Instr) : Entry Val :=
  ⟨"/run", ⟨t, 0, ⟨-100, [9], i⟩⟩, .body prog⟩

/-- A session: the runner and these inputs. -/
def session (W : Nat) (inputs : Store Val) : Sys Val (List Instr) :=
  { lang := fun _ => eval, store := inputs, threads := [runner], window := W, reads := [] }

/-- The runner does nothing but wait for Runs and start them. -/
theorem runner_listens (W : Nat) (seen : Seen Val) :
    Listens W ["/run"] (eval [.serve] seen) ∧ ∀ b, Listens W ["/run"] (eval [.inThread b, .serve] seen) := by
  induction seen with
  | nil => exact ⟨rfl, fun _ => trivial⟩
  | cons o seen ih =>
    refine ⟨?_, fun b => ih.1⟩
    match o with
    | some ⟨_, _, .body b⟩ => exact ih.2 b
    | some ⟨_, _, .num _⟩ | some ⟨_, _, .running⟩ | some ⟨_, _, .rerunning⟩ | some ⟨_, _, .done⟩ | some ⟨_, _, .free⟩ => exact ih.1
    | none => exact ih.1

/-- However many Runs there are, and even if several share a moment, the
runner hears every one, in key order. -/
theorem runner_hears_every_run {W : Nat} {inputs : Store Val} {s' : Sys Val (List Instr)} {upTo : Time}
    (hw : (session W inputs).WellFormed) (hr : RunsTo upTo (session W inputs) s')
    {th' : Thread Val (List Instr)} (hth' : th' ∈ s'.threads) (hp : th'.path = [0]) :
    ∃ L, Heard (eval [.serve]) ["/run"] th'.seen L ∧ L.Pairwise (fun a b => a.key < b.key) ∧
      ∀ e ∈ s'.store, e.addr = "/run" → e.key.step.thread ≠ [0] → 0 ≤ e.key.time → e.key.time < upTo → e ∈ L := by
  obtain ⟨L, h1, h2, _, h4⟩ := listener_hears_all (addrs := ["/run"]) hw .nil hr (th := runner)
    (by simp [session]) rfl rfl rfl rfl hth' hp (fun pre _ => (runner_listens W pre).1)
  have hrun : ¬ IsLoopCue "/run" := by decide
  exact ⟨L, h1, h2, fun e he hea hp ht hu => h4 e he ⟨by simp [hea], hp,
    (Time.lt_or_eq_of_le ht).imp id fun h => ⟨h.symm, hea ▸ hrun⟩⟩ hu⟩

end Lang
