# Time State in Lean

A model of Time State and its scheduler in Lean 4, with proofs that a session comes out the same every time. Threads
start threads, functions and `live_loop`s are defined and redefined, threads fail partway, the tempo changes while they
sleep, a DAW's playhead jumps, and news from outside turns up late. Times and beats are exact fractions, and what
happens when one gets too big for the machine is in the model too.

- `THEOREMS.md`: what is proved, by number
- `DECISIONS.md`: the rules that could have been otherwise, by number

## How far the proofs go

They are about this model. They are not about the Rust beside it, or the Ruby that runs a thread's code.

- **Proved:** the theorems, for the model. None is left open (there is no `sorry`), and they rest only on Lean's three
  standard axioms, which `#print axioms` at the end of the main files shows.
- **Tested:** that the Rust does what the model does. Lean makes up sessions and works out what must happen in each, and
  `../tests/from_lean.rs` checks the Rust matches: every read, every time, and every entry with its key.
- **Checked at random:** some things about the model that aren't proved. `THEOREMS.md` says which. `Checks/` also breaks
  the rules one at a time and shows that what threads see then changes, so the checks can fail.
- **Outside it:** sound, `rand`, the Ruby itself, and the conditions below, which the code round it has to meet.

## Running it

Needs Lean, by way of [elan](https://github.com/leanprover/elan), which reads the version from `lean-toolchain`. Nothing
else: there is no Mathlib.

    lake build              # checks every proof
    lake build Checks       # the random checks
    ../scripts/from-lean.sh # makes the sessions for the Rust's tests

## The model

- Every value is an entry: an address, a key and a value.
  - A key is (time, round, priority, name, thread path, counter), compared in that order. The name is that of the `live_loop` the thread belongs to (D24). The time is an exact fraction.
    - Outside inputs have priority -100.
    - A thread acts at its own time and round, with its own path and counter.
    - A thread woken by a `sync` acts at the cue's time, in the round after the cue's.
    - `sleep d` with d > 0 goes back to round 0. `sleep 0` keeps the round.
    - A `set` with a positive warp of `ahead` is stamped at time + ahead, round 0.
    - A `get` that looks back `back` reads at time − back, in the thread's round.
  - `get` is the newest entry strictly before the key, leaving out what other threads did in that very round (D25). `sync` is the next entry at or after the thread's current time that it hasn't already heard and didn't write, or wait (D23).
  - A thread runs a program. A fixed language turns its program and what it has seen so far into its next action: set, get, sync, sync until a time, sleep, start a thread, or stop. Every theorem holds for any language.
  - `syncTill` waits for a cue or a time, whichever is first. A sleep on Link is built from it: read the tempo, wait until the beat is due or the tempo changes, and start again if it changed.
  - Starting a thread gives the child the parent's time and round and the path parent ++ [k] for the parent's kth child. A path sorts before every path below it, so the child acts after the parent is done with that moment.
  - `Lang.lean` is one such language:
    - `define :foo` sets the function's body at `/def/foo`. A call is a `get` of `/def/foo` at the caller's key.
    - `live_loop :foo` defines `live_loop_foo`, then starts a thread that goes round cueing and calling it, unless a thread holds the name at `/thread/foo`.
    - Run is an outside input at `/run`, holding the program. A runner thread waits on `/run` and starts each program as its own thread.
  - `Tempo.lean` is another:
    - The tempo is an entry at `/link/tempo`. It holds a list of lines, each saying which beat falls at which time and how long a beat is. A change adds a line and keeps the old ones.
    - At its own BPM a thread's `sleep` lasts that many beats at that BPM, from the thread's own time.
    - Our count of beats never jumps. How far the DAW's count is ahead of ours, and whether a DAW sets the tempo, is an entry of its own at `/link/bar`. Its playhead jumping changes only that.
    - `link` reads both, works out the DAW's next bar line in our count, and waits for it. If either changes while it waits, it looks again.
    - The global time warp is an entry at `/warp`, read by each `play`.
    - Beats and times are exact fractions. Every number a thread works out goes through one function, `h`, which may round it. `exact` rounds nothing, and `Limit.hold` rounds what doesn't fit.
  - The scheduler always runs the thread with the least next key.

## The conditions

What the proofs take for granted, for whoever changes the code round the scheduler.

| | Condition | Where the proofs use it |
|---|---|---|
| C1 | Keys are unique: thread paths differ, each thread counts its steps, and what comes from outside has a path and counter of its own | `WellFormed`. The scheduler then keeps it (`keys_unique`) |
| C2 | Threads at the same moment act in key order, not the order they were queued | `next` picks the least key |
| C3 | A woken thread acts in the round after its cue | `nextKey`, `effect` |
| C4 | No `set` or `cue` in a negative `time_warp` | A write is never before the step that made it |
| C5 | The look-back window is fixed, and looking further back is an error | `get` fails past `W` |
| C6 | Nothing is sent for before what its source has promised is all in. That goes for Run too | Theorems 22 and 23, and `Keeps`, deliver, where one promise covers everything |
| C7 | Old values are dropped a window behind the scheduler | `Keeps`, trim |
| C8 | Code sees the outside world only through `get` and `sync` | Code is a function of what its thread saw. `Time.now` breaks it |
| C9 | An offline bounce waits for the runtime | Not in the model: it is about sound output |
| C10 | A param slot keeps the newest key | Theorems 5 and 10. There are no param slots yet |
| C11 | Thinning uses a fixed grid | Theorem 6. Nothing is thinned yet |
| C12 | A tempo change moves only beats heard more than the schedule-ahead after it, and no two share a time | `Spares`, `one`. `Fits` for theorem 16, which also needs the new tempo to join on to the old, and lets changes share a time |
| C13 | A time's bottom number fits the machine | `held_if_it_fits`, theorem 15. A fixed set of BPMs does. A new BPM on every pass, like `use_bpm rrand(60, 180)`, soon doesn't, and is then late by less than a picosecond for each sleep |

## Not in the model

- Sound: `play` and what the engine does. Every thread ends in the same state, so the sound it asks for is the same.
- Ruby. The proofs are for any language in which a thread reads Time State only through `get` and `sync` (C8). `Lang.lean`,
  `Tempo.lean` and `Ahead.lean` are three small ones.
- The arguments a function is called with, and what it gives back.
- Rounding a number in the code to a fraction on the way in (D15). Sleeps and BPMs here are fractions already.
- How the Rust stores entries: in order at each address, with a binary search. The model searches a list.
- Threads that never sleep. The theorems are about runs that finish.
- Which thread to stop when one is slow (D12, D13).
- How a MIDI clock's ticks become a tempo and a beat. Clockwork does that.
- A DAW's loop points. `link 8` waits for ever while a DAW loops beats 0 to 4.

## Files

| File | What it holds |
  |---|---|
  | `TimeState/Key.lean` | Keys: (time, round, priority, name, thread path, counter), and their order |
  | `TimeState/Best.lean` | Picking the newest or oldest item from a list, proved once for `get`, `sync` and the param table |
  | `TimeState/Store.lean` | Entries, `get`, `sync`, and theorem 1 |
  | `TimeState/Window.lean` | The window, trimming, and theorem 3 |
  | `TimeState/Sched.lean` | Threads, starting threads, and the scheduler |
  | `TimeState/Sound.lean` | Theorem 2: soundness |
  | `TimeState/Live.lean` | Live sessions, and theorem 4: determinism |
  | `TimeState/Fail.lean` | Threads that fail: theorem 7 |
  | `TimeState/Clock.lean` | Real time: theorem 8 |
  | `TimeState/Hear.lean` | A listener hears every cue: theorem 9 |
  | `TimeState/Params.lean` | The param table against Time State: theorem 5 |
  | `TimeState/Slot.lean` | What Clockwork has to be told for a param slot to be right: theorem 10 |
  | `TimeState/Thin.lean` | Thinning automation: theorem 6 |
  | `TimeState/Lang.lean` | A small Sonic Pi: `in_thread`, `define`, calls, `live_loop`, Run |
  | `TimeState/Beat.lean` | Sleeping until a beat while the tempo changes: theorems 11 and 12 |
  | `TimeState/Tempo.lean` | A second small Sonic Pi: `use_bpm`, Link, `use_real_time`, `set_link_bpm!`, `link`, `link_sync`, the global time warp. Theorem 14 |
  | `TimeState/Scale.lean` | Multiplying every time in a session, for any language |
  | `TimeState/Slower.lean` | The same session at another BPM: theorem 13 |
  | `TimeState/Limit.lean` | When a fraction is too big for the machine: theorem 15 |
  | `TimeState/Curve.lean` | What a tempo change may do, and a session with its tempo changes taken out |
  | `TimeState/Steady.lean` | The two run side by side: the proof behind theorem 16 |
  | `TimeState/Moving.lean` | A tempo that moves: theorem 16 |
  | `TimeState/MovingRuns.lean`, `MovingRuns2.lean` | Sessions computed for theorem 16. They take a while |
  | `TimeState/Order.lean` | What a `sync` hears doesn't depend on where its thread comes: theorem 26 |
  | `TimeState/Names.lean` | The order loops are written in changes nothing, nor does whose turn it is change a `get`: theorems 27 and 28 |
  | `TimeState/Turn.lean` | A thread keeps its turn until it sleeps or waits: theorem 18 |
  | `TimeState/Bar.lean` | A DAW's playhead jumping, and `link`'s wait for its bar, and `link_sync`'s for the DAW to play: theorems 19, 20 and 25 |
  | `TimeState/Walk.lean` | A thread works out the time for itself and is never wrong, for any language that goes a step at a time |
  | `TimeState/Ahead.lean` | A third small Sonic Pi: sleeps of less than nothing, `use_sched_ahead_time`, `set_sched_ahead_time!`, `time_warp`, `with_density`, `sync_bpm`, `link`, `link_sync`, and the same for a MIDI clock. Theorems 30 to 33, 35, 37 and 39 |
  | `TimeState/Density.lean` | A density is a quicker tempo. Theorem 38 |
  | `TimeState/Reach.lean` | How far back a `get` can look. Theorems 40 and 41 |
  | `TimeState/Forget.lean` | Letting old tempo changes go: theorem 36 |
  | `TimeState/Late.lean` | Which late changes can still go in at their own time: theorem 21 |
  | `TimeState/Promise.lean` | Running on what outside sources have promised, and dropping old values meanwhile: theorems 22 to 24. `Checks/PromiseSessions.lean` makes up sessions for it |
  | `TimeState/Killed.lean` | Threads killed while others wait for promises: theorems 44 and 45. `Checks/PromisesKilled.lean` runs sessions like that |
  | `TimeState/Once.lean`, `Defined.lean` | `defonce`: theorems 34, 42 and 43 |
  | `Export.lean` | Makes up sessions and their answers for the Rust to match |
  | `TimeState/Daw.lean` | Staying on a DAW's beat, and one DAW change worked out three ways: theorem 17 |
  | `TimeState/Before.lean` | The cases that started this: the old scheduler failing these, and the small Sonic Pi, computed |
  | `TimeState/Heard.lean` | A host whose clock is a float: theorem 47 |
  | `Checks/*.lean` | Random sessions: coverage counts and rule-breaking variants |
