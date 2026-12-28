# Time State in Rust

Sonic Pi's Time State and scheduler as one piece: the entries, the tempo, the threads, and which of them runs next. It
runs no code and makes no sound. A host asks it whose turn it is, runs that thread until it sleeps or waits, and tells it
each thing the thread does.

The web app and the plugin run on it, through `c/` and `../host/sp_time_state.c`. The desktop app doesn't.

The behaviour is the Lean model's, in `model/`, where the guarantees are proved. The proofs are about the
model, not about this code, so the tests compare the two: Lean makes up sessions and works out what must happen, and the
Rust has to match every read, every time and every entry with its key.

    scripts/from-lean.sh       # makes the sessions the tests need, once, and after the model changes. Needs Lean
    cargo test --release

| File | |
|---|---|
| `src/rat.rs`, `src/wide.rs` | Exact fractions, and bigger ones for the middle of a sum |
| `src/key.rs` | The order everything happens in |
| `src/data.rs` | Values that can be read here, and not just kept |
| `src/pattern.rs` | Patterns for addresses |
| `src/guard.rs` | What can be asked of a value |
| `src/store.rs` | The entries |
| `src/sched.rs` | The threads, and which runs next |
| `src/tempo.rs` | The timeline: which beat is heard when, following a DAW, and telling a jump from a change of tempo |
| `src/session.rs` | The scheduler with beats: what a host uses |
| `c/` | The same for C, and the one place where floats become fractions |
| `model/` | The model and its proofs, in Lean |
| `tests/from_lean.rs` | 27,000 cases from the model |
| `tests/sync.rs` | What a `sync` hears and a `get` sees, with the loops in every order |
| `tests/patterns.rs`, `tests/guards.rs` | `sync` and `get` on patterns, and with guards |
| `tests/behind.rs` | Sleeps of less than nothing, and schedule-aheads |
| `tests/once.rs` | `defonce` |
| `tests/warp.rs` | `time_warp` |
| `tests/tempo_kept.rs` | Old tempo changes being let go |
| `tests/priority.rs` | Which loops see what others set at the same moment |
| `tests/by_hand.rs` | The cases that started this, at real tempos, and a million calls in any order |

No dependencies, and no unsafe code.

## What a `sync` hears

The next event at or after the thread's current time that it hasn't already heard and didn't send. A `live_loop`'s
automatic cue (anything under `/live_loop/`) at the current time only counts if the thread was already waiting for that
loop from an earlier time.

If there is something already, the thread goes on in the round after it, just as if it had waited. Either way `sync` returns
nothing, the turn is over, and `next` gives the thread back with what it heard. It only returns something itself when the
thread is past that round already.

Where the thread comes in the order makes no difference to that (`session_sync` in the model).

Loops that cue each other can go round for ever without time moving. A `sync` is refused with `Endless` once its thread has
heard 1,000 events at one moment (`MOST_HEARD`), and the host stops that thread with an error. It is counted, not timed, so
it happens at the same place every time.

## What a `get` sees

Everything from before this moment, everything from outside at this moment, what the thread itself has done, and what was
there when the cue that woke it was sent. Not what another thread does at this very moment. So a `get` on the same beat as
another loop's `set` always gives the previous value, whichever comes first (`get_same_in_any_place` in the model), unless
the other loop has a higher priority.

`get_so_far` sees everything before the thread's own turn. It is how a name is taken, and not for programs.

## Priorities

A `Priority` is 0 to 9, and 9 goes first. `LOW` is 2, `MEDIUM` is 5 and `HIGH` is 8. A `get` sees what a thread of a higher
priority set at this very moment. Threads of one priority don't see each other's. Any thread can be given one as it starts,
and otherwise has that of the thread that started it. It never changes.

It only orders threads in the same round. One woken by a cue comes after all those that slept to that moment, whatever its
priority, so a loop that slept there won't see what it sets. That loop can `sync` on it.

## Behind its own time

A `sleep` of less than nothing doesn't take a thread back. Others may have read what it did, or run past it. Its time stays,
its sounds go out that much earlier, and its next sleep makes that up first (`Clock::behind`). Until then
a `set` or `cue` would be in the past, so it is refused with `Past`, as in a negative `time_warp`. So are `set_lead` and
`set_link_tempo`. A `get`
reads back in time from there, as it does in one. But a `live_loop`'s cue of its own name is at the thread's time. A cue that wakes a thread puts it right.

`use_lead` is `use_sched_ahead_time`, and `set_lead` is `set_sched_ahead_time!`, which is an entry as the tempo is. A thread
asleep on Link looks again when that changes, so its next note is still on the beat. With more of a lead than it had, or than
the session began with, a beat can be due before now. It is then behind too. Any sounds that had gone out already are at the
old tempo.

A thread up to 1/10,000 of a beat past a bar line is on it, so a `link` can take it back by that much. It isn't a sleep back,
and the thread can still `set`.

This is `Ahead.lean` in the model, theorems 30 to 32 and 37. `tests/from-lean/ahead.txt` has sessions to match.

## How far back a `get` can look

`Window::KEPT` is 32 beats, by the thread's own BPM or Link's, and 100 seconds. Further back in beats is `TooFarBack`, whatever
the tempo. A density counts as a quicker tempo. The seconds are how long values are kept for. They are enough for 32 beats at
20 BPM, and slower than that they are the limit.

Both can be made bigger later. Nothing changes but what was an error (`more_beats` in the model), and more is kept.

## Old tempo changes

A tempo entry holds the changes before it, back to the window. Older ones are let go, now and then, as new ones come
(`Tempo::forget`, theorem 36). A thread that has slept back further than the window hears its beats by the oldest tempo kept.

## `time_warp`

The host calls `warp`, then `sleep` for how far it goes, then runs the block, then `unwarp` with what `warp` gave it.
In between, no `sleep` waits. It only moves where the block is, and `heard`, `set`, `get`, `spawn` and `place` all go by that.
A `sync` or `link_sync` is refused with `Warped`, and a `get` ahead of now with `Ahead`. A `link` moves on to the bar line.

`set_link_tempo` and `set_lead` ahead in one are for then, as a `set` is. The session starts a thread there to do it, which
`next` never gives to the host (`ahead_is_for_then` in the model).

A thread started in one begins at that moment. On Link that is a beat, so it hears of any change of tempo before then.

## `with_density` and `sync_bpm`

`with_density` makes each `sleep` that many times as short, and gives what to end it with, for `set_density`. One in another
multiplies. A thread started in one takes it along.

For `sync_bpm` the host keeps the thread's BPM, or that it is on Link, with each value it `set`s. After the `sync` it calls
`use_bpm` or `use_link` with what came. A cue from outside has none, so that is `use_link`.

## `defonce`

The host calls `once`. If the answer is `Yours`, it runs the block in the same thread, keeping its BPM, synth and random stream to itself, and then calls `once_done` with the value, or `once_failed` if it had an error or a `stop`.
If the answer is None, another thread is running it: the turn is over, and the host asks again when the thread has its next.
`define` and `defined` are for functions: `defined` says which body a call runs, and goes by what a `get` sees. All of them are at the thread's own time, whatever `time_warp` it is in.

If a thread is killed in the block, the name is let go, as a `live_loop`'s is.

## Names

`spawn_loop` gives a `live_loop`'s thread its name, or an `in_thread name:`'s. It gives None if a thread has that name already. A thread has its name until it ends:

- If it ends in its own turn, by an error or not, the name goes at that point in its turn.
- If it is killed from outside, the name goes at the furthest `next` has been asked to run. Everything before that has been or will be run as if the name were still taken, so start the next run no sooner than that. For a replay, that time is part of the record.

So the next Run brings a dead loop back. Whoever is in a `sync` on it waits until then, and hears it.

On the desktop a name also stays taken until what the thread played has finished sounding. Here it goes when the thread ends, as the scheduler doesn't know about sounds.

## Patterns and guards

`pattern` gives a pattern such as `/midi*/note_on` a number, as `addr` does an address, and `get`, `sync` and `writes`
take either. What one can have in it is what Sonic Pi has today: `*`, `?`, `[abc]`, `[!abc]` and `{a,b}`. A thread waiting
on one hears from an address nobody had heard of until then. A source can promise for one, such as everything a keyboard
might send, and only those who might hear it wait for that. Names are compared once, when one is new.

`get_if` and `sync_if` also ask something of the value, with a `Guard`. It is a graph of steps, made once and handed what
the thread knows each time, as a synthdef is. The scheduler runs it and not the thread. It has no loops and keeps nothing
between events. If it can't be worked out, because a list is too short for instance, that is no match. `which` says which of
several took an entry.

A `get` with a guard looks through the look-back window, and at what each address had as the window began, and no further.
So when old values are dropped makes no difference (`Window.lean` in the model).

A guard only sees values that are `Data`, or that a host shows as `Data` (`Plain`).

## Ties

`spawn_loop` starts a `live_loop`'s thread, by name, and everything it starts with `spawn` has that name too. Of two threads
at one moment, the one whose name sorts first goes first. So the order loops are written in changes nothing
(`loops_in_any_order` in the model). Two threads with the same name go by which was started first.

## Changes from outside

A DAW, a MIDI port and the knobs on the screen are each a `source`, with a name that is the same in every session, such as
the port's. When two send something at the same time, the names decide which comes first, and not the order they were
added in. Two devices with the same name must be told apart by the host. A source says which addresses it `writes` to, sends
changes with `deliver`, and says `promise(t)` once everything it has for before `t` is in. The host does that once a
block. If something turns up later, it gives it a later time.

The scheduler runs as far as it can on what is promised, and then `next` gives nobody a turn:

- A `get` waits until everyone who writes there has promised past the time it looks at. So does a `sync`, past the thread's
  own time, since it looks there first. It is refused with `Wait`, which
  ends the turn. When `next` gives the thread back, the host does the same again.
- If a thread is in a `sync`, nobody runs past what is promised there, since that thread might still be woken first. A
  sleep on Link counts too: it listens for a change of tempo.
- An address that only code writes to is never waited for.

So a change can turn up at any moment, even for a time that has been run, and it makes no difference when
(`arrival_decides_nothing` in the model). It is only refused if its source goes back on a promise, or writes where it
never said it would. Either is a bug in the host.

A source that stops promising holds everyone up in the end. `waiting_for` says which one it is.

A DAW is told of with `leads` (where it is, and how fast) and then `plays` (it started there, or it stopped). `link_sync`
waits for the start and then for a bar line. If the DAW starts on a bar line, the first sound is for
that moment. The thread hears of it as it happens, so the sound goes out at once, stamped with a time that has just gone.

## MIDI clocks

`timeline("some port")` gives a MIDI clock its own tempo and bar line, beside Link's, and `tells` says which source its news
comes from. The host tells of it as it does of a DAW, with `leads` and `plays`. Working out a tempo and a beat from the ticks
is for the host, and Clockwork does it already. To follow whichever clock came first, have a timeline for that, and tell it
what that clock says.

| In code | Here |
|---|---|
| `use_bpm :midi, quantum: 4` | `meet(clock, 4, 0)` |
| `midi_sync 4, 0` | `meet_sync(clock, 4, 0)` |
| `link`, `link_sync` | the same, with `Timeline::LINK` |
| `sync_bpm`, after a cue from a thread on a clock | `follow(clock)` |

Someone can press start on it again partway through a bar. A thread asleep on it stays on the beat, and only `meet` and
`meet_sync` line up with the new bar. In a session made with `rejoining()` it goes on from the new bar line instead. Neither has been
tried with real hardware.

A thread hears of a start as it happens, and what it plays for bar 1 is for that moment, so it goes out at once. The rest
are on the clock's beat (`tests/midi.rs`).

## When things go wrong

A thread can die at any moment: in its turn, asleep or in a `sync`. `kill` ends one, and `kill_under` ends a whole run.
What it did stays, it does nothing more, and nothing else changes (`failures_eq_reference` in the model, and `killed_is_stopped` for one killed while others wait for
promises).

This code must not die with it. A call that makes no sense is refused, says why, and changes nothing.

## Where it isn't the model step for step

- A thread keeps its turn until it sleeps, waits or stops. The model picks the least thread again after every action.
  `keeps_turn` in the model proves that is the same.
- A `get` that has to wait gives up its turn. In the model it just isn't taken yet. The sessions with promises check that
  the two stop in the same places.
- Entries are kept in order at each address, and waiting threads by the address they wait on. The model searches a list.
  This is tested and not proved.
- A fraction's bottom number has 80 bits, not the 128 of D15, so the top number has room for a long session. Past that
  it is rounded up to a picosecond, as D15 says. Only numbers too big to keep are rounded, so two moments less than a
  picosecond apart can then change places.

- The limit on what is heard at one moment isn't in the model. To the model, a thread stopped by it is one that failed.

## Not here yet

- Threads that say where they write. Each address has a list of its sources, and threads could join it.
- Which thread to stop when a `live_loop` is replaced. They aren't in the
  model either.
- A DAW's loop points. Without them, `link 8` in a DAW looping beats 0 to 4 waits for ever: the bar line is the top of the
  loop, and we hear of the jump back too late to play on it.
- The look-back of a `get` with a guard in beats. It goes by the seconds.
- A `sync` that gives up after a time as one call. It can be made from what is here: another thread sleeps, then cues an
  address the `sync` is on too (`giving_up_after_a_time` in `tests/patterns.rs`).

## In the WebAssembly build

Rust has to be given the module's own `malloc`. On `wasm32-unknown-unknown` it otherwise brings an allocator that grows
the module's memory itself, and Emscripten's can then hand out the same memory. `c/src/lib.rs` does that.
