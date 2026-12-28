# Decisions

The rules the model goes by that could have been otherwise. The code and the proofs refer to them by number. All of them
are how the Rust works too, except where it says "not built". `Before.lean` has the cases that led to many of them, and
"the old scheduler" is the web app's and the plugin's before this one, up to plugin 6.2.

- **D1. Same-moment order.** Threads due at the same time act in key order (priority, then name, then thread path), not in the order they were queued (`Before.lean`: same moment).

- **D2. A thread woken by `sync` acts in the round after its cue.**
  - Its key is (cue time, cue round + 1, its own step), so its `get` sees everything up to the cue, including what the cuer set just before cueing.
  - The cuer carries on in round 0 first, then the woken thread acts in round 1, as VHDL's delta cycles do.
  - What a `sync` then hears is D23.
  - In the old scheduler the woken thread kept its own key, which could sort before the cue it woke on (`Before.lean`: sync before cue).

- **D3. No writes into the past.** `set` or `cue` inside a negative `time_warp` is an error. Positive warps stay as they are.

- **D4. The window is part of the language.** A fixed number of beats or seconds. Theorem 13 needs beats: with seconds, a `get` could be too far back at a slow BPM and fine at a fast one. A `get` further back is an error, never a quiet `nil`. The horizon is the scheduler's time minus the window.
  - It is 32 beats of the thread's own, or Link's. Values are kept for 100 seconds, which is enough for that at 20 BPM, the slowest `set_link_bpm!` takes. A thread slower than that can look back 100 seconds.
  - Both can be made bigger later, and only errors change (theorem 41). Before a `get` can have a guard, there is something to settle: it goes by the 100 seconds, and gives `nil` when nothing in there passes, so a longer window could change what it finds.

- **D5. A param slot keeps the newest key, not the last write to land.** Not built: there are no param slots yet. Otherwise a knob turned during the `ahead` gap is overwritten by an older code write landing late, and the synth and `get` disagree until the next write (`Before.lean`: param slot).

- **D6. Thinning uses a fixed grid, not the host's block size.** Each cell keeps its last point, stamped at the cell's end (`Before.lean`: block size). The param table would have to get the thinned values too, for theorem 5 to hold exactly. Not built.

- **D7. Don't run a moment until nothing still to come could change its result**. Inputs carry the time they happened, and each source says how far it has told us everything. A thread that reads something waits only for the sources that can write there. Then no change is ever refused, however late it turns up (theorems 21 to 23), so refusal can't be a race. If one is, a source broke its promise, and that is a bug in our code. The desktop waits 1 ms instead.

- **D8. A started thread acts once its parent is done with that moment**, in the round after its parent's. The old scheduler ran an `in_thread` child first: if the parent set `x` straight after starting it, the child read the old `x`, though by key the `set` came first (`Before.lean`: started thread). Running the child first would need the child's key before the parent's next step, which this key cannot give.
  - A `get` can't race a `set` from a thread that was started a moment ago. A new thread's first key is after its parent's (`Thread.Spec.child`), and the scheduler always runs the least key, so when a `get` runs, nothing that comes before it is still to come, from any thread, born or not (`reads_final`). No waiting and no write permission is needed. At the very same moment the `get` doesn't see it, whichever comes first (D25, `Before.lean`: brand new thread).

- **D9. A definition is a timed `set`, and a call is a `get` at the caller's key.** A call runs the newest definition from before this moment, or one the thread made itself (D25). So one thread's `define` is seen by the others from the next moment on, whatever the threads are called. A function that is defined for the first time at this very moment isn't there yet for another thread, and calling it is an error.

- **D10. A named thread is held in Time State.** `live_loop :foo` looks at `/thread/foo` and sets it in the same moment, so two Runs at the same time get one loop. (That look sees what every thread before it has done, unlike a program's `get`: the first gets the name.) The desktop decides by the wall clock. A redefined `live_loop` picks up the new body on its first time round after the definition's key: at the same moment, the loop's round 0 comes before a Run's definition, so the new body starts a beat later (`Before.lean`: redefining a `live_loop`).

- **D11. A failure is recorded, and reported into Time State****.** The record is the thread and its action count, for replay. The report is a timed input that frees the thread's name, so the next Run can bring a dead `live_loop` back (`Before.lean`: a thread fails). Without it, D10 would leave the name held for good.

- **D12. Stop the thread that used the time, not the one that noticed.** With one scheduler a slow thread makes the others late, so a check in `sleep` can stop an innocent one (`Before.lean`: the thread that notices). It needs real time counted per thread. Not built.

- **D13. When the whole machine stalls, stop nobody.** After a closed lid or a change of audio device every thread is behind and none is at fault. The desktop has a 5 s grace after an engine rebuild for one case of this. Not built.

- **D14. A tempo change is a timed entry, and keeps the old tempo for beats before it.** The old scheduler kept one tempo and worked out every beat from it, so a `use_real_time` loop sleeping 0.03 of a beat went from 2.000 s back to 1.980 s when the tempo halved.

- **D15. Beats are counted exactly.** Added up as floats, ten `sleep 0.1` end just before one `sleep 1`, so a `get` after them misses a `set` made on beat 1 by another thread. Every beat and time is an exact fraction instead, with 80 bits for its bottom number in the Rust. A number that doesn't fit is rounded up to a picosecond (theorem 15). The number in the code still has to be rounded once on the way in, because Ruby's 0.1 isn't a tenth and three of its `1.0/3` are not 1. For sleeps and BPMs alike that is to the nearest 36,036,000,000th. Any number of up to six decimal places is then exact, as are thirds, sevenths, ninths, elevenths, thirteenths and 256ths. A seventeenth is not.

- **D16. The global time warp is a timed entry.** A sound reads it at its own time, so a bounce or a replay has the same slider moves.

- **D17. A DAW's tempo change is followed on to the DAW's own beat, and nothing is skipped or swapped on the way.** In a plugin the DAW owns the tempo. When it changes, the next schedule-ahead has already gone out at the old tempo, so our count and the DAW's differ by a sliver: 0.017 of a beat going from 120 to 140.
  - Beats caught in the sliver run straight away, in order. From then on (1 ms later will do) the beat is exactly the DAW's (`follow_is_the_daws`). If the DAW slowed down, our count creeps until the DAW reaches it.
  - Going straight to the DAW's line, as the plugin did up to 6.2, lets two threads swap: one sleeping until a beat in the sliver keeps its old time, while one just after it gets its new one. Computed in `Daw.lean`: going from 120 to 140 on beat 3, a `get` on beat 3.118 misses a `set` on beat 3.108. Followed, it sees it, as it does at a steady 120.
  - In 1,000 random sessions in the model, that changed what a thread did in 13, and following did in none. Only speeding up does it: with a DAW that only slows down, none.

- **D18. The tempo changes in one place.** That place is the tempo entry in Time State. The DAW, `set_link_bpm!` and the tempo field all go through it. Link threads never keep a tempo or a wake-up time of their own.

- **D19. Time State lives inside the new scheduler.** Entries, the tempo, the threads and which runs next are one piece, which knows nothing about mruby. Running the code, making sound, and the fast route from a knob to a running synth stay outside.

- **D20. A playhead that jumps leaves running loops alone.** Only `link` uses the new position. A `link` that is waiting looks again.

- **D21. `set_link_bpm!` does nothing but log a message while a DAW sets the tempo**.

- **D22. A source outside has a fixed name**. Its place in the order comes from its name, such as a MIDI port's, and not from when it was added. So two notes at the same time from two ports are always heard in the same order. In the model a source can have any place that isn't a thread's or below one, so the proofs hold as they are.

- **D23. What a `sync` hears**. The next event at or after your current time that you haven't already heard and didn't send. A `live_loop`'s automatic cue at your current time only counts if you were already waiting for that loop from an earlier time.
  - A `sleep` that moves time forgets what was heard. `sleep 0` doesn't.
  - The old scheduler looked from the last cue heard, or from the thread's own place in the order. So whether a `sync` heard a cue at its own moment depended on which loop was written first, and with `sleep 0` it could hear one event for ever.
  - A `sync` now reads its own moment first, so with promises it waits as a `get` does.
  - Loops that cue each other for ever without time moving are stopped with an error. That is in the Rust, by count, and not in the model: to the model it is a thread that failed (theorem 7).

- **D24. Ties between `live_loop`s go by name**, and not by which was started first. A thread belongs to the `live_loop` that started it, and has its name. It decides which of two `set`s at one moment is the newest, and which of two cues is heard first.
  - So swapping two loops changes nothing. Renaming one can, if two of them set the same thing at the same moment.

- **D25. What a `get` sees**. Everything from before this moment, everything from outside at this moment, what the thread itself has done, and what was there when the cue that woke it was sent. Not what another thread does at this very moment.
  - So a `get` on the same beat as another loop's `set` always gives the previous value, and at the very start `nil`. To get the new one, `sync` on it.
  - A `sync` that hears something at once moves on to the round after it, as one that waited does. So `sync :n` and then `get :n` gives the value it heard.
  - The scheduler's own reads (the tempo, the bar line, whether a name is taken) see everything before them.

- **D26. A `sync` waits for a pattern**. A pattern (`Pat`) is a test on the address and a test on the value. The model never looks inside either, so the theorems hold for any pattern language.
  - Promises only go by the address test. A scheduler that can't tell if a pattern could match an address may assume that it does (`Sys.May`).

- **D27. A `get` with a guard**. A guard is a test on the value, run by the scheduler. The `get` finds the newest value that passes among those in the look-back window, and what each address had as the window began. Otherwise `nil`. A `get` with no guard is as before: the newest, however old.
  - Without that limit the answer would depend on when old values were dropped. `Checks/Guards.lean` has a broken version that shows it.
  - It is a test on the address and value and nothing else, so it can't use the time, `rand` or another `get`. What the thread knows is part of the test it hands over.
  - Address lists and guards are run in the random checks. Real address patterns are only run in the Rust.

- **D28. Priorities**. A `live_loop` or an `in_thread` can be given a priority as it starts, 0 to 9, or `:low`, `:medium` or `:high`. 9 goes first. One that isn't given any has that of the thread it is in, and a program is `:medium`. A `get` sees what a thread of a higher priority did at this very moment too. So a loop that sets the chord can go before the ones that play it.
  - In the model a priority is a level of 0 or more, and the least goes first (`Start.level`). What comes from outside has a level under 0, so nothing in the code can come before it. The model has no most: 0 to 9 is the Rust's.
  - It only orders threads in the same round. One woken by a `sync` comes after all those that slept to that moment, whatever its priority.
  - Two of the same priority are as in D25. Everything in D24 holds with priorities too.
  - A thread never changes its priority. If a loop's is edited, it is started again at the top.

- **D29. A sleep of less than nothing.** A thread's time stays where it is, its sounds go out that much sooner, and the next sleep makes it up first. A cue that wakes it puts it right.
  - Until it has made it up, a `set` or `cue` is an error, as in a negative `time_warp` (D3): it would be in the past. At its own BPMs, that is exactly when it is short of the furthest it has been (`back_is_how_far`). On Link it is too, for a thread that is on its beat (`back_is_how_far_on_link`).
  - A `get` reads back in time from there, as in a negative `time_warp`, as the desktop does. Further back than the window is an error (D4).
  - Sounds can also be behind because a thread has more of a schedule-ahead than it had. It hasn't slept back, so it can `set`.
  - A `live_loop`'s cue of its own name is at the thread's time instead, or a loop that ends on a sleep back would stop.
  - `set_link_bpm!` and `set_sched_ahead_time!` are errors until then too, as they are for everyone.

- **D30. A thread asleep on Link looks again when the session's schedule-ahead changes**, as it does for the tempo. Without that its next note is off the beat (`Checks/Ahead.lean` has a version that doesn't look, and it fails).

- **D31. `time_warp`**, as the desktop has it. In one, `sleep` only moves where the block is and never waits, and `sync` is an error. `set`, `get` and `play` go by where the block is. A thread started in one begins at that moment: if it is in the past, as if it had slept back (D29).
  - `set_link_bpm!` and `set_sched_ahead_time!` ahead in one are for then, as a `set` is (theorem 39). What it plays on Link after that, still in the block, goes by the tempo as it was when the block ran.
  - `define` is for now, wherever it is, as the next line may call it.
  - A `get` ahead of now is an error.

- **D32. `defonce` runs its block in the thread that calls it**, as its docs say. A `sleep` in it makes that thread wait, and the value is there on the next line. On the desktop it has a thread of its own, and until that is done the function gives `:undefined`.
  - The name is held at `/once/foo` while the block runs, as a thread's is (D10). Another thread that comes to the same `defonce` waits for it. In a `time_warp` that is an error, as any `sync` is.
  - If the block has an error or a `stop`, so does the thread, and the name is let go.
  - Two threads that are each in a `defonce` the other wants wait for ever.

- **D33. Loading a sample starts no thread**. It is part of playing it, so it isn't in the model at all.
  - Neither this nor a `defonce` counts as a thread when random streams are given out, so every Run has the same random numbers, the first one included.

- **D34. `with_density` and `sync_bpm`** are as they are on the desktop. A density shares out sleeps, a `time_warp`'s own too, and a thread started in one takes it along. A cue carries the BPM its thread had, or that it was on Link, and `sync_bpm` takes that. One from outside puts the thread on Link.
  - The desktop's docs for `time_warp` said a density doesn't change how far one goes. It always did, and only that agrees with the docs for `density`, which say the BPM is multiplied (theorem 38). The docs now say so.

- **D35. A MIDI clock is a timeline of its own, beside Link.** Each has its own tempo and bar line, and says when it starts and stops. `use_bpm :midi` is `link` to that clock, with its `quantum:` as the bar, and `midi_sync` is `link_sync`. A thread that wasn't on that clock already keeps its own BPM until it gets there. A thread started by one on a clock is on it too, and so is one that hears a cue from it with `sync_bpm`.
  - What a thread asleep on a MIDI clock does when the clock starts again is a switch for the whole session (`St.rejoins`), still to be tried with real hardware. Off, which is how it is: it stays on the beat, as with a DAW (D17), and only `link` and `midi_sync` line up with the new bar. On: it goes on from the new bar line, as `midi_sync` would.
  - With it on, the thread has to look as it wakes too, and not only while it sleeps. The random sessions found that: the clock can start at the very moment that a sleep ends, and then the thread played a note by the old count and another for bar 1.
  - With it on, a thread goes on with its next line, wherever in its loop it was. So a four-beat loop that was on its third beat plays that on bar 1, as on the desktop.
  - That it lands on the new bar line is in the random sessions (`Checks/Ahead.lean`, 382 threads caught asleep in 1,000 sessions), and isn't proved.

- **D36. A new tempo waits for what has been sent**. After `set_sched_ahead_time! 2`, a change of Link's tempo is heard two seconds later, and notes stay in order. A smaller schedule-ahead since doesn't bring it nearer until those have been heard. `Checks/Ahead.lean` has a version that doesn't wait, and it fails. A DAW's tempo is still followed from the schedule-ahead the session began with, since the DAW doesn't wait.

- **D37. On Link a new schedule-ahead moves no note off its beat**. A note played before the next `sleep` was heard a whole new schedule-ahead from then, so after `set_sched_ahead_time! 2` it came after the notes that follow it. It now goes by the schedule-ahead the thread got to its beat with (`new_lead_same_beat`). With none at all, which is real time, it is heard now, as before: a loop that answers a MIDI note wants it at once. At a BPM of its own nothing changes, and all of its notes move. `Checks/Ahead.lean` has a version without this, and it fails.
