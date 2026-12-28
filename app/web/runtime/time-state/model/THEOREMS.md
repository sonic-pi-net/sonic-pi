# What is proved

The theorems, by number, with the names they have in Lean. They are about the model in this folder and not about the
Rust or the Ruby: `README.md` says how far that goes. Where one says "computed", Lean worked out one case. Where it says
"random sessions", that part was tried on made-up sessions and not proved. C and D numbers are the conditions in
`README.md` and the decisions in `DECISIONS.md`.

1. **Arrival order doesn't matter.**
   - A `get` at key k depends only on the entries before k (`get_congr_past`), never on the order they arrived in (`get_perm`).
   - A `sync` that found an entry has its final answer once everything up to that entry is in (`sync_congr_upto`).
2. **The scheduler is sound** (`Sound.lean`). From any well-formed start:
   - each step happens at a later key than the one before it (`run_keys_increase`);
   - every answer a thread got is still the answer at the end, so no later write changes a read already made (`reads_final`);
   - no thread holds an entry it saw that isn't before its own key, so an effect never comes before its cause (`seen_before_key`);
   - keys stay unique (`keys_unique`), and there is only one possible run (`runsTo_unique`).
3. **Trimming can't be seen.**
   - Every `get` and `sync` at or after the horizon returns what it would have with nothing trimmed (`trim_get`, `trim_sync`).
   - Threads waiting on a `sync` don't hold the horizon back (`trim_waiting`).
   - What's kept from before the horizon is at most one entry per address (`trim_keeps_one`).
4. **Live equals the reference** (`Live.lean`).
   - A live session sees exactly what the reference sees with every input known from the start (`live_eq_reference`). It may run in batches of any size, take its inputs in any chunks and trim along the way. The reference always finishes when the live session does (`live_has_reference`).
   - It must keep two rules: no input is delivered at a time the scheduler has already run past, and trims stay a window behind.
   - Two live sessions with the same inputs, run as far, see the same thing (`live_eq_live`). A DAW bounce needs exactly this.
5. **The param table agrees with Time State.**
   - With only timed writes, the synth at time T hears what Time State held at T − ahead, with either slot rule (`timed_table_eq_ts`, `timed_landing_eq_ts`).
   - With knobs too, under the slot rule in D5, the synth is never behind Time State and never ahead of it (`table_never_behind`, `table_never_ahead`).
   - When nothing was written in the last `ahead`, the synth hears exactly what Time State holds now (`table_settles`).
6. **What thinning keeps.**
   - A read anywhere in a grid cell sees the newest raw point from before that cell began (`thin_get`).
   - Thinning a live stream cell by cell gives what thinning the whole recording gives (`thin_append`, `thin_perm`).

7. **A failed thread leaves everything else determined** (`Fail.lean`).
   - A failure is a thread's path and how many actions it had taken. Which thread and when is up to the machine. There is no clock in the record.
   - A live session in which threads fail at any moments sees exactly what the reference sees with the same inputs and the same list of failures (`failures_eq_reference`).
   - So it can be replayed from its inputs and that list, in any batches (`failures_replay`).
   - A failed thread writes, reads and starts nothing more (`failed_does_nothing`).
   - Pressing Stop fits the same record: one failure for each thread of the run.
8. **Real time** (`Clock.lean`), after the FARM 2014 paper, for many threads run one at a time.
   - No step starts before its virtual time (`never_early`, the paper's Lemma 1).
   - Sounds are on time exactly when, over every stretch of the run, all the threads' work fits in that stretch plus the schedule-ahead (`on_time_iff`).
   - If the scheduler never runs more than `lead` ahead of the clock, and inputs are stamped at least `lead` after they arrive, the live rules hold (`clock_keeps_rules`). So C6 follows from the clock.
   - The same holds when `lead` changes, as it does when the global time warp goes below zero, if an input is also never stamped before a time already run (`moving_lead_keeps_rules`). It is then never put later than the longest lead after it arrived (`stamp_not_far`).
9. **A listener hears every cue** (`Hear.lean`).
   - Take a thread that syncs on some addresses over and over, doing anything in between that doesn't sleep. It hears every entry there from the moment it starts: each once, in key order, including all those that share a moment (`listener_hears_all`).
   - It doesn't hear what it wrote itself, or a `live_loop`'s automatic cue at the very moment it started.
   - So the runner starts every Run (`runner_hears_every_run`).
   - The other theorems say the result is always the same. This one says it is the right one, for the loops that play MIDI.

10. **What a param slot has to be told** (`Slot.lean`). A slot holds one number next to its value. A write that arrives replaces the value unless its number is older; on equal numbers the later arrival wins.
   - The slot is right exactly when, for every two writes, the numbers pick the same one Time State does (`slot_right_iff`).
   - The number is whole, so here a time is rounded down to a tick of the engine's clock. An outside time has to be rounded to a tick on the way in, before Time State uses it.
   - With the tick alone, the slot is right exactly when writes in the same tick arrive in Time State's order (`time_enough_iff`). Writes in different ticks may arrive in any order.
   - That holds for outside changes on one route plus code that is all the same distance ahead (`plain_right`). The scheduler gives the order for code, if no `set` is inside a positive `time_warp` (`writes_in_key_order`, `code_right`).
   - It fails for two writes at the same time when one thread is in real time, when one is a `set` inside a positive `time_warp`, or when two outside sources take different routes. It also fails if an outside time isn't on a tick, or if the slot is told a different time from Time State's. Each is computed.
   - One number is always enough if it is the tick with room below it for the order within that tick (`stamp_right`), whatever order the writes arrive in. A write is not sent when Time State already has a newer one for that param in that tick (`unsent_shadowed`). It needs each outside source to have its own priority and to send its own changes in order.

11. **A thread asleep on Link wakes on its beat** (`Beat.lean`).
   - It wakes at the first moment its beat is due by the tempo in force at that moment, out of every tempo change in the session (`wakes_first_due`). This holds for any way of turning a beat into a time, so for any rounding.
   - Two threads asleep until the same beat wake at the same time, whenever each went to sleep (`same_beat_same_time`).
12. **Every thread on Link plays a beat at the same time** (`Beat.lean`, `Tempo.lean`).
   - This includes `use_real_time` threads, and is exactly when the tempo says the beat is (`link_plays_together`, `link_sleep_on_the_beat`). The thread must go to sleep before the beat is due.
   - It needs one rule: a tempo change moves only beats heard more than the schedule-ahead after it (`Spares`). `set_link_bpm!` keeps the rule here (`setTempo_spares`). Tempo changes from outside must keep it too (C12).
   - A thread's own idea of the time is always right (`clock_right`).
   - All of this holds when the machine has to round, so threads on Link always meet.

13. **A slower BPM is the same session, stretched** (`Scale.lean`, `Slower.lean`).
   - Slow every tempo in a session by the same factor, any fraction above zero, and keep each outside input on its beat. The same threads act in the same order and read the same values, and every time is that factor longer (`slower_same`). They play the same notes (`slower_plays`).
   - It holds for every tempo, so every session is the same session at any other BPM. For a tempo that moves partway, see theorem 16.
   - It needs every thread to have the same schedule-ahead, and the look-back window to be in beats. The schedule-ahead and the warp slider may stay in seconds.
   - BPM does change what a thread reads with `use_real_time`, with an outside input that stays at its second, and when only Link's tempo changes and a thread has its own BPM. Each is computed.
   - A bounce doesn't need this. It keeps the BPM and runs the clock faster, which is theorem 4: the same result with none of these conditions.

14. **Threads that sleep as long meet, at any BPMs** (`Tempo.lean`).
   - Take two threads at the same time at any point of a run: started together, one woken by the other's cue, or both woken by a note from outside. Each then sleeps at BPMs of its own, as many and as different as it likes. If the two take as long, they are at the same time again, exactly (`threads_meet`).
   - It holds because nothing is rounded: any mix of sleeps ends exactly as much later as the sleeps add up to (`own_adds_up`), and going from a beat to a time and back loses nothing (`beatOf_timeOf`, and on Link `beatAt_timeAt`).
   - Rounding each wake time to a tick breaks it: in random sessions that failed in 1,872 of 2,000.
15. **While the fractions fit the machine, nothing changes** (`Limit.lean`).
   - The bottom number of a fraction can grow with each new BPM a thread goes through. The machine has room up to a limit. A number that fits is kept exactly, and any other is rounded up to a tick. The rule looks only at the number, so the same number is always rounded the same way.
   - While every number a session works out fits, the session is the exact one in every step (`held_if_it_fits`), so theorems 13 and 14 hold for it.
   - A loop through the same BPMs never needs a bigger bottom number, however long it runs (`loop_fits`). A loop through eight BPMs with awkward sleeps, started by a note timed to a nanosecond, needs 71 bits (computed).
   - When a number doesn't fit, a thread at its own BPMs is never early, and is late by less than a tick for each sleep (`never_far`). Threads that took different ways to one moment can then miss each other. Threads on Link still meet, and theorems 2 to 4 don't depend on it.

16. **A tempo that moves changes when, never what** (`Moving.lean`).
   - Take any session on Link, its tempo changed by a DAW, by `set_link_bpm!`, or both, as often as you like. Take the same session at one tempo throughout. Every thread does the same things in the same order, reads the same values and plays the same notes, each on the same beat, and Time State holds the same entries on the same beats (`tempo_moves`).
   - So two sessions that differ only in what their tempos do are the same, beat for beat (`any_two_tempos`). For a DAW's tempo automation, the session is the very same one with the automation removed (`any_curve`).
   - The two runs don't match step for step. A tempo change wakes every sleeper, which looks at the tempo and goes back to sleep. The proof shows that nothing else can tell.
   - Every thread must be on Link with the session's schedule-ahead: no `use_bpm` and no `use_real_time`, which do read something else at another tempo (theorem 13). Other outside inputs stay on their beats. It is about sessions that finish.
   - A tempo change from outside must join on: the new tempo starts from the beat the old one has reached, a schedule-ahead or more later (`Fits`). `set_link_bpm!` always does (`all_fit`). A playhead that jumps breaks it, and changes a read (computed).
   - One session with a tempo ramp is shown to meet every condition, so the theorem isn't empty. In 1,000 random sessions, with outside notes, started threads and tempo changes from a DAW or from code, all matched.

17. **On the DAW's beat** (`Daw.lean`).
   - Follow each of a DAW's tempo changes as in D17, and the session does the same things on the same beats as at any one tempo throughout (`daw_tempo`), and is on the DAW's own beat after each change until the next (`follow_is_the_daws`). Nothing is asked of the DAW's line, so it needn't join on to ours.
   - The conditions are those of theorem 16, with no `set_link_bpm!` in the code.

18. **A thread keeps its turn** (`Turn.lean`).
   - After any action that doesn't sleep, wait or stop, the thread that acted is the least again, whatever it wrote, whoever that woke, and whichever thread it started (`keeps_turn`). So a scheduler may let it carry on without looking, as the Rust does.

19. **A playhead that jumps moves nobody** (`Bar.lean`).
   - However often it jumps and wherever to, a session with no `link` and no `set_link_bpm!` in it runs exactly as if it hadn't (`playhead_moves_nobody`), rounding included. A jump alone writes no tempo, so nobody asleep even wakes (`jump_alone`).
   - A DAW says only where it is and how fast. `heed` works out whether it jumped, changed tempo, or both. After that our beat and the entry at `/link/bar` make the DAW's own beat, to a 10,000th of a beat (`always_the_daws`). After a jump, or when it first speaks, there is nothing to catch up, even if its tempo changed too (`moved_is_exact`).

20. **`link` starts on the DAW's bar** (`Bar.lean`).
   - In any session, whatever the tempo and the playhead did while it waited, `link` ends on Link, on the first of the DAW's bar lines since it last looked, going by where the DAW is as it wakes. Its next sound is heard exactly then (`link_lands`).
   - A DAW going round a loop of whole bars moves no bar line (`loops_of_whole_bars`).
   - `link 8` waits for ever while a DAW loops beats 0 to 4 (computed). There is a bar line at the top of the loop, but we hear of each jump back only as it happens, when sounds for that moment have already gone out. Knowing the loop points would fix it. In a loop with no such bar line at all, like `link 16` in beats 8 to 12, knowing them isn't enough, and what should happen is not decided.
   - In 2,000 random sessions with tempo changes and jumps, all 7,734 waits looked at ended on one of the DAW's bar lines. With a waiting `link` deaf to jumps, 621 of the sessions went wrong.
   - Theorem 16 leaves `link` out. That a moving tempo changes nothing `link` does is checked on 1,000 random sessions, and not proved.

21. **A late change is fine exactly when it alters nothing done so far** (`Late.lean`).
   - Say the scheduler has already run to `u` when a change turns up for a time before that. If every read made so far would have had the same answer with it there, and nobody waiting would have been woken by it before `u`, it can go in at its own time. Every thread has then done just what it would have with the change there from the start. Otherwise it can't be put right (`late_is_fine_iff`).
   - A change at an address a `get` didn't ask for can't alter that `get` (`get_unmoved`).
   - If each source promises "you have everything from me before time T", and each read waits until the sources that can write there have promised past it, no change that keeps its promise is ever refused (`never_refused`). So when a change turns up decides nothing.
   - They are about a store with nothing trimmed.
22. **However promises come, changes turn up and old values are dropped, the session is the one where every change was there from the start and nothing was dropped** (`Promise.lean`, `promised`).
   - Each source says which addresses it writes to, and promises now and then that everything it has for before some time is in. The scheduler always runs the thread with the least key, and takes a step once two things are promised (`Sys.May`): what a `get` looks at, up to the time it looks at, and what anyone is waiting for, up to this step. Otherwise that one might still be woken first. If they aren't, everyone waits.
   - A change can turn up at any moment, for any time its source hasn't promised, even one the scheduler has gone past. A source can begin to write at an address partway through, for times after the last step.
   - An address that only code writes to needs no promise.
   - Old values can be dropped at any moment, a window behind how far everything has been run for good (`Sys.reach`). That is before the next thread's time, and before what is promised to anyone still waiting: they could wake that early and look back from there. Leaving them out was a real mistake in the first version, in 6 of 2,000 random sessions.
23. **When changes turn up decides nothing** (`arrival_decides_nothing`). Two sessions that get the same changes, in any order, at any moments, with any promises along the way, each dropping old values when it likes, have done exactly the same by the time they have run as far.
24. **Nothing is held up for good** (`never_stuck`). Once everyone has promised up to `T`, every step before `T` can be taken.
25. **`link_sync` starts with the DAW** (`Bar.lean`, `link_sync_lands`).
   - The DAW starting and stopping are entries at `/link/start` and `/link/stop`, and the newest says which it did last. While it is stopped, `link_sync` waits. With no word from a DAW it is `link`.
   - When `link_sync` goes on, the DAW is playing. If it waited for the bar line, the DAW hasn't stopped by the time it wakes. If the DAW does stop, it waits for the next start.
   - It ends on the first of the DAW's bar lines, as `link` does. If the DAW started at that very moment, it looks from the beat the DAW started on, so a bar line it started on counts.
   - The thread's time never goes back, as it did in the old scheduler. But when the DAW starts on a bar line, the first sound is still for that moment (theorem 46). This smaller model doesn't keep that.
   - A DAW that stops at the very moment the bar line is due doesn't hold it back.

26. **A thread's place in the order doesn't change what its `sync` hears** (`Order.lean`).
   - What a `sync` gets is the first entry in the finished Time State that the thread may hear (`session_sync`). Which it may hear depends on the thread's time, what it has heard and what it was waiting for, and not on its round or its place in the text.
   - So two threads that differ only in where they come hear the same (`place_doesnt_matter`).
   - This is about each `sync`. When two threads cue at the same moment, everyone hears both, and the loops' names say which comes first (theorem 27).
27. **The order loops are written in changes nothing** (`loops_in_any_order`, `Names.lean`). Number the top-level threads another way and list them in any order: every entry has the same address, time, round and value, and every thread sees the same.
   - It needs each name to belong to one top-level thread, a language that doesn't look at a thread's path (`blind_lang` and `blind_tempo`: neither of ours does), and outside sources that keep their places (D22).
   - It is proved for loops that are there from the start. In a real program one thread starts them one after another, and swapping two lines also swaps what that thread does. That is checked and not proved: random loops in every order, here (`Checks/Order.lean`) and in the Rust.
28. **A `get` in a program sees the same wherever its thread comes at that moment** (`get_same_in_any_place`, `Names.lean`). It depends on the time, the round and what the thread itself has done, and on nothing else about its place.
29. **A `get` sees what a higher priority did at that moment** (`get_sees_higher_priority`, `Names.lean`), if it is in the same round: it finds that, or something newer.
30. **No sleep is lost, and no thread goes back** (`every_sleep_counts`, `Ahead.lean`). At its own BPMs, after any mix of sleeps of any sign, a thread's place is exactly the sum of them on. Its own time never went back. What it has still to make up is how much sooner its sounds go out. A `set_sched_ahead_time!` on the way moves no thread (`setLead_moves_nothing`).
31. **On Link, every note is on its beat** (`on_its_beat`, `Ahead.lean`), by the tempo as it is when the thread wakes, for any schedule-ahead, any change of it, and a sleep either way. The same goes for a MIDI clock, by that clock's tempo, whichever way the switch in D35 is set.
    - A thread that gets to a beat late, as when a DAW has just started, plays it for when the beat was and not for now. `never_late` shows a thread that goes forwards, with no more of a lead than the session has or began with, isn't late.
32. **Everyone plays a beat at the same time, whatever their schedule-ahead** (`same_beat_for_all`, `Ahead.lean`). No later tempo change moves it, however `set_link_bpm!` and `set_sched_ahead_time!` are mixed. A new tempo is heard once everything already sent has been, which never goes back (`reach_mono`), and both calls keep their part of that (`tempoFrom_spares`, `setLead_keeps`). This is for sounds no further ahead than the session's schedule-ahead, or than it began with. A thread with a longer one of its own has sent some before the change is known, so those are where the tempo was then. A change from outside, such as a DAW's, must keep the rule itself (`SparesTill`).
33. **A `time_warp` moves what is in it, and not the thread** (`warp_gives_back`, `warp_on_the_beat`, `Ahead.lean`). At its own BPMs, the block's place is on by the warp and every sleep in it, exactly, and afterwards the thread is just where it was. On Link, its sounds are on the beat it says, by the tempo as the thread reads it then. The first is for a block with no warp or change to Link in it; those are in the random sessions.
34. **A `defonce` runs once** (`runs_once`, `Once.lean`). Whichever threads come to it, even at the same moment, its block begins a second time only if the first one had an error. That the value is always there for a call on the next line is in the random sessions (`Checks/Once.lean`), and isn't proved. `override: true` isn't in the model.
35. **`with_density d` makes its block take one `d`th of the time** (`density_shares`, `Ahead.lean`), exactly, at the thread's own BPMs and in whatever density it is in already, and then that density is back. On Link it is in the random sessions, and isn't proved. Nor is `sync_bpm`.
36. **Old tempo changes can be let go** (`forget_beat`, `forget_time`, `Forget.lean`). With all but the newest of those that had come by some moment gone, every time from then on has the same beat, and every beat heard from then on has the same time. A beat from before it stays before it. This is about the list alone. The sessions in the model keep every change.
37. **`link` lands on the DAW's bar line, and is heard on it, whatever the thread owes** (`link_lands`, `Ahead.lean`). Theorem 20 is for sleeps that go forwards and the session's own schedule-ahead. This is for a thread that has slept back, has any schedule-ahead, or both. It never counts as having slept back further. A `link` in a `time_warp` is in the random sessions and isn't proved here. It holds for the bar line of any MIDI clock as well as the DAW's.
38. **A density is a quicker tempo, `time_warp` and all** (`density_is_a_tempo`, `Density.lean`). At 60 BPM, a block at a density of 2 is heard note for note as it is at 120 BPM, with any `time_warp`s in it, and the thread wakes at the same times. That is because a density shares out a `time_warp`'s own distance too. If it didn't, that would be false for every density but 1 (`left_alone_is_not`). It is for a thread at its own BPM, and a block that doesn't change its BPM or hold another density.
39. **`set_link_bpm!` and `set_sched_ahead_time!` ahead in a `time_warp` are for then** (`ahead_is_for_then`, `Ahead.lean`). Each does exactly what a thread started there to do it would, so whatever is proved of one of those holds here.
40. **How far back a `get` can look is in beats** (`reach_own`, `reach_link`, `reach_dense`, `Reach.lean`). Whether one is too far depends only on how many beats back it is, by the thread's own BPM or on Link, through any changes of tempo. A density counts as the quicker tempo it is. The scheduler keeps values for a time in seconds. If that is long enough for the beats, it never refuses what the language lets through (`reach_kept`, at a thread's own BPM).
41. **A bigger window is only more memory** (`more_beats`, `longer_window`, `Reach.lean`). With more beats, more seconds, or both, every thread sees the same and every entry is the same, step for step, until the first time a `get` would have been refused. So the numbers can be tuned later. It isn't so of a `get` with a guard: one that finds nothing in the window can find something in a longer one (`guards_go_further`).
42. **After a `defonce`, the function is there** (`there_on_the_next_line`, `Defined.lean`). A thread that is past a `defonce :foo` finds something when it calls `foo`, on the next line or any after, whoever ran the block and whatever else is going on. The same goes for `override: true`.
43. **With `override: true`, one at a time** (`one_at_a_time`, `Once.lean`). The block runs again, but only once the last one is over, whether it was done or had an error.
44. **A thread that is killed might as well have stopped there by itself** (`killed_is_stopped`, `Killed.lean`).
   - It can be killed at any moment, asleep or waiting, while changes still come late and others wait for promises. It is gone at once, and so is any wait for what it was waiting for.
   - Everyone has then seen the same as in the session where every change was there from the start and that thread stopped by itself after as many actions. If it was waiting for something, it stopped instead of beginning to wait.
   - Letting go of a name it had (theorem 34) is not part of this: that is an entry with a time of its own, like any other change from outside.
45. **All that a kill decides is how much its thread had seen** (`kills_are_replayed`). Two sessions with the same changes, and the same threads killed at the same places, come to the same. It doesn't matter how far the others had got when each was killed. So a session with kills can be replayed from its changes and the list of who was killed and where.
46. **`link_sync` lands on the DAW's bar line, and is heard on it** (`link_sync_lands`, `starts_with_it`, `Ahead.lean`), as 37 has it for `link`. If the DAW starts on a bar line, a thread that was waiting goes on from that one, and its first note is for that moment, though it hears of the start only as it happens. The note goes out at once. If a new tempo comes with the start, the first note goes by the old one, since beats up to a schedule-ahead from then do.
47. **What the host's clock reads can't make anything late** (`Heard.lean`). A browser's or a plugin's clock is a float, so it can be a hair behind a time that is already past, or say the same for two notes. Nothing is assumed of it here: it can be off by any amount, stand still or go back.
   - What comes from outside is given the time read, or how far the scheduler has run if that is later. No promise is then ever broken, so nothing from outside is refused (`hosted_promised`), and two hosts that gave the same things the same times do the same (`clock_decides_nothing`).
   - It is heard on the very next tick, whatever that reads (`heard_at_once`, `nobody_left_waiting`).
   - The time given is the one read, or within a step (1 µs in the Rust) of the later of the clock and the last time given (`given_soon`).
   - This is about changes to values. Runs, a new tempo and a DAW starting are given their times by the same rule in the Rust, but that is tested and not proved.
