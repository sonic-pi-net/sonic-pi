// SPDX-License-Identifier: AGPL-3.0-or-later
//! Sleeps of less than nothing, and schedule-aheads. Times are in hundredths of a second, and the session's
//! schedule-ahead is half a second.

use time_state::*;

fn at(hundredths: i128) -> Rat {
    Rat::new(hundredths, 100)
}

struct T {
    s: Session<i32>,
    t: Tid,
}

impl T {
    /// A thread in its turn at 0, at 60 BPM: its own, or Link's.
    fn new(link: bool) -> T {
        let mut s = Session::new(Rat::ONE, at(50), Window { time: Rat::from(10), ..Window::KEPT }, Limit::KEPT).unwrap();
        let t = s.start(Rat::ZERO, Priority::MEDIUM).unwrap();
        s.next(Rat::ONE).unwrap().unwrap();
        if !link {
            s.use_bpm(Rat::ONE).unwrap();
        }
        T { s, t }
    }
    fn sleep(&mut self, hundredths: i128) {
        if self.s.sleep(at(hundredths)).unwrap() {
            assert_eq!(self.s.next(Rat::from(100)).unwrap().unwrap().thread, self.t);
        }
    }
    /// Its own time, and when a sound made now is heard.
    fn is(&mut self, now: i128, heard: i128) {
        assert_eq!(self.s.sched().thread(self.t).unwrap().time, at(now), "its time");
        assert_eq!(self.s.heard().unwrap(), at(heard), "when it is heard");
    }
}

#[test]
fn a_sleep_of_less_than_nothing_is_made_up_by_the_next() {
    for link in [false, true] {
        let mut t = T::new(link);
        t.sleep(100);
        t.is(100, 150);
        t.sleep(-30);
        t.is(100, 120);
        t.sleep(-10);
        t.is(100, 110);
        t.sleep(0);
        t.is(100, 110);
        // some of it, and then the rest
        t.sleep(25);
        t.is(100, 135);
        t.sleep(25);
        t.is(110, 160);
        t.sleep(100);
        t.is(210, 260);
    }
}

/// A `set` there would be in the past, where others may have looked already. So it is an error until the thread is level
/// again, whichever way it gets there.
#[test]
fn it_cant_set_in_the_past() {
    for link in [false, true] {
        let mut t = T::new(link);
        let a = t.s.addr("/a");
        t.sleep(100);
        t.sleep(-50);
        assert_eq!(t.s.set(a, 1, Rat::ZERO), Err(Refused::Past));
        t.sleep(25);
        assert_eq!(t.s.set(a, 1, Rat::ZERO), Err(Refused::Past));
        // further back, and all of it in two goes
        t.sleep(-10);
        t.sleep(20);
        t.sleep(15);
        t.s.set(a, 1, Rat::ZERO).unwrap();
        let set: Vec<_> = t.s.sched().store().entries().map(|e| e.key.time).collect();
        assert_eq!(set, [at(100)]);
    }
}

/// In a `time_warp` it is set where that says, if that isn't in the past.
#[test]
fn a_time_warp_from_behind() {
    let mut t = T::new(false);
    let a = t.s.addr("/a");
    t.sleep(100);
    assert_eq!(t.s.set(a, 1, at(-1)), Err(Refused::Past));
    t.sleep(-50);
    assert_eq!(t.s.set(a, 1, at(49)), Err(Refused::Past));
    t.s.set(a, 1, at(50)).unwrap();
    t.s.set(a, 1, at(80)).unwrap();
    let set: Vec<_> = t.s.sched().store().entries().map(|e| e.key.time).collect();
    assert_eq!(set, [at(100), at(130)]);
}

/// Sleeping back is one way to read back in time. A `time_warp` is another, and they add up.
#[test]
fn it_reads_back_in_time() {
    for link in [false, true] {
        let mut t = T::new(link);
        let a = t.s.addr("/a");
        for n in 0..4 {
            t.s.set(a, n, Rat::ZERO).unwrap();
            t.sleep(100);
        }
        // it is at 4, and set 3 at 3
        let got = |t: &mut T, back| t.s.get(&[a], at(back)).map(|e| e.map(|e| e.val));
        assert_eq!(got(&mut t, 0), Ok(Some(Value::Of(3))));
        t.sleep(-150);
        assert_eq!(got(&mut t, 0), Ok(Some(Value::Of(2))));
        assert_eq!(got(&mut t, 100), Ok(Some(Value::Of(1))));
        // forwards again in a `time_warp`, but not past where it has been
        assert_eq!(got(&mut t, -100), Ok(Some(Value::Of(3))));
        assert_eq!(got(&mut t, -151), Err(Refused::Ahead));
        t.sleep(100);
        assert_eq!(got(&mut t, 0), Ok(Some(Value::Of(3))));
        // with more of a schedule-ahead only its sounds are behind
        t.sleep(50);
        t.s.use_lead(Some(at(400))).unwrap();
        t.sleep(0);
        assert_eq!(got(&mut t, 0), Ok(Some(Value::Of(3))));
        // the window is 10 long
        t.sleep(-1100);
        assert_eq!(got(&mut t, 0), Err(Refused::TooFarBack));
    }
}

/// A `live_loop` that ends on a sleep of less than nothing still cues its own name as it goes round.
#[test]
fn a_live_loop_can_cue_itself_from_behind() {
    let mut t = T::new(false);
    let a = t.s.addr("/live_loop/foo");
    t.sleep(100);
    t.sleep(-50);
    t.s.set(a, 1, Rat::ZERO).unwrap();
    assert_eq!(t.s.sched().store().entries().next().unwrap().key.time, at(100));
}

/// It can't have more to make up than its sounds are behind, whatever its schedule-ahead was before.
#[test]
fn less_schedule_ahead_and_then_back() {
    let mut t = T::new(true);
    let a = t.s.addr("/a");
    t.s.use_lead(Some(at(1000))).unwrap();
    t.sleep(200);
    t.is(0, 250);
    t.s.use_lead(Some(at(20))).unwrap();
    t.sleep(-240);
    t.is(0, 10);
    t.s.use_bpm(Rat::ONE).unwrap();
    assert_eq!(t.s.set(a, 1, at(9)), Err(Refused::Past));
    t.s.set(a, 1, at(10)).unwrap();
    assert_eq!(t.s.sched().store().entries().next().unwrap().key.time, at(0));
}

/// With more of a schedule-ahead than it had, only its sounds are behind. It hasn't slept back, so it can set.
#[test]
fn more_schedule_ahead_doesnt_stop_a_set() {
    let mut t = T::new(true);
    let a = t.s.addr("/a");
    t.sleep(100);
    t.s.use_lead(Some(at(200))).unwrap();
    t.sleep(25);
    t.is(100, 175);
    t.s.set(a, 1, Rat::ZERO).unwrap();
    t.sleep(-10);
    assert_eq!(t.s.set(a, 1, Rat::ZERO), Err(Refused::Past));
    t.sleep(10);
    t.is(100, 175);
    t.s.set(a, 1, Rat::ZERO).unwrap();
}

/// A thread started while it is behind is as far behind.
#[test]
fn a_new_thread_is_as_far_behind() {
    let mut t = T::new(false);
    t.sleep(100);
    t.sleep(-40);
    t.s.spawn(None).unwrap();
    t.s.stop().unwrap();
    t.t = t.s.next(Rat::from(100)).unwrap().unwrap().thread;
    t.is(100, 110);
    t.sleep(50);
    t.is(110, 160);
}

/// A cue is heard at its own time, so a thread it wakes isn't behind any more.
#[test]
fn a_cue_puts_it_right() {
    for link in [false, true] {
        let mut t = T::new(link);
        let a = t.s.addr("/cue");
        let other = t.s.spawn(None).unwrap();
        t.sleep(-40);
        t.is(0, 10);
        t.s.sync(&[a]).unwrap();
        assert_eq!(t.s.next(Rat::from(9)).unwrap().unwrap().thread, other);
        t.s.use_bpm(Rat::ONE).unwrap();
        t.s.sleep(at(200)).unwrap();
        t.s.next(Rat::from(9)).unwrap().unwrap();
        t.s.set(a, 1, Rat::ZERO).unwrap();
        t.s.stop().unwrap();
        assert_eq!(t.s.next(Rat::from(9)).unwrap().unwrap().thread, t.t);
        t.is(200, 250);
        t.sleep(100);
        t.is(300, 350);
    }
}

/// Going to a BPM of its own, or on Link, is from where its sounds are and not from its time.
#[test]
fn a_change_of_bpm_while_behind() {
    let mut t = T::new(true);
    t.sleep(100);
    t.sleep(-50);
    t.s.use_bpm(at(200)).unwrap();
    t.sleep(100);
    t.is(250, 300);
    t.sleep(-25);
    t.is(250, 250);
    t.s.use_link().unwrap();
    t.sleep(100);
    t.is(300, 350);
}

/// A schedule-ahead of its own moves its sounds, and on Link it wakes that much sooner, so they are still on the beat.
#[test]
fn a_schedule_ahead_of_its_own() {
    let mut t = T::new(false);
    t.s.use_lead(Some(at(100))).unwrap();
    t.is(0, 100);
    t.sleep(100);
    t.is(100, 200);
    t.s.use_lead(None).unwrap();
    t.is(100, 150);
    let mut t = T::new(true);
    t.s.use_lead(Some(at(100))).unwrap();
    t.sleep(25);
    t.is(0, 75);
    t.sleep(100);
    t.is(75, 175);
    assert_eq!(t.s.use_lead(Some(at(-1))), Err(Refused::BadNumber));
}

/// The session's is an entry, as the tempo is, and every thread without one of its own has it.
#[test]
fn a_schedule_ahead_for_everyone() {
    let mut t = T::new(false);
    let own = t.s.spawn(None).unwrap();
    let not = t.s.spawn(None).unwrap();
    t.s.set_lead(at(20)).unwrap();
    t.is(0, 20);
    t.s.stop().unwrap();
    t.s.next(Rat::ONE).unwrap().unwrap();
    t.t = own;
    t.s.use_lead(Some(at(70))).unwrap();
    t.is(0, 70);
    t.s.stop().unwrap();
    t.s.next(Rat::ONE).unwrap().unwrap();
    t.t = not;
    t.is(0, 20);
}

/// A thread that plays a second ahead hears of a new tempo too late to have waited for it. It is behind for a moment, and
/// its notes are where everyone else's are.
#[test]
fn far_ahead_on_link_through_a_change_of_tempo() {
    let mut heard = vec![];
    for lead in [50, 200] {
        let mut t = T::new(true);
        let other = t.s.spawn(None).unwrap();
        t.s.use_lead(Some(at(lead))).unwrap();
        t.sleep_past(300);
        // the other makes it four times as fast at 1, from what is heard at 1.5
        assert_eq!(t.s.next(Rat::from(9)).unwrap().unwrap().thread, other);
        t.s.use_bpm(Rat::ONE).unwrap();
        t.s.sleep(at(80)).unwrap();
        assert_eq!(t.s.next(Rat::from(9)).unwrap().unwrap().thread, other);
        t.s.set_link_tempo(at(25)).unwrap();
        t.s.stop().unwrap();
        assert_eq!(t.s.next(Rat::from(9)).unwrap().unwrap().thread, t.t);
        let mut times = vec![t.s.heard().unwrap()];
        for _ in 0..4 {
            t.sleep(100);
            times.push(t.s.heard().unwrap());
        }
        heard.push(times);
    }
    assert_eq!(heard[0], heard[1]);
}

impl T {
    fn sleep_past(&mut self, hundredths: i128) {
        assert!(self.s.sleep(at(hundredths)).unwrap());
    }
}

/// Asleep on Link while the session's schedule-ahead changes, a thread looks again. So its next note is still on the beat,
/// whichever way it changed, and so is one after it has changed back.
#[test]
fn asleep_on_link_when_the_schedule_ahead_changes() {
    // how long after the one before, and the new one
    for leads in [vec![(95, 20)], vec![(50, 90)], vec![(95, 90)], vec![(80, 20), (30, 50)], vec![(20, 90), (30, 20)]] {
        let mut t = T::new(true);
        let other = t.s.spawn(None).unwrap();
        t.sleep_past(100);
        assert_eq!(t.s.next(Rat::from(9)).unwrap().unwrap().thread, other);
        t.s.use_bpm(Rat::ONE).unwrap();
        // the thread would wake at 1
        for (wait, lead) in &leads {
            t.s.sleep(at(*wait)).unwrap();
            assert_eq!(t.s.next(Rat::from(9)).unwrap().unwrap().thread, other);
            t.s.set_lead(at(*lead)).unwrap();
        }
        t.s.stop().unwrap();
        assert_eq!(t.s.next(Rat::from(9)).unwrap().unwrap().thread, t.t);
        assert_eq!(t.s.heard().unwrap(), at(150), "{leads:?}");
        t.sleep(100);
        assert_eq!(t.s.heard().unwrap(), at(250), "{leads:?}");
    }
}

/// With less of a schedule-ahead than it had, even a sleep of less than nothing can have to wait.
#[test]
fn a_sleep_of_less_than_nothing_can_wait() {
    let mut t = T::new(true);
    t.s.use_lead(Some(at(90))).unwrap();
    t.sleep(100);
    t.is(60, 150);
    t.s.use_lead(Some(at(20))).unwrap();
    t.sleep(-10);
    t.is(120, 140);
    t.sleep(-30);
    t.is(120, 110);
}

/// With more than it had, the next beat can be due already. It is still on the beat.
#[test]
fn more_schedule_ahead_than_it_had() {
    let mut t = T::new(true);
    t.s.use_real_time().unwrap();
    t.sleep(100);
    t.is(150, 150);
    t.s.use_lead(None).unwrap();
    t.sleep(25);
    t.is(150, 175);
    t.sleep(100);
    t.is(225, 275);
}

/// A thread this little past a bar line is on it. Going to it is no sleep back, so it can still `set`.
#[test]
fn link_never_goes_back() {
    for warp in [false, true] {
        for own in [false, true] {
            let mut s: Session<i32> = Session::new(Rat::new(1, 2), Rat::new(1, 2), Window { time: Rat::from(100), ..Window::KEPT }, Limit::KEPT).unwrap();
            let a = s.addr("/a");
            s.start(Rat::ZERO, Priority::MEDIUM).unwrap();
            s.next(Rat::from(9)).unwrap().unwrap();
            s.use_link().unwrap();
            s.use_lead(Some(Rat::from(2))).unwrap();
            assert!(s.sleep(Rat::from(4) + Rat::new(1, 20_000)).unwrap());
            s.next(Rat::from(9)).unwrap().unwrap();
            if own {
                s.use_bpm(Rat::new(1, 2)).unwrap();
            }
            let was = warp.then(|| s.warp().unwrap());
            let heard = s.heard().unwrap();
            assert!(!s.link(Rat::from(4), Rat::ZERO).unwrap());
            s.set(a, 1, Rat::ZERO).unwrap();
            let now = s.heard().unwrap();
            assert!(now <= heard && heard - now < Rat::new(1, 10_000), "{heard:?} then {now:?}");
            if let Some(was) = was {
                s.unwarp(was).unwrap();
            }
        }
    }
}

/// A `get` can look back 32 beats and no more, at any BPM, on Link through a change of tempo, and in a density, which
/// counts as a quicker tempo.
#[test]
fn it_looks_back_so_many_beats() {
    // beats last this long in hundredths, or are Link's
    for own in [Some(100), Some(300), Some(7), None] {
        for density in [1, 2, 5] {
            for (back, ok) in [(3200, true), (3201, false), (-10, false)] {
                let mut s = Session::new(Rat::ONE, at(50), Window::KEPT, Limit::KEPT).unwrap();
                let a = s.addr("/a");
                let t = s.start(Rat::ZERO, Priority::MEDIUM).unwrap();
                s.next(Rat::ONE).unwrap().unwrap();
                s.set(a, 1, Rat::ZERO).unwrap();
                if let Some(per) = own {
                    s.use_bpm(at(per)).unwrap();
                }
                // there is something from every beat, and halfway through Link gets slower
                for n in 0..80 {
                    if own.is_none() && n == 40 {
                        s.set_link_tempo(at(250)).unwrap();
                    }
                    s.sleep(Rat::ONE).unwrap();
                    assert_eq!(s.next(Rat::from(1000)).unwrap().unwrap().thread, t);
                    s.set(a, n, Rat::ZERO).unwrap();
                    s.trim();
                }
                _ = s.with_density(Rat::from(density)).unwrap();
                let was = s.warp().unwrap();
                s.sleep(at(-back)).unwrap();
                let got = s.get(&[a], Rat::ZERO);
                let why = format!("{own:?} density {density} back {back}");
                assert_eq!(got.is_ok(), ok, "{why}: {got:?}");
                if back == 3200 && density == 1 {
                    // what it set on that very beat, 32 before beat 80
                    assert_eq!(got.unwrap().unwrap().val, Value::Of(47), "{why}");
                }
                if back > 3200 {
                    assert_eq!(s.get(&[a], Rat::ZERO), Err(Refused::TooFarBack), "{why}");
                }
                s.unwarp(was).unwrap();
                assert!(s.get(&[a], Rat::ZERO).is_ok());
            }
        }
    }
}

/// At tempos that don't fit, times and beats are rounded, and exactly 32 beats back is still not too far.
#[test]
fn what_was_rounded_is_not_too_far() {
    for link in [false, true] {
        for i in 0..200 {
            let mut s: Session<i32> = Session::new(Rat::ONE, at(50), Window::KEPT, Limit::KEPT).unwrap();
            let a = s.addr("/a");
            s.start(Rat::ZERO, Priority::MEDIUM).unwrap();
            s.next(Rat::ONE).unwrap().unwrap();
            for n in 0..6 {
                let per = Rat::new(9_000_000_011 + 2 * i, 10_000_000_019 + 1000 * n);
                if link {
                    s.set_link_tempo(per).unwrap();
                } else {
                    s.use_bpm(per).unwrap();
                }
                s.sleep(Rat::new(70_000_000_001 + n, 9_009_000_000)).unwrap();
                s.next(Rat::from(1000)).unwrap().unwrap();
            }
            let was = s.warp().unwrap();
            for _ in 0..32 {
                s.sleep(Rat::from(-1)).unwrap();
            }
            assert!(s.get(&[a], Rat::ZERO).is_ok(), "link: {link}, {i}");
            s.unwarp(was).unwrap();
        }
    }
}

/// A new tempo is heard once everything already sent has been. A thread sends beats at the session's schedule-ahead, which
/// goes through `leads`, and at `when` the tempo is made twice as fast. Says when each beat was heard.
fn heard_through(leads: &[(i128, i128)], when: i128) -> Vec<Rat> {
    let mut t = T::new(true);
    let other = t.s.spawn(None).unwrap();
    let mut notes = vec![t.s.heard().unwrap()];
    t.s.sleep(Rat::ONE).unwrap();
    let mut todo: Vec<(i128, Option<i128>)> = leads.iter().map(|&(w, l)| (w, Some(l))).collect();
    todo.push((when, None));
    let (mut todo, mut now) = (todo.into_iter(), 0);
    let mut doing: Option<(i128, Option<i128>)> = None;
    while notes.len() < 14 {
        let who = t.s.next(Rat::from(100)).unwrap().unwrap().thread;
        if who == other {
            if now == 0 && doing.is_none() {
                t.s.use_bpm(Rat::ONE).unwrap();
            }
            match doing.take() {
                Some((_, Some(l))) => t.s.set_lead(at(l)).unwrap(),
                Some((_, None)) => assert!(t.s.set_link_tempo(at(50)).unwrap()),
                None => {}
            }
            match todo.next() {
                Some(d) => {
                    t.s.sleep(at(d.0 - now)).unwrap();
                    now = d.0;
                    doing = Some(d);
                }
                None => _ = t.s.stop().unwrap(),
            }
        } else {
            notes.push(t.s.heard().unwrap());
            // when that is no wait, it is still its turn
            while !t.s.sleep(Rat::ONE).unwrap() {
                notes.push(t.s.heard().unwrap());
            }
        }
    }
    notes
}

/// Heard in order, a beat apart at one tempo and then at the other, and never closer than that.
fn in_order(leads: &[(i128, i128)], when: i128, from: i128) {
    let notes = heard_through(leads, when);
    let gaps: Vec<Rat> = notes.windows(2).map(|w| w[1] - w[0]).collect();
    let changed = gaps.iter().position(|g| *g != Rat::ONE).unwrap_or_else(|| panic!("{leads:?}: no new tempo, {notes:?}"));
    // the beat it changes in is part one tempo and part the other
    assert!(gaps[changed] >= at(50) && gaps[changed] < Rat::ONE, "{leads:?}: {gaps:?}");
    assert!(gaps[changed + 1..].iter().all(|g| *g == at(50)), "{leads:?}: {gaps:?}");
    // so much of that beat went by before the change, and it is the time the change was heard at
    assert_eq!(notes[changed + 1] + gaps[changed] - Rat::ONE, at(from), "{leads:?}: {notes:?}");
}

#[test]
fn a_new_tempo_is_heard_after_what_was_already_sent() {
    in_order(&[], 325, 375);
    in_order(&[(110, 200)], 325, 525);
    // everything sent two seconds ahead is still to be heard, though now it is half a second again
    in_order(&[(110, 200), (320, 50)], 325, 520);
    in_order(&[(110, 200), (320, 50), (322, 10)], 325, 520);
    in_order(&[(110, 200), (320, 50)], 610, 660);
    // less than it began with: as it began
    in_order(&[(110, 20)], 325, 375);
}

/// On Link a sound is for the beat the thread is at, and a new schedule-ahead is for the beats after it.
#[test]
fn a_new_schedule_ahead_leaves_the_beat_where_it_is() {
    for everyone in [true, false] {
        for lead in [200, 10] {
            let mut t = T::new(true);
            t.sleep(100);
            t.is(100, 150);
            let to = |t: &mut T, l| if everyone { t.s.set_lead(at(l)).unwrap() } else { t.s.use_lead(Some(at(l))).unwrap() };
            to(&mut t, lead);
            t.is(100, 150);
            assert_eq!(t.s.place().unwrap(), at(150 - lead), "with the schedule-ahead it is when it's heard");
            t.sleep(25);
            assert_eq!(t.s.heard().unwrap(), at(175));
            // real time is now, and going back from it is the beat again
            t.s.use_real_time().unwrap();
            let now = t.s.sched().thread(t.t).unwrap().time;
            assert!(t.s.heard().unwrap() <= now);
            to(&mut t, lead);
            t.s.use_lead(None).unwrap();
            assert_eq!(t.s.heard().unwrap(), at(175));
        }
    }
    // at a BPM of its own all of its notes move
    let mut t = T::new(false);
    t.s.set_lead(at(200)).unwrap();
    t.is(0, 200);
    t.sleep(100);
    t.is(100, 300);
}

/// One that woke at the very moment another set it.
#[test]
fn another_threads_new_schedule_ahead_leaves_the_beat_where_it_is() {
    let mut t = T::new(true);
    let other = t.s.spawn(None).unwrap();
    assert!(t.s.sleep(Rat::ONE).unwrap());
    assert_eq!(t.s.next(Rat::from(9)).unwrap().unwrap().thread, other);
    assert!(t.s.sleep(Rat::ONE).unwrap());
    let first = t.s.next(Rat::from(9)).unwrap().unwrap().thread;
    t.s.set_lead(at(200)).unwrap();
    assert_eq!(t.s.heard().unwrap(), at(150));
    t.s.stop().unwrap();
    assert_ne!(t.s.next(Rat::from(9)).unwrap().unwrap().thread, first);
    assert_eq!(t.s.sched().current().and_then(|c| t.s.sched().thread(c)).unwrap().time, Rat::ONE);
    assert_eq!(t.s.heard().unwrap(), at(150));
}

/// What a `time_warp` does to the schedule-ahead its beat goes by is over when it is.
#[test]
fn use_bpm_link_in_a_time_warp_leaves_the_next_note_on_its_beat() {
    let mut t = T::new(true);
    t.sleep(100);
    let was = t.s.warp().unwrap();
    t.s.use_lead(Some(at(200))).unwrap();
    t.s.use_link().unwrap();
    t.s.unwarp(was).unwrap();
    assert_eq!(t.s.heard().unwrap(), at(150));
}
