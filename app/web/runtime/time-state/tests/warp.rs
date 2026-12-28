// SPDX-License-Identifier: AGPL-3.0-or-later
//! `time_warp`. Times are in hundredths of a second, and the session's schedule-ahead is half a second.

use time_state::*;

fn at(hundredths: i128) -> Rat {
    Rat::new(hundredths, 100)
}

/// A thread in its turn at 1, at 60 BPM: its own, or Link's.
fn thread(link: bool) -> (Session<i32>, Tid) {
    let mut s = Session::new(Rat::ONE, at(50), Window { time: Rat::from(10), ..Window::KEPT }, Limit::KEPT).unwrap();
    let t = s.start(Rat::ZERO, Priority::MEDIUM).unwrap();
    s.next(Rat::ONE).unwrap().unwrap();
    if !link {
        s.use_bpm(Rat::ONE).unwrap();
    }
    if s.sleep(Rat::ONE).unwrap() {
        s.next(Rat::from(9)).unwrap().unwrap();
    }
    (s, t)
}

/// Its own time, and when a sound made now is heard.
fn is(s: &mut Session<i32>, now: i128, heard: i128) {
    let t = s.sched().current().unwrap();
    assert_eq!(s.sched().thread(t).unwrap().time, at(now), "its time");
    assert_eq!(s.heard().unwrap(), at(heard), "when it is heard");
}

#[test]
fn a_warp_moves_sounds_and_not_the_thread() {
    for link in [false, true] {
        for by in [-150, -20, 0, 30, 400] {
            let (mut s, _) = thread(link);
            let was = s.warp().unwrap();
            assert!(!s.sleep(at(by)).unwrap());
            is(&mut s, 100, 150 + by);
            // no sleep in there waits
            assert!(!s.sleep(at(700)).unwrap());
            is(&mut s, 100, 850 + by);
            // one in another
            let inner = s.warp().unwrap();
            assert!(!s.sleep(at(-100)).unwrap());
            is(&mut s, 100, 750 + by);
            s.unwarp(inner).unwrap();
            is(&mut s, 100, 850 + by);
            s.unwarp(was).unwrap();
            is(&mut s, 100, 150);
            assert!(s.sleep(at(100)).unwrap());
            s.next(Rat::from(9)).unwrap().unwrap();
            is(&mut s, 200, 250);
        }
    }
}

/// A `set` in the past is an error, one ahead is for then, and a `get` reads back in time but not ahead.
#[test]
fn set_and_get_in_a_warp() {
    for link in [false, true] {
        let (mut s, _) = thread(link);
        let a = s.addr("/a");
        s.set(a, 1, Rat::ZERO).unwrap();
        s.sleep(at(100)).unwrap();
        s.next(Rat::from(9)).unwrap().unwrap();
        s.set(a, 2, Rat::ZERO).unwrap();
        s.sleep(at(100)).unwrap();
        s.next(Rat::from(9)).unwrap().unwrap();
        let was = s.warp().unwrap();
        s.sleep(at(-50)).unwrap();
        assert_eq!(s.set(a, 3, Rat::ZERO), Err(Refused::Past));
        assert_eq!(s.get(&[a], Rat::ZERO).unwrap().unwrap().val, Value::Of(2));
        s.sleep(at(-100)).unwrap();
        assert_eq!(s.get(&[a], Rat::ZERO).unwrap().unwrap().val, Value::Of(1));
        s.sleep(at(200)).unwrap();
        assert_eq!(s.get(&[a], Rat::ZERO), Err(Refused::Ahead));
        s.set(a, 3, Rat::ZERO).unwrap();
        s.unwarp(was).unwrap();
        assert_eq!(s.get(&[a], Rat::ZERO).unwrap().unwrap().val, Value::Of(2));
        let set: Vec<_> = s.sched().store().entries().map(|e| e.key.time).collect();
        assert_eq!(set, [at(100), at(200), at(350)]);
    }
}

/// From behind, a warp is from where the thread is.
#[test]
fn a_warp_from_behind() {
    for link in [false, true] {
        let (mut s, _) = thread(link);
        let a = s.addr("/a");
        s.sleep(at(-50)).unwrap();
        let was = s.warp().unwrap();
        s.sleep(at(30)).unwrap();
        is(&mut s, 100, 130);
        assert_eq!(s.set(a, 1, Rat::ZERO), Err(Refused::Past));
        s.sleep(at(30)).unwrap();
        is(&mut s, 100, 160);
        s.set(a, 1, Rat::ZERO).unwrap();
        s.unwarp(was).unwrap();
        is(&mut s, 100, 100);
        assert_eq!(s.sched().store().entries().next().unwrap().key.time, at(110));
    }
}

/// A thread started in one starts at that moment. If that is in the past, it is as if it had slept back.
#[test]
fn a_thread_started_in_a_warp() {
    for link in [false, true] {
        for (by, now) in [(-30, 100), (0, 100), (40, 140), (250, 350)] {
            let (mut s, _) = thread(link);
            let a = s.addr("/a");
            let was = s.warp().unwrap();
            s.sleep(at(by)).unwrap();
            let child = s.spawn(None).unwrap();
            s.unwarp(was).unwrap();
            is(&mut s, 100, 150);
            s.stop().unwrap();
            assert_eq!(s.next(Rat::from(9)).unwrap().unwrap().thread, child);
            is(&mut s, now, 150 + by);
            assert_eq!(s.set(a, 1, Rat::ZERO).is_err(), by < 0);
            // it isn't in the warp itself, so this waits
            assert!(s.sleep(at(100)).unwrap());
            s.next(Rat::from(9)).unwrap().unwrap();
            is(&mut s, 200 + by, 250 + by);
            s.set(a, 1, Rat::ZERO).unwrap();
        }
    }
}

/// Started ahead on Link, it hears of a new tempo before it starts.
#[test]
fn a_thread_started_ahead_follows_the_tempo() {
    let (mut s, _) = thread(true);
    let was = s.warp().unwrap();
    s.sleep(at(400)).unwrap();
    let child = s.spawn(None).unwrap();
    s.unwarp(was).unwrap();
    // twice as fast from 1.5, as heard: beat 1
    s.set_link_tempo(at(50)).unwrap();
    s.stop().unwrap();
    assert_eq!(s.next(Rat::from(9)).unwrap().unwrap().thread, child);
    is(&mut s, 300, 350);
}

/// A BPM set in one stays, and so does being on Link, but not the time.
#[test]
fn a_change_of_bpm_in_a_warp() {
    let (mut s, _) = thread(true);
    let was = s.warp().unwrap();
    s.sleep(at(100)).unwrap();
    s.use_bpm(at(200)).unwrap();
    s.sleep(at(100)).unwrap();
    is(&mut s, 100, 450);
    s.use_link().unwrap();
    s.sleep(at(100)).unwrap();
    is(&mut s, 100, 550);
    s.use_bpm(at(200)).unwrap();
    s.unwarp(was).unwrap();
    is(&mut s, 100, 150);
    let was = s.warp().unwrap();
    s.sleep(at(100)).unwrap();
    s.use_link().unwrap();
    s.unwarp(was).unwrap();
    is(&mut s, 100, 150);
    assert!(s.sleep(at(100)).unwrap());
    s.next(Rat::from(9)).unwrap().unwrap();
    is(&mut s, 200, 250);
}

/// Nothing in one can wait for something to happen.
#[test]
fn no_sync_in_a_warp() {
    let (mut s, _) = thread(true);
    let a = s.addr("/a");
    let was = s.warp().unwrap();
    assert_eq!(s.sync(&[a]).unwrap_err(), Refused::Warped);
    assert_eq!(s.link_sync(Rat::from(4), Rat::ZERO), Err(Refused::Warped));
    s.unwarp(was).unwrap();
    assert_eq!(s.sync(&[a]).unwrap(), None);
}

/// `link` only moves on to the bar line.
#[test]
fn link_in_a_warp() {
    let (mut s, _) = thread(true);
    let was = s.warp().unwrap();
    assert!(!s.link(Rat::from(4), Rat::ZERO).unwrap());
    is(&mut s, 100, 450);
    s.unwarp(was).unwrap();
    is(&mut s, 100, 150);
}

/// `set_link_bpm!` and `set_sched_ahead_time!` are for everyone, so as with `set`, not in the past.
#[test]
fn nothing_for_everyone_in_the_past() {
    for link in [false, true] {
        let (mut s, _) = thread(link);
        let was = s.warp().unwrap();
        s.sleep(at(-20)).unwrap();
        assert_eq!(s.set_link_tempo(at(50)), Err(Refused::Past));
        assert_eq!(s.set_lead(at(10)), Err(Refused::Past));
        s.sleep(at(20)).unwrap();
        s.set_lead(at(50)).unwrap();
        s.unwarp(was).unwrap();
        s.sleep(at(-20)).unwrap();
        assert_eq!(s.set_link_tempo(at(50)), Err(Refused::Past));
        assert_eq!(s.set_lead(at(10)), Err(Refused::Past));
        assert!(s.sleep(at(100)).unwrap());
        s.next(Rat::from(9)).unwrap().unwrap();
        s.set_lead(at(10)).unwrap();
        assert!(s.set_link_tempo(at(50)).unwrap());
    }
}

/// `with_density` shares out sleeps, a `time_warp`'s too, and one in another shares them again.
#[test]
fn density() {
    for link in [false, true] {
        let (mut s, _) = thread(link);
        assert_eq!(s.with_density(Rat::ZERO), Err(Refused::BadNumber));
        let one = s.with_density(Rat::from(2)).unwrap();
        assert!(s.sleep(at(100)).unwrap());
        s.next(Rat::from(9)).unwrap().unwrap();
        is(&mut s, 150, 200);
        let two = s.with_density(Rat::from(5)).unwrap();
        let was = s.warp().unwrap();
        s.sleep(at(100)).unwrap();
        is(&mut s, 150, 210);
        s.unwarp(was).unwrap();
        let child = s.spawn(None).unwrap();
        s.set_density(two).unwrap();
        s.set_density(one).unwrap();
        assert!(s.sleep(at(100)).unwrap());
        // the child took it along
        assert_eq!(s.next(Rat::from(9)).unwrap().unwrap().thread, child);
        assert!(s.sleep(at(100)).unwrap());
        assert_eq!(s.next(Rat::from(9)).unwrap().unwrap().thread, child);
        is(&mut s, 160, 210);
        s.stop().unwrap();
        s.next(Rat::from(9)).unwrap().unwrap();
        is(&mut s, 250, 300);
    }
}

/// A density of 2 at 60 BPM is 120 BPM: every sound and every sleep, in a `time_warp` or out of one, and in what is
/// started there (`density_is_a_tempo` in the model).
#[test]
fn a_density_is_a_quicker_tempo() {
    let play = |dense: bool| {
        let (mut s, _) = thread(false);
        if dense {
            _ = s.with_density(Rat::from(2)).unwrap();
        } else {
            s.use_bpm(at(50)).unwrap();
        }
        let mut heard = vec![];
        for by in [100, -30, 260] {
            let was = s.warp().unwrap();
            s.sleep(at(by)).unwrap();
            heard.push(s.heard().unwrap());
            let more = s.warp().unwrap();
            s.sleep(at(40)).unwrap();
            heard.push(s.heard().unwrap());
            s.unwarp(more).unwrap();
            s.sleep(at(70)).unwrap();
            heard.push(s.heard().unwrap());
            s.spawn(None).unwrap();
            s.unwarp(was).unwrap();
            s.sleep(at(90)).unwrap();
            while s.next(Rat::from(9)).unwrap().unwrap().thread != s.sched().threads().next().unwrap().0 {
                heard.push(s.heard().unwrap());
                s.sleep(at(110)).unwrap();
            }
            heard.push(s.heard().unwrap());
        }
        heard
    };
    let (dense, quick) = (play(true), play(false));
    assert!(dense.len() > 12);
    assert_eq!(dense, quick);
}

/// `set_link_bpm!` and `set_sched_ahead_time!` ahead are for then, as a `set` is. It is what a thread started there would
/// do, and the host never sees it.
#[test]
fn for_everyone_from_then_on() {
    for link in [false, true] {
        for by in [30, 400] {
            let hears = |started: bool| {
                let (mut s, t) = thread(link);
                let was = s.warp().unwrap();
                s.sleep(at(by)).unwrap();
                let child = if started {
                    Some(s.spawn(None).unwrap())
                } else {
                    s.set_link_tempo(at(50)).unwrap();
                    s.set_lead(at(20)).unwrap();
                    None
                };
                s.unwarp(was).unwrap();
                // not yet
                is(&mut s, 100, 150);
                let mut heard = vec![];
                s.use_link().unwrap();
                while heard.len() < 9 {
                    if s.sched().current().is_none() {
                        let turn = s.next(Rat::from(20)).unwrap().unwrap().thread;
                        if Some(turn) == child {
                            s.set_link_tempo(at(50)).unwrap();
                            s.set_lead(at(20)).unwrap();
                            s.stop().unwrap();
                            continue;
                        }
                        assert_eq!(turn, t);
                    }
                    heard.push((s.sched().thread(t).unwrap().time, s.heard().unwrap()));
                    s.sleep(at(100)).unwrap();
                }
                heard
            };
            let (own, started) = (hears(false), hears(true));
            assert_eq!(own, started);
            assert_eq!(own[0].1, at(150));
            // a beat lasts half as long by the end, and is worked out later
            assert_eq!(own[8].1 - own[7].1, at(50));
            assert_eq!(own[8].1 - own[8].0, at(20));
        }
    }
}

/// Ahead of now, a `get` is an error of its own.
#[test]
fn no_get_ahead() {
    let (mut s, _) = thread(false);
    let a = s.addr("/a");
    let was = s.warp().unwrap();
    s.sleep(at(10)).unwrap();
    assert_eq!(s.get(&[a], Rat::ZERO), Err(Refused::Ahead));
    assert_eq!(s.get(&[a], at(10)).unwrap(), None);
    s.unwarp(was).unwrap();
    assert_eq!(s.get(&[a], Rat::from(11)), Err(Refused::TooFarBack));
}

/// If the DAW hasn't said yet what it did by then, the change waits for that, and isn't lost.
#[test]
fn from_then_on_once_the_daw_is_sure() {
    let mut s = Session::<i32>::new(Rat::ONE, at(50), Window { time: Rat::from(10), ..Window::KEPT }, Limit::KEPT).unwrap();
    let (daw, bar) = (s.source("daw"), s.addr("/link/bar"));
    s.writes(daw, bar).unwrap();
    let t = s.start(Rat::ONE, Priority::MEDIUM).unwrap();
    s.next(Rat::from(9)).unwrap().unwrap();
    s.use_bpm(Rat::ONE).unwrap();
    let was = s.warp().unwrap();
    s.sleep(at(30)).unwrap();
    s.set_link_tempo(at(50)).unwrap();
    s.unwarp(was).unwrap();
    s.sleep(at(400)).unwrap();
    s.promise(daw, at(120)).unwrap();
    let tempos = |s: &mut Session<i32>| {
        let tempo = s.addr("/link/tempo");
        s.sched().store().entries().filter(|e| e.addr == tempo).map(|e| e.key.time).collect::<Vec<_>>()
    };
    assert!(s.next(Rat::from(9)).unwrap().is_none());
    assert_eq!(tempos(&mut s), []);
    s.promise(daw, Rat::from(9)).unwrap();
    assert_eq!(s.next(Rat::from(9)).unwrap().unwrap().thread, t);
    assert_eq!(tempos(&mut s), [at(130)]);
}
