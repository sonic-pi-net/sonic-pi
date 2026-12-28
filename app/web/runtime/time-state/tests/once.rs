// SPDX-License-Identifier: AGPL-3.0-or-later
//! `defonce`. Its block runs in the thread that comes to it first, and others wait.

use time_state::*;

type S = Session<i32>;

fn session(threads: usize) -> (S, Vec<Tid>) {
    let mut s = Session::new(Rat::ONE, Rat::new(1, 2), Window { time: Rat::from(10), ..Window::KEPT }, Limit::KEPT).unwrap();
    let t = (0..threads).map(|_| s.start(Rat::ZERO, Priority::MEDIUM).unwrap()).collect();
    (s, t)
}
fn next(s: &mut S, t: Tid) -> Rat {
    next_by(s, t, 100)
}
fn next_by(s: &mut S, t: Tid, up_to: i128) -> Rat {
    assert_eq!(s.next(Rat::from(up_to)).unwrap().unwrap().thread, t);
    s.sched().thread(t).unwrap().time
}
fn yours(s: &mut S, again: bool) -> bool {
    matches!(s.once("x", again).unwrap(), Some(Once::Yours(_)))
}
fn have(s: &mut S) -> i32 {
    match s.once("x", false).unwrap() {
        Some(Once::Have(e)) => {
            assert_eq!(s.defined("x").unwrap().unwrap().val, e.val, "and a call finds the same");
            let Value::Of(v) = e.val else { panic!("{:?}", e.val) };
            v
        }
        other => panic!("{other:?}"),
    }
}

#[test]
fn a_sleep_in_the_block_is_the_callers() {
    let (mut s, t) = session(1);
    next(&mut s, t[0]);
    assert!(yours(&mut s, false));
    assert!(s.sleep(Rat::from(2)).unwrap());
    assert_eq!(next(&mut s, t[0]), Rat::from(2));
    s.once_done("x", 10).unwrap();
    assert_eq!(have(&mut s), 10);
    // it doesn't run again
    assert!(s.sleep(Rat::ONE).unwrap());
    next(&mut s, t[0]);
    assert_eq!(have(&mut s), 10);
}

/// Two threads come to it at the same moment. The first runs it, and the other waits for as long as it takes.
#[test]
fn another_thread_waits_for_it() {
    for sleeps in [false, true] {
        let (mut s, t) = session(2);
        next(&mut s, t[0]);
        assert!(yours(&mut s, false));
        if sleeps {
            s.sleep(Rat::ONE).unwrap();
        } else {
            s.once_done("x", 1).unwrap();
            s.stop().unwrap();
        }
        next(&mut s, t[1]);
        assert_eq!(s.once("x", false).unwrap(), None);
        if sleeps {
            // it hears that the other has begun
            next(&mut s, t[1]);
            assert_eq!(s.once("x", false).unwrap(), None);
            next(&mut s, t[0]);
            s.once_done("x", 1).unwrap();
            s.stop().unwrap();
        }
        assert_eq!(next(&mut s, t[1]), if sleeps { Rat::ONE } else { Rat::ZERO });
        assert_eq!(have(&mut s), 1);
    }
}

/// If the block has an error, or its thread is stopped from outside, the next to come to it runs its own.
#[test]
fn a_block_that_fails_lets_go() {
    for (killed, says) in [(false, true), (false, false), (true, false)] {
        let (mut s, t) = session(2);
        next_by(&mut s, t[0], 1);
        assert!(yours(&mut s, false));
        s.sleep(Rat::from(5)).unwrap();
        for _ in 0..2 {
            next_by(&mut s, t[1], 1);
            assert_eq!(s.once("x", false).unwrap(), None);
        }
        if killed {
            // everything before 3 has been run
            assert!(s.next(Rat::from(3)).unwrap().is_none());
            s.kill(t[0]).unwrap();
        } else {
            next(&mut s, t[0]);
            // an error that ends the thread is enough
            if says {
                s.once_failed("x").unwrap();
            }
            s.stop().unwrap();
        }
        assert_eq!(next(&mut s, t[1]), Rat::from(if killed { 3 } else { 5 }));
        assert!(yours(&mut s, false));
        s.once_done("x", 2).unwrap();
        assert_eq!(have(&mut s), 2);
    }
}

/// `override: true` runs it again, but never two at a time.
#[test]
fn override_runs_it_again() {
    let (mut s, t) = session(2);
    next(&mut s, t[0]);
    for v in [1, 2] {
        assert!(yours(&mut s, true));
        s.once_done("x", v).unwrap();
        assert_eq!(have(&mut s), v);
    }
    assert!(yours(&mut s, true));
    // until it is done, it is what it was
    s.sleep(Rat::ONE).unwrap();
    next(&mut s, t[1]);
    assert_eq!(s.once("x", true).unwrap(), None);
    next(&mut s, t[1]);
    assert_eq!(have(&mut s), 2);
}

#[test]
fn one_inside_itself_is_skipped() {
    let (mut s, t) = session(1);
    next(&mut s, t[0]);
    for again in [false, true] {
        assert!(yours(&mut s, again));
        assert_eq!(s.once("x", true).unwrap(), Some(Once::Inside));
        s.once_done("x", 1).unwrap();
    }
}

/// `define` counts: there is nothing left for a `defonce` to do.
#[test]
fn it_is_defined_already() {
    let (mut s, t) = session(1);
    next(&mut s, t[0]);
    s.define("x", 7).unwrap();
    assert_eq!(have(&mut s), 7);
}

/// A function isn't in the past or the future: a `time_warp` or a negative `sleep` makes no difference to it.
#[test]
fn a_warp_makes_no_difference() {
    let (mut s, t) = session(2);
    next(&mut s, t[0]);
    for by in [Rat::from(3), Rat::new(-1, 4)] {
        let was = s.warp().unwrap();
        s.sleep(by).unwrap();
        assert!(yours(&mut s, true));
        s.sleep(Rat::ONE).unwrap();
        s.once_done("x", 4).unwrap();
        assert_eq!(have(&mut s), 4);
        s.unwarp(was).unwrap();
        assert_eq!(have(&mut s), 4);
    }
    s.sleep(Rat::new(-1, 4)).unwrap();
    assert!(yours(&mut s, true));
    s.once_done("x", 5).unwrap();
    assert_eq!(have(&mut s), 5);
}
