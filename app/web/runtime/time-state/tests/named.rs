// SPDX-License-Identifier: AGPL-3.0-or-later
//! A `live_loop`'s name: one thread at a time has it, and it is let go however that thread ends.

use time_state::*;

type S = Session<i32>;

fn session() -> S {
    Session::new(Rat::ONE, Rat::new(1, 2), Window { time: Rat::from(10), ..Window::KEPT }, Limit::KEPT).unwrap()
}

/// A Run at `time` with `live_loop :a` in it. The loop's thread, if this Run started it.
fn run(s: &mut S, time: i128) -> Option<Tid> {
    let t = s.start(Rat::from(time), Priority::MEDIUM).unwrap();
    while s.next(Rat::from(time + 1)).unwrap().unwrap().thread != t {
        s.sleep(Rat::ONE).unwrap();
    }
    s.use_bpm(Rat::ONE).unwrap();
    let new = s.spawn_loop("a", None).unwrap();
    s.stop().unwrap();
    new
}

/// Goes round until everything before `up_to` has been run.
fn go(s: &mut S, up_to: i128) {
    while s.next(Rat::from(up_to)).unwrap().is_some() {
        s.sleep(Rat::ONE).unwrap();
    }
}

#[test]
fn a_second_run_starts_no_second_loop() {
    let mut s = session();
    run(&mut s, 1).unwrap();
    for time in [2, 3, 7] {
        assert_eq!(run(&mut s, time), None);
        go(&mut s, time + 1);
    }
    assert_eq!(s.sched().threads().count(), 1);
}

/// Two Runs at one moment: the first gets the name.
#[test]
fn two_at_once_start_one_loop() {
    let mut s = session();
    let ts = [(); 2].map(|_| s.start(Rat::ZERO, Priority::MEDIUM).unwrap());
    let got = ts.map(|t| {
        assert_eq!(s.next(Rat::ONE).unwrap().unwrap().thread, t);
        let new = s.spawn_loop("a", None).unwrap();
        s.stop().unwrap();
        new.is_some()
    });
    assert_eq!(got, [true, false]);
}

/// The loop has an error in its turn, or is stopped from outside, asleep or in a `sync`. The next Run brings it back.
#[test]
fn a_dead_loop_comes_back_at_the_next_run() {
    for how in ["error", "asleep", "sync", "stop all"] {
        let mut s = session();
        let a = run(&mut s, 0).unwrap();
        assert_eq!(s.next(Rat::ONE).unwrap().unwrap().thread, a);
        let on = s.addr("/x");
        match how {
            "error" => _ = s.stop().unwrap(),
            "sync" => _ = s.sync(&[on]).unwrap(),
            _ => _ = s.sleep(Rat::from(5)).unwrap(),
        }
        assert!(s.next(Rat::from(2)).unwrap().is_none());
        match how {
            "error" => {}
            "stop all" => assert_eq!(s.kill_under(&[0]).len(), 1),
            _ => _ = s.kill(a).unwrap(),
        }
        let b = run(&mut s, 2).unwrap_or_else(|| panic!("{how}: the name is still held"));
        assert_ne!(a, b);
        // and it holds the name in its turn
        assert_eq!(run(&mut s, 3), None, "{how}");
    }
}

/// Whoever `sync`s on a dead loop waits, and hears it once it is back.
#[test]
fn a_sync_on_it_waits_until_it_is_back() {
    let mut s = session();
    let cue = s.addr("/live_loop/a");
    let a = run(&mut s, 0).unwrap();
    s.next(Rat::ONE).unwrap().unwrap();
    s.stop().unwrap();
    let hears = s.start(Rat::ONE, Priority::MEDIUM).unwrap();
    assert_eq!(s.next(Rat::from(4)).unwrap().unwrap().thread, hears);
    s.sync(&[cue]).unwrap();
    assert!(s.next(Rat::from(4)).unwrap().is_none());
    let b = run(&mut s, 5).unwrap();
    assert_ne!(a, b);
    assert_eq!(s.next(Rat::from(6)).unwrap().unwrap().thread, b);
    s.set(cue, 0, Rat::ZERO).unwrap();
    s.sleep(Rat::ONE).unwrap();
    let woke = s.next(Rat::from(6)).unwrap().unwrap();
    assert_eq!((woke.thread, woke.saw.unwrap().key.time), (hears, Rat::from(5)));
}

/// A thread that ends must not let go of a name that another has by then.
#[test]
fn only_the_holder_lets_go() {
    let mut s = session();
    let a = run(&mut s, 0).unwrap();
    go(&mut s, 1);
    // a thread the loop started has the loop's name in the order, and doesn't hold it
    assert_eq!(s.next(Rat::from(2)).unwrap().unwrap().thread, a);
    let child = s.spawn(None).unwrap();
    s.sleep(Rat::ONE).unwrap();
    assert_eq!(s.next(Rat::from(2)).unwrap().unwrap().thread, child);
    s.stop().unwrap();
    assert_eq!(run(&mut s, 3), None);
}
