// SPDX-License-Identifier: AGPL-3.0-or-later
//! The calls as C makes them, at a plugin's clock.
use std::ptr::null;
use time_state_c::*;

const NOW: f64 = 3_976_000_000.25;

struct S(*mut Host);
impl Drop for S {
    fn drop(&mut self) {
        unsafe { ts_free(self.0) }
    }
}
impl S {
    fn new() -> S {
        let s = S(ts_new());
        assert_eq!(unsafe { ts_begin(s.0, NOW, 60.0, 0.5) }, 0);
        s
    }
    fn place(&self) -> [f64; 4] {
        let mut w = [0.0; 4];
        assert_eq!(unsafe { ts_where(self.0, w.as_mut_ptr()) }, 0);
        w[0] -= NOW;
        w
    }
    fn ask(&self, a: &str) {
        unsafe { ts_ask(self.0, a.as_ptr(), a.len()) }
    }
    fn set(&self, a: &str, v: &str) -> i64 {
        unsafe { ts_set(self.0, a.as_ptr(), a.len(), v.as_ptr(), v.len(), 120.0, 7.0, 1.5) }
    }
    fn cue(&self, a: &str, v: &str, at: f64) -> i64 {
        self.cue_at(a, v, &mut (NOW + at))
    }
    fn cue_at(&self, a: &str, v: &str, at: &mut f64) -> i64 {
        unsafe { ts_cue(self.0, a.as_ptr(), a.len(), v.as_ptr(), v.len(), at) }
    }
    fn saw(&self) -> Option<(String, f64, f64, f64, f64)> {
        let (mut len, mut f) = (0, [0.0; 4]);
        let p = unsafe { ts_saw(self.0, &mut len, f.as_mut_ptr()) };
        (p != null()).then(|| (String::from_utf8(unsafe { std::slice::from_raw_parts(p, len) }.to_vec()).unwrap(), f[0] - NOW, f[1], f[2], f[3]))
    }
    fn next(&self, at: f64) -> i64 {
        unsafe { ts_next(self.0, NOW + at) }
    }
}

#[test]
fn a_run_sleeps_to_its_beats() {
    let s = S::new();
    unsafe {
        let t = ts_start(s.0, NOW);
        for beat in 0..4 {
            let at = beat as f64 * 0.25;
            assert_eq!(s.next(at), t);
            assert_eq!(s.place(), [at, at, 0.5, 60.0]);
            assert_eq!(ts_sleep(s.0, 0.25), 1);
            assert_eq!(s.next(at), -1);
            assert_eq!(ts_due(s.0), NOW + at + 0.25);
            assert_eq!(ts_wakes(s.0, t), NOW + at + 0.25);
        }
    }
}

#[test]
fn a_cue_from_outside_wakes_a_sync_on_a_pattern() {
    let s = S::new();
    unsafe {
        let t = ts_start(s.0, NOW);
        assert_eq!(s.next(0.0), t);
        s.ask("/midi*/note_on");
        assert_eq!(ts_sync(s.0), 1);
        assert_eq!(s.next(1.0), -1);
        assert_eq!(s.cue("/midi:a/note_on", "60", 1.25), 0);
        assert_eq!(s.next(2.0), t);
        let (v, at, bpm, ..) = s.saw().unwrap();
        assert_eq!((v.as_str(), at, bpm), ("60", 1.25, 0.0));
        assert_eq!(s.place()[0], 1.25);
        // and the same address again. From before what has been run, it is given the time that has got to
        s.ask("/midi*/note_on");
        assert_eq!(ts_sync(s.0), 1);
        let mut at = NOW + 1.0;
        assert_eq!(s.cue_at("/midi:a/note_on", "61", &mut at), 0);
        assert!(at - NOW >= 1.25 && at - NOW < 1.2501, "{}", at - NOW);
        assert_eq!(s.next(2.0), t);
        assert_eq!(s.saw().unwrap().0, "61");
    }
}

#[test]
fn a_name_is_taken_until_its_thread_ends() {
    let s = S::new();
    unsafe {
        let t = ts_start(s.0, NOW);
        assert_eq!(s.next(0.0), t);
        let l = ts_spawn(s.0, b"drums".as_ptr(), 5, -1);
        assert!(l >= 0);
        assert_eq!(ts_spawn(s.0, b"drums".as_ptr(), 5, -1), -1);
        assert_eq!(s.set("/set/a", "1"), 0);
        s.ask("/set/a");
        assert_eq!(ts_get(s.0), 1);
        assert_eq!(s.saw(), Some(("1".into(), 0.0, 120.0, 7.0, 1.5)));
        ts_sleep(s.0, 1.0);
        ts_kill(s.0, l);
        assert_eq!(s.next(1.0), t);
        assert!(ts_spawn(s.0, b"drums".as_ptr(), 5, 9) >= 0);
    }
}

#[test]
fn a_loop_goes_on_with_another_priority() {
    let s = S::new();
    unsafe {
        let run = ts_start(s.0, NOW);
        assert_eq!(s.next(0.0), run);
        let a = ts_spawn(s.0, b"a".as_ptr(), 1, -1);
        let b = ts_spawn(s.0, b"b".as_ptr(), 1, -1);
        ts_sleep(s.0, 1.5);
        for (t, at) in [(a, 0.0), (b, 0.0), (a, 1.0)] {
            assert_eq!(s.next(at), t);
            if at == 0.0 { ts_sleep(s.0, 1.0); }
        }
        // b goes on at 1, still at 1, and is there before a from then on
        ts_sleep(s.0, 1.0);
        assert_eq!(s.next(1.0), b);
        assert_eq!(ts_again(s.0, b"b".as_ptr(), 1, 10), -7);
        let c = ts_again(s.0, b"b".as_ptr(), 1, 8);
        assert!(c >= 0 && c != b);
        assert_eq!(s.next(1.0), c);
        assert_eq!(s.place()[..2], [1.0, 1.0]);
        ts_sleep(s.0, 1.0);
        // the name was never free
        assert_eq!(s.next(1.5), run);
        assert_eq!(ts_spawn(s.0, b"b".as_ptr(), 1, -1), -1);
        ts_sleep(s.0, 5.0);
        assert_eq!(s.next(2.0), c);
        assert_eq!(ts_stop(s.0), 0);
        assert_eq!(s.next(2.0), a);
        assert!(ts_spawn(s.0, b"b".as_ptr(), 1, -1) >= 0);
    }
}

#[test]
fn a_set_in_the_past_is_refused() {
    let s = S::new();
    unsafe {
        ts_start(s.0, NOW);
        s.next(0.0);
        ts_sleep(s.0, 1.0);
        s.next(1.0);
        assert_eq!(ts_sleep(s.0, -0.5), 0);
        assert_eq!(s.place()[0], 0.5);
        assert_eq!(s.set("/set/a", "1"), -2);
        let w = ts_warp(s.0);
        ts_sleep(s.0, 2.0);
        assert_eq!(s.place()[0], 2.5);
        assert_eq!(ts_unwarp(s.0, w), 0);
        assert_eq!(ts_unwarp(s.0, w), -10);
        assert_eq!(s.place()[0], 0.5);
    }
}

#[test]
fn the_page_and_a_daw_set_the_tempo() {
    let s = S::new();
    unsafe {
        let t = ts_start(s.0, NOW);
        s.next(0.0);
        ts_sleep(s.0, 2.0);
        assert_eq!(ts_tempo(s.0, NOW + 1.0, 120.0), 0);
        // it is heard from 1.5, which is beat 1, so beat 2 is at 2.0 and its thread half a second before
        assert_eq!(s.next(1.75), t);
        assert_eq!(s.place(), [1.5, 2.0, 0.5, 120.0]);
        ts_sleep(s.0, 1.0);
        assert_eq!(s.next(1.7), -1);
        assert_eq!(ts_daw(s.0, NOW + 1.7, NOW + 2.2, 100.0, 60.0), 0);
        assert_eq!(s.next(5.0), t);
        assert_eq!(s.place()[3], 60.0);
        assert_eq!(ts_set_tempo(s.0, 90.0), 0);
    }
}

#[test]
fn time_the_host_lost_is_added_to_everything() {
    let s = S::new();
    unsafe {
        let t = ts_start(s.0, NOW);
        s.next(0.0);
        ts_sleep(s.0, 1.0);
        ts_hold(s.0, 10.0);
        assert_eq!(s.next(5.0), -1);
        assert_eq!(s.next(11.0), t);
        assert_eq!(s.place()[0], 11.0);
    }
}

#[test]
fn a_program_hears_a_daw_start_and_stop() {
    let s = S::new();
    unsafe {
        assert_eq!(ts_daw(s.0, NOW, NOW + 0.5, 0.0, 60.0), 0);
        assert_eq!(ts_stops(s.0, NOW), 0);
        let t = ts_start(s.0, NOW);
        s.next(0.0);
        s.ask("/link/start");
        assert_eq!(ts_sync(s.0), 1);
        assert_eq!(s.next(1.0), -1);
        assert_eq!(ts_plays(s.0, NOW + 1.5, NOW + 1.5, 4.0, 60.0), 0);
        assert_eq!(s.next(2.0), t);
        assert_eq!(s.saw(), Some(("a\0\0\0\0".into(), 1.5, 0.0, 0.0, NOW + 1.5)));
        // and what was there already
        s.ask("/link/stop");
        assert_eq!(ts_get(s.0), 1);
        assert_eq!(s.saw().unwrap().1, 0.0);
    }
}

#[test]
fn a_thread_is_due_when_it_is_said_to_be() {
    // the float is a hair before some of these, and a hair after others
    let s = S::new();
    unsafe {
        let t = ts_start(s.0, NOW);
        assert_eq!(s.next(0.0), t);
        for i in 1..2000 {
            assert_eq!(ts_sleep(s.0, 0.1 + i as f64 / 7919.0), 1);
            assert_eq!(ts_next(s.0, ts_due(s.0)), t, "after {i}");
        }
    }
}

#[test]
fn what_has_come_from_outside_is_heard_at_once() {
    // whatever the clock reads: `heard_at_once` in the Lean. A plugin's floats, a clock in whole milliseconds, one that
    // stands still, and one that goes back a little
    let clocks: [fn(f64) -> f64; 4] = [|t| t, |t| (t * 1000.0).floor() / 1000.0, |t| t.floor(), |t| t - (t * 7919.0).fract() / 100.0];
    for (c, clock) in clocks.iter().enumerate() {
        let s = S::new();
        unsafe {
            let t = ts_start(s.0, NOW);
            assert_eq!(s.next(0.0), t);
            let mut last = 0.0;
            for i in 1..2000 {
                let now = clock(NOW + 1000.123 + i as f64 / 791.9);
                for v in ["60", "64", "67"] {
                    s.ask("/note");
                    assert_eq!(ts_sync(s.0), 1);
                    let mut at = now;
                    assert_eq!(s.cue_at("/note", v, &mut at), 0);
                    assert!(at >= last, "clock {c}: {v} after {i}");
                    last = at;
                    assert_eq!(ts_next(s.0, clock(now)), t, "clock {c}: {v} after {i}");
                    assert_eq!(s.saw().unwrap().0, v);
                }
            }
        }
    }
}

#[test]
fn a_run_begins_at_once() {
    let s = S::new();
    unsafe {
        for i in 0..2000 {
            // two at one reading, the second after the first has run
            let now = NOW + i as f64 / 791.9;
            for _ in 0..2 {
                let t = ts_start(s.0, now);
                assert!(ts_wakes(s.0, t) >= now - 1e-6);
                assert_eq!(ts_next(s.0, now), t);
                assert_eq!(ts_stop(s.0), 0);
            }
        }
    }
}

#[test]
fn a_call_runs_what_was_defined_before_this_moment() {
    let s = S::new();
    let define = |which| assert_eq!(unsafe { ts_define(s.0, "foo".as_ptr(), 3, which, 0) }, 0);
    let runs = || {
        let mut before = -1;
        (unsafe { ts_defined(s.0, "foo".as_ptr(), 3, &mut before) }, before)
    };
    unsafe {
        ts_start(s.0, NOW);
        assert!(s.next(0.0) >= 0);
        assert_eq!(runs(), (-1, -1), "nothing yet");
        define(0);
        assert_eq!(runs(), (0, 0), "its own, from this moment");
        let (a, z) = (ts_spawn(s.0, "a".as_ptr(), 1, -1), ts_spawn(s.0, "z".as_ptr(), 1, -1));
        ts_stop(s.0);
        for t in [a, z] {
            assert_eq!(s.next(0.0), t);
            assert_eq!(runs().0, 0, "what the thread that started it had defined");
            ts_sleep(s.0, 1.0);
        }
        assert_eq!(s.next(1.0), a);
        assert_eq!(runs(), (0, 1));
        define(1);
        assert_eq!(runs(), (1, 0));
        ts_sleep(s.0, 1.0);
        assert_eq!(s.next(1.0), z);
        assert_eq!(runs(), (0, 1), "not what another thread does at this moment");
        ts_sleep(s.0, 1.0);
        assert_eq!(s.next(2.0), a);
        assert_eq!(runs(), (1, 1));
    }
}
