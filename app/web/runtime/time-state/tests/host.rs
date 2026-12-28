// SPDX-License-Identifier: AGPL-3.0-or-later
//! What a host with a real clock needs: a first run that isn't at 0, later runs on the same beat, and a tempo from its page.
use time_state::{beat_lasts, Limit, Priority, Rat, Refused, Session, Window};

fn r(x: f64) -> Rat {
    Rat::from_f64(x).unwrap()
}

fn session() -> Session<i64> {
    Session::new(beat_lasts(60.0).unwrap(), r(0.5), Window::KEPT, Limit::KEPT).unwrap()
}

/// Gives the thread `n` turns, each a sleep of a beat, and says when each began.
fn beats(s: &mut Session<i64>, n: usize) -> Vec<f64> {
    (0..n)
        .map(|_| {
            s.next(r(1e10)).unwrap().unwrap();
            let at = s.place().unwrap().to_f64();
            assert_eq!(s.sleep(Rat::ONE), Ok(true));
            at
        })
        .collect()
}

#[test]
fn the_first_run_is_beat_0_wherever_the_clock_is() {
    let mut s = session();
    let at = 3_976_000_000.125;
    s.begin_at(r(at), beat_lasts(120.0).unwrap(), r(0.25)).unwrap();
    let t = s.start_run(r(at), Priority::MEDIUM).unwrap();
    assert_eq!(beats(&mut s, 4), [at, at + 0.5, at + 1.0, at + 1.5]);
    assert_eq!(s.sched().thread(t).unwrap().own.beat, Rat::from(3));
}

#[test]
fn a_later_run_takes_the_beat_there_is() {
    let mut s = session();
    s.begin_at(r(1000.0), beat_lasts(60.0).unwrap(), r(0.5)).unwrap();
    let first = s.start_run(r(1000.0), Priority::MEDIUM).unwrap();
    beats(&mut s, 3);
    s.kill(first);
    let later = s.start_run(r(1e10 + 0.25), Priority::MEDIUM).unwrap();
    s.next(r(2e10)).unwrap().unwrap();
    assert_eq!(s.sched().thread(later).unwrap().own.beat, r(1e10 - 1000.0 + 0.25));
    assert_eq!(s.sleep(Rat::ONE), Ok(true));
}

#[test]
fn it_begins_only_once_and_before_any_thread() {
    let mut s = session();
    s.start(Rat::ZERO, Priority::MEDIUM).unwrap();
    assert!(matches!(s.begin_at(Rat::ONE, Rat::ONE, r(0.5)), Err(Refused::Late { .. })));
}

#[test]
fn a_tempo_from_the_page_moves_who_is_asleep() {
    let mut s = session();
    s.begin_at(r(100.0), beat_lasts(60.0).unwrap(), r(0.5)).unwrap();
    s.start_run(r(100.0), Priority::MEDIUM).unwrap();
    s.next(r(100.5)).unwrap().unwrap();
    assert_eq!(s.sleep(Rat::from(4)), Ok(true));
    assert!(matches!(s.next(r(102.0)), Ok(None)));
    // twice as fast from two beats in
    s.start_tempo(r(102.0), beat_lasts(120.0).unwrap()).unwrap();
    s.next(r(200.0)).unwrap().unwrap();
    assert_eq!(s.place().unwrap(), r(103.0));
}

#[test]
fn a_tempo_from_the_page_is_no_thread_of_the_hosts() {
    let mut s = session();
    s.start_tempo(Rat::ZERO, beat_lasts(120.0).unwrap()).unwrap();
    assert!(matches!(s.next(r(10.0)), Ok(None)));
    assert_eq!(s.start_tempo(Rat::ZERO, Rat::ZERO), Err(Refused::BadNumber));
}
