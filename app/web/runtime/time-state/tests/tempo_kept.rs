// SPDX-License-Identifier: AGPL-3.0-or-later
//! Old tempo changes are let go, or a DAW with its tempo on a curve would use more memory for as long as it plays.

use time_state::*;

/// A DAW that changes tempo 50 times a second, and three threads on Link. When all of their sounds are heard, and how
/// many lines the tempo still has.
fn follows(window: i128, changes: i128) -> (Vec<Rat>, usize) {
    let mut s: Session<i32> = Session::new(Rat::new(1, 2), Rat::new(1, 2), Window { time: Rat::from(window), ..Window::KEPT }, Limit::KEPT).unwrap();
    let daw = s.source("daw");
    for a in ["/link/tempo", "/link/bar"] {
        let a = s.addr(a);
        s.writes(daw, a).unwrap();
    }
    // the last of them sleeps back, by less than the window
    let sleeps = [vec![Rat::new(1, 3)], vec![Rat::from(7), Rat::new(1, 8)], vec![Rat::from(2), Rat::from(-1)]];
    let threads: Vec<Tid> = sleeps.iter().map(|_| s.start(Rat::ZERO, Priority::MEDIUM).unwrap()).collect();
    let mut slept = [0; 3];
    let (mut heard, mut beat) = (vec![], Rat::ZERO);
    for i in 0..changes {
        let at = Rat::new(i, 50);
        s.promise(daw, at).unwrap();
        while let Some(turn) = s.next(at).unwrap() {
            let t = threads.iter().position(|t| *t == turn.thread).unwrap();
            loop {
                heard.push(s.heard().unwrap());
                let by = sleeps[t][slept[t] % sleeps[t].len()];
                slept[t] += 1;
                if s.sleep(by).unwrap() {
                    break;
                }
            }
        }
        // 90 to 150 bpm and back
        let per = Rat::new(60, 90 + (i % 120 - 60).abs());
        s.leads(daw, Timeline::LINK, at, Line { at, beat, per }, Rat::new(1, 1000)).unwrap();
        beat = beat + Rat::along_over(Rat::ZERO, Rat::new(1, 50), Rat::ZERO, per, Limit::KEPT);
        s.trim();
    }
    let kept = s.sched().store().entries().filter_map(|e| match &e.val {
        Value::Tempo(t) => Some(t.lines().count()),
        _ => None,
    });
    (heard, kept.max().unwrap())
}

#[test]
fn old_tempos_are_let_go() {
    let (all, every) = follows(1_000_000, 3000);
    let (heard, few) = follows(4, 3000);
    assert!(every > 5000, "{every}");
    // two lines for each change in the window and the half second to come, and up to as many again
    assert!(few <= 2 * 2 * (4 * 50 + 25 + 2), "{few}");
    assert!(all.len() > 300);
    assert!(heard == all, "they play at other times");
}

/// Further back than the window, a beat is where the oldest tempo kept puts it.
#[test]
fn a_beat_from_before_them() {
    let first = Line { at: Rat::ZERO, beat: Rat::ZERO, per: Rat::ONE };
    let line = |i: i128| Line { at: Rat::from(i), beat: Rat::from(2 * i), per: Rat::new(1, 2) };
    let all = (1..=100).fold(Tempo::default(), |t, i| t.with(line(i)));
    let kept = all.forget(Rat::new(181, 2));
    assert_eq!(kept.lines().count(), 11);
    assert_eq!(kept.lines().last(), Some(&line(90)));
    for t in [&all, &kept] {
        assert_eq!(t.time_at(&first, Rat::from(180), Limit::KEPT), Rat::from(90));
        assert_eq!(t.beat_at(&first, Rat::from(95), Limit::KEPT), Rat::from(190));
    }
    assert_eq!(all.time_at(&first, Rat::ONE, Limit::KEPT), Rat::ONE);
    assert_eq!(kept.time_at(&first, Rat::ONE, Limit::KEPT), Rat::new(1, 2));
    // nothing older than that, so nothing goes, and before the first change it is still the first tempo
    let few = (1..=100).fold(Tempo::default(), |t, i| t.with(line(i))).forget(Rat::ZERO);
    assert_eq!(few, all);
    assert_eq!(few.time_at(&first, Rat::ONE, Limit::KEPT), Rat::ONE);
    // and a short one is left alone
    let short = (1..=10).fold(Tempo::default(), |t, i| t.with(line(i)));
    assert_eq!(short.clone().forget(Rat::from(9)), short);
}
