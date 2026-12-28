// SPDX-License-Identifier: AGPL-3.0-or-later
//! Priorities, 0 to 9: which loops see what others set at the same moment.

use time_state::*;

/// What `:getter` reads on each beat, where `:setter` sets 1, 2 and so on, one each beat.
fn reads(setter: Priority, getter: Priority, setter_first: bool) -> Vec<Option<i32>> {
    let mut s: Sched<i32, bool> = Sched::new(Rat::from(9));
    let at = s.addr("/foo");
    s.start(Rat::ZERO, Priority::MEDIUM, false).unwrap();
    s.next(Rat::ONE).unwrap();
    for sets in [setter_first, !setter_first] {
        let (name, prio) = if sets { ("setter", setter) } else { ("getter", getter) };
        s.spawn_loop(name, Some(prio), sets).unwrap();
    }
    s.stop().unwrap();
    let mut out = vec![];
    while let Some(woke) = s.next(Rat::from(4)).unwrap() {
        let (now, sets) = (s.thread(woke.thread).unwrap().time, *s.own_mut(woke.thread).unwrap());
        let beat = out.len() as i32;
        if sets {
            let n = (0..9).find(|n| Rat::from(*n) == now).unwrap() as i32 + 1;
            s.set(at, n, Rat::ZERO).unwrap();
        } else {
            out.push(s.get(&[at], Rat::ZERO).unwrap().map(|e| e.val));
            assert_eq!(Rat::from(beat as i128), now);
        }
        s.sleep_until(now + Rat::ONE).unwrap();
    }
    out
}

#[test]
fn a_get_sees_what_a_higher_priority_set_at_that_moment() {
    let all: Vec<Priority> = (0..=9).map(|n| Priority::new(n).unwrap()).collect();
    for &setter in &all {
        for &getter in &all {
            let want = if setter > getter { [Some(1), Some(2), Some(3), Some(4)] } else { [None, Some(1), Some(2), Some(3)] };
            for setter_first in [true, false] {
                assert_eq!(reads(setter, getter, setter_first), want, "{setter:?} sets, {getter:?} gets, setter first: {setter_first}");
            }
        }
    }
}

#[test]
fn they_go_from_0_to_9() {
    assert!(Priority::new(10).is_none());
    assert_eq!(Priority::default(), Priority::new(5).unwrap());
    assert!(Priority::HIGH > Priority::MEDIUM && Priority::MEDIUM > Priority::LOW);
}

/// What comes from outside is before every thread, even one at 9.
#[test]
fn a_knob_is_before_everyone() {
    let mut s: Sched<i32, ()> = Sched::new(Rat::from(9));
    let (cc, midi) = (s.addr("/midi/cc"), s.source("midi"));
    s.writes(midi, cc).unwrap();
    s.start(Rat::ONE, Priority::new(9).unwrap(), ()).unwrap();
    s.deliver(midi, cc, Rat::ONE, 64).unwrap();
    s.promise(midi, Rat::from(2)).unwrap();
    s.next(Rat::from(2)).unwrap().unwrap();
    assert_eq!(s.get(&[cc], Rat::ZERO).unwrap().unwrap().val, 64);
}

/// What a loop starts with `in_thread` has its priority.
#[test]
fn a_thread_has_its_loops_priority() {
    for n in 0..=9 {
        let mut s: Sched<i32, ()> = Sched::new(Rat::from(9));
        s.start(Rat::ZERO, Priority::MEDIUM, ()).unwrap();
        s.next(Rat::ONE).unwrap();
        s.spawn_loop("a", Priority::new(n), ()).unwrap();
        s.stop().unwrap();
        let a = s.next(Rat::ONE).unwrap().unwrap().thread;
        let child = s.spawn(None, ()).unwrap();
        assert_eq!(s.thread(child).unwrap().prio, s.thread(a).unwrap().prio, "{n}");
    }
}

/// `in_thread` can be given one of its own, and what that starts has it too.
#[test]
fn any_thread_can_have_its_own() {
    let mut s: Sched<i32, ()> = Sched::new(Rat::from(9));
    let a = s.addr("/chord");
    s.start(Rat::ZERO, Priority::MEDIUM, ()).unwrap();
    s.next(Rat::ONE).unwrap();
    // the one that gets starts first
    s.spawn(Priority::new(4), ()).unwrap();
    let sets = s.spawn(Priority::new(6), ()).unwrap();
    s.stop().unwrap();
    assert_eq!(s.next(Rat::ONE).unwrap().unwrap().thread, sets);
    let child = s.spawn(None, ()).unwrap();
    assert_eq!(s.thread(child).unwrap().prio, s.thread(sets).unwrap().prio);
    s.set(a, 1, Rat::ZERO).unwrap();
    s.stop().unwrap();
    s.next(Rat::ONE).unwrap().unwrap();
    assert_eq!(s.get(&[a], Rat::ZERO).unwrap().unwrap().val, 1);
}
