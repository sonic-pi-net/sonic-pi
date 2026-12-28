// SPDX-License-Identifier: AGPL-3.0-or-later
//! `get` and `sync` that ask something of the value: a guard, which the scheduler runs.

use time_state::Step::*;
use time_state::*;

type S = Sched<Data, ()>;

fn r(n: i128) -> Rat {
    Rat::from(n)
}

fn turn(s: &mut S, time: i128) -> Tid {
    let t = s.start(r(time), Priority::MEDIUM, ()).unwrap();
    assert_eq!(s.next(r(time + 1)).unwrap().unwrap().thread, t);
    t
}

/// Another, a moment after 0.
fn turn_after(s: &mut S) {
    s.start(Rat::new(1, 2), Priority::MEDIUM, ()).unwrap();
    s.next(r(1)).unwrap().unwrap();
}

fn guard(steps: &[Step], args: &[Data]) -> Guard {
    Guard::new(steps.into()).unwrap().with(args.into()).unwrap()
}

fn list(l: &[i64]) -> Data {
    Data::List(l.iter().map(|n| Data::Int(*n)).collect())
}

fn map(of: &[(&str, i64)]) -> Data {
    Data::Map(of.iter().map(|(k, v)| (Data::Symbol((*k).into()), Data::Int(*v))).collect())
}

/// Whether the guard takes `val`, sent to `/midi:keys/note_on`.
fn takes(steps: &[Step], args: &[Data], val: &Data) -> bool {
    let mut s = S::new(r(4));
    let a = s.addr("/midi:keys/note_on");
    turn(&mut s, 0);
    s.set(a, val.clone(), Rat::ZERO).unwrap();
    s.get_if(&[Ask { at: a, guard: Some(guard(steps, args)) }], Rat::ZERO).unwrap().is_some()
}

#[test]
fn what_a_guard_can_ask() {
    let note = |n: i64, v: i64| list(&[n, v]);
    // velocity over 80
    let loud = [Value, Item(0, 1), Const(Data::Int(80)), Less(2, 1)];
    assert!(takes(&loud, &[], &note(60, 100)));
    assert!(!takes(&loud, &[], &note(60, 80)));
    // the same note as the thread's own, whatever its octave
    let same = [Value, Item(0, 0), Arg(0), Sub(1, 2), Const(Data::Int(12)), Rem(3, 4), Const(Data::Int(0)), Equal(5, 6)];
    for (n, yes) in [(60, true), (48, true), (84, true), (61, false), (47, false)] {
        assert_eq!(takes(&same, &[Data::Int(60)], &note(n, 1)), yes, "{n}");
    }
    // from the end, a key, a length, a kind, and part of the address
    assert!(takes(&[Value, Item(0, -1), Const(Data::Int(3)), Equal(1, 2)], &[], &list(&[1, 2, 3])));
    let amp = [Value, Key(0, Data::Symbol("amp".into())), Const(Data::Float(2.0)), Equal(1, 2)];
    assert!(takes(&amp, &[], &map(&[("cutoff", 90), ("amp", 2)])));
    assert!(!takes(&amp, &[], &map(&[("cutoff", 2)])));
    assert!(takes(&[Value, Len(0), Const(Data::Int(2)), Equal(1, 2)], &[], &note(1, 1)));
    assert!(takes(&[Value, Is(0, Kind::List)], &[], &note(1, 1)));
    assert!(!takes(&[Value, Is(0, Kind::Number)], &[], &note(1, 1)));
    assert!(takes(&[Part(0), Const(Data::text("midi:keys")), Equal(0, 1)], &[], &Data::Nil));
    assert!(!takes(&[Part(5), Const(Data::text("midi:keys")), Equal(0, 1)], &[], &Data::Nil));
}

/// As in Erlang: a guard that can't be worked out doesn't match, and `Not` doesn't turn that round.
#[test]
fn what_cant_be_worked_out_is_no_match() {
    let third = [Value, Item(0, 2), Const(Data::Int(1)), Equal(1, 2)];
    assert!(!takes(&third, &[], &list(&[1, 1])));
    assert!(!takes(&third, &[], &Data::Int(1)));
    assert!(!takes(&[Value, Item(0, 2), Const(Data::Int(1)), Equal(1, 2), Not(3)], &[], &list(&[1, 1])));
    let sum = |c| [Value, Const(c), Add(0, 1), Is(2, Kind::Number)];
    assert!(takes(&sum(Data::Int(1)), &[], &Data::Int(1)));
    assert!(!takes(&sum(Data::text("1")), &[], &Data::Int(1)));
    assert!(!takes(&sum(Data::Int(1)), &[], &Data::Int(i64::MAX)));
    assert!(!takes(&[Value, Const(Data::Int(0)), Rem(0, 1), Is(2, Kind::Number)], &[], &Data::Int(5)));
    // a number is no answer
    assert!(!takes(&[Value], &[], &Data::Int(1)));
    // but one part that settles it is enough, if it is first
    let is_short = [Value, Len(0), Const(Data::Int(3)), Less(1, 2), Item(0, 2), Const(Data::Int(1)), Equal(4, 5), Or(3, 6), Or(6, 3)];
    assert!(takes(&is_short[..8], &[], &list(&[7])));
    assert!(!takes(&is_short, &[], &list(&[7])));
}

/// Each step only looks back, so there is no way to write a loop. What makes no sense is refused before anything runs.
#[test]
fn a_guard_that_makes_no_sense_is_refused() {
    assert!(Guard::new(vec![]).is_none());
    assert!(Guard::new(vec![Not(0)]).is_none());
    assert!(Guard::new(vec![Value, Equal(0, 2), Value]).is_none());
    assert!(Guard::new(vec![Value; MOST_STEPS]).is_some());
    assert!(Guard::new(vec![Value; MOST_STEPS + 1]).is_none());
    let g = Guard::new(vec![Arg(0), Arg(1), Equal(0, 1)]).unwrap();
    assert!(g.with([Data::Nil].into()).is_none());
    assert!(g.with([Data::Nil, Data::Nil].into()).is_some());
}

/// The plainest sum of all of it: hear only what passes, from a device nobody had heard of.
#[test]
fn a_sync_sleeps_through_what_it_doesnt_want() {
    let mut s = S::new(r(4));
    let p = s.pattern("/midi*/note_on");
    let t = turn(&mut s, 0);
    let loud = guard(&[Value, Item(0, 1), Arg(0), Less(2, 1)], &[Data::Int(80)]);
    assert!(s.sync_if(&[Ask { at: p, guard: Some(loud) }]).unwrap().is_none());
    let (port, a) = (s.source("keys"), s.addr("/midi:keys/note_on"));
    s.promise(port, r(1)).unwrap();
    s.writes(port, a).unwrap();
    for (time, velocity) in [(2, 10), (3, 80), (4, 90), (5, 100)] {
        s.deliver(port, a, r(time), list(&[60, velocity])).unwrap();
    }
    s.promise(port, r(9)).unwrap();
    let woke = s.next(r(9)).unwrap().unwrap();
    assert_eq!((woke.thread, woke.saw.unwrap().val), (t, list(&[60, 90])));
    assert_eq!(s.thread(t).unwrap().time, r(4));
}

/// Each of several can have its own guard. An entry that any of them takes will do.
#[test]
fn each_address_has_its_own_guard() {
    let mut s = S::new(r(4));
    let (a, b) = (s.addr("/a"), s.addr("/b"));
    let over = |n| Some(guard(&[Value, Arg(0), Less(1, 0)], &[Data::Int(n)]));
    turn(&mut s, 0);
    for (at, val, time) in [(a, 5, 1), (b, 5, 2), (a, 15, 3)] {
        s.set(at, Data::Int(val), r(time)).unwrap();
    }
    s.stop().unwrap();
    turn_after(&mut s);
    let asks = [Ask { at: a, guard: over(10) }, Ask { at: b, guard: over(1) }];
    s.sync_if(&asks).unwrap();
    let saw = s.next(r(9)).unwrap().unwrap().saw.unwrap();
    assert_eq!((saw.addr, s.which(&asks, &saw)), (b, Some(1)));
    // where more than one does, it is the first
    let both = [Ask { at: b, guard: over(9) }, Ask { at: s.pattern("/*"), guard: over(4) }, b.into()];
    assert_eq!(s.which(&both, &saw), Some(1));
    s.sleep_until(r(4)).unwrap();
    s.next(r(9)).unwrap();
    assert_eq!(s.get_if(&asks, Rat::ZERO).unwrap().unwrap().val, Data::Int(15));
    assert_eq!(s.get_if(&asks, r(1)).unwrap().unwrap().val, Data::Int(5));
}

/// It looks through the window, and at what each address had as the window began. When old values are dropped makes no
/// difference (decision D27).
#[test]
fn a_guarded_get_looks_no_further_than_the_window() {
    let small = guard(&[Value, Const(Data::Int(10)), Less(0, 1)], &[]);
    for trims in [false, true] {
        for (now, want) in [(4, Some(1)), (7, Some(1)), (8, None)] {
            let mut s = S::new(r(4));
            let a = s.addr("/a");
            turn(&mut s, 0);
            for (time, val) in [(0, 1), (3, 20), (5, 30)] {
                s.set(a, Data::Int(val), r(time)).unwrap();
            }
            s.stop().unwrap();
            assert!(s.next(r(now)).unwrap().is_none());
            if trims {
                s.trim();
            }
            turn(&mut s, now);
            let ask = [Ask { at: a, guard: Some(small.clone()) }];
            assert_eq!(s.get_if(&ask, Rat::ZERO).unwrap().map(|e| e.val), want.map(Data::Int), "at {now}, trims: {trims}");
            // one with no guard finds the newest, however old
            assert!(s.get(&[a], Rat::ZERO).unwrap().is_some());
        }
    }
}

/// `1 == 1.0` in Ruby, and whole numbers too big for a float are still told apart.
#[test]
fn numbers() {
    let is = |a: Data, b: Data| takes(&[Value, Arg(0), Equal(0, 1)], &[a], &b);
    assert!(is(Data::Int(1), Data::Float(1.0)));
    assert!(!is(Data::Int(i64::MAX), Data::Int(i64::MAX - 1)));
    assert!(!is(Data::Float(f64::NAN), Data::Float(f64::NAN)));
    assert!(is(list(&[1, 2]), Data::List([Data::Float(1.0), Data::Int(2)].into())));
    assert!(!is(Data::text("a"), Data::Symbol("a".into())));
    // a piece of text in some language isn't the same thing as plain text
    let tagged = Data::Text { lang: Some("foolang".into()), text: "a".into() };
    assert!(is(tagged.clone(), tagged.clone()));
    assert!(!is(tagged, Data::text("a")));
    // as Ruby's %, it has the sign of what it is divided by
    let rem = |a: Data, b: Data, c: Data| takes(&[Value, Arg(0), Rem(0, 1), Arg(1), Equal(2, 3)], &[b, c], &a);
    assert!(rem(Data::Int(-1), Data::Int(12), Data::Int(11)));
    assert!(rem(Data::Int(1), Data::Int(-12), Data::Int(-11)));
    assert!(rem(Data::Float(-0.5), Data::Int(2), Data::Float(1.5)));
}
