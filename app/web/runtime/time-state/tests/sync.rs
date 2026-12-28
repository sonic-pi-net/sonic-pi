// SPDX-License-Identifier: AGPL-3.0-or-later
//! What a `sync` hears: the next event at or after the thread's current time that it hasn't already heard and didn't
//! send. A `live_loop`'s automatic cue at the current time only counts if the thread was already waiting for that loop
//! from an earlier time.
//!
//! What a `get` sees: everything from before this moment, what the thread did itself, and what was there when the cue that
//! woke it was sent. So the order loops are written in makes no difference to either.

use time_state::*;

#[derive(Clone, Debug)]
enum Do {
    Sync(&'static [&'static str]),
    Cue(&'static str),
    /// In eighths of a beat.
    Sleep(i32),
    Play(i32),
    Set(&'static str, i32),
    /// Plays what it finds, and 0 for nothing.
    Get(&'static [&'static str]),
    /// A thread that does the rest.
    Thread(Vec<Do>),
}
use Do::*;

/// A `live_loop`, or a loop that sends no cue of its own if it has no name.
type Loop = (&'static str, Vec<Do>);

const ENDLESS: &str = "went round for ever";

/// What is played before `up_to` and when, in eighths, with the loops in this order. None if one of them went round for
/// ever without time moving.
fn plays(loops: &[Loop], up_to: i32) -> Option<Vec<(f64, i32)>> {
    let mut s: Sched<i32, (String, Vec<Do>, usize)> = Sched::new(Rat::from(100));
    s.start(Rat::ZERO, Priority::MEDIUM, Default::default()).unwrap();
    s.next(Rat::ONE).unwrap();
    for (name, body) in loops {
        s.spawn_loop(name, None, (name.to_string(), body.clone(), 0)).unwrap();
    }
    s.stop().unwrap();
    let mut out = vec![];
    while let Some(turn) = s.next(Rat::from(up_to as i128)).unwrap() {
        loop {
            let (name, body, at) = s.own_mut(turn.thread).unwrap();
            let i = *at;
            let once = name == "once";
            if once && i > body.len() {
                s.stop().unwrap();
                break;
            }
            *at = if once { i + 1 } else { (i + 1) % (body.len() + 1) };
            let (name, todo) = (name.clone(), i.checked_sub(1).map(|i| body[i].clone()));
            let Some(todo) = todo else {
                if !name.is_empty() && !once {
                    let a = s.addr(&format!("/live_loop/{name}"));
                    s.set(a, 0, Rat::ZERO).unwrap();
                }
                continue;
            };
            match todo {
                Sync(on) => {
                    let on: Vec<_> = on.iter().map(|a| s.addr(a)).collect();
                    match s.sync(&on) {
                        Ok(Some(_)) => {}
                        Ok(None) => break,
                        Err(Refused::Endless) => return None,
                        Err(e) => panic!("{e:?}, not {ENDLESS}"),
                    }
                }
                Cue(a) => {
                    let a = s.addr(a);
                    s.set(a, 1, Rat::ZERO).unwrap();
                }
                Sleep(d) => {
                    let to = s.thread(turn.thread).unwrap().time + Rat::from(d as i128);
                    if s.sleep_until(to).unwrap() {
                        break;
                    }
                }
                Play(n) => out.push((s.thread(turn.thread).unwrap().time.to_f64(), n)),
                Set(a, v) => {
                    let a = s.addr(a);
                    s.set(a, v, Rat::ZERO).unwrap();
                }
                Get(from) => {
                    let from: Vec<_> = from.iter().map(|a| s.addr(a)).collect();
                    let found = s.get(&from, Rat::ZERO).unwrap().map_or(0, |e| e.val);
                    out.push((s.thread(turn.thread).unwrap().time.to_f64(), found));
                }
                Thread(body) => {
                    s.spawn(None, ("once".into(), body, 0)).unwrap();
                }
            }
        }
    }
    out.sort_by(|a: &(f64, i32), b| a.partial_cmp(b).unwrap());
    Some(out)
}

fn orders(loops: &[Loop]) -> Vec<Vec<Loop>> {
    if loops.is_empty() {
        return vec![vec![]];
    }
    let mut all = vec![];
    for i in 0..loops.len() {
        let mut rest = loops.to_vec();
        let first = rest.remove(i);
        for mut o in orders(&rest) {
            o.insert(0, first.clone());
            all.push(o);
        }
    }
    all
}

/// When it plays, which must be the same in every order.
fn in_any_order(loops: &[Loop], up_to: i32) -> Vec<f64> {
    notes(loops, up_to).iter().map(|p| p.0).collect()
}

/// And what.
fn notes(loops: &[Loop], up_to: i32) -> Vec<(f64, i32)> {
    let all: Vec<_> = orders(loops).iter().map(|o| plays(o, up_to)).collect();
    assert!(all.iter().all(|p| *p == all[0]), "{all:?}");
    all[0].clone().expect(ENDLESS)
}

#[test]
fn a_sync_hears_a_whole_chord() {
    let keys = ("", vec![Sleep(8), Cue("/n"), Cue("/n"), Cue("/n")]);
    assert_eq!(in_any_order(&[keys, ("a", vec![Sync(&["/n"]), Play(1)])], 17), [8., 8., 8., 16., 16., 16.]);
}

#[test]
fn two_syncs_hear_two_cues_at_one_moment() {
    let keys = ("", vec![Sleep(8), Cue("/y"), Cue("/x")]);
    assert_eq!(in_any_order(&[keys, ("a", vec![Sync(&["/x"]), Sync(&["/y"]), Play(1)])], 17), [8., 16.]);
}

#[test]
fn a_cue_at_the_start_is_heard() {
    let b = ("b", vec![Cue("/n"), Sleep(8)]);
    assert_eq!(in_any_order(&[b, ("a", vec![Sync(&["/n"]), Play(1)])], 17), [0., 8., 16.]);
}

#[test]
fn a_loops_own_cue_counts_only_for_those_already_waiting() {
    let met = ("met", vec![Sleep(8)]);
    // at 0 it isn't waiting yet, so it misses that one
    assert_eq!(in_any_order(&[met.clone(), ("a", vec![Sync(&["/live_loop/met"]), Play(1)])], 25), [8., 16., 24.]);
    // it was waiting for `/go`, not `:met`, as 8 came
    let go = ("", vec![Sleep(8), Cue("/go"), Sleep(100)]);
    let a = ("a", vec![Sync(&["/go"]), Sync(&["/live_loop/met"]), Play(1)]);
    assert_eq!(in_any_order(&[met.clone(), go, a], 25), [16.]);
    // and here it was asleep
    assert_eq!(in_any_order(&[met, ("a", vec![Sleep(8), Sync(&["/live_loop/met"]), Play(1)])], 25), [16.]);
}

/// It was waiting for both as 8 came, so it hears both.
#[test]
fn waiting_for_two_loops_hears_both() {
    let (b, c) = (("b", vec![Sleep(8)]), ("c", vec![Sleep(8)]));
    let a = ("a", vec![Sync(&["/live_loop/b", "/live_loop/c"]), Play(1)]);
    assert_eq!(in_any_order(&[a, b, c], 17), [8., 8., 16., 16.]);
}

#[test]
fn a_loop_doesnt_hear_itself() {
    assert_eq!(in_any_order(&[("a", vec![Cue("/n"), Sync(&["/n"]), Play(1)])], 9), []);
}

#[test]
fn sleep_nothing_still_remembers() {
    let keys = ("", vec![Sleep(8), Cue("/n"), Cue("/n")]);
    assert_eq!(in_any_order(&[keys, ("a", vec![Sync(&["/n"]), Play(1), Sleep(0)])], 9), [8., 8.]);
}

/// Two loops that cue each other. Time never moves, so one of them is refused.
#[test]
fn going_round_for_ever_is_refused() {
    let a = ("", vec![Cue("/x"), Sync(&["/y"])]);
    let b = ("", vec![Cue("/y"), Sync(&["/x"])]);
    assert!(orders(&[a, b]).iter().all(|o| plays(o, 9).is_none()));
}

/// Each cues twice for every cue it hears, so there are twice as many each time over.
#[test]
fn nor_do_they_pile_up_first() {
    let a = ("", vec![Cue("/x"), Cue("/x"), Sync(&["/y"])]);
    let b = ("", vec![Cue("/y"), Cue("/y"), Sync(&["/x"])]);
    assert!(orders(&[a, b]).iter().all(|o| plays(o, 9).is_none()));
}

/// A chain of loops at one moment is no trouble.
#[test]
fn a_long_chain_isnt_refused() {
    let names: Vec<&'static str> = (0..=200).map(|i| &*Box::leak(format!("/{i}").into_boxed_str())).collect();
    let mut loops = vec![("", vec![Sleep(8), Cue(names[0])])];
    for i in 0..200 {
        loops.push(("", vec![Sync(Box::leak(Box::new([names[i]]))), Cue(names[i + 1])]));
    }
    loops.push(("", vec![Sync(Box::leak(Box::new([names[200]]))), Play(1)]));
    assert_eq!(plays(&loops, 17).unwrap(), [(8., 1), (16., 1)]);
    loops.reverse();
    assert_eq!(plays(&loops, 17).unwrap(), [(8., 1), (16., 1)]);
}

/// A `sync` looks at this moment first, so it waits until everything for this moment is in, as a `get` does.
#[test]
fn a_sync_waits_until_its_moment_is_promised() {
    let mut s: Sched<i32, ()> = Sched::new(Rat::from(9));
    let x = s.addr("/x");
    let key = s.source("keys");
    s.writes(key, x).unwrap();
    let t = s.start(Rat::ZERO, Priority::MEDIUM, ()).unwrap();
    s.next(Rat::ONE).unwrap().unwrap();
    assert_eq!(s.sync(&[x]).unwrap_err(), Refused::Wait);
    assert!(s.next(Rat::ONE).unwrap().is_none());
    // two notes for this very moment turn up late
    s.deliver(key, x, Rat::ZERO, 60).unwrap();
    s.deliver(key, x, Rat::ZERO, 64).unwrap();
    s.promise(key, Rat::ONE).unwrap();
    assert_eq!(s.next(Rat::ONE).unwrap().unwrap().thread, t);
    // it hears each in the round after it, so it takes another turn
    let mut hear = || s.sync(&[x]).unwrap().or_else(|| s.next(Rat::ONE).unwrap()?.saw).map(|e| e.val);
    assert_eq!([hear(), hear(), hear()], [Some(60), Some(64), None]);
}

/// Two loops cue different names at one moment, and a `sync` waits for either. It hears both, and the loops' names say
/// which comes first.
#[test]
fn names_say_which_of_two_cues_is_heard_first() {
    let b = ("b", vec![Cue("/x"), Sleep(100)]);
    let c = ("c", vec![Cue("/y"), Sleep(100)]);
    let a = |then: &'static str| ("a", vec![Sync(&["/x", "/y"]), Sync(if then == "/x" { &["/x"] } else { &["/y"] }), Play(1), Sleep(100)]);
    assert_eq!(notes(&[b.clone(), c.clone(), a("/x")], 9), []);
    assert_eq!(notes(&[b, c, a("/y")], 9), [(0., 1)]);
}

/// Two loops set the same thing at one moment. The later name is the newest.
#[test]
fn names_say_which_of_two_sets_is_the_newest() {
    let b = ("b", vec![Set("/v", 1), Sleep(100)]);
    let c = ("c", vec![Set("/v", 2), Sleep(100)]);
    let a = ("a", vec![Sleep(8), Get(&["/v"]), Sleep(100)]);
    assert_eq!(notes(&[b, c, a], 9), [(8., 2)]);
}

/// Another loop's `set` at this very moment isn't there yet, whoever comes first.
#[test]
fn a_get_sees_what_was_there_before_this_moment() {
    let b = ("b", vec![Set("/v", 1), Sleep(8), Set("/v", 2), Sleep(100)]);
    for name in ["a", "c"] {
        let get = (name, vec![Get(&["/v"]), Sleep(8), Get(&["/v"]), Sleep(4), Get(&["/v"]), Sleep(100)]);
        assert_eq!(notes(&[b.clone(), get], 20), [(0., 0), (8., 1), (12., 2)]);
    }
}

#[test]
fn a_get_sees_the_threads_own_set() {
    let a = ("a", vec![Set("/v", 1), Get(&["/v"]), Sleep(100)]);
    let b = ("b", vec![Set("/v", 2), Sleep(100)]);
    assert_eq!(notes(&[a, b], 9), [(0., 1)]);
}

/// Woken by a cue, it sees what was set before it, and by everyone else at that moment. Whether the `sync` had to wait
/// makes no difference.
#[test]
fn a_get_after_a_sync_sees_what_came_with_the_cue() {
    for wait in [0, 8] {
        let b = ("b", vec![Sleep(wait), Set("/v", 1), Cue("/n"), Sleep(100)]);
        for name in ["a", "c"] {
            assert_eq!(notes(&[b.clone(), (name, vec![Sync(&["/n"]), Get(&["/v"]), Sleep(100)])], 9), [(wait as f64, 1)]);
        }
    }
}

/// `sync :n` and then `get :n` is the value it was woken by.
#[test]
fn a_get_sees_what_the_sync_just_heard() {
    let b = ("b", vec![Set("/n", 5), Sleep(100)]);
    assert_eq!(notes(&[b, ("a", vec![Sync(&["/n"]), Get(&["/n"]), Sleep(100)])], 9), [(0., 5)]);
}

/// A new thread sees everything its parent did at that moment.
#[test]
fn a_new_thread_sees_its_parents_sets() {
    let a = ("a", vec![Set("/v", 1), Thread(vec![Get(&["/v"])]), Set("/v", 2), Sleep(100)]);
    assert_eq!(notes(&[a], 9), [(0., 2)]);
}

/// A MIDI note or a knob turn at this very moment is there. They all come before any thread.
#[test]
fn a_get_sees_changes_from_outside_at_this_moment() {
    let mut s: Sched<i32, ()> = Sched::new(Rat::from(9));
    let x = s.addr("/x");
    let knob = s.source("knob");
    s.writes(knob, x).unwrap();
    s.start(Rat::ONE, Priority::MEDIUM, ()).unwrap();
    s.deliver(knob, x, Rat::ONE, 7).unwrap();
    s.promise(knob, Rat::from(2)).unwrap();
    s.next(Rat::from(2)).unwrap().unwrap();
    assert_eq!(s.get(&[x], Rat::ZERO).unwrap().unwrap().val, 7);
}

/// Two threads that want one name at one moment: only the first gets it, so the second has to see that it is taken.
#[test]
fn only_one_thread_can_take_a_name() {
    let mut s: Sched<i32, ()> = Sched::new(Rat::from(9));
    let held = s.addr("/thread/a");
    s.start(Rat::ZERO, Priority::MEDIUM, ()).unwrap();
    s.start(Rat::ZERO, Priority::MEDIUM, ()).unwrap();
    s.next(Rat::ONE).unwrap().unwrap();
    assert!(s.get_so_far(&[held]).unwrap().is_none());
    s.set(held, 1, Rat::ZERO).unwrap();
    s.stop().unwrap();
    s.next(Rat::ONE).unwrap().unwrap();
    assert!(s.get(&[held], Rat::ZERO).unwrap().is_none());
    assert_eq!(s.get_so_far(&[held]).unwrap().unwrap().val, 1);
}

/// Two MIDI ports each send a note at the same time. Whichever port was opened first, and whichever note turned up first,
/// they are heard in the same order.
#[test]
fn the_order_ports_are_opened_makes_no_difference() {
    let hear = |open: [&str; 2], send: [&str; 2]| {
        let mut s: Sched<String, ()> = Sched::new(Rat::from(9));
        let x = s.addr("/note");
        for name in open {
            let port = s.source(name);
            s.writes(port, x).unwrap();
        }
        s.start(Rat::ZERO, Priority::MEDIUM, ()).unwrap();
        for name in send {
            // asking again for a port gives the same one
            let port = s.source(name);
            for i in 0..2 {
                s.deliver(port, x, Rat::ONE, format!("{name} {i}")).unwrap();
            }
        }
        for name in open {
            let port = s.source(name);
            s.promise(port, Rat::from(2)).unwrap();
        }
        let mut heard = vec![];
        while let Some(w) = s.next(Rat::from(2)).unwrap() {
            heard.extend(w.saw.map(|e| e.val));
            while let Some(e) = s.sync(&[x]).unwrap() {
                heard.push(e.val);
            }
        }
        heard
    };
    let (a, b) = (["midi keys", "midi pads"], ["midi pads", "midi keys"]);
    for (open, send) in [(a, a), (a, b), (b, a), (b, b)] {
        assert_eq!(hear(open, send), ["midi keys 0", "midi keys 1", "midi pads 0", "midi pads 1"]);
    }
}

/// Nor does it move the threads: a source takes nobody's place.
#[test]
fn a_source_takes_no_threads_place() {
    let first = |ports: &[&str]| {
        let mut s: Sched<i32, ()> = Sched::new(Rat::from(9));
        for p in ports {
            s.source(p);
        }
        let t = s.start(Rat::ZERO, Priority::MEDIUM, ()).unwrap();
        s.thread(t).unwrap().path.clone()
    };
    assert_eq!(first(&[]), first(&["a", "b"]));
}

/// Random loops that sync on each other and on cues, set and get the same things, and start threads, in every order. Some
/// go round without time moving.
fn no_difference(seed: u64) {
    let mut seed = seed;
    let mut rnd = move |n: usize| {
        seed ^= seed << 13;
        seed ^= seed >> 7;
        seed ^= seed << 17;
        (seed % n as u64) as usize
    };
    const NAMES: [&str; 4] = ["a", "b", "c", "d"];
    const ON: [&[&str]; 9] = [
        &["/live_loop/a"], &["/live_loop/b"], &["/live_loop/c"], &["/live_loop/d"], &["/x"], &["/y"],
        &["/x", "/y"], &["/live_loop/a", "/live_loop/b"], &["/live_loop/c", "/x"],
    ];
    const FROM: [&[&str]; 3] = [&["/v"], &["/w"], &["/v", "/w"]];
    let (mut played, mut endless) = (0, 0);
    for _ in 0..500 {
        let loops: Vec<Loop> = NAMES[..[2, 2, 3, 3, 3, 3, 3, 4][rnd(8)]]
            .iter()
            .enumerate()
            .map(|(i, name)| {
                let mut body: Vec<Do> = (0..1 + rnd(6))
                    .map(|j| match rnd(13) {
                        0..=2 => Sync(ON[rnd(9)]),
                        3 | 4 => Cue(["/x", "/y"][rnd(2)]),
                        5 | 6 => Sleep([0, 4, 8, 8, 16][rnd(5)]),
                        7 => Play((10 * i + j) as i32),
                        8 | 9 => Set(["/v", "/w"][rnd(2)], (100 + 10 * i + j) as i32),
                        10 | 11 => Get(FROM[rnd(3)]),
                        _ => Thread(vec![Get(&["/v"]), Set("/v", (200 + 10 * i + j) as i32)]),
                    })
                    .collect();
                body.push(Play(10 * i as i32 + 9));
                if !body.iter().any(|d| matches!(d, Sync(_) | Sleep(1..))) {
                    body.push(Sleep(8));
                }
                (*name, body)
            })
            .collect();
        let all: Vec<_> = orders(&loops).iter().map(|o| plays(o, 24)).collect();
        assert!(all.iter().all(|p| *p == all[0]), "{loops:?}\n{all:?}");
        played += all[0].as_ref().is_some_and(|p| p.len() > 4) as u32;
        endless += all[0].is_none() as u32;
    }
    println!("{played} played, {endless} went round for ever");
    assert!(played > 250 && endless > 0, "{played} {endless}");
}

#[test]
fn the_order_of_the_loops_makes_no_difference_1() {
    no_difference(7);
}
#[test]
fn the_order_of_the_loops_makes_no_difference_2() {
    no_difference(21);
}
#[test]
fn the_order_of_the_loops_makes_no_difference_3() {
    no_difference(1234);
}
#[test]
fn the_order_of_the_loops_makes_no_difference_4() {
    no_difference(99);
}
