// SPDX-License-Identifier: AGPL-3.0-or-later
//! `sync` and `get` on patterns, such as `/midi*/note_on`.

use time_state::*;

fn r(n: i128) -> Rat {
    Rat::from(n)
}

fn session() -> Sched<i32, ()> {
    Sched::new(r(8))
}

/// A thread in its turn at `time`.
fn turn(s: &mut Sched<i32, ()>, time: i128) -> Tid {
    let t = s.start(r(time), Priority::MEDIUM, ()).unwrap();
    assert_eq!(s.next(r(time + 1)).unwrap().unwrap().thread, t);
    t
}

/// What the thread whose turn it is hears next on `p`, before `up_to`.
fn hear(s: &mut Sched<i32, ()>, p: Addr, up_to: i128) -> Option<i32> {
    let found = s.sync(&[p]).unwrap();
    found.or_else(|| s.next(r(up_to)).unwrap()?.saw).map(|e| e.val)
}

/// Whether a `get` of `pattern` finds something at `at`, whichever of them is heard of first.
fn hits(pattern: &str, at: &str) -> bool {
    let found = [true, false].map(|pattern_first| {
        let mut s = session();
        let (p, a) = if pattern_first {
            let p = s.pattern(pattern);
            (p, s.addr(at))
        } else {
            let a = s.addr(at);
            (s.pattern(pattern), a)
        };
        turn(&mut s, 0);
        s.set(a, 1, Rat::ZERO).unwrap();
        s.get(&[p], Rat::ZERO).unwrap().is_some()
    });
    assert_eq!(found[0], found[1], "{pattern} on {at}: it matters which is first");
    found[0]
}

#[test]
fn what_matches() {
    for (pattern, at) in [
        ("/midi*/note_on", "/midi:my_keyboard:1/note_on"),
        ("/midi*/note_on", "/midi/note_on"),
        ("/midi*/*", "/midi:x/note_off"),
        ("/*b*d/x", "/abcbd/x"),
        ("/cue/dr?m", "/cue/drum"),
        ("/cue/[a-c]1", "/cue/b1"),
        ("/cue/[!a-c]1", "/cue/d1"),
        ("/cue/{kick,snare}", "/cue/snare"),
        ("/cue/{a,ab}c", "/cue/abc"),
        ("/cue/é*", "/cue/éa"),
    ] {
        assert!(hits(pattern, at), "{pattern} should match {at}");
    }
    for (pattern, at) in [
        ("/midi*/note_on", "/midi:x/note_off"),
        ("/midi*", "/midi:x/note_on"),
        ("/*/note_on", "/a/b/note_on"),
        ("/cue/dr?m", "/cue/drm"),
        ("/cue/[a-c]1", "/cue/d1"),
        ("/cue/[!a-c]1", "/cue/b1"),
        ("/cue/{kick,snare}", "/cue/kicksnare"),
        ("/cue/a.c*", "/cue/abc"),
    ] {
        assert!(!hits(pattern, at), "{pattern} shouldn't match {at}");
    }
}

/// None of these may panic, or take for ever.
#[test]
fn odd_patterns_are_harmless() {
    for p in ["/cue/[", "/cue/[]", "/cue/[!", "/cue/{", "/cue/{}", "/cue/{,}", "*", "?", "/*", "/cue/[z-a]", "/cue/[a-"] {
        hits(p, "/cue/abc");
    }
    assert!(!hits(&format!("/{}b", "*a".repeat(200)), &format!("/{}", "a".repeat(400))));
}

#[test]
fn a_waiting_thread_hears_an_address_nobody_had_heard_of() {
    let mut s = session();
    let p = s.pattern("/midi*/note_on");
    let t = turn(&mut s, 0);
    assert!(s.sync(&[p]).unwrap().is_none());
    let port = s.source("keyboard");
    let a = s.addr("/midi:keyboard/note_on");
    s.promise(port, r(1)).unwrap();
    s.writes(port, a).unwrap();
    s.deliver(port, a, r(2), 60).unwrap();
    s.promise(port, r(9)).unwrap();
    let woke = s.next(r(9)).unwrap().unwrap();
    let saw = woke.saw.unwrap();
    assert_eq!((woke.thread, saw.addr, saw.val), (t, a, 60));
}

#[test]
fn a_chord_from_two_keyboards_is_all_heard() {
    let mut s = session();
    let (a, b) = (s.addr("/midi:a/note_on"), s.addr("/midi:b/note_on"));
    let p = s.pattern("/midi*/note_on");
    turn(&mut s, 0);
    for (name, at, note) in [("a", a, 60), ("b", b, 61)] {
        let port = s.source(name);
        s.promise(port, r(1)).unwrap();
        s.writes(port, at).unwrap();
        s.deliver(port, at, r(2), note).unwrap();
        s.deliver(port, at, r(2), note + 10).unwrap();
        s.promise(port, r(9)).unwrap();
    }
    let heard = [(); 5].map(|_| s.current().and_then(|_| hear(&mut s, p, 5)));
    assert_eq!(heard, [Some(60), Some(70), Some(61), Some(71), None]);
}

/// A thread in a `sync` on a pattern waits for every source that might write something it matches, even where there is
/// nothing yet.
#[test]
fn a_pattern_waits_for_whoever_might_match_it() {
    for (says, held) in [
        ("/midi:keyboard/*", true),
        ("/midi:keyboard/note_*", true),
        ("/midi:keyboard/note_on", true),
        ("/midi:keyboard/note_off", false),
        ("/midi:keyboard/a/*", false),
        ("/m*/note_on", true),
        ("/osc:x/*", false),
    ] {
        for said_first in [true, false] {
            let mut s = session();
            let port = s.source("port");
            s.promise(port, r(1)).unwrap();
            let say = |s: &mut Sched<i32, ()>| {
                let w = s.pattern(says);
                s.writes(port, w).unwrap();
            };
            if said_first {
                say(&mut s);
            }
            let p = s.pattern("/midi*/note_on");
            turn(&mut s, 0);
            s.sync(&[p]).unwrap();
            if !said_first {
                say(&mut s);
            }
            let t = s.start(r(3), Priority::MEDIUM, ()).unwrap();
            let next = s.next(r(5)).unwrap().map(|w| w.thread);
            assert_eq!(next, if held { None } else { Some(t) }, "{says}, said first: {said_first}");
            if held {
                assert_eq!(s.waiting_for(), Some(port));
                s.promise(port, r(4)).unwrap();
                assert_eq!(s.next(r(5)).unwrap().unwrap().thread, t);
            }
        }
    }
}

#[test]
fn a_get_on_a_pattern_waits_for_whoever_might_match_it() {
    let mut s = session();
    let port = s.source("port");
    let w = s.pattern("/midi:keyboard/*");
    s.writes(port, w).unwrap();
    let p = s.pattern("/midi*/note_on");
    let t = turn(&mut s, 1);
    assert_eq!(s.get(&[p], Rat::ZERO).unwrap_err(), Refused::Wait);
    let a = s.addr("/midi:keyboard/note_on");
    s.deliver(port, a, r(1), 64).unwrap();
    s.promise(port, r(2)).unwrap();
    assert_eq!(s.next(r(2)).unwrap().unwrap().thread, t);
    assert_eq!(s.get(&[p], Rat::ZERO).unwrap().unwrap().val, 64);
}

#[test]
fn a_source_sends_what_its_pattern_covers_and_nothing_else() {
    let mut s = session();
    let port = s.source("port");
    let w = s.pattern("/midi:keyboard/*");
    s.writes(port, w).unwrap();
    let (yes, no) = (s.addr("/midi:keyboard/note_on"), s.addr("/midi:other/note_on"));
    assert_eq!(s.deliver(port, yes, r(1), 1), Ok(()));
    assert_eq!(s.deliver(port, no, r(1), 1), Err(Refused::NotYours));
    assert_eq!(s.deliver(port, w, r(1), 1), Err(Refused::Pattern));
}

#[test]
fn nobody_sets_a_pattern() {
    let mut s = session();
    let p = s.pattern("/cue/*");
    turn(&mut s, 0);
    assert_eq!(s.set(p, 1, Rat::ZERO), Err(Refused::Pattern));
}

/// A `live_loop`'s automatic cue at this very moment only counts if the thread was waiting for that loop already.
#[test]
fn a_live_loops_cue_through_a_pattern() {
    let mut s = session();
    let (cue, p) = (s.addr("/live_loop/met"), s.pattern("/live_loop/*"));
    let met = s.start(r(1), Priority::MEDIUM, ()).unwrap();
    let hears = s.start(r(1), Priority::LOW, ()).unwrap();
    assert_eq!(s.next(r(2)).unwrap().unwrap().thread, met);
    s.set(cue, 2, Rat::ZERO).unwrap();
    s.sleep_until(r(2)).unwrap();
    // it has only just got here, so it missed that one
    assert_eq!(s.next(r(2)).unwrap().unwrap().thread, hears);
    s.sync(&[p]).unwrap();
    assert!(s.next(r(2)).unwrap().is_none());
    assert_eq!(s.next(r(3)).unwrap().unwrap().thread, met);
    s.set(cue, 3, Rat::ZERO).unwrap();
    s.set(cue, 4, Rat::ZERO).unwrap();
    s.stop().unwrap();
    // it was waiting as this moment came, so it hears both
    assert_eq!(s.next(r(3)).unwrap().unwrap().saw.unwrap().val, 3);
    assert_eq!(hear(&mut s, p, 3), Some(4));
}

/// Killed in a `sync` on a pattern, it leaves nobody waiting.
#[test]
fn a_killed_thread_waits_for_nobody() {
    let mut s = session();
    let port = s.source("port");
    let (w, p) = (s.pattern("/midi:keyboard/*"), s.pattern("/midi*/note_on"));
    s.promise(port, r(1)).unwrap();
    s.writes(port, w).unwrap();
    let t = turn(&mut s, 0);
    s.sync(&[p, p]).unwrap();
    s.start(r(3), Priority::MEDIUM, ()).unwrap();
    assert!(s.next(r(5)).unwrap().is_none());
    s.kill(t).unwrap();
    assert!(s.next(r(5)).unwrap().is_some());
}

/// `set :ready?` is ordinary Ruby.
#[test]
fn an_address_can_be_spelled_like_a_pattern() {
    for name in ["/cue/ready?", "/cue/[x]", "/cue/{a,b}", "/cue/*"] {
        assert!(hits(name, name), "{name}");
    }
}

/// A `sync` that gives up after a time needs nothing new: another thread sleeps that long and then cues an address of its
/// own, and the `sync` is on that too. Of an entry and giving up at the same time, one from outside comes first.
#[test]
fn giving_up_after_a_time() {
    for (note_at, want) in [(3, "note"), (5, "note"), (6, "gave up")] {
        let mut s = session();
        let (note, enough) = (s.addr("/midi:keys/note_on"), s.addr("/enough/0"));
        let port = s.source("keys");
        s.promise(port, r(1)).unwrap();
        s.writes(port, note).unwrap();
        let t = turn(&mut s, 0);
        let timer = s.spawn(None, ()).unwrap();
        let p = s.pattern("/midi*/note_on");
        s.sync(&[p, enough]).unwrap();
        assert_eq!(s.next(r(1)).unwrap().unwrap().thread, timer);
        s.sleep_until(r(5)).unwrap();
        s.deliver(port, note, r(note_at), 60).unwrap();
        s.promise(port, r(9)).unwrap();
        let woke = loop {
            let w = s.next(r(9)).unwrap().unwrap();
            if w.thread == t {
                break w;
            }
            s.set(enough, 0, Rat::ZERO).unwrap();
            s.stop().unwrap();
        };
        assert_eq!(if woke.saw.unwrap().addr == note { "note" } else { "gave up" }, want, "a note at {note_at}");
        assert_eq!(s.thread(t).unwrap().time, r(note_at.min(5)));
    }
}
