// SPDX-License-Identifier: AGPL-3.0-or-later
//! The cases that started this, with real tempos and times.

use time_state::*;

/// What a thread does. `Get` notes what it found.
#[derive(Clone)]
enum Do {
    Sleep(f64),
    Bpm(f64),
    Set(i32),
    Get,
    /// Waits for the next change of `/x`.
    Sync,
    Play,
    Link(f64),
    LinkSync(f64),
    LinkBpm(f64),
    Thread(Vec<Do>),
}
use Do::*;

struct Run {
    s: Session<i32>,
    x: Addr,
    /// Turns the knob at `/x`.
    knob: Source,
    daw: Option<Source>,
    code: std::collections::BTreeMap<Tid, Vec<Do>>,
    got: Vec<Option<i32>>,
    heard: Vec<Rat>,
}

impl Run {
    /// At 120 bpm, sounds going out 50 ms ahead.
    fn new(threads: &[Vec<Do>]) -> Run {
        let mut s = Session::new(beat_lasts(120.0).unwrap(), Rat::new(1, 20), Window { time: Rat::from(10), ..Window::KEPT }, Limit::KEPT).unwrap();
        let x = s.addr("/x");
        let code = threads.iter().map(|t| (s.start(Rat::ZERO, Priority::MEDIUM).unwrap(), t.iter().rev().cloned().collect())).collect();
        let knob = s.source("knob");
        s.writes(knob, x).unwrap();
        Run { s, x, knob, daw: None, code, got: vec![], heard: vec![] }
    }

    /// Everything before `up_to`, once all that comes from outside for before then is in.
    fn run(mut self, up_to: Rat) -> Run {
        self.s.promise(self.knob, up_to).unwrap();
        if let Some(daw) = self.daw {
            self.s.promise(daw, up_to).unwrap();
        }
        self.go(up_to);
        assert!(self.s.sched().reached() >= up_to);
        self
    }

    /// As far as it can with what is promised.
    fn go(&mut self, up_to: Rat) {
        while let Some(turn) = self.s.next(up_to).unwrap() {
            loop {
                let next = self.code.get_mut(&turn.thread).unwrap().pop();
                match self.one(next.clone()) {
                    Ok(true) => break,
                    Ok(false) => {}
                    Err(Refused::Wait) => {
                        // it does that again once it can
                        self.code.get_mut(&turn.thread).unwrap().extend(next);
                        break;
                    }
                    Err(e) => panic!("{e:?}"),
                }
            }
        }
    }

    /// True when the thread's turn is over.
    fn one(&mut self, next: Option<Do>) -> Result<bool, Refused> {
        let r = |x: f64| Rat::from_f64(x).unwrap();
        match next {
            None => return self.s.stop().map(|_| true),
            Some(Sleep(b)) => return self.s.sleep(r(b)),
            Some(Link(bar)) => return self.s.link(r(bar), Rat::ZERO),
            Some(LinkSync(bar)) => return self.s.link_sync(r(bar), Rat::ZERO),
            Some(Sync) => return self.s.sync(&[self.x]).map(|e| e.is_none()),
            Some(LinkBpm(b)) => _ = self.s.set_link_tempo(beat_lasts(b).unwrap())?,
            Some(Bpm(b)) => self.s.use_bpm(beat_lasts(b).unwrap())?,
            Some(Set(v)) => self.s.set(self.x, v, Rat::ZERO)?,
            Some(Get) => {
                let found = self.s.get(&[self.x], Rat::ZERO)?.map(|e| e.val);
                self.got.push(found.map(|v| if let Value::Of(v) = v { v } else { panic!() }));
            }
            Some(Play) => {
                let at = self.s.heard()?;
                self.heard.push(at);
            }
            Some(Thread(b)) => {
                let child = self.s.spawn(None)?;
                self.code.insert(child, b.into_iter().rev().collect());
            }
        }
        Ok(false)
    }

    fn turn(&mut self, at: Rat, to: i32) -> Result<(), Refused> {
        self.s.deliver(self.knob, self.x, at, Value::Of(to))
    }

    /// Everything before `at`, and then the DAW says it is at `beat` just now, at `bpm`.
    fn daw(mut self, at: f64, beat: f64, bpm: f64) -> Run {
        let at = Rat::from_f64(at).unwrap();
        self = self.run(at);
        self.says(at, beat, bpm);
        self
    }

    /// Everything before `at`, and then the DAW says it started, on this beat at this tempo, or that it stopped.
    fn plays(mut self, at: f64, from: Option<(f64, f64)>) -> Run {
        let at = Rat::from_f64(at).unwrap();
        self = self.run(at);
        let line = from.map(|(b, bpm)| Line { at, beat: Rat::from_f64(b).unwrap(), per: beat_lasts(bpm).unwrap() });
        self.s.plays(self.daw.unwrap(), Timeline::LINK, at, line).unwrap();
        self
    }

    /// From `at` on, which must be how far it has been run.
    fn led_by_a_daw(&mut self, at: Rat) -> Source {
        let daw = self.s.source("daw");
        self.s.promise(daw, at).unwrap();
        for a in ["/link/tempo", "/link/bar", "/link/start", "/link/stop"] {
            let a = self.s.addr(a);
            self.s.writes(daw, a).unwrap();
        }
        *self.daw.insert(daw)
    }

    fn says(&mut self, at: Rat, beat: f64, bpm: f64) {
        let daw = self.daw.unwrap_or_else(|| self.led_by_a_daw(at));
        let line = Line { at, beat: Rat::from_f64(beat).unwrap(), per: beat_lasts(bpm).unwrap() };
        self.s.leads(daw, Timeline::LINK, at, line, Rat::new(1, 1000)).unwrap();
    }
}

/// `set` on beat 3.108, `get` on beat 3.118, and the DAW changes tempo on beat 3. Plugin 6.2 runs the `get` first
/// when it speeds up.
#[test]
fn a_daw_changing_tempo_swaps_nothing() {
    let code = [vec![Sleep(3.108), Set(1)], vec![Sleep(3.118), Get], vec![Sleep(4.0), Play]];
    let end = Rat::from(10);
    let steady = Run::new(&code).run(end);
    assert_eq!((steady.got, steady.heard), (vec![Some(1)], vec![Rat::new(41, 20)]));
    for bpm in [140.0, 180.0, 999.0, 100.0, 60.0, 130.7] {
        let r = Run::new(&code).daw(0.0, -0.1, 120.0).daw(1.55, 3.0, bpm).run(end);
        assert_eq!(r.got, [Some(1)], "to {bpm}");
        // beat 4 is where the DAW has it: one of its beats after beat 3. At 999 that is 60 ms, just after we can follow
        let daws = Rat::new(31, 20) + beat_lasts(bpm).unwrap();
        assert_eq!(r.heard, [daws], "to {bpm}");
    }
}

/// Added up as floats, ten of `sleep 0.1` end just before one `sleep 1`. Whichever of the two sets, the other's `get` is at the very
/// moment of the `set`: too early to see it, and not too late for a `sync` to hear it.
#[test]
fn threads_that_sleep_as_long_meet() {
    for (parts, each) in [(10, 0.1), (3, 1.0 / 3.0), (7, 1.0 / 7.0), (100, 0.01), (8, 0.125)] {
        for bpm in [None, Some(130.0), Some(97.3), Some(123.456)] {
            let own = bpm.map(Bpm);
            let one = || own.clone().into_iter().chain([Sleep(1.0)]);
            let many = || own.clone().into_iter().chain(vec![Sleep(each); parts]);
            let looks = [Get, Sync, Get];
            let sets_first = [one().chain([Set(1)]).collect(), many().chain(looks.clone()).collect()];
            let sets_last = [one().chain(looks).collect(), many().chain([Set(1)]).collect()];
            for code in [sets_first, sets_last] {
                let r = Run::new(&code).run(Rat::from(10));
                assert_eq!(r.got, [None, Some(1)], "{parts} sleeps of {each} at {bpm:?}");
            }
        }
    }
}

/// A `get` against a `set` from a thread that has only just started. At the same moment the `get` doesn't see it,
/// whichever thread comes first. A moment later it does.
#[test]
fn a_brand_new_thread_cant_race() {
    let writer = vec![Sleep(4.0), Thread(vec![Set(1)])];
    let reader = |b| vec![Sleep(b), Get];
    let got = |code: [Vec<Do>; 2]| Run::new(&code).run(Rat::from(10)).got;
    assert_eq!(got([writer.clone(), reader(4.0)]), [None]);
    assert_eq!(got([reader(4.0), writer.clone()]), [None]);
    assert_eq!(got([writer.clone(), reader(4.000001)]), [Some(1)]);
    assert_eq!(got([reader(4.000001), writer]), [Some(1)]);
}

/// The knob is turned at 0.3 s and 0.8 s. One thread plays when it hears that, one plays on the beat, one looks at the
/// knob at 0.25, 0.75 and 1.25. It is the same whenever the news gets here, and however the promises come.
#[test]
fn when_a_knob_change_turns_up_makes_no_difference() {
    let code = [vec![Sync, Play, Sync, Play], times(4, &[Play, Sleep(1.0)]), vec![Sleep(0.5), Get, Sleep(1.0), Get, Sleep(1.0), Get]];
    let ms = |t: i128| Rat::new(t, 1000);
    let turns = [(300, 1), (800, 2)];
    // how far the scheduler tries to get before each thing, in ms
    for tries in [0, 100, 500, 5000] {
        for promise_each in [1, 30, 100, 299, 300, 301, 5000] {
            let mut r = Run::new(&code);
            let mut left = turns.iter().peekable();
            let mut to = 0;
            while to < 5000 {
                r.go(ms(to + tries));
                to += promise_each;
                while let Some((t, v)) = left.next_if(|(t, _)| *t < to) {
                    // the scheduler has gone as far as it can already, and this is never refused
                    r.turn(ms(*t), *v).unwrap();
                }
                r.go(ms(to + tries));
                r.s.promise(r.knob, ms(to)).unwrap();
            }
            let r = r.run(Rat::from(10));
            assert_eq!(r.got, [None, Some(1), Some(2)], "{tries} {promise_each}");
            assert_eq!(secs(&r.heard), [0.05, 0.35, 0.55, 0.85, 1.05, 1.55], "{tries} {promise_each}");
        }
    }
}

/// Nothing is promised, and nobody looks at the knob until 5 s. Everything before that runs. Then everyone waits, and the
/// scheduler can say who for.
#[test]
fn nobody_waits_until_it_matters() {
    let code = [times(20, &[Play, Sleep(1.0)]), vec![Sleep(10.0), Get]];
    let mut r = Run::new(&code);
    r.go(Rat::from(100));
    assert_eq!((r.heard.len(), r.got.len()), (11, 0));
    assert_eq!((r.s.sched().waiting_for(), r.s.sched().reached()), (Some(r.knob), Rat::from(5)));
    // a change for long ago is still in time, since nobody has looked
    r.turn(Rat::ONE, 7).unwrap();
    r.go(Rat::from(100));
    assert_eq!(r.got.len(), 0, "a change isn't a promise");
    // up to 5 s isn't enough: there could be one at 5 s, and that comes first
    r.s.promise(r.knob, Rat::from(5)).unwrap();
    r.go(Rat::from(100));
    assert_eq!(r.got.len(), 0);
    r.s.promise(r.knob, Rat::new(5001, 1000)).unwrap();
    r.go(Rat::from(100));
    assert_eq!((r.heard.len(), r.got), (20, vec![Some(7)]));
    assert_eq!((r.s.sched().waiting_for(), r.s.sched().reached()), (None, Rat::from(100)));
}

/// A thread that is held can be stopped, and the others carry on.
#[test]
fn a_thread_can_die_while_it_waits_for_a_promise() {
    let mut r = Run::new(&[vec![Get], vec![Sync], times(3, &[Play, Sleep(1.0)])]);
    for stuck in [0, 1] {
        r.go(Rat::from(9));
        assert_eq!((r.heard.len(), r.s.sched().waiting_for()), (0, Some(r.knob)));
        assert_eq!(r.s.kill_under(&[stuck]).len(), 1);
    }
    r.go(Rat::from(9));
    assert_eq!((r.heard.len(), r.s.sched().waiting_for()), (3, None));
}

/// A source can't go back on what it promised, or write where it never said it would.
#[test]
fn a_broken_promise_is_refused() {
    let mut r = Run::new(&[vec![Sleep(1.0)]]).run(Rat::from(2));
    let late = Err(Refused::Promised { up_to: Rat::from(2) });
    assert_eq!(r.turn(Rat::new(199, 100), 1), late);
    assert_eq!(r.turn(Rat::from(2), 1), Ok(()));
    // a promise for less takes nothing back
    r.s.promise(r.knob, Rat::ONE).unwrap();
    assert_eq!(r.turn(Rat::new(199, 100), 1), late);
    let y = r.s.addr("/y");
    assert_eq!(r.s.deliver(r.knob, y, Rat::from(3), Value::Of(1)), Err(Refused::NotYours));
}

/// A MIDI port is plugged in partway through. What has been run didn't wait for it, so it can only write after that.
#[test]
fn a_source_can_join_later() {
    let mut r = Run::new(&[vec![Sleep(8.0), Get, Sleep(1.0), Get]]).run(Rat::from(2));
    let late = Err(Refused::Late { reached: Rat::from(2) });
    let port = r.s.source("port");
    assert_eq!(r.s.writes(port, r.x), late);
    r.s.promise(port, Rat::new(199, 100)).unwrap();
    assert_eq!(r.s.writes(port, r.x), late);
    r.s.promise(port, Rat::from(2)).unwrap();
    assert_eq!(r.s.writes(port, r.x), Ok(()));
    // from now on both are waited for
    r.s.promise(r.knob, Rat::from(9)).unwrap();
    r.go(Rat::from(9));
    assert_eq!((r.got.len(), r.s.sched().waiting_for()), (0, Some(port)));
    r.s.deliver(port, r.x, Rat::new(41, 10), Value::Of(5)).unwrap();
    r.s.promise(port, Rat::from(9)).unwrap();
    r.go(Rat::from(9));
    assert_eq!(r.got, [None, Some(5)]);
}

/// A thread is in a `sync` when the port joins. From then on the others wait for the port too, since it could wake that one.
#[test]
fn a_source_can_join_while_someone_waits() {
    let mut r = Run::new(&[vec![Sync, Play], times(8, &[Play, Sleep(1.0)])]).run(Rat::ONE);
    let port = r.s.source("port");
    r.s.promise(port, Rat::ONE).unwrap();
    r.s.writes(port, r.x).unwrap();
    r.s.promise(r.knob, Rat::from(9)).unwrap();
    r.go(Rat::from(9));
    assert_eq!((r.heard.len(), r.s.sched().waiting_for()), (2, Some(port)));
    r.s.deliver(port, r.x, Rat::new(6, 5), Value::Of(5)).unwrap();
    r.s.promise(port, Rat::new(13, 10)).unwrap();
    // it has woken, so nobody waits for the port any more
    r.go(Rat::from(9));
    assert_eq!(secs(&r.heard), [0.05, 0.55, 1.05, 1.25, 1.55, 2.05, 2.55, 3.05, 3.55]);
}

/// A `get` further back only needs what it looks at to be promised.
#[test]
fn looking_back_waits_for_less() {
    let mut s: Session<i32> = Session::new(Rat::ONE, Rat::ZERO, Window { time: Rat::from(10), ..Window::KEPT }, Limit::KEPT).unwrap();
    let (x, knob) = (s.addr("/x"), s.source("knob"));
    s.writes(knob, x).unwrap();
    s.start(Rat::from(8), Priority::MEDIUM).unwrap();
    s.next(Rat::from(9)).unwrap().unwrap();
    s.deliver(knob, x, Rat::from(2), Value::Of(1)).unwrap();
    s.promise(knob, Rat::from(3)).unwrap();
    assert_eq!(s.get(&[x], Rat::new(51, 10)).unwrap().map(|e| e.val), Some(Value::Of(1)));
    assert_eq!(s.get(&[x], Rat::from(5)), Err(Refused::Wait));
    assert_eq!(s.sched().waiting_for(), Some(knob));
    s.promise(knob, Rat::new(31, 10)).unwrap();
    s.next(Rat::from(9)).unwrap().unwrap();
    assert!(s.get(&[x], Rat::from(5)).is_ok());
}

/// The same from a thread's own code: it waits until the port has promised past now.
#[test]
fn a_thread_can_open_a_port() {
    let mut s: Session<i32> = Session::new(Rat::ONE, Rat::ZERO, Window { time: Rat::from(10), ..Window::KEPT }, Limit::KEPT).unwrap();
    let (x, port, t) = (s.addr("/x"), s.source("port"), s.start(Rat::from(3), Priority::MEDIUM).unwrap());
    assert_eq!(s.next(Rat::from(5)).unwrap().unwrap().thread, t);
    assert_eq!(s.writes(port, x), Err(Refused::Wait));
    for promised in [0, 3] {
        s.promise(port, Rat::from(promised)).unwrap();
        assert!(s.next(Rat::from(5)).unwrap().is_none());
        // it can't write there yet
        assert_eq!(s.deliver(port, x, Rat::from(4), Value::Of(1)), Err(Refused::NotYours));
    }
    s.promise(port, Rat::from(4)).unwrap();
    s.next(Rat::from(5)).unwrap().unwrap();
    assert_eq!((s.writes(port, x), s.get(&[x], Rat::ZERO)), (Ok(()), Ok(None)));
    assert_eq!(s.deliver(port, x, Rat::from(4), Value::Of(1)), Ok(()));
}

/// A thread with no parent can't start at or before the moment being run, or before what has been run.
#[test]
fn a_thread_cant_start_in_the_past() {
    let mut s: Session<i32> = Session::new(Rat::ONE, Rat::ZERO, Window { time: Rat::from(10), ..Window::KEPT }, Limit::KEPT).unwrap();
    let late = |t: i128| Err(Refused::Late { reached: Rat::from(t) });
    s.start(Rat::from(3), Priority::MEDIUM).unwrap();
    s.next(Rat::from(5)).unwrap().unwrap();
    assert_eq!(s.start(Rat::from(3), Priority::MEDIUM), late(3));
    s.stop().unwrap();
    // asking for less than has been run doesn't open the way again
    assert!(s.next(Rat::ONE).unwrap().is_none());
    assert_eq!(s.start(Rat::from(2), Priority::MEDIUM), late(3));
    assert!(s.next(Rat::from(5)).unwrap().is_none());
    assert_eq!(s.start(Rat::from(4), Priority::MEDIUM), late(5));
    assert!(s.start(Rat::from(5), Priority::MEDIUM).is_ok());
}

/// A DAW that says all it will ever say before anything runs, one that says it a word at a time, and one whose word only
/// gets here once everyone is waiting for it.
#[test]
fn when_a_daws_word_turns_up_makes_no_difference() {
    let code = [times(12, &[Play, Sleep(1.0)]), times(3, &[Sleep(0.25), Link(4.0), Play]), vec![Bpm(97.0), Sleep(2.0), Link(1.0), Play]];
    let words = [(0.0, 0.0, 120.0), (1.0, 33.5, 120.0), (1.2, 9.9, 140.0), (3.0, 14.1, 60.0)];
    let end = Rat::from(30);
    let turn_by_turn = words.iter().fold(Run::new(&code), |r, (at, beat, bpm)| r.daw(*at, *beat, *bpm)).run(end);
    let (mut first, mut waited) = (Run::new(&code), Run::new(&code));
    first.led_by_a_daw(Rat::ZERO);
    waited.led_by_a_daw(Rat::ZERO);
    for (at, beat, bpm) in words {
        let at = Rat::from_f64(at).unwrap();
        first.says(at, beat, bpm);
        waited.go(end);
        waited.says(at, beat, bpm);
    }
    for r in [first, waited] {
        assert_eq!(r.run(end).heard, turn_by_turn.heard);
    }
    assert_eq!(turn_by_turn.heard.len(), 16);
}

/// A thread's place is used again once it has stopped. Its old handle must not find the new thread.
#[test]
fn a_stopped_thread_is_gone() {
    let mut s: Session<i32> = Session::new(Rat::ONE, Rat::ONE, Window { time: Rat::ONE, ..Window::KEPT }, Limit::KEPT).unwrap();
    let old = s.start(Rat::ZERO, Priority::MEDIUM).unwrap();
    s.next(Rat::ONE).unwrap();
    s.stop().unwrap();
    let new = s.start(Rat::ONE, Priority::MEDIUM).unwrap();
    assert_ne!(old, new);
    assert!(s.sched().thread(old).is_none() && s.sched().thread(new).is_some());
}

#[test]
fn numbers_from_the_code() {
    let r = |x: f64| Rat::from_f64(x).unwrap();
    assert_eq!(r(0.1), Rat::new(1, 10));
    assert_eq!(r(1.0 / 3.0), Rat::new(1, 3));
    assert_eq!(r(-0.12332), Rat::new(-12332, 100_000));
    assert_eq!(r(0.0), Rat::ZERO);
    assert_eq!(r(1e-300), Rat::ZERO);
    assert_eq!(r(4096.5), Rat::new(8193, 2));
    assert!(Rat::from_f64(f64::NAN).is_none() && Rat::from_f64(f64::INFINITY).is_none());
    // too long to matter, but nothing breaks
    let far = r(1e300);
    assert!(far > r(1e18) && far + far >= far && r(-1e300) < r(-1e18));
    assert_eq!(beat_lasts(140.0), Some(Rat::new(3, 7)));
    assert_eq!((beat_lasts(0.0), beat_lasts(-1.0), beat_lasts(f64::NAN)), (None, None, None));
}

/// A long set with a DAW whose tempo never stops moving.
#[test]
fn a_very_long_list_of_tempos_can_be_dropped() {
    let line = Line { at: Rat::ZERO, beat: Rat::ZERO, per: Rat::ONE };
    let t = (0..1_000_000).fold(Tempo::default(), |t, _| t.with(line));
    let copy = t.clone();
    drop(t);
    assert_eq!(copy.lines().count(), 1_000_000);
}

/// Stop ends a run: its thread, and every thread that came from it, asleep or not. The other run carries on.
#[test]
fn stopping_a_run_leaves_the_others() {
    let run = |v| vec![Thread(vec![Sleep(1.0), Set(v), Sleep(1.0), Set(v)]), Sleep(1.5), Set(v)];
    let watch = vec![Sleep(2.5), Get];
    let r = Run::new(&[run(1), run(2), watch]).run(Rat::new(3, 10));
    let mut r = r;
    let gone: Vec<_> = r.s.kill_under(&[1]).iter().map(|t| t.path.to_vec()).collect();
    assert_eq!(gone, [vec![1], vec![1, 0]]);
    let r = r.run(Rat::from(10));
    assert_eq!(r.got, [Some(1)]);
    assert!(r.s.sched().store().entries().all(|e| e.val == Value::Of(1)), "the stopped run did nothing more");
    assert_eq!(r.s.sched().threads().count(), 0);
}

/// Calls that make no sense are refused.
#[test]
fn a_bad_call_is_refused() {
    let new = |per| Session::<i32>::new(per, Rat::ZERO, Window { time: Rat::ONE, ..Window::KEPT }, Limit::KEPT);
    assert_eq!(new(Rat::ZERO).err(), Some(Refused::BadNumber));
    let mut s = new(Rat::ONE).unwrap();
    let x = s.addr("/x");
    assert_eq!(s.set(x, 1, Rat::ZERO), Err(Refused::NoTurn));
    assert_eq!(s.sleep(Rat::ONE), Err(Refused::NoTurn));
    assert_eq!(s.stop().err(), Some(Refused::NoTurn));
    let t = s.start(Rat::ZERO, Priority::MEDIUM).unwrap();
    s.next(Rat::ONE).unwrap();
    assert_eq!(s.next(Rat::ONE).err(), Some(Refused::TurnTaken));
    assert_eq!(s.use_bpm(Rat::ZERO), Err(Refused::BadNumber));
    assert_eq!((s.link(Rat::ZERO, Rat::ZERO), s.link(-Rat::ONE, Rat::ZERO)), (Err(Refused::BadNumber), Err(Refused::BadNumber)));
    let daw = s.source("daw");
    let line = Line { at: Rat::ONE, beat: Rat::ONE, per: Rat::ONE };
    assert_eq!(s.leads(daw, Timeline::LINK, Rat::ONE, line, Rat::ZERO), Err(Refused::BadNumber));
    assert_eq!(s.leads(daw, Timeline::LINK, Rat::ONE, line, Rat::ONE), Err(Refused::NotYours));
    assert_eq!(s.get(&[x], Rat::from(2)), Err(Refused::TooFarBack));
    // it still has its turn, so the host can raise the error in the thread
    assert_eq!(s.set(x, 1, Rat::ZERO), Ok(()));
    assert!(s.kill(t).is_some() && s.kill(t).is_none());
    assert_eq!(s.sleep(Rat::ONE), Err(Refused::NoTurn));
}

/// Any call, in any order, with any number. Nothing panics, keys only go up, a refused call changes nothing, and nothing
/// from outside is refused if it keeps its promise.
#[test]
fn nothing_a_host_does_can_break_it() {
    let mut seed = 1u64;
    let mut rnd = move |n: u64| {
        seed ^= seed << 13;
        seed ^= seed >> 7;
        seed ^= seed << 17;
        seed % n
    };
    let odd = [0.0, -1.0, 0.1, 1.0 / 3.0, 1e300, -1e300, 1e-9, 5e-324, 130.7, 59.94, 1e12, 4e9];
    let (mut refused, mut turns, mut killed, mut seen, mut waits, mut late) = (0, 0, 0, 0, 0, 0);
    for _ in 0..200 {
        let mut s: Session<i32> = Session::new(beat_lasts(120.0).unwrap(), Rat::new(1, 20), Window { time: Rat::from(4), ..Window::KEPT }, Limit::KEPT).unwrap();
        let addrs = ["/x", "/y", "/link/tempo", "/warp", "/link/bar", "/link/start", "/link/stop"].map(|n| s.addr(n));
        let mut all = vec![];
        let mut last: Option<Key> = None;
        // each has said where it writes, or some of it
        let sources = ["a", "b", "c"].map(|n| s.source(n));
        let mut promised = [Rat::ZERO; 3];
        for (from, a) in [(0, 2), (0, 4), (0, 5), (0, 6), (1, 0), (2, 0), (2, 1)] {
            s.writes(sources[from], addrs[a]).unwrap();
        }
        let mut again = false;
        for _ in 0..5000 {
            let mut num = || match rnd(4) {
                0 => Rat::from_f64(odd[rnd(12) as usize]).unwrap(),
                1 => Rat::from_f64(rnd(1000) as f64 / 7.0).unwrap(),
                _ => Rat::from_f64(rnd(16) as f64 / 8.0).unwrap(),
            };
            let (a, b) = (num(), num());
            let (addr, what, from) = (addrs[rnd(7) as usize], rnd(36), rnd(3) as usize);
            let to = s.sched().reached() + Rat::from_f64(rnd(8) as f64 / 4.0).unwrap();
            let was = (s.sched().next_due(), s.sched().reached(), s.sched().current(), s.sched().threads().count());
            let r = match what {
                0 if all.len() < 400 => s.start(s.sched().reached().max(a), Priority::MEDIUM).map(|t| all.push(t)),
                1 if all.len() < 400 => s.spawn(None).map(|t| all.push(t)),
                2 => s.stop().map(|_| ()),
                3 if !all.is_empty() => {
                    let t = all.swap_remove(rnd(all.len() as u64) as usize);
                    killed += s.kill(t).is_some() as u32;
                    continue;
                }
                4 => s.set(addr, 1, a),
                5 => s.get(&[addr, addrs[0]], a).map(|e| seen += e.is_some() as u32),
                6 => s.sync(&[addr, addr, addrs[1]]).map(|_| ()),
                7 | 8 => s.sleep(a).map(|_| ()),
                9 => s.use_bpm(a),
                10 => s.use_link(),
                11 => s.use_real_time(),
                12 => s.set_link_tempo(a).map(|_| ()),
                17 => s.link(a, b).map(|_| ()),
                24 | 25 => s.link_sync(a, b).map(|_| ()),
                26 => s.plays(sources[from], Timeline::LINK, to, (b > a).then_some(Line { at: to, beat: a, per: Rat::ONE })),
                13 => s.heard().map(|_| ()),
                14 | 18 => {
                    // for any time it hasn't promised, even one that was run long ago
                    let to = if what == 14 { promised[from] } else { to };
                    let r = s.deliver(sources[from], addr, to, Value::Warp(a));
                    late += (r.is_ok() && to < s.sched().reached()) as u32;
                    assert!(matches!(r, Ok(()) | Err(Refused::NotYours)) || to < promised[from], "{r:?}");
                    r
                }
                15 => s.leads(sources[from], Timeline::LINK, to, Line { at: to, beat: a, per: b }, Rat::new(1, 1000)),
                19..=22 => {
                    promised[from] = promised[from].max(to);
                    s.promise(sources[from], to)
                }
                23 if rnd(20) == 0 => s.writes(sources[from], addr),
                16 => {
                    s.trim();
                    Ok(())
                }
                _ => s.next(to).map(|w| {
                    if let Some(w) = w {
                        turns += 1;
                        let k = s.sched().thread(w.thread).unwrap().key();
                        let up = last.as_ref().is_none_or(|l| *l < k || again && *l == k);
                        assert!(up, "{last:?} then {k:?}");
                        (last, again) = (Some(k), false);
                    }
                }),
            };
            if r == Err(Refused::Wait) {
                // its turn is over, it is next, and it must do that again
                (waits, again) = (waits + 1, true);
                assert_eq!((s.sched().current(), s.sched().threads().count()), (None, was.3));
                assert!(s.sched().waiting_for().is_some() && s.next(to).unwrap().is_none());
            } else if r.is_err() {
                refused += 1;
                let now = (s.sched().next_due(), s.sched().reached(), s.sched().current(), s.sched().threads().count());
                assert_eq!(was, now, "{r:?}");
            }
        }
    }
    let all = format!("{turns} turns, {refused} refused, {killed} killed, {seen} found, {waits} waits, {late} late");
    println!("{all}");
    assert!(turns > 20_000 && refused > 20_000 && killed > 1_000 && seen > 1_000 && waits > 1_000 && late > 1_000, "{all}");
}

/// A DAW's tempo with numbers that never come out even, changing again before we have caught up with the last one. A
/// later beat is never heard before an earlier one, and a later time is never an earlier beat, but for a picosecond: only
/// numbers too big to keep are rounded, so one can be rounded up past its neighbour. We end on the DAW's line.
#[test]
fn rounding_never_turns_time_back() {
    let mut seed = 7u64;
    let mut rnd = move || {
        seed ^= seed << 13;
        seed ^= seed >> 7;
        seed ^= seed << 17;
        (seed >> 11) as f64 / (1u64 << 53) as f64
    };
    let r = |x: f64| Rat::from_f64(x).unwrap();
    let pico = Rat::new(1, 1_000_000_000_000);
    for case in 0..300 {
        let first = Line { at: Rat::ZERO, beat: Rat::ZERO, per: beat_lasts(20.0 + 500.0 * rnd()).unwrap() };
        let (mut tempo, mut shift, mut from, mut daw) = (Tempo::default(), None, Rat::ZERO, first);
        for _ in 0..12 {
            from = from + r(if rnd() < 0.3 { 0.0004 * rnd() } else { 3.0 * rnd() });
            let at = from - r(0.05 * rnd());
            let beat = daw.beat + Rat::slope(at, daw.at, daw.per, Rat::ZERO, Limit::KEPT);
            // a slip, a jump, or neither
            let out = [0.0, 0.0, 0.05 * rnd() - 0.025, 100.0 * rnd()][(4.0 * rnd()) as usize];
            let per = if rnd() < 0.3 { daw.per } else { beat_lasts(20.0 + 500.0 * rnd()).unwrap() };
            daw = Line { at, beat: beat + r(out), per };
            let (t, s) = tempo.heed(&first, shift, from, daw, Rat::new(1, if rnd() < 0.3 { 1_000_000 } else { 1000 }));
            (tempo, shift) = (t.unwrap_or(tempo), Some(s));
        }
        let shift = shift.unwrap();
        let (mut beats, mut times) = (vec![], vec![]);
        for l in tempo.lines() {
            for by in [-Rat::ONE, -pico - pico, -pico, Rat::ZERO, pico, pico + pico, Rat::ONE] {
                beats.push(l.beat + by);
                times.push(l.at + by);
            }
        }
        beats.sort();
        times.sort();
        for w in beats.windows(2) {
            let (a, b) = (tempo.time_at(&first, w[0], Limit::KEPT), tempo.time_at(&first, w[1], Limit::KEPT));
            assert!(a <= b + pico, "case {case}: beat {:?} at {a:?}, then {:?} at {b:?}", w[0], w[1]);
        }
        for w in times.windows(2) {
            let (a, b) = (tempo.beat_at(&first, w[0], Limit::KEPT), tempo.beat_at(&first, w[1], Limit::KEPT));
            assert!(a <= b + pico, "case {case}: at {:?} beat {a:?}, then at {:?} {b:?}", w[0], w[1]);
        }
        // our beat and the shift are the DAW's beat
        let later = daw.beat + Rat::from(100);
        let off = tempo.time_at(&first, later - shift, Limit::KEPT) - Rat::along(daw.at, later, daw.beat, daw.per, Limit::KEPT);
        assert!(off.max(-off) < Rat::new(1, 1000), "case {case}: {off:?} from the DAW");
    }
}

fn times(n: usize, code: &[Do]) -> Vec<Do> {
    code.iter().cloned().cycle().take(n * code.len()).collect()
}

fn secs(all: &[Rat]) -> Vec<f64> {
    all.iter().map(|t| (t.to_f64() * 1e6).round() / 1e6).collect()
}

/// `link; play; sleep 4` plays every bar. In the plugin it once waited a bar too many now and then, at tempos like these.
#[test]
fn link_never_skips_a_bar() {
    for bpm in [120.0, 137.0, 93.7, 174.0, 130.7, 59.94] {
        // the DAW starts partway through a bar, at a place that isn't even
        for start in [0.0, 0.1, 7.3333333, 1234.5678] {
            let bar = 240.0 / bpm;
            let r = Run::new(&[times(50, &[Link(4.0), Play, Sleep(4.0)])]).daw(0.0, start, bpm).run(Rat::from(300));
            let heard: Vec<f64> = r.heard.iter().map(|t| t.to_f64()).collect();
            assert_eq!(heard.len(), 50);
            let daws = |t: f64| (start + t * bpm / 60.0) / 4.0;
            assert!((daws(heard[0]) - daws(heard[0]).round()).abs() < 1e-6, "{bpm} from {start}: {}", daws(heard[0]));
            for w in heard.windows(2) {
                assert!((w[1] - w[0] - bar).abs() < 1e-6, "{bpm} from {start}: {w:?}");
            }
        }
    }
}

/// The DAW goes round and round one bar. Where it says it is comes as a decimal, never quite the start of the bar. `link`
/// still plays every bar: being a hair past a bar line isn't having missed it.
#[test]
fn link_plays_every_time_round_a_loop() {
    let mut r = Run::new(&[times(40, &[Link(4.0), Play, Sleep(4.0)])]);
    for i in 0..30 {
        r = r.daw(2.0 * i as f64, [0.0, 0.00004, -0.00003, 0.00001, -0.00004][i % 5], 120.0);
    }
    let heard = secs(&r.heard);
    assert_eq!(heard.len(), 29);
    for (i, t) in heard.iter().enumerate() {
        assert!((t - 2.0 * (i + 1) as f64).abs() < 1e-4, "time {} round is at {t}", i + 1);
    }
}

/// At 120 a loop plays every half a second. The DAW's playhead jumps, twice, and the loop goes on. A `link` that was
/// waiting through it gets the bar line of the last place the DAW went.
#[test]
fn a_jumping_playhead_moves_only_link() {
    let band = [times(12, &[Play, Sleep(1.0)]), vec![Sleep(0.25), Link(4.0), Play]];
    let steady = Run::new(&band[..1]).run(Rat::from(20));
    let r = Run::new(&band).daw(0.0, 0.0, 120.0).daw(1.0, 33.5, 120.0).daw(1.2, 9.9, 120.0).run(Rat::from(20));
    // beat 9.9 at 1.2 s, so beat 12 at 2.25
    let (link, others): (Vec<f64>, Vec<f64>) = secs(&r.heard).iter().partition(|t| **t == 2.25);
    assert_eq!((link.len(), others), (1, secs(&steady.heard)));
}

/// At 120, a DAW that is stopped, and starts on a bar line at 3.3 s. The session hears of it as it
/// happens, and the first note still goes out for that moment. The rest are on the DAW's beats. `link` would have waited for the next bar.
#[test]
fn link_sync_starts_with_the_daw() {
    let code = [vec![LinkSync(4.0), Play, Sleep(1.0), Play, Sleep(1.0), Play]];
    let stopped = || Run::new(&code).daw(0.0, 8.0, 120.0).plays(0.0, None);
    assert!(stopped().run(Rat::from(9)).heard.is_empty());
    let r = stopped().daw(3.3, 8.0, 120.0).plays(3.3, Some((8.0, 120.0))).run(Rat::from(9));
    assert_eq!(secs(&r.heard), [3.3, 3.8, 4.3]);
    // a new tempo at that moment too, slower or faster: it is still that bar line. Up to a schedule-ahead from now beats
    // are heard by the old tempo, so the first note is that far out at most
    for (bpm, first, beat) in [(60.0, 3.325, 1.0), (180.0, 3.275, 1.0 / 3.0)] {
        let r = stopped().daw(3.3, 8.0, bpm).plays(3.3, Some((8.0, bpm))).run(Rat::from(9));
        assert_eq!(secs(&r.heard[..1]), [first]);
        let on = 3.3 + beat;
        assert!((r.heard[1].to_f64() - on).abs() < 0.002, "{bpm}: {:?}", secs(&r.heard));
    }
}

/// It starts a beat into a bar, stops, and starts again further on.
#[test]
fn link_sync_waits_again_if_the_daw_stops() {
    let r = Run::new(&[vec![LinkSync(4.0), Play]]).daw(0.0, 0.0, 120.0).plays(0.0, None);
    let r = r.daw(1.0, 9.0, 120.0).plays(1.0, Some((9.0, 120.0))).plays(2.0, None);
    let r = r.daw(5.0, 11.0, 120.0).plays(5.0, Some((11.0, 120.0)));
    assert_eq!(secs(&r.run(Rat::from(20)).heard), [5.5]);
}

/// With a DAW that is playing already, or that never says, or with none.
#[test]
fn link_sync_is_link_otherwise() {
    let ways = [LinkSync(4.0), Link(4.0)].map(|l| {
        let code = [vec![Sleep(0.5), l, Play]];
        let new = || Run::new(&code);
        [new(), new().daw(0.0, 1.3, 120.0), new().daw(0.0, 1.3, 120.0).plays(0.0, Some((1.3, 120.0)))]
            .map(|r| secs(&r.run(Rat::from(9)).heard))
    });
    assert_eq!(ways[0], ways[1]);
    assert_eq!(ways[0][1], ways[0][2]);
}

/// Where the DAW started is told by where it is, so it must have said that.
#[test]
fn a_daw_that_starts_says_where_it_is_first() {
    let mut r = Run::new(&[vec![]]);
    let daw = r.led_by_a_daw(Rat::ZERO);
    let line = Line { at: Rat::ONE, beat: Rat::ZERO, per: Rat::ONE };
    assert_eq!(r.s.plays(r.knob, Timeline::LINK, Rat::ONE, None), Err(Refused::NotYours));
    assert_eq!(r.s.plays(daw, Timeline::LINK, Rat::ONE, Some(line)), Err(Refused::TooSoon));
    assert_eq!(r.s.plays(daw, Timeline::LINK, Rat::ONE, None), Ok(()));
}

/// While a DAW sets the tempo `set_link_bpm!` does nothing. With no DAW it works.
#[test]
fn a_daws_tempo_is_the_daws() {
    let code = [vec![LinkBpm(60.0), Sleep(2.0), Play]];
    assert_eq!(secs(&Run::new(&code).daw(0.0, 0.0, 120.0).run(Rat::from(9)).heard), [1.05]);
    // from a schedule-ahead on, so all of it
    assert_eq!(secs(&Run::new(&code).run(Rat::from(9)).heard), [2.05]);
}

/// Until a DAW has said something, code can set the tempo, and what the DAW's first word comes to depends on that. So
/// everything before it must have been run. After that it can say things for any time it likes.
#[test]
fn a_daws_first_word_waits_for_the_code() {
    let mut r = Run::new(&[vec![Sleep(1.0), LinkBpm(60.0)]]);
    let daw = r.led_by_a_daw(Rat::ZERO);
    let line = Line { at: Rat::ONE, beat: Rat::ZERO, per: Rat::ONE };
    assert_eq!(r.s.leads(daw, Timeline::LINK, Rat::ONE, line, Rat::new(1, 1000)), Err(Refused::TooSoon));
    let mut r = r.run(Rat::ONE);
    assert_eq!(r.s.leads(daw, Timeline::LINK, Rat::ONE, line, Rat::new(1, 1000)), Ok(()));
    assert_eq!(r.s.leads(daw, Timeline::LINK, Rat::from(9), line, Rat::new(1, 1000)), Ok(()));
}

/// The DAW's tempo goes from 120 to 180 over four seconds and it says where it is once a block, by when it has moved on
/// a little further than the last tempo makes it. Those slips are followed: at the end we are on its beat.
#[test]
fn after_a_ramp_we_are_on_the_daws_beat() {
    let beat = |t: f64| if t < 4.0 { 2.0 * t + 0.125 * t * t } else { 10.0 + 3.0 * (t - 4.0) };
    let mut r = Run::new(&[times(40, &[Sleep(1.0), Play])]);
    let block = 2048.0 / 48000.0;
    for i in 0..100 {
        let t = i as f64 * block;
        // the session's beat 0 is heard at 0.05
        r = r.daw(0.05 + t, beat(t), 120.0 + 15.0 * t.min(4.0));
    }
    let r = r.run(Rat::from(30));
    for (i, t) in r.heard.iter().enumerate().skip(14) {
        let off = beat(t.to_f64() - 0.05) - (i + 1) as f64;
        assert!(off.abs() < 1e-6, "beat {} is {off} out", i + 1);
    }
}
