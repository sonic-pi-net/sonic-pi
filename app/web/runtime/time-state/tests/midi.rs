// SPDX-License-Identifier: AGPL-3.0-or-later
//! Threads on a MIDI clock: `use_bpm :midi` is `meet`, and `midi_sync` is `meet_sync`.

use time_state::*;

fn at(hundredths: i128) -> Rat {
    Rat::new(hundredths, 100)
}
const FOUR: i128 = 400;

/// What a loop does: joins, then plays and sleeps.
#[derive(Clone, Copy)]
enum Do {
    Meet(usize),
    MeetSync(usize),
    Follow(usize),
    Play,
    Sleep(i128),
}
use Do::*;

/// A session with two MIDI clocks. The default BPM is 60, and sounds go out 50 ms ahead.
struct Midi {
    s: Session<i32>,
    clocks: [Timeline; 2],
    from: [Source; 2],
}

impl Midi {
    fn new(rejoins: bool) -> Midi {
        Midi::with(rejoins, 5)
    }

    fn with(rejoins: bool, ahead: i128) -> Midi {
        let s = Session::new(Rat::ONE, at(ahead), Window::KEPT, Limit::KEPT).unwrap();
        let mut s = if rejoins { s.rejoining() } else { s };
        let clocks = [s.timeline("Digitakt"), s.timeline("TR-8S")];
        let from = [s.source("Digitakt"), s.source("TR-8S")];
        for i in 0..2 {
            s.tells(from[i], clocks[i]).unwrap();
        }
        Midi { s, clocks, from }
    }

    /// Clock `i` is at `beat` at `time`, at `bpm`.
    fn says(&mut self, i: usize, time: i128, beat: i128, bpm: i128) -> Line {
        let line = Line { at: at(time), beat: at(beat), per: Rat::new(60, bpm) };
        self.s.leads(self.from[i], self.clocks[i], at(time), line, Rat::new(1, 1000)).unwrap();
        line
    }

    /// Someone presses play on it, at beat 0.
    fn starts(&mut self, i: usize, time: i128, bpm: i128) {
        let line = self.says(i, time, 0, bpm);
        self.s.plays(self.from[i], self.clocks[i], at(time), Some(line)).unwrap();
    }

    /// Nothing more will come from outside for before `time`.
    fn promise(&mut self, time: i128) {
        for f in self.from {
            self.s.promise(f, at(time)).unwrap();
        }
    }
}

struct Loop {
    todo: Vec<Do>,
    next: usize,
    heard: Vec<Rat>,
}

/// Runs each loop to `end`. The host does an instruction again when it has to wait.
fn run(m: &mut Midi, loops: &mut [(Tid, Loop)], end: i128) {
    while let Some(turn) = m.s.next(at(end)).unwrap() {
        let l = &mut loops.iter_mut().find(|l| l.0 == turn.thread).unwrap().1;
        loop {
            let Some(what) = l.todo.get(l.next).copied() else {
                m.s.stop().unwrap();
                break;
            };
            let done = match what {
                Meet(c) => m.s.meet(m.clocks[c], at(FOUR), Rat::ZERO),
                MeetSync(c) => m.s.meet_sync(m.clocks[c], at(FOUR), Rat::ZERO),
                Follow(c) => m.s.follow(m.clocks[c]).map(|_| false),
                Play => m.s.heard().map(|t| {
                    l.heard.push(t);
                    false
                }),
                Sleep(b) => m.s.sleep(at(b)),
            };
            match done {
                Err(Refused::Wait) => break,
                done => {
                    l.next += 1;
                    if done.unwrap() {
                        break;
                    }
                }
            }
        }
    }
}

fn begin(m: &mut Midi, code: &[Vec<Do>]) -> Vec<(Tid, Loop)> {
    code.iter()
        .map(|c| (m.s.start(Rat::ZERO, Priority::default()).unwrap(), Loop { todo: c.clone(), next: 0, heard: vec![] }))
        .collect()
}

fn heard(loops: &[(Tid, Loop)]) -> Vec<Vec<f64>> {
    let secs = |t: &Rat| (t.num() as f64 / t.den() as f64 * 1000.0).round() / 1000.0;
    loops.iter().map(|l| l.1.heard.iter().map(secs).collect()).collect()
}

fn beats(first: Do, sleep: i128, n: usize) -> Vec<Do> {
    [first].into_iter().chain([Play, Sleep(sleep)].repeat(n)).collect()
}

/// `use_bpm :midi` joins on the clock's bar line, at its tempo.
#[test]
fn it_joins_on_the_bar() {
    let mut m = Midi::new(false);
    m.says(0, 0, 100, 120);
    m.promise(1000);
    let mut l = begin(&mut m, &[beats(Meet(0), 100, 3)]);
    run(&mut m, &mut l, 1000);
    // beat 1 is at 0, so beat 4 is a second and a half later
    assert_eq!(heard(&l), [[1.5, 2.0, 2.5]]);
}

/// Two clocks and Link, all at once.
#[test]
fn each_goes_by_its_own() {
    let mut m = Midi::new(false);
    m.says(0, 0, 0, 120);
    m.says(1, 0, 0, 100);
    m.promise(2000);
    let link = [Play, Sleep(100)].repeat(3);
    let mut l = begin(&mut m, &[beats(Follow(0), 100, 3), beats(Follow(1), 100, 3), link]);
    run(&mut m, &mut l, 2000);
    let gaps = |l: &[f64]| [l[1] - l[0], l[2] - l[1]].map(|g| (g * 1000.0).round() / 1000.0);
    let got = heard(&l);
    assert_eq!([gaps(&got[0]), gaps(&got[1]), gaps(&got[2])], [[0.5, 0.5], [0.6, 0.6], [1.0, 1.0]]);
}

/// The clock starts again at 2.3 seconds, partway through a bar.
fn started_again(rejoins: bool) -> Vec<Vec<f64>> {
    let mut m = Midi::new(rejoins);
    m.says(0, 0, 0, 120);
    m.promise(230);
    let mut l = begin(&mut m, &[beats(Follow(0), 100, 8), beats(Follow(0), 200, 4), beats(Meet(0), 400, 3)]);
    run(&mut m, &mut l, 230);
    m.starts(0, 230, 120);
    m.promise(2000);
    run(&mut m, &mut l, 2000);
    heard(&l)
}

/// As it is: they keep their beat.
#[test]
fn they_stay_on_the_beat() {
    let got = started_again(false);
    assert_eq!(got[0], [0.05, 0.55, 1.05, 1.55, 2.05, 2.55, 3.05, 3.55]);
    assert_eq!(got[1], [0.05, 1.05, 2.05, 3.05]);
    assert_eq!(got[2], [2.0, 4.0, 6.0]);
}

/// With the switch: whatever each was in the middle of, all three are on the clock's bar 1 together. They hear of the start
/// as it happens, and that note goes out for that moment.
#[test]
fn or_they_go_on_from_the_new_bar_line() {
    let got = started_again(true);
    assert_eq!(got[0], [0.05, 0.55, 1.05, 1.55, 2.05, 2.3, 2.8, 3.3]);
    assert_eq!(got[1], [0.05, 1.05, 2.05, 2.3]);
    assert_eq!(got[2], [2.0, 2.3, 4.3]);
}

/// With as much schedule-ahead as the desktop has, half a second, the note for 2.5 has gone out before the clock starts
/// again at 2.3. Bar 1's note is still for 2.3, and the next is a beat later.
#[test]
fn a_long_schedule_ahead_moves_no_note() {
    let mut m = Midi::with(true, 50);
    m.says(0, 0, 0, 120);
    m.promise(230);
    let mut l = begin(&mut m, &[beats(Follow(0), 100, 8)]);
    run(&mut m, &mut l, 230);
    m.starts(0, 230, 120);
    m.promise(2000);
    run(&mut m, &mut l, 2000);
    assert_eq!(heard(&l), [[0.5, 1.0, 1.5, 2.0, 2.5, 2.3, 2.8, 3.3]]);
}

/// Its next beat is at the very moment that it starts again. There is one note there and not two.
#[test]
fn it_starts_again_as_they_wake() {
    let mut m = Midi::new(true);
    m.says(0, 0, 0, 120);
    m.promise(100);
    let mut l = begin(&mut m, &[beats(Follow(0), 100, 5)]);
    run(&mut m, &mut l, 100);
    m.starts(0, 100, 120);
    m.promise(1000);
    run(&mut m, &mut l, 1000);
    assert_eq!(heard(&l), [[0.05, 0.55, 1.0, 1.5, 2.0]]);
}

/// The other clock starting is nothing to them, and nor is Link's DAW.
#[test]
fn only_their_own_clock_matters() {
    let run_with = |other: bool| {
        let mut m = Midi::new(true);
        m.says(0, 0, 0, 120);
        m.promise(230);
        let mut l = begin(&mut m, &[beats(Follow(0), 100, 8), [Play, Sleep(100)].repeat(6)]);
        run(&mut m, &mut l, 230);
        if other {
            m.starts(1, 230, 133);
        }
        m.promise(2000);
        run(&mut m, &mut l, 2000);
        heard(&l)
    };
    assert_eq!(run_with(true), run_with(false));
}

/// `midi_sync` waits for someone to press play.
#[test]
fn midi_sync_waits_for_play() {
    let mut m = Midi::new(false);
    m.says(0, 0, 0, 120);
    m.s.plays(m.from[0], m.clocks[0], Rat::ZERO, None).unwrap();
    m.promise(300);
    let mut l = begin(&mut m, &[beats(MeetSync(0), 100, 3)]);
    run(&mut m, &mut l, 300);
    assert_eq!(heard(&l), [Vec::<f64>::new()]);
    m.starts(0, 300, 120);
    m.promise(1000);
    run(&mut m, &mut l, 1000);
    assert_eq!(heard(&l), [[3.0, 3.5, 4.0]]);
}

/// However late the clock's promises come, and in whatever pieces, it is the same session.
#[test]
fn promises_in_any_pieces_change_nothing() {
    for rejoins in [false, true] {
        let whole = started_again(rejoins);
        for step in [1, 7, 30, 100] {
            let mut m = Midi::new(rejoins);
            m.says(0, 0, 0, 120);
            let mut l = begin(&mut m, &[beats(Follow(0), 100, 8), beats(Follow(0), 200, 4), beats(Meet(0), 400, 3)]);
            for t in 0..=2000 {
                if t == 230 {
                    m.promise(230);
                    m.starts(0, 230, 120);
                }
                if t % step == 0 {
                    m.promise(t);
                    run(&mut m, &mut l, 2000);
                }
            }
            assert_eq!(heard(&l), whole, "every {step}");
        }
    }
}

/// Its tempo and its start can come from two places. A thread waits until it is sure of both.
#[test]
fn a_start_from_somewhere_else() {
    // as it wakes, or while it sleeps, when the news of a tempo wakes it
    let run_with = |time: i128, bpm: i128, late: bool| {
        let mut s: Session<i32> = Session::new(Rat::ONE, at(5), Window::KEPT, Limit::KEPT).unwrap().rejoining();
        let clocks = [s.timeline("Digitakt"), s.timeline("TR-8S")];
        let from = [s.source("tempo"), s.source("buttons")];
        for (i, what) in [(0, "tempo"), (0, "bar"), (1, "start"), (1, "stop")] {
            let a = s.addr(&format!("/clock/Digitakt/{what}"));
            s.writes(from[i], a).unwrap();
        }
        let mut m = Midi { s, clocks, from };
        m.says(0, 0, 0, 120);
        m.promise(100);
        let mut l = begin(&mut m, &[beats(Follow(0), 100, 5)]);
        run(&mut m, &mut l, 100);
        let line = m.says(0, time, 0, bpm);
        m.s.promise(m.from[0], at(1000)).unwrap();
        if late {
            run(&mut m, &mut l, 1000);
        }
        m.s.plays(m.from[1], m.clocks[0], at(time), Some(line)).unwrap();
        m.promise(1000);
        run(&mut m, &mut l, 1000);
        heard(&l)
    };
    assert_eq!(run_with(100, 120, false), [[0.05, 0.55, 1.0, 1.5, 2.0]]);
    assert_eq!(run_with(100, 120, true), run_with(100, 120, false));
    // it starts at 1.2, but until 1.25 beats are heard by the old tempo
    assert_eq!(run_with(120, 100, false), [[0.05, 0.55, 1.05, 1.208, 1.8]]);
    assert_eq!(run_with(120, 100, true), run_with(120, 100, false));
}

/// `sync_bpm`, or any thread started by one on a clock: it goes by the same clock.
#[test]
fn a_new_thread_is_on_it_too() {
    let mut m = Midi::new(false);
    m.says(0, 0, 0, 90);
    m.promise(1000);
    let t = m.s.start(Rat::ZERO, Priority::default()).unwrap();
    m.s.next(at(1000)).unwrap().unwrap();
    m.s.follow(m.clocks[0]).unwrap();
    let child = m.s.spawn(None).unwrap();
    let on = |t| m.s.sched().thread(t).unwrap().own;
    assert_eq!((on(child).on, on(child).own), (on(t).on, None));
    assert_eq!(on(child).on, m.clocks[0]);
    assert_eq!(m.s.timeline("Digitakt"), m.clocks[0]);
}
