// SPDX-License-Identifier: AGPL-3.0-or-later
//! A session: the scheduler, with beats. A thread on Link knows only its beat. Its time is always looked up in the
//! tempo entry, never kept, so a tempo change has nothing to correct (decision D18). A sleep on Link waits for its
//! beat's time or for a change of tempo, whichever is first, and after a change it looks again. The same goes for a MIDI clock:
//! see `Timeline`.

use crate::data::{Data, Plain};
use crate::guard::Ask;
use crate::key::Priority;
use crate::rat::{Limit, Rat};
use crate::sched::{Doing, Once, Refused, Sched, Source, Thread, Tid, Woke};
use crate::store::{Addr, Entry};
use crate::tempo::{Line, NEAR, Tempo};
use alloc::string::String;
use alloc::vec;
use alloc::vec::Vec;

#[derive(Clone, Debug, PartialEq)]
pub enum Value<V> {
    /// The host's own.
    Of(V),
    Tempo(Tempo),
    /// How much later every sound is: the global time warp (decision D16).
    Warp(Rat),
    /// A DAW's bars: how far its count of beats is ahead of ours, and whether it sets the tempo. Its playhead jumping
    /// changes this and nothing else.
    Bar { shift: Rat, led: bool },
    /// The DAW started, at this beat of ours, or it stopped.
    Play(Option<Rat>),
    /// The session's schedule-ahead, `set_sched_ahead_time!`, and when everything sent before it was set has been heard.
    Ahead { lead: Rat, heard: Rat },
    /// How a `defonce` is getting on, or whether a `live_loop`'s name is taken.
    Once(Doing),
}


/// A guard sees the host's values, and not the session's own.
impl<V: Plain> Plain for Value<V> {
    fn data(&self) -> Option<&Data> {
        match self {
            Value::Of(v) => v.data(),
            _ => None,
        }
    }
}

/// A thread's beats.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Clock {
    /// On Link: the beat it is at.
    pub beat: Rat,
    /// How long its own beat lasts. None on Link.
    pub own: Option<Rat>,
    /// How far ahead of its time its sounds go out, if it doesn't go by the session. 0 in real time.
    pub lead: Option<Rat>,
    /// On Link: the schedule-ahead it got to its beat with. Its sounds go by that until it gets to another, so a new one
    /// moves no note off its beat.
    pub got: Rat,
    /// How far its sounds are behind that. A sleep of less than nothing can't take a thread back, since others may have read
    /// what it did, or run past it. So its time stays, its sounds go out earlier, and the next sleep makes it up first. On
    /// Link it can also be behind by hearing of a change later than its lead needs: of a tempo, or of a DAW that has just
    /// started. What it plays is still for when its beat is.
    pub behind: Rat,
    /// How much of that is from sleeping back, and not from having more of a lead. Until it has made it up, a `set` would
    /// be in the past.
    pub back: Rat,
    /// `with_density`: how many times its sleeps are shared out.
    density: Rat,
    /// In a `time_warp`: how much later it is there than where the thread is.
    warp: Option<Rat>,
    /// Started in a `time_warp` by that much, and not there yet.
    start: Option<Rat>,
    /// Asleep until a beat.
    to: Option<To>,
    /// What it goes by with no BPM of its own.
    pub on: Timeline,
    /// The bar line it last lined up with: which beat of how many.
    grid: (Rat, Rat),
    /// When it last got its beat from `on`.
    since: Rat,
    /// All it is here to do. The host never sees it. See `Session::at_warp`.
    only: Option<Global>,
    /// It hasn't had a turn, and takes the session's beat in its first. See `Session::start_run`.
    fresh: bool,
}

/// A beat that threads can share: Link's, or a MIDI clock's. Each has its own tempo and bar line, and says when it starts
/// and stops (`Clock` in the model). See `Session::timeline`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Timeline(u32);

impl Timeline {
    pub const LINK: Timeline = Timeline(0);
}

/// Where a timeline's news is written.
#[derive(Clone, Copy, Debug)]
struct News {
    tempo: Addr,
    bar: Addr,
    /// It starting, and stopping. The newest says whether it plays.
    play: [Addr; 2],
}

/// For everyone, from the moment it is done.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Global {
    Tempo(Rat),
    Lead(Rat),
}

impl Clock {
    /// Its sounds are this far behind now, after going `on` by so much.
    fn moves(&mut self, behind: Rat, on: Rat) {
        self.behind = behind.max(Rat::ZERO);
        self.back = (self.back - on).max(Rat::ZERO).min(self.behind);
    }

    /// Nothing to make up.
    fn level(&mut self) {
        (self.behind, self.back) = (Rat::ZERO, Rat::ZERO);
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum To {
    Beat(Rat),
    /// In a `link`: a DAW's bar line, `phase` past a multiple of `bar`, at our `beat` for now. `sync` in a `link_sync`,
    /// which waits only while the DAW plays.
    Bar { beat: Rat, bar: Rat, phase: Rat, sync: bool },
    /// In a `link_sync`, while the DAW is stopped.
    Play { bar: Rat, phase: Rat },
}

/// How far back a `get` may look.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Window {
    /// By the thread's own BPM, or Link's. So whether it is too far doesn't depend on the tempo (`reach_own` and
    /// `reach_link` in the model).
    pub beats: Rat,
    /// In seconds, whatever the tempo. Values from before that are let go.
    pub time: Rat,
}

impl Window {
    /// The time is enough for that many beats at 20 BPM, the slowest that `set_link_bpm!` takes. Slower than that, it is
    /// the time that counts.
    pub const KEPT: Window = Window { beats: Rat::part(32, 1), time: Rat::part(100, 1) };
}

/// How a thread was before a `time_warp`. `Session::unwarp` puts it back.
#[derive(Clone, Copy, Debug)]
#[must_use]
pub struct Warp {
    by: Option<Rat>,
    /// On a timeline: its beat, and the schedule-ahead it got there with.
    beat: Option<(Rat, Rat)>,
    on: Timeline,
}

/// Whose turn it is, and what its `sync` found.
pub type Turn<V> = Woke<Value<V>>;

pub struct Session<V> {
    sched: Sched<Value<V>, Clock>,
    /// What a thread woke for. It is held until it can know the session's beat.
    cue: Option<Turn<V>>,
    warp: Addr,
    lead: Addr,
    /// Of each timeline, by its number.
    news: Vec<(String, News)>,
    /// How each begins, until it has said something.
    first: Line,
    ahead: Rat,
    /// How many beats back a `get` may look.
    reach: Rat,
    /// See `Session::rejoining`.
    rejoins: bool,
    limit: Limit,
    /// Who has which name: of a `live_loop`, or of a `defonce` whose block it is in.
    holds: Vec<(Tid, Addr)>,
    /// The furthest `next` has been asked to run. Nothing from here on has been.
    asked: Rat,
}

impl News {
    fn at<V: Plain>(sched: &mut Sched<Value<V>, Clock>, under: &str) -> News {
        let mut addr = |what| sched.addr(&alloc::format!("{under}/{what}"));
        News { tempo: addr("tempo"), bar: addr("bar"), play: [addr("start"), addr("stop")] }
    }
}

impl<V: Plain> Session<V> {
    /// A beat lasts `per` to begin with. Sounds go out `ahead` of their thread's time. See `Window` for how far
    /// back a `get` can look.
    pub fn new(per: Rat, ahead: Rat, window: Window, limit: Limit) -> Result<Self, Refused> {
        let mut sched = Sched::new(window.time);
        let warp = sched.addr("/warp");
        let lead = sched.addr("/sched-ahead");
        let first = Line { at: ahead, beat: Rat::ZERO, per: a_tempo(per)? };
        let link = News::at(&mut sched, "/link");
        Ok(Session { sched, cue: None, warp, lead, news: vec![("".into(), link)], first, ahead, reach: window.beats, rejoins: false, limit, holds: Vec::new(), asked: Rat::ZERO })
    }

    /// The scheduler underneath, to look at.
    pub fn sched(&self) -> &Sched<Value<V>, Clock> {
        &self.sched
    }

    pub fn addr(&mut self, name: &str) -> Addr {
        self.sched.addr(name)
    }

    /// A pattern of addresses, for `get`, `sync` and `writes`. See `Sched::pattern`.
    pub fn pattern(&mut self, text: &str) -> Addr {
        self.sched.pattern(text)
    }

    /// A thread with no parent, on Link.
    pub fn start(&mut self, time: Rat, prio: Priority) -> Result<Tid, Refused> {
        self.sched.start(time, prio, Clock { beat: Rat::ZERO, own: None, lead: None, got: self.ahead, behind: Rat::ZERO, back: Rat::ZERO, density: Rat::ONE, warp: None, start: None, to: None, on: Timeline::LINK, grid: (Rat::from(4), Rat::ZERO), since: Rat::ZERO, only: None, fresh: false })
    }

    /// The same, for a run that a host starts at any time: it is on whatever beat Link is on by then.
    pub fn start_run(&mut self, time: Rat, prio: Priority) -> Result<Tid, Refused> {
        let t = self.start(time, prio)?;
        if let Some(c) = self.sched.own_mut(t) {
            c.fresh = true;
        }
        Ok(t)
    }

    /// Where the session begins on the host's clock: a sound made at `time` is on beat 0, with a beat lasting `per` and
    /// sounds going out `ahead`. For the first run, whose time isn't known when the session is made. Refused once there has
    /// been a thread.
    pub fn begin_at(&mut self, time: Rat, per: Rat, ahead: Rat) -> Result<(), Refused> {
        let per = a_tempo(per)?;
        if ahead < Rat::ZERO {
            return Err(Refused::BadNumber);
        }
        if self.sched.had_threads() {
            return Err(Refused::Late { reached: self.sched.reached() });
        }
        self.first = Line { at: time + ahead, beat: Rat::ZERO, per };
        self.ahead = ahead;
        Ok(())
    }

    /// `set_link_bpm!` from outside any thread, such as from a page: as if by a thread at `time` that did only that. While
    /// a DAW sets the tempo it does nothing.
    pub fn start_tempo(&mut self, time: Rat, per: Rat) -> Result<(), Refused> {
        let per = a_tempo(per)?;
        let t = self.start(time, Priority::MEDIUM)?;
        if let Some(c) = self.sched.own_mut(t) {
            c.only = Some(Global::Tempo(per));
        }
        Ok(())
    }

    /// Gives the least thread its turn, if it is due before `up_to`. None when everything before `up_to` has been run, or
    /// when that thread has to wait for a promise. If the last thing it did was refused with `Wait`, it must do it again.
    pub fn next(&mut self, up_to: Rat) -> Result<Option<Turn<V>>, Refused> {
        self.asked = self.asked.max(up_to);
        while let Some(turn) = self.wakes(up_to)? {
            let done = match self.clock()?.only {
                None => return Ok(Some(turn)),
                Some(Global::Tempo(per)) => self.set_link_tempo(per).map(|_| ()),
                Some(Global::Lead(lead)) => self.set_lead(lead),
            };
            // it does this again once it can
            if done != Err(Refused::Wait) {
                done?;
                self.stop()?;
            }
        }
        Ok(None)
    }

    fn wakes(&mut self, up_to: Rat) -> Result<Option<Turn<V>>, Refused> {
        while let Some(woke) = self.sched.next(up_to)? {
            let woke = self.cue.take().filter(|c| c.thread == woke.thread).unwrap_or(woke);
            if woke.saw.is_some() {
                self.clock()?.level();
            }
            if self.clock()?.fresh {
                match self.use_link() {
                    Err(Refused::Wait) => {
                        self.cue = Some(woke);
                        continue;
                    }
                    done => done?,
                }
                self.clock()?.fresh = false;
            }
            if let Some(by) = self.clock()?.start {
                match self.begin(by) {
                    // it does this again once it can
                    Err(Refused::Wait) => continue,
                    Ok(true) => continue,
                    done => _ = done?,
                }
            }
            let Some(to) = self.clock()?.to else {
                // a cue on Link: the beat is the session's now
                let Clock { own, on, .. } = *self.clock()?;
                if woke.saw.is_some() && own.is_none() {
                    match self.follow(on) {
                        Err(Refused::Wait) => {
                            self.cue = Some(woke);
                            continue;
                        }
                        done => done?,
                    }
                }
                return Ok(Some(woke));
            };
            let done = match (to, woke.saw.is_some()) {
                (To::Beat(beat), saw) => self.slept(beat, saw),
                (To::Bar { beat, .. }, false) => self.arrive(beat),
                // that, or the DAW's playhead jumped: the bar line may be somewhere else now
                (To::Bar { bar, phase, sync: false, .. }, true) => self.look_again(bar, phase),
                // or it started, or stopped
                (To::Bar { bar, phase, sync: true, .. } | To::Play { bar, phase }, _) => self.sync_to_bar(bar, phase, None),
            };
            let asleep = match done {
                Err(Refused::Wait) => {
                    self.cue = Some(woke);
                    continue;
                }
                done => done?,
            };
            if asleep {
                continue;
            }
            return Ok(Some(Woke { thread: woke.thread, saw: None }));
        }
        Ok(None)
    }

    // Changes from outside

    /// Somewhere for changes to come from, by name. See `Sched::source`.
    pub fn source(&mut self, name: &str) -> Source {
        self.sched.source(name)
    }

    /// `source` writes at `addr` from here on. See `Sched::writes`.
    pub fn writes(&mut self, source: Source, addr: Addr) -> Result<(), Refused> {
        self.sched.writes(source, addr)
    }

    /// Everything `source` has for before `up_to` is in.
    pub fn promise(&mut self, source: Source, up_to: Rat) -> Result<(), Refused> {
        self.sched.promise(source, up_to)
    }

    /// A change from outside. See `Sched::deliver`.
    pub fn deliver(&mut self, source: Source, addr: Addr, time: Rat, val: Value<V>) -> Result<(), Refused> {
        self.sched.deliver(source, addr, time, val)
    }

    /// What a thread asleep on a MIDI clock does when the clock starts again. As a session begins, nothing: it stays on the
    /// beat, and only `meet` and `meet_sync` line up with the new bar. After this it goes on from the new bar line instead,
    /// as `meet_sync` would, with the bar it last lined up with. For the whole session, so say it before it has any threads.
    pub fn rejoining(mut self) -> Self {
        self.rejoins = true;
        self
    }

    /// The timeline of a MIDI clock, by a name that is the same in every session, such as its port's. Asking again for a
    /// name gives the same one. Its news is at `/clock/<name>/tempo`, `/bar`, `/start` and `/stop`.
    ///
    /// To follow whichever clock came first, have one timeline for that, and tell it what that clock says.
    pub fn timeline(&mut self, name: &str) -> Timeline {
        let had = self.news.iter().skip(1).position(|(n, _)| n == name).map(|i| i + 1);
        Timeline(had.unwrap_or_else(|| {
            let news = News::at(&mut self.sched, &alloc::format!("/clock/{name}"));
            self.news.push((name.into(), news));
            self.news.len() - 1
        }) as u32)
    }

    /// `source` writes all the news of `on` from here on. See `Sched::writes`.
    pub fn tells(&mut self, source: Source, on: Timeline) -> Result<(), Refused> {
        let News { tempo, bar, play: [start, stop] } = self.of(on);
        [tempo, bar, start, stop].into_iter().try_for_each(|a| self.sched.writes(source, a))
    }

    /// Where a DAW is, or a MIDI clock: `line` is its own, in its own count of beats, and we heard at `time`. Say it
    /// whenever it moves. Its tempo is followed, and we are on its beat `soon` after we can be, which is over 0. If its
    /// playhead jumped, or it was started again, only `meet` takes any notice. Nobody but `source` writes its tempo and
    /// bar line.
    ///
    /// Of Link, say it the first time once everything before `time` has been run: at 0, so before any thread. Code can
    /// change Link's tempo until then.
    pub fn leads(&mut self, source: Source, on: Timeline, time: Rat, line: Line, soon: Rat) -> Result<(), Refused> {
        a_tempo(line.per)?;
        if soon <= Rat::ZERO {
            return Err(Refused::BadNumber);
        }
        let its = self.of(on);
        self.sched.can_send(source, its.tempo, time)?;
        self.sched.can_send(source, its.bar, time)?;
        let key = self.sched.sends(source, time)?;
        let before = lines(self.sched.store().get(&[its.tempo], &key));
        let was = self.sched.store().get(&[its.bar], &key).map(|e| e.val);
        let (shift, led) = bars(&was);
        if !led && on == Timeline::LINK && time > self.sched.reached() {
            return Err(Refused::TooSoon);
        }
        let (tempo, shift) = before.heed(&self.first, led.then_some(shift), time + self.ahead, line, soon);
        if let Some(tempo) = tempo {
            let tempo = tempo.forget(time - self.sched.window());
            self.sched.deliver(source, its.tempo, time, Value::Tempo(tempo))?;
        }
        if bars(&was) == (shift, true) {
            return Ok(());
        }
        self.sched.deliver(source, its.bar, time, Value::Bar { shift, led: true })
    }

    /// It started, and `line` is where, as told to `leads` just before. Or it stopped. Until it has said that it is stopped,
    /// `meet_sync` is `meet`. So for a MIDI clock, say that first.
    pub fn plays(&mut self, source: Source, on: Timeline, time: Rat, line: Option<Line>) -> Result<(), Refused> {
        let News { bar, play: [start, stop], .. } = self.of(on);
        self.sched.can_send(source, start, time)?;
        self.sched.can_send(source, stop, time)?;
        let Some(line) = line else {
            return self.sched.deliver(source, stop, time, Value::Play(None));
        };
        let key = self.sched.sends(source, time)?;
        let (shift, led) = bars(&self.sched.store().get(&[bar], &key).map(|e| e.val));
        if !led {
            return Err(Refused::TooSoon);
        }
        self.sched.deliver(source, start, time, Value::Play(Some(line.beat_of(time, Limit::KEPT) - shift)))
    }

    /// Drops what no `get` can reach any more.
    pub fn trim(&mut self) {
        self.sched.trim();
    }

    /// Ends a thread at any moment. See `Sched::kill`.
    ///
    /// Any name it had is let go at the furthest `next` has been asked to run, so start the next run no sooner.
    pub fn kill(&mut self, t: Tid) -> Option<Thread<Clock>> {
        let th = self.sched.kill(t)?;
        for name in self.lets_go(t) {
            self.sched.note(name, self.asked, Value::Once(Doing::Free));
        }
        Some(th)
    }

    /// The names it had, which it no longer has.
    fn lets_go(&mut self, t: Tid) -> Vec<Addr> {
        let its = self.holds.iter().filter(|h| h.0 == t).map(|h| h.1).collect();
        self.holds.retain(|h| h.0 != t);
        its
    }

    /// Ends the thread at `path` and all that came from it: a whole run, as Stop does.
    pub fn kill_under(&mut self, path: &[u32]) -> Vec<Thread<Clock>> {
        self.sched.under(path).into_iter().filter_map(|t| self.kill(t)).collect()
    }

    // What a thread does in its turn

    fn clock(&mut self) -> Result<&mut Clock, Refused> {
        let t = self.sched.current().ok_or(Refused::NoTurn)?;
        self.sched.own_mut(t).ok_or(Refused::NoTurn)
    }

    fn time(&self) -> Result<Rat, Refused> {
        self.sched.current().and_then(|t| self.sched.thread(t)).map(|th| th.time).ok_or(Refused::NoTurn)
    }

    fn of(&self, on: Timeline) -> News {
        self.news[on.0 as usize].1
    }

    /// Of the timeline this thread goes by.
    fn its(&mut self) -> Result<News, Refused> {
        let on = self.clock()?.on;
        Ok(self.of(on))
    }

    fn tempo(&mut self) -> Result<Tempo, Refused> {
        let its = self.its()?;
        self.sched.get_so_far(&[its.tempo]).map(lines)
    }

    /// `set` or `cue`, `ahead` of where the thread is in a `time_warp`. An error if that is before its own time. But a
    /// `live_loop`'s cue of its own name is never too early: it is at the thread's time if it would be.
    pub fn set(&mut self, addr: Addr, val: V, ahead: Rat) -> Result<(), Refused> {
        let ahead = ahead - self.reads_back()?;
        if ahead < Rat::ZERO && !self.sched.store().is_loop_cue(addr) {
            return Err(Refused::Past);
        }
        self.sched.set(addr, Value::Of(val), ahead)
    }

    /// An error if the thread has slept back, or is in the past in a `time_warp`: others have been there already.
    fn not_early(&mut self) -> Result<(), Refused> {
        if self.reads_back()? > Rat::ZERO { Err(Refused::Past) } else { Ok(()) }
    }

    /// Ahead in a `time_warp`, something for everyone is for then, as a `set` is. The tempo by then isn't known yet, so a
    /// thread is started there to do it. False if it isn't ahead, and is for now.
    fn at_warp(&mut self, what: Global) -> Result<bool, Refused> {
        if self.reads_back()? >= Rat::ZERO {
            return Ok(false);
        }
        let clock = Clock { only: Some(what), ..self.childs()? };
        self.sched.spawn(None, clock).map(|_| true)
    }

    /// The start of a `with_density`: a beat is `by` times as short, for `sleep` and nothing else here, and on top of any
    /// it is in already. A thread started in one takes it along. Gives what to end it with, for `set_density`.
    pub fn with_density(&mut self, by: Rat) -> Result<Rat, Refused> {
        if by <= Rat::ZERO {
            return Err(Refused::BadNumber);
        }
        let was = self.clock()?.density;
        self.clock()?.density = Rat::along(Rat::ZERO, was, Rat::ZERO, by, Limit::KEPT);
        self.nothing()?;
        Ok(was)
    }

    pub fn set_density(&mut self, density: Rat) -> Result<(), Refused> {
        self.clock()?.density = density;
        self.nothing()
    }

    /// See `Sched::get`. `back` is from where the thread is: a sleep of less than nothing reads back in time as a
    /// negative `time_warp` does.
    pub fn get(&mut self, addrs: &[Addr], back: Rat) -> Result<Option<Entry<Value<V>>>, Refused> {
        let back = self.looks_back(back)?;
        self.sched.get(addrs, back)
    }

    /// `back` from where the thread is, from its own time. An error if that is too many beats.
    fn looks_back(&mut self, back: Rat) -> Result<Rat, Refused> {
        let back = back + self.reads_back()?;
        if back <= Rat::ZERO {
            return Ok(back);
        }
        let Clock { own, density, .. } = *self.clock()?;
        let beats = match own {
            Some(per) => Rat::along_over(Rat::ZERO, back, Rat::ZERO, per, Limit::ROOM),
            None => {
                let its = self.its()?;
                self.sched.sure([its.tempo], Rat::ZERO)?;
                let (tempo, heard) = (self.tempo()?, self.time()? + self.lead()?);
                let beat = |time| tempo.beat_at(&self.first, time, self.limit);
                beat(heard) - beat(heard - back)
            }
        };
        // a density counts as the quicker tempo it is, and a thousandth is for what was rounded on the way
        if Rat::along(Rat::ZERO, beats, Rat::ZERO, density, Limit::ROOM) > self.reach + Rat::new(1, 1000) { Err(Refused::TooFarBack) } else { Ok(back) }
    }

    /// See `Sched::get_if`.
    pub fn get_if(&mut self, asks: &[Ask], back: Rat) -> Result<Option<Entry<Value<V>>>, Refused> {
        let back = self.looks_back(back)?;
        self.sched.get_if(asks, back)
    }

    /// For taking a name. See `Sched::get_so_far`.
    pub fn get_so_far(&mut self, addrs: &[Addr]) -> Result<Option<Entry<Value<V>>>, Refused> {
        self.sched.get_so_far(addrs)
    }

    /// See `Sched::sync`. If None, its turn is over.
    pub fn sync(&mut self, addrs: &[Addr]) -> Result<Option<Entry<Value<V>>>, Refused> {
        let asks: Vec<Ask> = addrs.iter().map(|a| (*a).into()).collect();
        self.sync_if(&asks)
    }

    /// See `Sched::sync_if`. If None, its turn is over.
    pub fn sync_if(&mut self, asks: &[Ask]) -> Result<Option<Entry<Value<V>>>, Refused> {
        if self.clock()?.warp.is_some() {
            return Err(Refused::Warped);
        }
        let Clock { own, on, .. } = *self.clock()?;
        let shared = own.is_none();
        if shared {
            // if there is something already, the beat is the session's now, and that must be sure before it hears it
            self.sched.sure(asks.iter().map(|a| a.at), Rat::ZERO)?;
            if self.sched.finds_now(asks)? {
                self.sched.sure([self.of(on).tempo], Rat::ZERO)?;
            }
        }
        let found = self.sched.sync_if(asks)?;
        if found.is_some() {
            self.clock()?.level();
        }
        if found.is_some() && shared {
            self.follow(on)?;
        }
        Ok(found)
    }

    /// Starts a thread at this moment, at this thread's beat and tempo.
    pub fn spawn(&mut self, prio: Option<Priority>) -> Result<Tid, Refused> {
        let clock = self.childs()?;
        self.sched.spawn(prio, clock)
    }

    /// The same, for the `live_loop` called `name`, or an `in_thread name:`. None if a thread has that name. It has the
    /// name until it ends, however it ends. `"foo"` and `:foo` are two names in Sonic Pi: the host gives them different text.
    pub fn spawn_loop(&mut self, name: &str, prio: Option<Priority>) -> Result<Option<Tid>, Refused> {
        let clock = self.childs()?;
        let at = self.addr(&alloc::format!("/thread/{name}"));
        if let Some(Value::Once(Doing::Running)) = self.sched.get_so_far(&[at])?.map(|e| e.val) {
            return Ok(None);
        }
        self.sched.set(at, Value::Once(Doing::Running), Rat::ZERO)?;
        let t = self.sched.spawn_loop(name, prio, clock)?;
        self.holds.push((t, at));
        Ok(Some(t))
    }

    /// The `live_loop` whose turn it is goes on with another priority, as the thread this gives: one started here that has
    /// its name from the first, and then its own end. A thread never changes its priority.
    pub fn again(&mut self, name: &str, prio: Priority) -> Result<Tid, Refused> {
        let was = self.sched.current().ok_or(Refused::NoTurn)?;
        let clock = self.childs()?;
        let t = self.sched.spawn_loop(name, Some(prio), clock)?;
        for h in self.holds.iter_mut().filter(|h| h.0 == was) {
            h.0 = t;
        }
        self.stop()?;
        Ok(t)
    }

    /// Started in a `time_warp`, it begins at that moment.
    fn childs(&mut self) -> Result<Clock, Refused> {
        let clock = *self.clock()?;
        Ok(Clock { warp: None, start: clock.warp, ..clock })
    }

    /// Goes to where a thread started in a `time_warp` begins. True if it has to wait for that.
    fn begin(&mut self, by: Rat) -> Result<bool, Refused> {
        let (now, clock) = (self.time()?, *self.clock()?);
        if clock.own.is_some() {
            let wake = now - clock.behind + by;
            let c = self.clock()?;
            c.moves(now - wake, by);
            c.start = None;
            return self.sched.sleep_until(wake);
        }
        let its = self.its()?;
        self.sched.sure([its.tempo], Rat::ZERO)?;
        let c = self.clock()?;
        (c.start, c.back) = (None, (c.back - by).max(Rat::ZERO));
        self.sleep_to_beat(clock.beat)
    }

    /// The start of a `time_warp`. In one, `sleep` only moves where it is, and never waits. So the host does `sleep` for
    /// how far it goes, then what is in it, and then `unwarp`. One can be in another.
    pub fn warp(&mut self) -> Result<Warp, Refused> {
        let c = self.clock()?;
        let was = Warp { by: c.warp, beat: c.own.is_none().then_some((c.beat, c.got)), on: c.on };
        c.warp = Some(c.warp.unwrap_or(Rat::ZERO));
        self.nothing()?;
        Ok(was)
    }

    /// The end of it. The thread is where it was, at whatever BPM it has by now.
    pub fn unwarp(&mut self, was: Warp) -> Result<(), Refused> {
        let c = self.clock()?;
        c.warp = was.by;
        if c.own.is_some() {
            return self.nothing();
        }
        match was.beat {
            Some(at) if c.on == was.on => (c.beat, c.got) = at,
            _ => {
                let on = c.on;
                return self.follow(on);
            }
        }
        self.nothing()
    }

    /// How far back from its own time it is, for a `set` or a `get`. Less than nothing if it is ahead, in a `time_warp`.
    fn reads_back(&mut self) -> Result<Rat, Refused> {
        self.clock().map(|c| c.back - c.warp.unwrap_or(Rat::ZERO))
    }

    /// To `beat` in a `time_warp`, from the beat `from`.
    fn warp_to(&mut self, tempo: &Tempo, from: Rat, beat: Rat) -> Result<bool, Refused> {
        let by = tempo.time_at(&self.first, beat, self.limit) - tempo.time_at(&self.first, from, self.limit);
        self.warp_by(by, beat)
    }

    fn warp_by(&mut self, by: Rat, beat: Rat) -> Result<bool, Refused> {
        let c = self.clock()?;
        c.warp = c.warp.map(|w| w + by);
        self.arrive(beat)
    }

    /// The thread has ended, or its code went wrong. It lets go of any name it has.
    pub fn stop(&mut self) -> Result<Thread<Clock>, Refused> {
        let t = self.sched.current().ok_or(Refused::NoTurn)?;
        for name in self.lets_go(t) {
            self.sched.set(name, Value::Once(Doing::Free), Rat::ZERO)?;
        }
        self.sched.stop()
    }

    /// True if its turn is over. False for a sleep of nothing or less, or one that is over already. See `Clock::behind`.
    pub fn sleep(&mut self, beats: Rat) -> Result<bool, Refused> {
        let (now, clock) = (self.time()?, *self.clock()?);
        let shared = |x| if clock.density == Rat::ONE { x } else { Rat::along_over(Rat::ZERO, x, Rat::ZERO, clock.density, Limit::ROOM) };
        match clock.own {
            Some(per) => {
                let per = shared(per);
                let from = now - clock.behind + clock.warp.unwrap_or(Rat::ZERO);
                let wake = if beats == Rat::ZERO { from } else { Rat::along(from, beats, Rat::ZERO, per, self.limit) };
                if let Some(by) = clock.warp {
                    self.clock()?.warp = Some(by + (wake - from));
                    return self.nothing().map(|_| false);
                }
                self.clock()?.moves(now - wake, wake - from);
                self.sched.sleep_until(wake)
            }
            None => {
                let its = self.its()?;
                self.sched.sure([its.tempo], Rat::ZERO)?;
                let to = Rat::along_over(clock.beat, beats, Rat::ZERO, clock.density, self.limit);
                self.sched.sleep_until(now)?;
                if clock.warp.is_some() {
                    let tempo = self.tempo()?;
                    return self.warp_to(&tempo, clock.beat, to);
                }
                self.sleep_to_beat(to)
            }
        }
    }

    /// Its sleep to `beat` is over, or something changed. Nothing here has to wait: it listened for all of it, so it didn't
    /// wake until all of it was sure.
    fn slept(&mut self, beat: Rat, changed: bool) -> Result<bool, Refused> {
        if !changed {
            self.arrive(beat)?;
        }
        // that can have been at the very moment that it woke
        if self.restarted()? {
            return self.rejoin();
        }
        if changed { self.sleep_to_beat(beat) } else { Ok(false) }
    }

    fn sleep_to_beat(&mut self, beat: Rat) -> Result<bool, Refused> {
        let tempo = self.tempo()?;
        let its = self.its()?;
        let on = [its.tempo, self.lead, its.play[0]];
        let on = if self.heeds()? { &on } else { &on[..2] };
        self.sleep_to(&tempo, beat, To::Beat(beat), on)
    }

    /// It looks out for its clock starting again.
    fn heeds(&mut self) -> Result<bool, Refused> {
        let rejoins = self.rejoins;
        self.clock().map(|c| rejoins && c.on != Timeline::LINK && c.warp.is_none())
    }

    fn restarted(&mut self) -> Result<bool, Refused> {
        if !self.heeds()? {
            return Ok(false);
        }
        let (its, since) = (self.its()?, self.clock()?.since);
        Ok(self.sched.get_so_far(&its.play[..1])?.is_some_and(|e| e.key.time > since))
    }

    fn rejoin(&mut self) -> Result<bool, Refused> {
        let (bar, phase) = self.clock()?.grid;
        self.sync_to_bar(bar, phase, None)
    }

    /// `link`: waits for the DAW's next bar line, `phase` past a multiple of `bar`, and is on Link from there. True if its
    /// turn is over. False if it is on one already.
    pub fn link(&mut self, bar: Rat, phase: Rat) -> Result<bool, Refused> {
        self.meet(Timeline::LINK, bar, phase)
    }

    /// `link`, but to any timeline's bar line. `use_bpm :midi` is this, with its `quantum:` for `bar`.
    pub fn meet(&mut self, on: Timeline, bar: Rat, phase: Rat) -> Result<bool, Refused> {
        if bar <= Rat::ZERO {
            return Err(Refused::BadNumber);
        }
        let clock = self.onto(on)?;
        let its = self.of(on);
        self.sched.sure([its.tempo, its.bar], Rat::ZERO)?;
        let tempo = self.tempo()?;
        // on one already, a thread knows its beat exactly
        let from = if clock.own.is_none() { clock.beat } else { self.beat_now(&tempo)? };
        if clock.warp.is_some() {
            let beat = self.bar_from(from, bar, phase)?;
            self.clock()?.grid = (bar, phase);
            // it can be a hair past the bar line, and going to that is no step back
            let by = tempo.time_at(&self.first, beat, self.limit) - tempo.time_at(&self.first, from, self.limit);
            return self.warp_by(by.max(Rat::ZERO), beat);
        }
        self.sleep_to_bar(&tempo, from, bar, phase, false)
    }

    /// On its way to a timeline. If it wasn't on it, its beat means nothing there. So until it arrives it is as one at a BPM
    /// of its own.
    fn onto(&mut self, on: Timeline) -> Result<Clock, Refused> {
        let first = self.first.per;
        let c = self.clock()?;
        if c.on != on {
            (c.on, c.own) = (on, Some(c.own.unwrap_or(first)));
        }
        Ok(*c)
    }

    fn look_again(&mut self, bar: Rat, phase: Rat) -> Result<bool, Refused> {
        let tempo = self.tempo()?;
        let from = self.beat_now(&tempo)?;
        self.sleep_to_bar(&tempo, from, bar, phase, false)
    }

    /// `link_sync`: waits until the DAW plays, and then as `link` does. If the DAW stops before the bar line, it waits for
    /// it to start again.
    pub fn link_sync(&mut self, bar: Rat, phase: Rat) -> Result<bool, Refused> {
        self.meet_sync(Timeline::LINK, bar, phase)
    }

    /// `link_sync`, but for any timeline. `midi_sync` is this.
    pub fn meet_sync(&mut self, on: Timeline, bar: Rat, phase: Rat) -> Result<bool, Refused> {
        if bar <= Rat::ZERO {
            return Err(Refused::BadNumber);
        }
        if self.clock()?.warp.is_some() {
            return Err(Refused::Warped);
        }
        let clock = self.onto(on)?;
        self.sync_to_bar(bar, phase, clock.own.is_none().then_some(clock.beat))
    }

    /// From the beat `from`, or else the session's.
    fn sync_to_bar(&mut self, bar: Rat, phase: Rat, mut from: Option<Rat>) -> Result<bool, Refused> {
        // A `get` that has to wait does nothing, and this all starts again. So the first comes once the rest are sure of
        // theirs.
        let (now, its) = (self.time()?, self.its()?);
        let last = loop {
            let key = self.sched.current().and_then(|t| self.sched.thread(t)).ok_or(Refused::NoTurn)?.key();
            let last = self.sched.store().get(&its.play, &key).map(|e| (e.key.time, e.val));
            if !matches!(last, Some((_, Value::Play(None)))) {
                break last;
            }
            self.sched.get_so_far(&its.play)?;
            self.clock()?.to = Some(To::Play { bar, phase });
            if self.sched.sync(&its.play)?.is_none() {
                return Ok(true);
            }
            // it has started or stopped at this very moment
            from = None;
        };
        self.sched.sure([its.tempo, its.bar], Rat::ZERO)?;
        self.sched.get_so_far(&its.play)?;
        let tempo = self.tempo()?;
        let from = match (last, from) {
            // It hears of a start as it happens, when sounds for that moment have already gone out. The bar line the DAW
            // started on still counts.
            (Some((time, Value::Play(Some(beat)))), _) if time == now => beat,
            (_, Some(beat)) => beat,
            _ => self.beat_now(&tempo)?,
        };
        self.sleep_to_bar(&tempo, from, bar, phase, true)
    }

    /// The DAW's next bar line, in our beats.
    fn bar_from(&mut self, from: Rat, bar: Rat, phase: Rat) -> Result<Rat, Refused> {
        let its = self.its()?;
        let shift = bars(&self.sched.get_so_far(&[its.bar])?.map(|e| e.val)).0;
        let one = Rat::along(phase, Rat::ZERO, shift, Rat::ONE, self.limit);
        Ok(Rat::first_of(one, bar, from, NEAR, self.limit))
    }

    fn sleep_to_bar(&mut self, tempo: &Tempo, from: Rat, bar: Rat, phase: Rat, sync: bool) -> Result<bool, Refused> {
        let beat = self.bar_from(from, bar, phase)?;
        let News { tempo: a, bar: b, play: [start, stop] } = self.its()?;
        let on = [a, self.lead, b, start, stop];
        self.sleep_to(tempo, beat, To::Bar { beat, bar, phase, sync }, if sync { &on } else { &on[..3] })
    }

    /// Until `beat` is due, or something changes at `on`.
    fn sleep_to(&mut self, tempo: &Tempo, beat: Rat, to: To, on: &[Addr]) -> Result<bool, Refused> {
        let (now, lead) = (self.time()?, self.lead()?);
        let due = tempo.time_at(&self.first, beat, self.limit) - lead;
        let was = match *self.clock()? {
            Clock { own: None, beat, .. } => tempo.time_at(&self.first, beat, self.limit),
            _ => self.goes_out()?,
        };
        let goes = due + lead - was;
        // a thread can be a hair past the bar line it goes to, and that is no sleep back
        let goes = if matches!(to, To::Bar { .. }) { goes.max(Rat::ZERO) } else { goes };
        let clock = self.clock()?;
        clock.moves(now - due, goes);
        clock.got = lead;
        clock.to = Some(to);
        Ok(self.sched.sync_till(on, due)? || self.arrive(beat)?)
    }

    /// On its timeline, at `beat`, and awake.
    fn arrive(&mut self, beat: Rat) -> Result<bool, Refused> {
        let now = self.time()?;
        let c = self.clock()?;
        if let Some(To::Bar { bar, phase, .. }) = c.to {
            (c.grid, c.since) = ((bar, phase), now);
        }
        (c.beat, c.own, c.to) = (beat, None, None);
        Ok(false)
    }

    /// The session's beat, as the thread's next sound is heard.
    fn beat_now(&mut self, tempo: &Tempo) -> Result<Rat, Refused> {
        let heard = self.goes_out()?;
        Ok(tempo.beat_at(&self.first, heard, self.limit))
    }

    /// `use_bpm`: a beat of its own, lasting `per`.
    pub fn use_bpm(&mut self, per: Rat) -> Result<(), Refused> {
        self.clock()?.own = Some(a_tempo(per)?);
        self.nothing()
    }

    /// `use_bpm :link`: the session's beat from here on.
    pub fn use_link(&mut self) -> Result<(), Refused> {
        self.follow(Timeline::LINK)
    }

    /// `use_link`, but for any timeline. It is on its beat from here on, wherever the bar line is: `meet` waits for that.
    pub fn follow(&mut self, on: Timeline) -> Result<(), Refused> {
        self.clock()?.on = on;
        let tempo = self.tempo()?;
        let beat = self.beat_now(&tempo)?;
        let (now, lead) = (self.time()?, self.lead()?);
        let c = self.clock()?;
        (c.since, c.got) = (now, lead);
        self.arrive(beat).map(|_| ())
    }

    pub fn use_real_time(&mut self) -> Result<(), Refused> {
        self.use_lead(Some(Rat::ZERO))
    }

    /// `use_sched_ahead_time`. None goes by the session again, as after a `with_sched_ahead_time`.
    ///
    /// With more than the session has, notes on Link that have gone out already keep the tempo they went out at.
    pub fn use_lead(&mut self, lead: Option<Rat>) -> Result<(), Refused> {
        if lead.is_some_and(|l| l < Rat::ZERO) {
            return Err(Refused::BadNumber);
        }
        self.clock()?.lead = lead;
        self.nothing()
    }

    /// `set_sched_ahead_time!`: for every thread without one of its own, from here on. Ahead in a `time_warp`, from then on.
    pub fn set_lead(&mut self, lead: Rat) -> Result<(), Refused> {
        if lead < Rat::ZERO {
            return Err(Refused::BadNumber);
        }
        self.not_early()?;
        if self.at_warp(Global::Lead(lead))? {
            return Ok(());
        }
        let heard = self.all_heard()?;
        self.sched.set(self.lead, Value::Ahead { lead, heard }, Rat::ZERO)
    }

    /// How long a beat lasts on this thread's timeline, whatever BPM it has of its own.
    pub fn link_beat(&mut self) -> Result<Rat, Refused> {
        let (now, first) = (self.sounds()?, self.first);
        Ok(self.tempo()?.lines().find(|l| l.at <= now).unwrap_or(&first).per)
    }

    /// The schedule-ahead this thread goes by.
    pub fn lead(&mut self) -> Result<Rat, Refused> {
        if let Some(lead) = self.clock()?.lead {
            return Ok(lead);
        }
        Ok(self.session_lead()?.map_or(self.ahead, |(lead, _)| lead))
    }

    /// The session's schedule-ahead, if it has been set, and when everything sent before that has been heard.
    fn session_lead(&self) -> Result<Option<(Rat, Rat)>, Refused> {
        // only code writes here, so there is no promise to wait for
        let key = self.sched.current().and_then(|t| self.sched.thread(t)).ok_or(Refused::NoTurn)?.key();
        Ok(match self.sched.store().get(&[self.lead], &key).map(|e| e.val) {
            Some(Value::Ahead { lead, heard }) => Some((lead, heard)),
            _ => None,
        })
    }

    /// When everything sent by now at any schedule-ahead the session has had, or began with, has been heard. It never goes
    /// back (`reach_mono` in the model). A thread with a longer one of its own isn't counted.
    fn all_heard(&self) -> Result<Rat, Refused> {
        let now = self.time()?;
        let least = now + self.ahead;
        Ok(self.session_lead()?.map_or(least, |(lead, heard)| least.max(now + lead).max(heard)))
    }

    /// The time as the code sees it, after any sleep back and in any `time_warp`: its schedule-ahead before a sound made
    /// now goes out.
    pub fn place(&mut self) -> Result<Rat, Refused> {
        Ok(self.sounds()? - self.lead()?)
    }

    /// When a sound made now goes out, but for the global time warp. On Link that is when its beat is, whatever has been done
    /// to the schedule-ahead since it got there (`new_lead_same_beat` in the model). In real time it is now.
    fn sounds(&mut self) -> Result<Rat, Refused> {
        let (c, lead) = (*self.clock()?, self.lead()?);
        let by = if c.own.is_none() && lead != Rat::ZERO { c.got } else { lead };
        Ok(self.time()? + by - c.behind + c.warp.unwrap_or(Rat::ZERO))
    }

    /// Where the session's beat is taken from: a whole schedule-ahead on from its time.
    fn goes_out(&mut self) -> Result<Rat, Refused> {
        let c = *self.clock()?;
        Ok(self.time()? + self.lead()? - c.behind + c.warp.unwrap_or(Rat::ZERO))
    }

    /// Counts as something done, as in the model.
    fn nothing(&mut self) -> Result<(), Refused> {
        let now = self.time()?;
        self.sched.sleep_until(now).map(|_| ())
    }

    /// `define`. It is at the thread's own time, whatever `time_warp` it is in.
    pub fn define(&mut self, name: &str, val: V) -> Result<(), Refused> {
        let def = self.addr(&alloc::format!("/def/{name}"));
        self.sched.set(def, Value::Of(val), Rat::ZERO)
    }

    /// What `name` is defined as, for calling it.
    pub fn defined(&mut self, name: &str) -> Result<Option<Entry<Value<V>>>, Refused> {
        let def = self.addr(&alloc::format!("/def/{name}"));
        self.sched.get(&[def], Rat::ZERO)
    }

    /// `defonce`. If it is `Yours`, run the block in this thread, with its own BPM and so on, and then say `once_done`, or
    /// `once_failed` if it had an error or a `stop`. If None, another thread has it, and this one's turn is over: ask again when it has its next.
    /// `again` is for `override: true`.
    pub fn once(&mut self, name: &str, again: bool) -> Result<Option<Once<Value<V>>>, Refused> {
        let (def, at) = (self.addr(&alloc::format!("/def/{name}")), self.addr(&alloc::format!("/once/{name}")));
        loop {
            let doing = |v: &Value<V>| if let Value::Once(d) = v { *d } else { Doing::Free };
            match self.sched.once(def, at, Value::Once(Doing::Running), doing, again)? {
                Once::Taken(_) if self.sync(&[at])?.is_none() => return Ok(None),
                Once::Taken(_) => {}
                found => {
                    if let (Once::Yours(_), Some(t)) = (&found, self.sched.current()) {
                        self.holds.push((t, at));
                    }
                    return Ok(Some(found));
                }
            }
        }
    }

    pub fn once_done(&mut self, name: &str, val: V) -> Result<(), Refused> {
        self.define(name, val)?;
        self.once_is(name, Doing::Done)
    }

    pub fn once_failed(&mut self, name: &str) -> Result<(), Refused> {
        self.once_is(name, Doing::Free)
    }

    fn once_is(&mut self, name: &str, how: Doing) -> Result<(), Refused> {
        let at = self.addr(&alloc::format!("/once/{name}"));
        self.holds.retain(|h| h.1 != at);
        self.sched.set(at, Value::Once(how), Rat::ZERO)
    }

    /// `set_link_bpm!`: a beat lasts `per` from when everything already sent has been heard (`all_heard`), so notes stay in
    /// order. False, and it does nothing, while a DAW sets the tempo. Ahead in a `time_warp` it is from then, and true: only
    /// then is it known if a DAW does.
    pub fn set_link_tempo(&mut self, per: Rat) -> Result<bool, Refused> {
        let from = self.all_heard()?;
        a_tempo(per)?;
        self.not_early()?;
        if self.at_warp(Global::Tempo(per))? {
            return Ok(true);
        }
        let link = self.of(Timeline::LINK);
        self.sched.sure([link.tempo, link.bar], Rat::ZERO)?;
        if bars(&self.sched.get_so_far(&[link.bar])?.map(|e| e.val)).1 {
            return Ok(false);
        }
        let tempo = self.sched.get_so_far(&[link.tempo]).map(lines)?;
        let beat = tempo.beat_at(&self.first, from, self.limit);
        let at = tempo.time_at(&self.first, beat, self.limit);
        let tempo = tempo.with(Line { at, beat, per }).forget(self.time()? - self.sched.window());
        self.sched.set(link.tempo, Value::Tempo(tempo), Rat::ZERO)?;
        Ok(true)
    }

    /// When a sound made now is heard.
    pub fn heard(&mut self) -> Result<Rat, Refused> {
        let warp = match self.sched.get_so_far(&[self.warp])?.map(|e| e.val) {
            Some(Value::Warp(w)) => w,
            _ => Rat::ZERO,
        };
        Ok(self.sounds()? + warp)
    }
}

fn a_tempo(per: Rat) -> Result<Rat, Refused> {
    if per > Rat::ZERO { Ok(per) } else { Err(Refused::BadNumber) }
}

/// How far the DAW's count is ahead of ours, and whether it sets the tempo.
fn bars<V>(e: &Option<Value<V>>) -> (Rat, bool) {
    match e {
        Some(Value::Bar { shift, led }) => (*shift, *led),
        _ => (Rat::ZERO, false),
    }
}

fn lines<V>(e: Option<Entry<Value<V>>>) -> Tempo {
    match e.map(|e| e.val) {
        Some(Value::Tempo(t)) => t,
        _ => Tempo::default(),
    }
}
