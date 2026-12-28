// SPDX-License-Identifier: AGPL-3.0-or-later
//! Which thread runs next: always the one with the least key. So when a `get` runs, nothing that comes before it is
//! still to come, from any thread, or from one that hasn't started yet: a new thread's key is after its parent's.
//!
//! Of two threads at one moment, the names of their `live_loop`s say which has the least key.
//!
//! Changes from outside are different: they turn up whenever they like. So whoever sends them, a `Source`, says which
//! addresses it writes to, and promises now and then that everything it has for before some time is in. It gives each
//! change its time, so one that turns up after a promise gets a time after it. A step is taken once these are promised:
//!
//! - for a `get`, what it looks at, up to the time it looks at;
//! - whatever any thread is waiting for, up to this step. Otherwise that thread might still be woken first.
//!
//! If they aren't, everyone waits, and nobody loses their place. So no later write changes a read, no change is ever
//! too late, and when it turned up makes no difference (`arrival_decides_nothing` in the model).
//!
//! A thread takes its turn with `next`, and keeps it until it sleeps, waits or stops. That is the model's one action
//! at a time: after anything else a thread does, it is still the least.

use crate::data::Plain;
use crate::guard::Ask;
use crate::key::{Key, Name, Path, Priority};
use crate::rat::Rat;
use crate::store::{Addr, Entry, Store, Want};
use alloc::boxed::Box;
use alloc::collections::{BTreeMap, BTreeSet};
use alloc::vec::Vec;

/// A thread. One that has stopped is never mistaken for a newer one in its place.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Tid {
    slot: u32,
    life: u32,
}

impl Tid {
    /// As one number, for a host in another language to keep.
    pub fn number(self) -> u64 {
        (self.life as u64) << 32 | self.slot as u64
    }
    /// Of a `number`. Any other is a thread that has stopped.
    pub fn of(number: u64) -> Tid {
        Tid { slot: number as u32, life: (number >> 32) as u32 }
    }
}

#[derive(Clone, Debug, PartialEq)]
#[allow(clippy::large_enum_variant)] // every thread is in each of them in turn
pub enum Status {
    Running,
    /// Its `sync` found this at once. It gets it in the round after, as it would if it had been waiting.
    Heard(Addr, Key),
    /// In a `sync`, for an entry after `since`, giving up at `till` if there is one.
    Waiting { want: Box<Want>, since: Key, till: Option<Rat> },
}

/// How a `defonce` is getting on.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Doing {
    Running,
    Done,
    /// Its block had an error, or its thread was stopped. The next to come to it runs its own.
    Free,
}

/// How a thread finds a `defonce`. See `Sched::once`.
#[derive(Clone, Debug, PartialEq)]
pub enum Once<V> {
    /// It has been defined.
    Have(Entry<V>),
    /// This thread is in its block already.
    Inside,
    /// It is this thread's to run. What was there before, if anything.
    Yours(Option<Entry<V>>),
    /// Another thread has it. `sync` on the name, and then ask again.
    Taken(Entry<V>),
}

#[derive(Clone, Debug)]
pub struct Thread<X> {
    pub path: Path,
    pub prio: i32,
    pub name: Name,
    pub time: Rat,
    pub round: u32,
    pub n: u64,
    pub status: Status,
    /// What the host keeps with it.
    pub own: X,
    kids: u32,
    /// The entry that last woke it, until it sleeps. `sync_till` looks from there: a thread acts in the round after its
    /// cue, and would miss a change of tempo in between.
    last: Option<Key>,
    /// What its `sync`s have heard at this moment, in order.
    heard: Vec<Key>,
    /// What it was waiting for when it was woken into this moment.
    awaited: Vec<Addr>,
    /// Where it is in the queue.
    due: Option<Key>,
}

impl<X> Thread<X> {
    fn new(path: Path, prio: i32, name: Name, time: Rat, round: u32, own: X) -> Self {
        let (heard, awaited) = (Vec::new(), Vec::new());
        Thread { path, prio, name, time, round, n: 0, status: Status::Running, own, kids: 0, last: None, heard, awaited, due: None }
    }
    pub fn key(&self) -> Key {
        self.at(self.time, self.round)
    }
    /// Time has moved, so what it heard is behind it.
    fn moved_on(&mut self) {
        self.last = None;
        self.heard.clear();
        self.awaited.clear();
    }
    fn at(&self, time: Rat, round: u32) -> Key {
        Key { time, round, prio: self.prio, name: self.name.clone(), path: self.path.clone(), n: self.n }
    }
}

/// The most a thread's `sync`s can hear at one moment. Past this it is taken to be going round for ever without time moving,
/// as two loops that cue each other do. It is counted, not timed, so it always happens at the same place.
pub const MOST_HEARD: usize = 1000;

/// Where changes come from outside: a DAW, a MIDI port, the knobs on the screen.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Source(u32);

/// Changes from outside come before anything a thread does at the same moment.
pub const OUTSIDE: i32 = -100;

struct Outside {
    path: Path,
    /// How many changes it has sent.
    n: u64,
    /// Everything it has for before this is in.
    promised: Rat,
    /// How many are waiting for it: once for each thread and address.
    waited: usize,
}

/// Whose turn it is, and what its `sync` found. None if it slept, has just started, or gave up waiting.
#[derive(Clone, Debug)]
pub struct Woke<V> {
    pub thread: Tid,
    pub saw: Option<Entry<V>>,
}

/// Why a call was refused. It changed nothing, but for `Wait`, which ends the thread's turn.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Refused {
    /// Only the thread whose turn it is can do that, and it is nobody's.
    NoTurn,
    /// It is still another thread's turn.
    TurnTaken,
    /// Something it looks at could still change. Its turn is over. When `next` gives the thread back, do the same again.
    Wait,
    /// A thread, or a new address for a source, from a time that has already been run, or is being run.
    Late { reached: Rat },
    /// A change for before what its source has promised is all in.
    Promised { up_to: Rat },
    /// The source hasn't said it writes there.
    NotYours,
    /// A write at a pattern. Only an address can have a value.
    Pattern,
    /// A DAW's first word, for a time that hasn't been reached. Code could still change the tempo before it.
    TooSoon,
    /// A `sync` in a thread that seems to be going round for ever without time moving. See `MOST_HEARD`.
    Endless,
    /// A `get` further back than the window.
    TooFarBack,
    /// A `get` ahead of its own time, in a `time_warp`. What will be there by then isn't known yet.
    Ahead,
    /// A `set` or `cue` before the thread's own time: in a negative `time_warp`, or after a sleep of less than nothing.
    /// Another thread may have looked there already (decision D3).
    Past,
    /// A `sync` or a `link_sync` in a `time_warp`: it can't wait there.
    Warped,
    /// A tempo or a schedule-ahead that makes no sense, or no time to join a DAW in.
    BadNumber,
}

pub struct Sched<V, X> {
    store: Store<V>,
    slots: Vec<(u32, Option<Thread<X>>)>,
    free: Vec<u32>,
    roots: u32,
    no_name: Name,
    /// Every thread that can run, by the key it runs at.
    queue: BTreeMap<Key, Tid>,
    /// Who is in a `sync` on each address.
    waiting: Vec<BTreeSet<Tid>>,
    sources: Vec<Outside>,
    /// Which sources write at each address. Nobody waits for an address with none.
    writers: Vec<Vec<Source>>,
    /// The last thread to be held in its turn, and what for: that source must promise past that time.
    held: Option<(Tid, Source, Rat)>,
    turn: Option<Tid>,
    window: Rat,
    /// Everything before this has been run, for good.
    reached: Rat,
    /// When the last turn was. It can be after `reached`, if a thread has begun to wait for something not promised yet.
    moment: Option<Rat>,
}

impl<V: Plain, X> Sched<V, X> {
    /// A `get` can look back as far as `window`.
    pub fn new(window: Rat) -> Self {
        Sched {
            store: Store::default(),
            slots: Vec::new(),
            free: Vec::new(),
            roots: 0,
            no_name: Name::from(""),
            queue: BTreeMap::new(),
            waiting: Vec::new(),
            sources: Vec::new(),
            writers: Vec::new(),
            held: None,
            turn: None,
            window,
            reached: Rat::ZERO,
            moment: None,
        }
    }

    pub fn store(&self) -> &Store<V> {
        &self.store
    }

    /// Everything before this has been run, for good.
    pub fn reached(&self) -> Rat {
        self.reached
    }

    pub fn thread(&self, t: Tid) -> Option<&Thread<X>> {
        self.slots.get(t.slot as usize).filter(|(life, _)| *life == t.life)?.1.as_ref()
    }
    fn thread_mut(&mut self, t: Tid) -> Option<&mut Thread<X>> {
        self.slots.get_mut(t.slot as usize).filter(|(life, _)| *life == t.life)?.1.as_mut()
    }

    pub fn threads(&self) -> impl Iterator<Item = (Tid, &Thread<X>)> {
        self.slots.iter().enumerate().filter_map(|(i, (life, th))| Some((Tid { slot: i as u32, life: *life }, th.as_ref()?)))
    }

    /// What the host keeps with a thread.
    pub fn own_mut(&mut self, t: Tid) -> Option<&mut X> {
        self.thread_mut(t).map(|th| &mut th.own)
    }

    pub fn addr(&mut self, name: &str) -> Addr {
        self.store.addr(name)
    }

    /// A pattern such as `/midi*/note_on`, for `get`, `sync` and `writes`. It takes in every address it matches, whether
    /// or not anyone has heard of it yet. See `pattern.rs` for what one can have in it.
    pub fn pattern(&mut self, text: &str) -> Addr {
        self.store.pattern(text)
    }

    fn me(&mut self) -> Result<(Tid, &mut Thread<X>), Refused> {
        let t = self.turn.ok_or(Refused::NoTurn)?;
        Ok((t, self.thread_mut(t).ok_or(Refused::NoTurn)?))
    }

    /// The thread whose turn it is.
    pub fn current(&self) -> Option<Tid> {
        self.turn
    }

    // Threads

    fn add(&mut self, th: Thread<X>) -> Tid {
        let slot = self.free.pop().unwrap_or_else(|| {
            self.slots.push((0, None));
            self.slots.len() as u32 - 1
        });
        let place = &mut self.slots[slot as usize];
        place.1 = Some(th);
        let t = Tid { slot, life: place.0 };
        self.queue_up(t);
        t
    }

    /// Whether a thread can still start at `time`.
    fn not_late(&self, time: Rat) -> Result<(), Refused> {
        match self.moment {
            _ if time < self.reached => Err(Refused::Late { reached: self.reached }),
            Some(now) if time <= now => Err(Refused::Late { reached: now }),
            _ => Ok(()),
        }
    }

    /// Whether any thread has been started, by the host or for it.
    pub fn had_threads(&self) -> bool {
        self.roots > 0
    }

    /// A thread with no parent, from `time`.
    pub fn start(&mut self, time: Rat, prio: Priority, own: X) -> Result<Tid, Refused> {
        self.not_late(time)?;
        let path = Path::from([self.roots]);
        self.roots += 1;
        Ok(self.add(Thread::new(path, prio.level(), self.no_name.clone(), time, 0, own)))
    }

    /// Starts a thread at this moment, in the round after this one, so it sees everything this thread does before it next
    /// sleeps or waits (decision D8). It belongs to the same `live_loop`, and
    /// has this thread's priority if it isn't given one.
    pub fn spawn(&mut self, prio: Option<Priority>, own: X) -> Result<Tid, Refused> {
        let name = self.me()?.1.name.clone();
        self.child(name, prio, own)
    }

    /// Starts the thread of the `live_loop` called `name`. The host makes sure that no two at once have one name, as
    /// `Session::spawn_loop` does.
    ///
    /// A thread never changes its priority. If a `live_loop`'s is edited, the host starts it again, at the top of the loop:
    /// this, and then `stop` (`Session::again`).
    pub fn spawn_loop(&mut self, name: &str, prio: Option<Priority>, own: X) -> Result<Tid, Refused> {
        self.child(name.into(), prio, own)
    }

    fn child(&mut self, name: Name, prio: Option<Priority>, own: X) -> Result<Tid, Refused> {
        let th = self.me()?.1;
        let path = th.path.iter().copied().chain([th.kids]).collect();
        th.kids += 1;
        th.n += 1;
        let prio = prio.map_or(th.prio, Priority::level);
        let child = Thread::new(path, prio, name, th.time, th.round + 1, own);
        Ok(self.add(child))
    }

    /// The thread has ended, or its code went wrong: its turn is over and it is gone.
    pub fn stop(&mut self) -> Result<Thread<X>, Refused> {
        let t = self.me()?.0;
        self.kill(t).ok_or(Refused::NoTurn)
    }

    /// Ends a thread at any moment: in its turn, asleep or in a `sync`. What it did stays, it does nothing more, and
    /// nothing else changes. Its path and how much it had done (`n`) are all a replay needs to know
    /// (`failures_eq_reference` in the model). None if it is gone already.
    pub fn kill(&mut self, t: Tid) -> Option<Thread<X>> {
        self.thread(t)?;
        let place = self.slots.get_mut(t.slot as usize)?;
        let th = place.1.take()?;
        place.0 = place.0.wrapping_add(1);
        self.free.push(t.slot);
        if let Some(k) = &th.due {
            self.queue.remove(k);
        }
        if let Status::Waiting { want, .. } = &th.status {
            self.wait_no_more(t, &want.asks);
        }
        if self.turn == Some(t) {
            self.turn = None;
        }
        Some(th)
    }

    /// Ends the thread at `path` and every thread it started, and they started: a whole run, as Stop does.
    pub fn kill_under(&mut self, path: &[u32]) -> Vec<Thread<X>> {
        self.under(path).into_iter().filter_map(|t| self.kill(t)).collect()
    }

    pub(crate) fn under(&self, path: &[u32]) -> Vec<Tid> {
        self.threads().filter(|(_, th)| th.path.starts_with(path)).map(|(t, _)| t).collect()
    }

    // The queue

    /// The key a thread runs at next, if it can run.
    fn next_key(&self, th: &Thread<X>) -> Option<Key> {
        match &th.status {
            Status::Running | Status::Heard(..) => Some(th.key()),
            Status::Waiting { want, since, till } => {
                let found = self.store.sync(want, since).map(|(_, (k, _))| (k.time, k.round + 1));
                match (found, *till) {
                    (Some((time, _)), Some(till)) if till <= time => Some(th.at(till, 0)),
                    (Some((time, round)), _) => Some(th.at(time, round)),
                    (None, till) => till.map(|till| th.at(till, 0)),
                }
            }
        }
    }

    fn queue_up(&mut self, t: Tid) {
        let Some(th) = self.thread(t) else { return };
        let due = self.next_key(th);
        if due == th.due {
            return;
        }
        if let Some(old) = &th.due {
            let old = old.clone();
            self.queue.remove(&old);
        }
        if let Some(k) = &due {
            self.queue.insert(k.clone(), t);
        }
        if let Some(th) = self.thread_mut(t) {
            th.due = due;
        }
    }

    /// The thread's turn is over.
    fn done(&mut self) {
        if let Some(t) = self.turn.take() {
            self.queue_up(t);
        }
    }

    fn wait_no_more(&mut self, t: Tid, asks: &[Ask]) {
        for a in asks.iter().map(|a| a.at) {
            if self.waiting.get_mut(a.0 as usize).is_some_and(|w| w.remove(&t)) {
                self.count(a, |n| n - 1);
            }
        }
    }

    /// Everyone who writes at `a` has one more, or one fewer, waiting for them.
    fn count(&mut self, a: Addr, change: fn(usize) -> usize) {
        for s in self.store.meets(a).iter().filter_map(|a| self.writers.get(a.0 as usize)).flatten() {
            let n = &mut self.sources[s.0 as usize].waited;
            *n = change(*n);
        }
    }

    /// When the next thread is due, if any is.
    pub fn next_due(&self) -> Option<Rat> {
        self.queue.keys().next().map(|k| k.time)
    }

    /// When `t` is due, if it is asleep.
    pub fn due(&self, t: Tid) -> Option<Rat> {
        self.thread(t).and_then(|th| th.due.as_ref()).map(|k| k.time)
    }

    /// Who must promise more before `t` can have its turn at `time`.
    fn wanting(&self, t: Tid, time: Rat) -> Option<Source> {
        if let Some((_, s, at)) = self.held.filter(|h| h.0 == t) {
            if self.sources[s.0 as usize].promised <= at {
                return Some(s);
            }
        }
        self.sources.iter().position(|o| o.waited > 0 && o.promised <= time).map(|i| Source(i as u32))
    }

    /// Who the next thread is waiting for, if a promise is all it needs. If this doesn't change for long, that source is
    /// stuck.
    pub fn waiting_for(&self) -> Option<Source> {
        let (key, &t) = self.queue.first_key_value()?;
        self.wanting(t, key.time)
    }

    /// Gives the least thread its turn, if it is due before `up_to`. None when everything before `up_to` has been run, or
    /// when that thread has to wait for a promise.
    pub fn next(&mut self, up_to: Rat) -> Result<Option<Woke<V>>, Refused> {
        if self.turn.is_some() {
            return Err(Refused::TurnTaken);
        }
        let least = self.queue.first_key_value().filter(|(k, _)| k.time < up_to).map(|(k, &t)| (k.time, k.round, t));
        let Some((time, round, t)) = least.filter(|&(time, _, t)| self.wanting(t, time).is_none()) else {
            // whoever waits could still be woken as early as what they wait for is promised
            let waited = self.sources.iter().filter(|o| o.waited > 0).map(|o| o.promised);
            let all = waited.chain(least.map(|(time, _, _)| time)).fold(up_to, Rat::min);
            self.reached = self.reached.max(all);
            return Ok(None);
        };
        self.queue.pop_first();
        self.turn = Some(t);
        self.moment = Some(time);
        let th = self.me()?.1;
        th.due = None;
        let (want, since) = match core::mem::replace(&mut th.status, Status::Running) {
            Status::Waiting { want, since, .. } => (want, since),
            Status::Heard(addr, key) => return Ok(Some(Woke { thread: t, saw: self.store.entry_at(addr, &key) })),
            Status::Running => return Ok(Some(Woke { thread: t, saw: None })),
        };
        th.n += 1;
        if time != th.time {
            th.moved_on();
        }
        (th.time, th.round) = (time, round);
        // round 0 is the time it gave up at: a cue wakes it in the round after
        let saw = if round == 0 { None } else { self.store.sync(&want, &since).map(|(a, e)| Store::entry(a, e)) };
        let th = self.me()?.1;
        th.last = saw.as_ref().map(|e| e.key.clone());
        // `sync`, and not `sync_till`
        if want.not_by.is_some() {
            if time != since.time {
                th.awaited = want.asks.iter().map(|a| a.at).collect();
            }
            th.heard.extend(th.last.clone());
        }
        self.wait_no_more(t, &want.asks);
        Ok(Some(Woke { thread: t, saw }))
    }

    // Entries

    fn put(&mut self, addr: Addr, key: Key, val: V) {
        self.store.insert(addr, key, val);
        for i in 0..self.store.meets(addr).len() {
            let on = self.store.meets(addr)[i];
            for t in self.waiting.get(on.0 as usize).cloned().unwrap_or_default() {
                self.queue_up(t);
            }
        }
    }

    // Changes from outside

    /// Somewhere for changes to come from, by a name that is the same in every session, such as a MIDI port's. A new one has
    /// promised nothing. Asking again for a name gives the same source, so a port can close and open again.
    ///
    /// Of two changes at the same time from different sources, the one whose name sorts first comes first. The order they
    /// were added in makes no difference. Two sources must not share a name: the host tells two devices called the same
    /// thing apart.
    pub fn source(&mut self, name: &str) -> Source {
        // no thread is ever here, or below it
        let path: Path = core::iter::once(u32::MAX).chain(name.bytes().map(u32::from)).collect();
        if let Some(i) = self.sources.iter().position(|o| o.path == path) {
            return Source(i as u32);
        }
        self.sources.push(Outside { path, n: 0, promised: Rat::ZERO, waited: 0 });
        Source(self.sources.len() as u32 - 1)
    }

    /// `source` writes at `addr` from here on, or at anything a pattern matches. It must have promised past everything that has been run, since that was
    /// run without waiting for it. In a thread's turn, the thread waits for that.
    pub fn writes(&mut self, source: Source, addr: Addr) -> Result<(), Refused> {
        let promised = self.sources.get(source.0 as usize).ok_or(Refused::NotYours)?.promised;
        let i = addr.0 as usize;
        if self.writers.len() <= i {
            self.writers.resize_with(i + 1, Vec::new);
        }
        if self.writers[i].contains(&source) {
            return Ok(());
        }
        if self.turn.is_some() {
            let now = self.me()?.1.time;
            if promised <= now {
                return self.hold(source, now);
            }
        }
        self.not_late(promised)?;
        self.writers[i].push(source);
        let waiting = self.store.meets(addr).iter().filter_map(|a| self.waiting.get(a.0 as usize)).map(|w| w.len()).sum::<usize>();
        self.sources[source.0 as usize].waited += waiting;
        Ok(())
    }

    /// Everything `source` has for before `up_to` is in. It can't take that back.
    pub fn promise(&mut self, source: Source, up_to: Rat) -> Result<(), Refused> {
        let o = self.sources.get_mut(source.0 as usize).ok_or(Refused::NotYours)?;
        o.promised = o.promised.max(up_to);
        Ok(())
    }

    /// Whether `source` can send a change for `addr` at `time`.
    pub(crate) fn can_send(&self, source: Source, addr: Addr, time: Rat) -> Result<(), Refused> {
        if self.store.is_pattern(addr) {
            return Err(Refused::Pattern);
        }
        if !self.store.meets(addr).iter().filter_map(|a| self.writers.get(a.0 as usize)).any(|w| w.contains(&source)) {
            return Err(Refused::NotYours);
        }
        let up_to = self.sources[source.0 as usize].promised;
        if time < up_to { Err(Refused::Promised { up_to }) } else { Ok(()) }
    }

    /// The key of the next change `source` sends, for `time`.
    pub(crate) fn sends(&self, source: Source, time: Rat) -> Result<Key, Refused> {
        let o = self.sources.get(source.0 as usize).ok_or(Refused::NotYours)?;
        Ok(Key { time, round: 0, prio: OUTSIDE, name: self.no_name.clone(), path: o.path.clone(), n: o.n })
    }

    /// A change from outside. It can turn up at any moment, however far things have been run, but not for before what
    /// its source has promised. Two at the same time count in the order they are sent.
    pub fn deliver(&mut self, source: Source, addr: Addr, time: Rat, val: V) -> Result<(), Refused> {
        self.can_send(source, addr, time)?;
        let key = self.sends(source, time)?;
        self.sources[source.0 as usize].n += 1;
        self.put(addr, key, val);
        Ok(())
    }

    /// A change of the engine's own, for a `time` that hasn't been run: it comes with those from outside, and nobody has
    /// to wait for it.
    pub(crate) fn note(&mut self, addr: Addr, time: Rat, val: V) {
        let own = self.source("");
        let Ok(key) = self.sends(own, time) else { return };
        self.sources[own.0 as usize].n += 1;
        self.put(addr, key, val);
    }

    /// The thread's turn is over until `source` has promised past `at`.
    fn hold(&mut self, source: Source, at: Rat) -> Result<(), Refused> {
        self.held = Some((self.me()?.0, source, at));
        self.done();
        Err(Refused::Wait)
    }

    /// Makes sure that nothing the thread would find at `addrs`, `back` before now, could still change.
    pub(crate) fn sure(&mut self, addrs: impl IntoIterator<Item = Addr>, back: Rat) -> Result<(), Refused> {
        let at = self.me()?.1.time - back;
        let writers = addrs.into_iter().flat_map(|a| self.store.meets(a)).filter_map(|a| self.writers.get(a.0 as usize)).flatten();
        match writers.copied().find(|s| self.sources[s.0 as usize].promised <= at) {
            Some(s) => self.hold(s, at),
            None => Ok(()),
        }
    }

    /// How far back a `get` can look.
    pub(crate) fn window(&self) -> Rat {
        self.window
    }

    /// Drops what no `get` can reach any more.
    pub fn trim(&mut self) {
        self.store.trim(self.reached - self.window);
    }

    // What a thread does in its turn

    /// `set` or `cue`, `ahead` of its time in a positive `time_warp`. A negative one counts as none: a write into the
    /// past could change what another thread has already read (decision D3).
    pub fn set(&mut self, addr: Addr, val: V, ahead: Rat) -> Result<(), Refused> {
        if self.store.is_pattern(addr) {
            return Err(Refused::Pattern);
        }
        let th = self.me()?.1;
        let key = if ahead > Rat::ZERO { th.at(th.time + ahead, 0) } else { th.key() };
        th.n += 1;
        self.put(addr, key, val);
        Ok(())
    }

    /// The newest entry before this moment, or `back` before it. What this thread did at this moment counts too, and so
    /// does what came from outside, and what was there when the cue that woke it was sent. What another thread does at
    /// this very moment doesn't, whichever of them comes first (decision D25).
    pub fn get(&mut self, addrs: &[Addr], back: Rat) -> Result<Option<Entry<V>>, Refused> {
        let asks: Vec<Ask> = addrs.iter().map(|a| (*a).into()).collect();
        self.get_if(&asks, back)
    }

    /// `get`, asking something of the values too. It looks through the window, and at what each address had as the window
    /// began, and no further.
    pub fn get_if(&mut self, asks: &[Ask], back: Rat) -> Result<Option<Entry<V>>, Refused> {
        let key = self.looks(asks.iter().map(|a| a.at), back)?;
        let floor = self.me()?.1.time - self.window;
        Ok(self.store.get_settled(asks, &key, floor))
    }

    /// Everything so far, from every thread that has come before this one at this very moment too. This is how to take a
    /// name: of two threads that want one, the first gets it, and the second sees that it has gone. A `get` in a program
    /// is never this.
    pub fn get_so_far(&mut self, addrs: &[Addr]) -> Result<Option<Entry<V>>, Refused> {
        let key = self.looks(addrs.iter().copied(), Rat::ZERO)?;
        Ok(self.store.get(addrs, &key))
    }

    /// For a `defonce`, defined at `def`, with `name` for who has it. If it is this thread's, `running` is written there
    /// at once, so nobody else runs it (`runs_once` in the model). `doing` reads what is there. With `again` it is run even if it has been defined, but never by two threads at a time.
    pub fn once(&mut self, def: Addr, name: Addr, running: V, doing: impl Fn(&V) -> Doing, again: bool) -> Result<Once<V>, Refused> {
        if !again {
            if let Some(e) = self.get(&[def], Rat::ZERO)? {
                return Ok(Once::Have(e));
            }
        }
        let me = self.me()?.1;
        let (key, path) = (me.key(), me.path.clone());
        if self.store.get(&[name], &key).is_some_and(|e| e.key.path == path && doing(&e.val) == Doing::Running) {
            return Ok(Once::Inside);
        }
        match self.get_so_far(&[name])? {
            Some(e) if doing(&e.val) == Doing::Running || !again && doing(&e.val) == Doing::Done => Ok(Once::Taken(e)),
            was => {
                self.set(name, running, Rat::ZERO)?;
                Ok(Once::Yours(was))
            }
        }
    }

    /// Where the thread looks from, once that is sure.
    fn looks(&mut self, addrs: impl IntoIterator<Item = Addr>, back: Rat) -> Result<Key, Refused> {
        self.me()?;
        if back < Rat::ZERO {
            return Err(Refused::Ahead);
        }
        if back > self.window {
            return Err(Refused::TooFarBack);
        }
        self.sure(addrs, back)?;
        let th = self.me()?.1;
        let key = th.at(th.time - back, th.round);
        th.n += 1;
        Ok(key)
    }

    /// The next entry at any of `addrs`, at or after this moment, that it hasn't heard and didn't write. A `live_loop`'s
    /// automatic cue at this moment counts only if the thread was waiting for it when the moment came.
    ///
    /// If None, its turn is over, and `next` gives it back with what it found. That is so even if there is one already:
    /// the thread goes on in the round after it, where a `get` sees what was set before it. If the thread is past that
    /// round, it gets it here and carries on.
    ///
    /// Nothing here depends on where the thread comes in the order (`session_sync` in the model).
    pub fn sync(&mut self, addrs: &[Addr]) -> Result<Option<Entry<V>>, Refused> {
        let asks: Vec<Ask> = addrs.iter().map(|a| (*a).into()).collect();
        self.sync_if(&asks)
    }

    /// `sync`, asking something of the values too. It sleeps through whatever its guards don't take.
    pub fn sync_if(&mut self, asks: &[Ask]) -> Result<Option<Entry<V>>, Refused> {
        if self.me()?.1.heard.len() >= MOST_HEARD {
            return Err(Refused::Endless);
        }
        // it looks at its own moment, as a `get` does
        self.sure(asks.iter().map(|a| a.at), Rat::ZERO)?;
        let want = self.wanted(asks)?;
        let (found, key) = self.already(&want)?;
        let Some(e) = found else {
            self.wait(want, key, None)?;
            return Ok(None);
        };
        let th = self.me()?.1;
        th.n += 1;
        if let Err(i) = th.heard.binary_search(&e.key) {
            th.heard.insert(i, e.key.clone());
        }
        if e.key.round < th.round {
            return Ok(Some(e));
        }
        th.round = e.key.round + 1;
        th.last = Some(e.key.clone());
        th.status = Status::Heard(e.addr, e.key);
        self.done();
        Ok(None)
    }

    /// Whether a `sync` would find something at once.
    pub(crate) fn finds_now(&mut self, asks: &[Ask]) -> Result<bool, Refused> {
        let want = self.wanted(asks)?;
        Ok(self.already(&want)?.0.is_some())
    }

    /// Which of `asks` took this entry: the first that does.
    pub fn which(&self, asks: &[Ask], e: &Entry<V>) -> Option<usize> {
        asks.iter().position(|ask| self.store.is_for(ask, e))
    }

    fn wanted(&mut self, asks: &[Ask]) -> Result<Want, Refused> {
        let t = self.me()?.0;
        let th = self.thread(t).ok_or(Refused::NoTurn)?;
        let late = asks.iter().any(|a| self.store.is_loop_cue(a.at) || self.store.is_pattern(a.at));
        let late = late.then(|| (th.awaited.clone(), th.time));
        Ok(Want { asks: asks.into(), late, not_by: Some(th.path.clone()) })
    }

    fn already(&mut self, want: &Want) -> Result<(Option<Entry<V>>, Key), Refused> {
        let t = self.me()?.0;
        let th = self.thread(t).ok_or(Refused::NoTurn)?;
        let key = th.key();
        Ok((self.store.missed(want, &th.heard, &key), key))
    }

    /// `sync`, giving up at `till`. False if that time has come already, and the thread carries on.
    pub fn sync_till(&mut self, addrs: &[Addr], till: Rat) -> Result<bool, Refused> {
        let th = self.me()?.1;
        if till <= th.time {
            th.n += 1;
            return Ok(false);
        }
        let since = th.last.clone().unwrap_or_else(|| th.key());
        self.wait(Want { asks: addrs.iter().map(|a| (*a).into()).collect(), late: None, not_by: None }, since, Some(till))?;
        Ok(true)
    }

    fn wait(&mut self, want: Want, since: Key, till: Option<Rat>) -> Result<(), Refused> {
        let (t, th) = self.me()?;
        th.n += 1;
        let addrs: Vec<Addr> = want.asks.iter().map(|a| a.at).collect();
        th.status = Status::Waiting { want: Box::new(want), since, till };
        for a in addrs {
            let i = a.0 as usize;
            if self.waiting.len() <= i {
                self.waiting.resize_with(i + 1, BTreeSet::new);
            }
            if self.waiting[i].insert(t) {
                self.count(a, |n| n + 1);
            }
        }
        self.done();
        Ok(())
    }

    /// Sleeps until `time`. False if that time has come already, and the thread carries on.
    pub fn sleep_until(&mut self, time: Rat) -> Result<bool, Refused> {
        let th = self.me()?.1;
        th.n += 1;
        if time <= th.time {
            return Ok(false);
        }
        (th.time, th.round) = (time, 0);
        th.moved_on();
        self.done();
        Ok(true)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A thread killed in a `sync` leaves nothing behind. Every Stop would leak otherwise, and everyone would wait for
    /// promises that nobody needs.
    #[test]
    fn a_killed_thread_leaves_nothing_behind() {
        let mut s: Sched<i32, ()> = Sched::new(Rat::ONE);
        let on = ["/a", "/b"].map(|a| s.addr(a));
        let from = s.source("knob");
        s.writes(from, on[0]).unwrap();
        for i in 0..6 {
            let at = |more: i128| Rat::from(10 * i + more);
            s.promise(from, at(1)).unwrap();
            assert!(s.next(at(0)).unwrap().is_none());
            let t = s.start(at(0), Priority::MEDIUM, ()).unwrap();
            s.next(at(5)).unwrap().unwrap();
            s.sync(&[on[0], on[1], on[0]]).unwrap();
            assert_eq!(s.sources[0].waited, 1);
            if i % 2 == 0 {
                // it hears something first
                s.deliver(from, on[0], at(2), 1).unwrap();
                s.promise(from, at(3)).unwrap();
                s.next(at(5)).unwrap().unwrap();
            }
            s.kill(t).unwrap();
            assert_eq!(s.sources[0].waited, 0);
        }
        assert!(s.queue.is_empty() && s.waiting.iter().all(|w| w.is_empty()));
        assert_eq!(s.slots.len(), 1);
    }
}
