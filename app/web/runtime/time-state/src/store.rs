// SPDX-License-Identifier: AGPL-3.0-or-later
//! Time State's entries. A `set`, a `cue`, a MIDI note, a knob turn and a tempo change are all entries: a value at an
//! address, with a key. State and events are the same thing.

use crate::data::Plain;
use crate::guard::Ask;
use crate::key::{Key, Path};
use crate::pattern::{Pattern, is_pattern};
use crate::rat::Rat;
use alloc::collections::{BTreeMap, BTreeSet};
use alloc::string::String;
use alloc::sync::Arc;
use alloc::vec;
use alloc::vec::Vec;

/// An address, or a pattern of them, as a number. `Sched::addr` and `Sched::pattern` give a name its number.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Addr(pub(crate) u32);

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Entry<V> {
    pub addr: Addr,
    pub key: Key,
    pub val: V,
}

/// What a thread waits for.
#[derive(Clone, Debug, PartialEq)]
pub struct Want {
    pub asks: Vec<Ask>,
    /// It is too late for what any `live_loop` cues by itself at this time, but for these.
    pub(crate) late: Option<(Vec<Addr>, Rat)>,
    /// Nor does it count what this thread wrote: itself.
    pub(crate) not_by: Option<Path>,
}

/// Each address's entries, in key order.
///
/// Names are compared once, when one is new: with every pattern so far, or a new pattern with every name so far. After
/// that it is all numbers.
#[derive(Clone, Debug)]
pub struct Store<V> {
    names: BTreeMap<Arc<str>, Addr>,
    /// The name of each number.
    called: Vec<Arc<str>>,
    patterns: BTreeMap<String, (Addr, Pattern)>,
    /// For each number, itself and every other one that some address matches both of.
    meets: Vec<Vec<Addr>>,
    /// Which numbers are patterns. Nothing is ever written at one.
    pattern: Vec<bool>,
    by_addr: Vec<Vec<(Key, V)>>,
    loops: BTreeSet<Addr>,
}

/// Where a `live_loop` cues its own name each time round.
const LOOP_CUES: &str = "/live_loop/";

impl<V> Default for Store<V> {
    fn default() -> Self {
        Store {
            names: BTreeMap::new(),
            called: Vec::new(),
            patterns: BTreeMap::new(),
            meets: Vec::new(),
            pattern: Vec::new(),
            by_addr: Vec::new(),
            loops: BTreeSet::new(),
        }
    }
}

impl<V: Plain> Store<V> {
    pub(crate) fn addr(&mut self, name: &str) -> Addr {
        if let Some(&a) = self.names.get(name) {
            return a;
        }
        let plain = Pattern::plain(name);
        let others = self.patterns.iter().filter(|(text, (_, p))| *text == name || p.meets(&plain)).map(|(_, (a, _))| *a);
        let a = self.add(name, others.collect(), false);
        self.names.insert(name.into(), a);
        if name.starts_with(LOOP_CUES) {
            self.loops.insert(a);
        }
        a
    }

    /// A pattern, or an address if that is all it is. A pattern matches an address spelled just as it is, too.
    pub(crate) fn pattern(&mut self, text: &str) -> Addr {
        if !is_pattern(text) {
            return self.addr(text);
        }
        if let Some((a, _)) = self.patterns.get(text) {
            return *a;
        }
        let new = Pattern::new(text);
        let names = self.names.iter().filter(|(name, _)| &***name == text || new.meets(&Pattern::plain(name))).map(|(_, a)| *a);
        let others = self.patterns.values().filter(|(_, p)| new.meets(p)).map(|(a, _)| *a);
        let a = self.add(text, names.chain(others).collect(), true);
        self.patterns.insert(text.into(), (a, new));
        a
    }

    fn add(&mut self, name: &str, others: Vec<Addr>, pattern: bool) -> Addr {
        let a = Addr(self.meets.len() as u32);
        for o in &others {
            self.meets[o.0 as usize].push(a);
        }
        self.meets.push(vec![a].into_iter().chain(others).collect());
        self.pattern.push(pattern);
        self.called.push(name.into());
        a
    }

    /// `a` itself, and every other number that some address matches both of.
    pub(crate) fn meets(&self, a: Addr) -> &[Addr] {
        self.meets.get(a.0 as usize).map_or(&[], |v| v)
    }

    pub(crate) fn is_pattern(&self, a: Addr) -> bool {
        self.pattern.get(a.0 as usize).is_some_and(|p| *p)
    }

    /// Every address that `at` takes in.
    fn all(&self, at: Addr) -> impl Iterator<Item = Addr> + '_ {
        let all = if self.is_pattern(at) { self.meets(at) } else { self.meets(at).get(..1).unwrap_or(&[]) };
        all.iter().copied().filter(|a| !self.is_pattern(*a))
    }

    pub(crate) fn is_for(&self, ask: &Ask, e: &Entry<V>) -> bool {
        self.all(ask.at).any(|a| a == e.addr) && self.takes(ask, e.addr, &e.val)
    }

    fn takes(&self, ask: &Ask, at: Addr, val: &V) -> bool {
        ask.guard.as_ref().is_none_or(|g| g.takes(&self.called[at.0 as usize], val.data()))
    }

    /// Whether a `live_loop` cues its own name here.
    pub(crate) fn is_loop_cue(&self, a: Addr) -> bool {
        self.loops.contains(&a)
    }

    fn at(&self, a: Addr) -> &[(Key, V)] {
        self.by_addr.get(a.0 as usize).map_or(&[], |v| v)
    }

    pub(crate) fn entry(addr: Addr, (key, val): &(Key, V)) -> Entry<V> {
        Entry { addr, key: key.clone(), val: val.clone() }
    }

    pub(crate) fn insert(&mut self, addr: Addr, key: Key, val: V) {
        let i = addr.0 as usize;
        if self.by_addr.len() <= i {
            self.by_addr.resize_with(i + 1, Vec::new);
        }
        let list = &mut self.by_addr[i];
        // nearly always the newest
        let place = if list.last().is_none_or(|(k, _)| *k < key) { list.len() } else { list.partition_point(|(k, _)| *k < key) };
        list.insert(place, (key, val));
    }

    /// The newest entry at any of `addrs` before `key`.
    pub fn get(&self, addrs: &[Addr], key: &Key) -> Option<Entry<V>> {
        let newest = |&at: &Addr| self.newest(at, key, None, |_, _| true);
        addrs.iter().filter_map(newest).max_by(|(_, x), (_, y)| x.0.cmp(&y.0)).map(|(a, e)| Store::entry(a, e))
    }

    /// The same, but what other threads did in `key`'s own round doesn't count (decision D25). So whose turn came first
    /// makes no difference (`get_same_in_any_place` in the model). What came from outside is before them all, and counts.
    ///
    /// It looks no further back than `floor`, and what each address had then. What is older may have been dropped already
    /// (decision D27). That only makes a difference if something is asked of the values: otherwise the newest will do.
    pub(crate) fn get_settled(&self, asks: &[Ask], key: &Key, floor: Rat) -> Option<Entry<V>> {
        let settled = |k: &Key| (k.time, k.round) != (key.time, key.round) || k.prio < key.prio || k.path == key.path;
        let newest = |ask: &Ask| self.newest(ask.at, key, Some(floor), |a, (k, v)| settled(k) && self.takes(ask, a, v));
        asks.iter().filter_map(newest).max_by(|(_, x), (_, y)| x.0.cmp(&y.0)).map(|(a, e)| Store::entry(a, e))
    }

    /// The entry with this very key.
    pub(crate) fn entry_at(&self, addr: Addr, key: &Key) -> Option<Entry<V>> {
        let list = self.at(addr);
        list.binary_search_by(|(k, _)| k.cmp(key)).ok().map(|i| Store::entry(addr, &list[i]))
    }

    fn newest(&self, at: Addr, key: &Key, floor: Option<Rat>, counts: impl Fn(Addr, &(Key, V)) -> bool) -> Option<(Addr, &(Key, V))> {
        let newest = |a: Addr| {
            let list = self.at(a);
            let from = floor.map_or(0, |f| list.partition_point(|(k, _)| k.time < f).saturating_sub(1));
            let to = list.partition_point(|(k, _)| k < key);
            list.get(from..to)?.iter().rfind(|e| counts(a, e)).map(|e| (a, e))
        };
        self.all(at).filter_map(newest).max_by(|(_, x), (_, y)| x.0.cmp(&y.0))
    }

    /// The oldest entry after `key` that `want` counts.
    pub(crate) fn sync(&self, want: &Want, key: &Key) -> Option<(Addr, &(Key, V))> {
        self.oldest(want, |k| k <= key, |_| true)
    }

    /// The oldest entry at `now`'s own time, before it, that `want` counts and that isn't among `heard`, which is in order.
    pub(crate) fn missed(&self, want: &Want, heard: &[Key], now: &Key) -> Option<Entry<V>> {
        let found = self.oldest(want, |k| k.time < now.time, |k| heard.binary_search(k).is_err());
        found.filter(|(_, (k, _))| k < now).map(|(a, e)| Store::entry(a, e))
    }

    fn oldest(&self, want: &Want, before: impl Fn(&Key) -> bool, new: impl Fn(&Key) -> bool) -> Option<(Addr, &(Key, V))> {
        let oldest = |ask: &Ask, a: Addr| {
            let list = self.at(a);
            let from = list.partition_point(|(k, _)| before(k));
            let late = want.late.as_ref().filter(|(but, _)| self.is_loop_cue(a) && !self.meets(a).iter().any(|a| but.contains(a))).map(|(_, now)| *now);
            let counts = |k: &Key| late != Some(k.time) && want.not_by.as_ref() != Some(&k.path) && new(k);
            list[from..].iter().find(|(k, v)| counts(k) && self.takes(ask, a, v)).map(|e| (a, e))
        };
        want.asks.iter().flat_map(|ask| self.all(ask.at).filter_map(move |a| oldest(ask, a))).min_by(|(_, x), (_, y)| x.0.cmp(&y.0))
    }

    /// Drops what no read at `horizon` or later can find: at each address, all but the newest entry before it.
    pub(crate) fn trim(&mut self, horizon: Rat) {
        for list in &mut self.by_addr {
            let before = list.partition_point(|(k, _)| k.time < horizon);
            list.drain(..before.saturating_sub(1));
        }
    }

    pub fn entries(&self) -> impl Iterator<Item = Entry<V>> + '_ {
        self.by_addr.iter().enumerate().flat_map(|(i, l)| l.iter().map(move |e| Store::entry(Addr(i as u32), e)))
    }
}
