// SPDX-License-Identifier: AGPL-3.0-or-later
//! `Session` for C. Times are the host's, in seconds, and beats are floats: they become fractions here. A call that is
//! refused changes nothing and gives one of the negative numbers in `code`.
//!
//! # Safety
//! `s` is from `ts_new` and used by one thread at a time. A pointer and a length are bytes that can be read.
#![allow(clippy::missing_safety_doc)]

use std::collections::BTreeMap;
use std::sync::Arc;
use time_state::{beat_lasts, Addr, Limit, Line, Once, Plain, Priority, Rat, Refused, Session, Source, Tid, Timeline, Value, Warp, Window};

/// The module has one heap, and that is malloc's. Rust can't go on when it is given no memory: it aborts, which traps the
/// module. So the C asks mruby for `room` before a call, and mruby raises NoMemoryError if there isn't that much. What
/// has to work even then, such as ending a thread, has `RESERVE`.
#[cfg(target_arch = "wasm32")]
mod heap {
    use std::alloc::{GlobalAlloc, Layout};
    use std::ptr::null_mut;
    use std::sync::atomic::{AtomicPtr, AtomicUsize, Ordering::Relaxed};
    extern "C" {
        fn malloc(size: usize) -> *mut u8;
        fn realloc(p: *mut u8, size: usize) -> *mut u8;
        fn free(p: *mut u8);
    }
    const RESERVE: usize = 1 << 16;
    static RESERVED: AtomicPtr<u8> = AtomicPtr::new(null_mut());
    /// The longest any list has been. One that is full is made twice as long.
    static LONGEST: AtomicUsize = AtomicUsize::new(0);

    pub fn room() -> usize {
        if RESERVED.load(Relaxed).is_null() {
            RESERVED.store(unsafe { malloc(RESERVE) }, Relaxed);
        }
        // two lists can fill up in one call
        RESERVE + 4 * LONGEST.load(Relaxed)
    }

    fn or_reserve(ask: impl Fn() -> *mut u8) -> *mut u8 {
        let p = ask();
        let reserved = if p.is_null() { RESERVED.swap(null_mut(), Relaxed) } else { null_mut() };
        if reserved.is_null() {
            return p;
        }
        unsafe { free(reserved) };
        ask()
    }

    struct Malloc;
    // malloc aligns to 16 in Emscripten, and nothing here asks for more
    unsafe impl GlobalAlloc for Malloc {
        unsafe fn alloc(&self, l: Layout) -> *mut u8 {
            if l.align() > 16 { null_mut() } else { or_reserve(|| unsafe { malloc(l.size()) }) }
        }
        unsafe fn dealloc(&self, p: *mut u8, _: Layout) {
            unsafe { free(p) }
        }
        unsafe fn realloc(&self, p: *mut u8, _: Layout, size: usize) -> *mut u8 {
            LONGEST.fetch_max(size, Relaxed);
            or_reserve(|| unsafe { realloc(p, size) })
        }
    }
    #[global_allocator]
    static HEAP: Malloc = Malloc;
}
#[cfg(not(target_arch = "wasm32"))]
mod heap {
    pub fn room() -> usize {
        0
    }
}

/// How much memory there has to be before a call, beside what a name or a value given to it needs.
#[no_mangle]
pub extern "C" fn ts_room() -> usize {
    heap::room()
}

/// A value as the runtime writes it (time_state.rb), with the BPM and beat of who sent it. A BPM of 0 is Link's.
#[derive(Clone, Debug, PartialEq)]
struct Kept {
    bytes: Arc<[u8]>,
    bpm: f64,
    beat: f64,
    /// Where its sender was on the wall clock (`Process#wall`).
    wall: f64,
}
impl Plain for Kept {}

/// An empty list, as the runtime writes it: the value of a cue of the session's own, such as a DAW starting.
const EMPTY: &[u8] = b"a\0\0\0\0";

pub struct Host {
    s: Session<Kept>,
    /// The host's time at the session's 0. A whole number of seconds to begin with, so nothing is lost by it.
    base: Option<f64>,
    /// Everything before this has been run.
    ran: Rat,
    ask: Vec<Addr>,
    /// What the last `ts_next`, `ts_sync` or `ts_get` found, and when it was.
    saw: Option<(Kept, f64)>,
    /// The `time_warp`s threads are in. One can wait there, for a `defonce`, so they don't end in any order.
    warps: BTreeMap<i64, Warp>,
    warp: i64,
    outside: Source,
    daw: Option<Source>,
    /// The latest time given to anything from outside. See `heard`.
    told: Rat,
}

/// Whoever is due by now is run up to here past its time, so that what comes from outside is always after it.
const STEP: f64 = 0.000001;
/// A DAW's new tempo is followed within this long.
const SOON: f64 = 0.05;

const NOBODY: i64 = -1;

fn code<T>(r: Result<T, Refused>, ok: impl FnOnce(T) -> i64) -> i64 {
    match r {
        Ok(x) => ok(x),
        Err(e) => match e {
            Refused::Past => -2,
            Refused::Endless => -3,
            Refused::Warped => -4,
            Refused::Ahead => -5,
            Refused::TooFarBack => -6,
            Refused::BadNumber => -7,
            Refused::Late { .. } | Refused::Promised { .. } | Refused::TooSoon => -8,
            Refused::Wait => -9,
            _ => -10,
        },
    }
}

fn rat(x: f64) -> Result<Rat, Refused> {
    Rat::from_f64(x).ok_or(Refused::BadNumber)
}

fn tempo(bpm: f64) -> Result<Rat, Refused> {
    beat_lasts(bpm).ok_or(Refused::BadNumber)
}

fn prio(n: i32) -> Option<Priority> {
    u8::try_from(n).ok().and_then(Priority::new)
}

unsafe fn text<'a>(p: *const u8, len: usize) -> std::borrow::Cow<'a, str> {
    String::from_utf8_lossy(unsafe { bytes(p, len) })
}

unsafe fn bytes<'a>(p: *const u8, len: usize) -> &'a [u8] {
    if len == 0 { &[] } else { unsafe { std::slice::from_raw_parts(p, len) } }
}

impl Host {
    fn time(&mut self, host: f64) -> Result<Rat, Refused> {
        rat(host - *self.base.get_or_insert(host.floor()))
    }
    /// The time to give something from outside, whose clock read `host`: never before what has been run. A clock is a
    /// float, so it can be a hair behind that, or say the same for two notes.
    fn given(&mut self, host: f64) -> Result<Rat, Refused> {
        Ok(self.time(host)?.max(self.ran))
    }
    /// The same for what has happened by now, which the next `ts_next` then gets to whatever its clock says.
    fn heard(&mut self, host: f64) -> Result<Rat, Refused> {
        let t = self.given(host)?;
        self.told = self.told.max(t);
        Ok(t)
    }
    fn host(&self, t: Rat) -> f64 {
        t.to_f64() + self.base.unwrap_or(0.0)
    }
    /// Where a DAW's news comes from. It writes nothing until the first.
    fn daws(&mut self) -> Result<Source, Refused> {
        if let Some(daw) = self.daw {
            return Ok(daw);
        }
        let daw = self.s.source("daw");
        self.s.promise(daw, self.ran)?;
        self.s.tells(daw, Timeline::LINK)?;
        self.daw = Some(daw);
        Ok(daw)
    }
    fn found(&mut self, e: Option<time_state::Entry<Value<Kept>>>) -> bool {
        self.saw = e.map(|e| {
            let at = self.host(e.key.time);
            match e.val {
                Value::Of(v) => (v, at),
                _ => (Kept { bytes: EMPTY.into(), bpm: 0.0, beat: 0.0, wall: at }, at),
            }
        });
        self.saw.is_some()
    }
}

#[no_mangle]
pub extern "C" fn ts_new() -> *mut Host {
    let (Ok(ahead), Ok(per)) = (rat(0.5), tempo(60.0)) else { return std::ptr::null_mut() };
    let Ok(mut s) = Session::new(per, ahead, Window::KEPT, Limit::KEPT) else { return std::ptr::null_mut() };
    let outside = s.source("outside");
    Box::into_raw(Box::new(Host { s, base: None, ran: Rat::ZERO, ask: vec![], saw: None, warps: BTreeMap::new(), warp: 0, outside, daw: None, told: Rat::ZERO }))
}

#[no_mangle]
pub unsafe extern "C" fn ts_free(s: *mut Host) {
    if !s.is_null() {
        drop(unsafe { Box::from_raw(s) });
    }
}

/// Exports one call on the session.
macro_rules! calls {
    ($($(#[$m:meta])* fn $name:ident($h:ident $(, $a:ident: $t:ty)*) $(-> $r:ty)? $body:block)*) => {$(
        $(#[$m])*
        #[no_mangle]
        pub unsafe extern "C" fn $name(s: *mut Host $(, $a: $t)*) $(-> $r)? {
            let $h = unsafe { &mut *s };
            $body
        }
    )*};
}

calls! {
    // The session, from outside any thread

    /// The first run's start. See `Session::begin_at`.
    fn ts_begin(h, at: f64, bpm: f64, ahead: f64) -> i64 {
        let r = h.time(at).and_then(|t| h.s.begin_at(t, tempo(bpm)?, rat(ahead)?));
        code(r, |_| 0)
    }
    /// A run: its thread, or a refusal. `ts_wakes` says when it begins.
    fn ts_start(h, at: f64) -> i64 {
        let r = h.heard(at).and_then(|t| h.s.start_run(t, Priority::MEDIUM));
        code(r, |t| t.number() as i64)
    }
    /// Whose turn it is, of all who are due by `now`, or -1. Due as `ts_due` says it, which is rounded: a host that comes
    /// back at that very time finds the thread. `ts_saw` then says what its `sync` found.
    fn ts_next(h, now: f64) -> i64 {
        // nothing has a time before there is one
        let Ok(by) = h.time(now) else { return -7 };
        let by = by.max(h.told);
        let Ok(step) = rat(STEP) else { return -7 };
        loop {
            let Some(due) = h.s.sched().next_due().filter(|d| *d <= by || h.host(*d) <= now) else {
                // nobody is due before `ran`, so this only says how far it has been run
                return code(h.s.next(h.ran), |_| NOBODY);
            };
            let up_to = due + step;
            h.ran = h.ran.max(up_to);
            for source in [Some(h.outside), h.daw].into_iter().flatten() {
                _ = h.s.promise(source, up_to);
            }
            match h.s.next(up_to) {
                Ok(Some(w)) => {
                    h.found(w.saw);
                    return w.thread.number() as i64;
                }
                // it was for nobody here: a change of tempo, or a thread that went back to sleep
                Ok(None) if h.s.sched().next_due() != Some(due) => {}
                Ok(None) => return -10,
                Err(e) => return code(Err::<(), _>(e), |_| 0),
            }
        }
    }
    /// When the next thread is due, or NaN.
    fn ts_due(h) -> f64 {
        h.s.sched().next_due().map_or(f64::NAN, |t| h.host(t))
    }
    /// When this one is, or NaN if it isn't asleep.
    fn ts_wakes(h, t: i64) -> f64 {
        h.s.sched().due(Tid::of(t as u64)).map_or(f64::NAN, |t| h.host(t))
    }
    /// The host lost this long, so everything is that much later.
    fn ts_hold(h, secs: f64) {
        if let Some(b) = &mut h.base { *b += secs }
    }
    fn ts_trim(h) {
        h.s.trim();
    }
    fn ts_kill(h, t: i64) {
        h.s.kill(Tid::of(t as u64));
    }
    /// A cue from outside, at `at`, which becomes the time it was given.
    fn ts_cue(h, name: *const u8, name_len: usize, val: *const u8, len: usize, at: *mut f64) -> i64 {
        let (name, bytes, at) = unsafe { (text(name, name_len), bytes(val, len), &mut *at) };
        let a = h.s.addr(&name);
        let r = h.heard(*at).and_then(|t| {
            *at = h.host(t);
            h.s.writes(h.outside, a)?;
            h.s.deliver(h.outside, a, t, Value::Of(Kept { bytes: bytes.into(), bpm: 0.0, beat: 0.0, wall: *at }))
        });
        code(r, |_| 0)
    }
    /// The page's tempo. See `Session::start_tempo`.
    fn ts_tempo(h, at: f64, bpm: f64) -> i64 {
        let r = h.given(at).and_then(|t| h.s.start_tempo(t, tempo(bpm)?));
        code(r, |_| 0)
    }
    /// Where a DAW is, heard at `now`: its `beat` sounds at `at`. See `Session::leads`.
    fn ts_daw(h, now: f64, at: f64, beat: f64, bpm: f64) -> i64 {
        let r = h.time(now).and_then(|t| {
            let line = Line { at: h.time(at)?, beat: rat(beat)?, per: tempo(bpm)? };
            // its first word counts from as far as it has been run: until then code could set the tempo
            let t = if h.daw.is_none() { t.min(h.ran) } else { t.max(h.ran) };
            let daw = h.daws()?;
            h.s.leads(daw, Timeline::LINK, t, line, rat(SOON)?)
        });
        code(r, |_| 0)
    }
    /// It started, with its `beat` sounding at `at`.
    fn ts_plays(h, now: f64, at: f64, beat: f64, bpm: f64) -> i64 {
        let r = h.heard(now).and_then(|t| {
            let line = Line { at: h.time(at)?, beat: rat(beat)?, per: tempo(bpm)? };
            h.s.plays(h.daw.ok_or(Refused::NotYours)?, Timeline::LINK, t, Some(line))
        });
        code(r, |_| 0)
    }
    fn ts_stops(h, now: f64) -> i64 {
        let r = h.heard(now).and_then(|t| {
            let daw = h.daws()?;
            h.s.plays(daw, Timeline::LINK, t, None)
        });
        code(r, |_| 0)
    }

    // What the thread whose turn it is does

    fn ts_stop(h) -> i64 {
        code(h.s.stop(), |_| 0)
    }
    /// 1 if its turn is over, as for every call here that can wait.
    fn ts_sleep(h, beats: f64) -> i64 {
        code(rat(beats).and_then(|b| h.s.sleep(b)), i64::from)
    }
    /// Its thread, or -1 if one has that name. No name is a null. `prio` is 0 to 9, or anything else for the parent's.
    fn ts_spawn(h, name: *const u8, len: usize, p: i32) -> i64 {
        let r = if name.is_null() { h.s.spawn(prio(p)).map(Some) } else { h.s.spawn_loop(&unsafe { text(name, len) }, prio(p)) };
        code(r, |t| t.map_or(NOBODY, |t| t.number() as i64))
    }
    /// The thread that goes on in its place. See `Session::again`. Its turn is over.
    fn ts_again(h, name: *const u8, len: usize, p: i32) -> i64 {
        let r = prio(p).ok_or(Refused::BadNumber).and_then(|p| h.s.again(&unsafe { text(name, len) }, p));
        code(r, |t| t.number() as i64)
    }
    fn ts_set(h, name: *const u8, name_len: usize, val: *const u8, len: usize, bpm: f64, beat: f64, wall: f64) -> i64 {
        let (name, bytes) = unsafe { (text(name, name_len), bytes(val, len)) };
        let a = h.s.addr(&name);
        code(h.s.set(a, Kept { bytes: bytes.into(), bpm, beat, wall }, Rat::ZERO), |_| 0)
    }
    /// One more address or pattern for the next `ts_get` or `ts_sync`.
    fn ts_ask(h, name: *const u8, len: usize) {
        let a = h.s.pattern(&unsafe { text(name, len) });
        h.ask.push(a);
    }
    /// 1 if it found something. `ts_saw` says what.
    fn ts_get(h) -> i64 {
        let ask = std::mem::take(&mut h.ask);
        let r = h.s.get(&ask, Rat::ZERO);
        code(r, |e| h.found(e) as i64)
    }
    /// 1 if its turn is over. 0 if there was something already.
    fn ts_sync(h) -> i64 {
        let ask = std::mem::take(&mut h.ask);
        let r = h.s.sync(&ask);
        code(r, |e| !h.found(e) as i64)
    }
    fn ts_link(h, bar: f64, phase: f64) -> i64 {
        code(rat(bar).and_then(|b| h.s.link(b, rat(phase)?)), i64::from)
    }
    fn ts_link_sync(h, bar: f64, phase: f64) -> i64 {
        code(rat(bar).and_then(|b| h.s.link_sync(b, rat(phase)?)), i64::from)
    }
    /// 0 is Link.
    fn ts_bpm(h, bpm: f64) -> i64 {
        code(if bpm == 0.0 { h.s.use_link() } else { tempo(bpm).and_then(|p| h.s.use_bpm(p)) }, |_| 0)
    }
    /// 1 if it is the tempo from here on, 0 if a DAW sets it.
    fn ts_set_tempo(h, bpm: f64) -> i64 {
        code(tempo(bpm).and_then(|p| h.s.set_link_tempo(p)), i64::from)
    }
    fn ts_density(h, times: f64) -> i64 {
        code(rat(times).and_then(|d| h.s.set_density(d)), |_| 0)
    }
    /// Below 0 goes by the session.
    fn ts_lead(h, secs: f64) -> i64 {
        code(if secs < 0.0 { h.s.use_lead(None) } else { rat(secs).and_then(|l| h.s.use_lead(Some(l))) }, |_| 0)
    }
    fn ts_set_lead(h, secs: f64) -> i64 {
        code(rat(secs).and_then(|l| h.s.set_lead(l)), |_| 0)
    }
    /// The start of a `time_warp`: a number to end it with.
    fn ts_warp(h) -> i64 {
        code(h.s.warp(), |w| {
            h.warp += 1;
            h.warps.insert(h.warp, w);
            h.warp
        })
    }
    fn ts_unwarp(h, was: i64) -> i64 {
        let Some(w) = h.warps.remove(&was) else { return -10 };
        code(h.s.unwarp(w), |_| 0)
    }
    /// 0: its block is this thread's to run. 1: it is defined. 2: this thread is in it. 3: its turn is over, and it asks again.
    fn ts_once(h, name: *const u8, len: usize, again: i32) -> i64 {
        code(h.s.once(&unsafe { text(name, len) }, again != 0), |o| match o {
            Some(Once::Yours(_)) => 0,
            Some(Once::Have(_)) => 1,
            Some(Once::Inside | Once::Taken(_)) => 2,
            None => 3,
        })
    }
    /// `define`, or a `defonce` whose block is done. `which` is the host's number for the body, from 0.
    fn ts_define(h, name: *const u8, len: usize, which: i64, once: i32) -> i64 {
        let (name, bytes) = (unsafe { text(name, len) }, which.to_le_bytes()[..].into());
        let val = Kept { bytes, bpm: 0.0, beat: 0.0, wall: 0.0 };
        code(if once != 0 { h.s.once_done(&name, val) } else { h.s.define(&name, val) }, |_| 0)
    }
    /// Which body a call of `name` runs in this thread now, or -1. `before`: whether it is from before this moment, and so
    /// what every thread finds from here on until the next `define`.
    fn ts_defined(h, name: *const u8, len: usize, before: *mut i32) -> i64 {
        let r = h.s.defined(&unsafe { text(name, len) });
        let now = h.s.sched().current().and_then(|t| h.s.sched().thread(t)).map(|t| t.time);
        code(r, |e| {
            let Some((Value::Of(v), key)) = e.map(|e| (e.val, e.key)) else { return NOBODY };
            unsafe { *before = (Some(key.time) < now) as i32 };
            v.bytes[..].try_into().map_or(NOBODY, i64::from_le_bytes)
        })
    }
    fn ts_once_failed(h, name: *const u8, len: usize) -> i64 {
        code(h.s.once_failed(&unsafe { text(name, len) }), |_| 0)
    }
    /// Where it is: the time as its code sees it, its beat (NaN at a BPM of its own), the schedule-ahead it goes by, and
    /// Link's BPM.
    fn ts_where(h, into: *mut f64) -> i64 {
        let r = (|| {
            let at = h.s.place()?;
            let t = h.s.sched().current().and_then(|t| h.s.sched().thread(t)).ok_or(Refused::NoTurn)?;
            let beat = if t.own.own.is_some() { f64::NAN } else { t.own.beat.to_f64() };
            let per = h.s.link_beat()?;
            Ok([h.host(at), beat, h.s.lead()?.to_f64(), 60.0 * per.den() as f64 / per.num() as f64])
        })();
        code(r, |w: [f64; 4]| {
            unsafe { into.copy_from_nonoverlapping(w.as_ptr(), 4) };
            0
        })
    }

    // What was found

    /// Its bytes, until the next call that finds something. Null if there was nothing.
    fn ts_saw(h, len: *mut usize, facts: *mut f64) -> *const u8 {
        let Some((v, at)) = &h.saw else { return std::ptr::null() };
        unsafe {
            *len = v.bytes.len();
            facts.copy_from_nonoverlapping([*at, v.bpm, v.beat, v.wall].as_ptr(), 4);
        }
        v.bytes.as_ptr()
    }
}
