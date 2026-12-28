// SPDX-License-Identifier: AGPL-3.0-or-later
//! The one timeline: which beat is heard when. It is an entry in Time State, and the tempo changes nowhere else
//! (decision D18). Old lines are kept for as long as a `get` can look back, so a beat before a change still has its time.

use crate::rat::{Limit, Rat};
use alloc::{sync::Arc, vec::Vec};

/// From the time `at`, as heard, the beat is `beat`, and each lasts `per`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Line {
    pub at: Rat,
    pub beat: Rat,
    pub per: Rat,
}

impl Line {
    fn time_of(&self, beat: Rat, limit: Limit) -> Rat {
        Rat::along(self.at, beat, self.beat, self.per, limit)
    }
    pub(crate) fn beat_of(&self, time: Rat, limit: Limit) -> Rat {
        Rat::along_over(self.beat, time, self.at, self.per, limit)
    }
}

/// This little past a bar line, in beats, is on it. A DAW's beats come as decimals, so they are never quite even.
pub(crate) const NEAR: Rat = Rat::part(1, 10_000);
/// Further out than this, in beats, and the DAW's playhead has jumped.
const SMALL: Rat = Rat::part(1, 8);

struct Link {
    line: Line,
    before: Tempo,
    count: usize,
    /// How many there can be before old ones are let go.
    room: usize,
    /// Older ones than this have been let go.
    cut: bool,
}
/// The least `room` there is.
const FEW: usize = 64;

/// The lines, newest first. Copying it copies nothing, so each tempo change can hold all the ones before it.
#[derive(Clone, Default)]
pub struct Tempo(Option<Arc<Link>>);

impl Tempo {
    pub fn lines(&self) -> impl Iterator<Item = &Line> {
        self.links().map(|l| &l.line)
    }

    pub fn with(&self, line: Line) -> Tempo {
        let (count, room) = self.0.as_ref().map_or((0, FEW), |l| (l.count, l.room));
        Tempo(Some(Arc::new(Link { line, before: self.clone(), count: count + 1, room, cut: false })))
    }

    /// Without the lines that were over before `from`. Any time from then on has the same beat as before, and any beat
    /// heard from then on the same time (`forget_beat` and `forget_time` in the model). The oldest line left goes for
    /// all before it too.
    ///
    /// The lines left are copied, so it waits until there are twice as many as were left the last time.
    pub fn forget(&self, from: Rat) -> Tempo {
        let Some(newest) = self.0.as_deref().filter(|l| l.count > l.room) else { return self.clone() };
        let old = self.lines().position(|l| l.at <= from).map_or(newest.count, |i| i + 1);
        let cut = old < newest.count || self.links().last().is_some_and(|l| l.cut);
        let left: Vec<Line> = self.lines().take(old).copied().collect();
        let mut kept = Tempo::default();
        for (i, line) in left.iter().rev().enumerate() {
            let room = FEW.max(2 * left.len());
            kept = Tempo(Some(Arc::new(Link { line: *line, before: kept, count: i + 1, room, cut: cut && i == 0 })));
        }
        kept
    }

    fn links(&self) -> impl Iterator<Item = &Link> {
        core::iter::successors(self.0.as_deref(), |l| l.before.0.as_deref())
    }

    /// The newest line that `has` it.
    fn line(&self, first: &Line, has: impl Fn(&Line) -> bool) -> Line {
        self.links().find(|l| l.cut || has(&l.line)).map_or(*first, |l| l.line)
    }

    /// When `beat` is heard, by the newest line that has reached it. `first` is the line the session began with.
    pub fn time_at(&self, first: &Line, beat: Rat, limit: Limit) -> Rat {
        self.line(first, |l| l.beat <= beat).time_of(beat, limit)
    }

    /// The beat heard at `time`.
    pub fn beat_at(&self, first: &Line, time: Rat, limit: Limit) -> Rat {
        self.line(first, |l| l.at <= time).beat_of(time, limit)
    }

    /// The line our beat is on, or is about to be.
    fn newest(&self, first: &Line) -> Line {
        self.lines().next().copied().unwrap_or(*first)
    }

    /// The DAW says it is on `daw`, in its own count of beats, which was `shift` ahead of ours, or `None` if it wasn't
    /// leading. Gives the tempo, if that changes, and how far ahead the DAW is now. Our beat and that make the DAW's
    /// (`always_the_daws` in the model).
    ///
    /// Our beat never jumps. If the DAW's did, or it has only now begun to lead, only the shift changes, so no thread is
    /// moved and there is nothing to catch up. A slip smaller than `SMALL` is no jump: it is left over from a change of
    /// tempo that came partway through a block, and is followed.
    pub fn heed(&self, first: &Line, shift: Option<Rat>, from: Rat, daw: Line, soon: Rat) -> (Option<Tempo>, Rat) {
        let newest = self.newest(first);
        let same = daw.per == newest.per;
        let was = shift.unwrap_or(Rat::ZERO);
        let slip = daw.beat - was - newest.beat_of(daw.at, Limit::KEPT);
        let moved = shift.is_none() || !slip.within(SMALL);
        let shift = match (moved, same) {
            (false, _) => was,
            (true, true) => was + slip,
            // its line goes through our beat at `from`
            (true, false) => daw.beat_of(from, Limit::KEPT) - self.beat_at(first, from, Limit::KEPT),
        };
        if same && (moved || slip.within(NEAR)) {
            return (None, shift);
        }
        (Some(self.follow(first, from, Line { beat: daw.beat - shift, ..daw }, soon)), shift)
    }

    /// Joins `daw`, the DAW's line in our count, heard of just now. Sounds up to `from` have gone out already, so until
    /// then the beat is ours. After that it goes straight to the DAW's line, and is on it `soon` after `from`, or `soon`
    /// after the DAW reaches our beat if it is behind. Nothing is skipped, and nothing changes places (decision D17).
    /// `soon` is over 0: there is no way to be there at once.
    fn follow(&self, first: &Line, from: Rat, daw: Line, soon: Rat) -> Tempo {
        let ours = self.beat_at(first, from, Limit::KEPT);
        let meet = from.max(daw.time_of(ours, Limit::KEPT)) + soon;
        let beat = daw.beat_of(meet, Limit::KEPT);
        // not over it only when rounded, at a tempo so slow that `soon` is less than a tick of a beat
        let joined = if beat > ours {
            self.with(Line { at: from, beat: ours, per: Rat::slope(meet, from, beat, ours, Limit::KEPT) })
        } else {
            self.clone()
        };
        joined.with(Line { at: meet, beat: beat.max(ours), per: daw.per })
    }
}

// Compared and shown as a list, and dropped as one: a long one would run out of stack a link at a time.
impl PartialEq for Tempo {
    fn eq(&self, b: &Tempo) -> bool {
        self.lines().eq(b.lines())
    }
}
impl core::fmt::Debug for Tempo {
    fn fmt(&self, f: &mut core::fmt::Formatter) -> core::fmt::Result {
        f.debug_list().entries(self.lines()).finish()
    }
}
impl Drop for Tempo {
    fn drop(&mut self) {
        let mut next = self.0.take();
        while let Some(mut link) = next.and_then(Arc::into_inner) {
            next = link.before.0.take();
        }
    }
}

/// How long a beat lasts at `bpm`. None if that is no tempo.
pub fn beat_lasts(bpm: f64) -> Option<Rat> {
    let bpm = Rat::from_f64(bpm).filter(|b| *b > Rat::ZERO)?;
    Some(Rat::slope(Rat::from(60), Rat::ZERO, bpm, Rat::ZERO, Limit::KEPT))
}
