// SPDX-License-Identifier: AGPL-3.0-or-later
//! Keys. Everything that happens has one, and no two are the same. They decide what a `get` finds, what a `sync` wakes
//! on and which thread runs next. Nothing in a key comes from how fast anything ran or when it arrived.

use crate::rat::Rat;
use alloc::sync::Arc;

/// Which thread: its parent's path, then how many the parent had started before it. A path comes before any longer
/// one that starts with it, so a parent comes before its children.
///
/// A source of changes from outside has a path no thread can have, made from its name.
pub type Path = Arc<[u32]>;

/// The `live_loop` a thread belongs to, or "". So the order loops are written in makes no difference: of two at the same
/// moment, the one whose name sorts first goes first (`loops_in_any_order` in the model).
pub type Name = Arc<str>;

/// Compared from the top down.
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Key {
    pub time: Rat,
    /// 0 for a thread that slept to this time. One woken by a cue is in the round after the cue's (decision D2), and a
    /// new one is in the round after its parent's (D8).
    pub round: u32,
    /// Lower first. Input from outside is at -100, and threads are at 0 to 9. See `Priority`.
    pub prio: i32,
    pub name: Name,
    pub path: Path,
    /// The thread's own count of what it has done.
    pub n: u64,
}

/// Which threads go first, of those at one moment and round: 0 to 9, and 9 goes first. A `get` sees what a thread of a
/// higher priority set at this very moment, and not what one of its own priority or a lower one did
/// (`get_sees_higher_priority` in the model).
///
/// A thread woken by a cue is in a later round, so it comes after those that slept to that moment, whatever its priority.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Priority(u8);

impl Priority {
    pub const LOW: Priority = Priority(2);
    /// What a thread has if nobody says.
    pub const MEDIUM: Priority = Priority(5);
    pub const HIGH: Priority = Priority(8);
    const MOST: u8 = 9;

    /// None if it is over 9.
    pub fn new(n: u8) -> Option<Self> {
        (n <= Self::MOST).then_some(Priority(n))
    }

    /// For a key, where the least goes first. It is never as little as what comes from outside has.
    pub(crate) fn level(self) -> i32 {
        (Self::MOST - self.0) as i32
    }
}

impl Default for Priority {
    fn default() -> Self {
        Priority::MEDIUM
    }
}
