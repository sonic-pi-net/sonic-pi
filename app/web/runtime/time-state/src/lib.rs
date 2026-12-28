// SPDX-License-Identifier: AGPL-3.0-or-later
//! Sonic Pi's Time State and its scheduler, as one piece: the entries, the tempo, the threads, and which of them
//! runs next. It runs no code and makes no sound. A host does that: it asks [`Session::next`] whose turn it is, runs
//! that thread until it sleeps or waits, and tells the session each thing the thread does.
//!
//! The behaviour is the Lean model's (`../time-state-lean`), where the guarantees are proved. The tests here run
//! sessions the model made and compare everything: each read, each time and each entry.
//!
//! Changes from outside come from a [`Source`], which promises now and then that everything up to some time is in.
//!
//! Nothing a program does can make this panic. A call that makes no sense is refused, and changes nothing.
#![no_std]
#![forbid(unsafe_code)]

extern crate alloc;

mod data;
mod guard;
mod key;
mod pattern;
mod rat;
mod sched;
mod session;
mod store;
mod tempo;
mod wide;

pub use data::{Data, Plain};
pub use guard::{At, Ask, Guard, Kind, MOST_STEPS, Step};
pub use key::{Key, Name, Path, Priority};
pub use rat::{Limit, Rat};
pub use sched::{Doing, Once, Refused, Sched, Source, Status, Thread, Tid, Woke, MOST_HEARD, OUTSIDE};
pub use session::{Clock, Session, Timeline, Turn, Value, Warp, Window};
pub use store::{Addr, Entry, Store, Want};
pub use tempo::{beat_lasts, Line, Tempo};
