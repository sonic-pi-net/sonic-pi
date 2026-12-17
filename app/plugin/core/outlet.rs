// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//! One of Clockwork's MIDI outlets (clockwork_embed.h): some MIDI channels of the Sonic Pis in a host, sent out of a
//! track of its own. A handle that leaves when dropped. For the tests: the plugin's shell calls Clockwork itself.

use std::ffi::c_int;
use std::ptr::{self, NonNull};

use crate::instance::Midi;

#[repr(C)]
pub struct RawOutlet {
    _private: [u8; 0],
}

/// `ClockworkMidiOutletCounts`: the messages that came out after their time, the ones lost because the outlet held
/// too many, and the ones it missed while the host was not rendering it.
#[repr(C)]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Counts {
    pub late: u64,
    pub dropped: u64,
    pub missed: u64,
}

// `Midi` is laid out as ClockworkEmbedMidi is: a frame, three bytes, a length.
unsafe extern "C" {
    fn clockwork_midi_outlet_join(clock_group: u64, sample_rate: f64, origin_ntp: f64, status: *mut c_int) -> *mut RawOutlet;
    fn clockwork_midi_outlet_leave(outlet: *mut RawOutlet);
    fn clockwork_midi_outlet_rate(outlet: *mut RawOutlet, sample_rate: f64) -> c_int;
    fn clockwork_midi_outlet_set_channels(outlet: *mut RawOutlet, channels: u16);
    fn clockwork_midi_outlet_channels(outlet: *const RawOutlet) -> u16;
    fn clockwork_midi_outlet_render(outlet: *mut RawOutlet, stamp_seconds: f64, frames: u32, events: *mut Midi, capacity: u32) -> u32;
    fn clockwork_midi_outlet_counts(outlet: *const RawOutlet) -> Counts;
    fn clockwork_midi_outlet_watch(outlet: *mut RawOutlet, watched: c_int);
    fn clockwork_midi_outlet_seen(outlet: *mut RawOutlet, seen: *mut Midi, capacity: u32) -> u32;
}

pub struct Outlet(NonNull<RawOutlet>);

// SAFETY: an outlet's calls are any thread's, but render, which is one thread's at a time (clockwork_embed.h).
unsafe impl Send for Outlet {}
unsafe impl Sync for Outlet {}

impl Outlet {
    /// An outlet with no channels yet, among the Sonic Pis of clock group `group`. `time_origin_ntp`: the time its
    /// clock starts from when it is rendered before any Sonic Pi of its group. None when it could not be made.
    pub fn new(sample_rate: f64, group: u64, time_origin_ntp: f64) -> Option<Outlet> {
        // SAFETY: no status is asked for.
        NonNull::new(unsafe { clockwork_midi_outlet_join(group, sample_rate, time_origin_ntp, ptr::null_mut()) }).map(Outlet)
    }

    /// The host's rate changed: not while render runs. Whether it was taken.
    pub fn rate(&self, sample_rate: f64) -> bool {
        // SAFETY: a live outlet.
        unsafe { clockwork_midi_outlet_rate(self.0.as_ptr(), sample_rate) == 0 }
    }

    /// The channels it sends: bit 0 is channel 1.
    pub fn set_channels(&self, channels: u16) {
        // SAFETY: a live outlet.
        unsafe { clockwork_midi_outlet_set_channels(self.0.as_ptr(), channels) }
    }

    pub fn channels(&self) -> u16 {
        // SAFETY: a live outlet.
        unsafe { clockwork_midi_outlet_channels(self.0.as_ptr()) }
    }

    /// The messages due in a render of `frames`, each with its frame: how many of `events` were filled. `block_time`
    /// is the host's time for the render, as `Transport::block_time` is.
    pub fn render(&self, block_time: f64, frames: u32, events: &mut [Midi]) -> usize {
        // SAFETY: a live outlet, and `events` holds what it is said to hold.
        unsafe { clockwork_midi_outlet_render(self.0.as_ptr(), block_time, frames, events.as_mut_ptr(), events.len() as u32) as usize }
    }

    pub fn counts(&self) -> Counts {
        // SAFETY: a live outlet.
        unsafe { clockwork_midi_outlet_counts(self.0.as_ptr()) }
    }

    /// Watched, an outlet is told every channel message the Sonic Pis of its group send the host, on any channel.
    pub fn watch(&self, watched: bool) {
        // SAFETY: a live outlet.
        unsafe { clockwork_midi_outlet_watch(self.0.as_ptr(), watched.into()) }
    }

    /// The messages whose time its renders have reached since this was last asked, in time order: how many of
    /// `seen` were filled.
    pub fn seen(&self, seen: &mut [Midi]) -> usize {
        // SAFETY: a live outlet, and `seen` holds what it is said to hold.
        unsafe { clockwork_midi_outlet_seen(self.0.as_ptr(), seen.as_mut_ptr(), seen.len() as u32) as usize }
    }
}

impl Drop for Outlet {
    fn drop(&mut self) {
        // SAFETY: made by clockwork_midi_outlet_join, and left once.
        unsafe { clockwork_midi_outlet_leave(self.0.as_ptr()) }
    }
}
