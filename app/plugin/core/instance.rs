// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//! One Sonic Pi (core/instance.h): the engine the host renders, its front, and
//! the runtime. A handle that frees it when dropped.

use std::ffi::{CString, c_char, c_int, c_void};
use std::ptr::NonNull;

#[repr(C)]
pub struct RawInstance {
    _private: [u8; 0],
}

#[repr(C)]
struct Config {
    struct_bytes: u32,
    sample_rate: f64,
    max_frames: u32,
    resources: *const c_char,
    time_origin_ntp: f64,
    group: u64,
}

/// What the instance says (instance.h): a record for the page, a log line, whether it runs, a run's job, an error.
pub const SAYS_RECORD: u32 = 1;
pub const SAYS_LOG: u32 = 2;
pub const SAYS_STATE: u32 = 3;
pub const SAYS_RUN: u32 = 4;
pub const SAYS_ERROR: u32 = 5;
pub const SAYS_TABLE: u32 = 6;
pub const SAYS_EARLIER: u32 = 7;
pub const SAYS_ENGINE: u32 = 8;
pub const SAYS_RUNTIME: u32 = 9;
pub const SAYS_LOADS: u32 = 10;
pub const SAYS_TEMPO: u32 = 11;
pub const SAYS_WARP: u32 = 12;
pub const SAYS_CLOCK: u32 = 13;
pub const SAYS_ARMED: u32 = 14;
/// How the plugin stands by its licence, as JSON (licence.rs, sonic-pi-licence Standing::to_json): said by the editor, not the instance.
pub const SAYS_LICENCE: u32 = 15;
/// A labelled run's job and its label, for an editor that asked (instance.h SP_SAYS_OWNER).
pub const SAYS_OWNER: u32 = 16;
/// The kinds whose messages start with their number, a little-endian u64 (instance.h).
pub const NUMBERED: [u32; 5] = [SAYS_RECORD, SAYS_LOG, SAYS_ENGINE, SAYS_RUNTIME, SAYS_LOADS];

/// The host's own transport at the next render's first frame (`SpTransport`, instance.h).
#[repr(C)]
#[derive(Clone, Copy, Debug)]
pub struct Transport {
    /// Its tempo; 0: it does not say.
    pub bpm: f64,
    /// Where it is in its bar, in quarter notes; below 0: it does not say.
    pub beat_in_bar: f64,
    /// 1 playing, 0 stopped; below 0: it does not say.
    pub playing: i32,
    /// Its time signature; 0: it does not say.
    pub meter_num: i32,
    pub meter_den: i32,
    /// The host's time stamp for the next render's first frame, in seconds; 0 or below: it does not say.
    pub block_time: f64,
    /// Where it is in its song, in quarter notes from the song's start; NaN: it does not say.
    pub song_beat: f64,
}

/// A short MIDI message at a frame of a render (`SpMidi`).
#[repr(C)]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Midi {
    pub frame: u32,
    pub bytes: [u8; 3],
    pub length: u8,
}

pub type Listener = unsafe extern "C" fn(ctx: *mut c_void, kind: u32, bytes: *const u8, size: u32);

unsafe extern "C" {
    fn sp_instance_new(config: *const Config, why: *mut c_char, why_bytes: u32) -> *mut RawInstance;
    fn sp_instance_free(instance: *mut RawInstance);
    fn sp_instance_loading(instance: *mut RawInstance) -> u32;
    fn sp_instance_reconfigure(instance: *mut RawInstance, rate: f64, max_frames: u32) -> c_int;
    fn sp_instance_render(
        instance: *mut RawInstance,
        out: *const *mut f32,
        out_channels: u32,
        input: *const *const f32,
        in_channels: u32,
        frames: u32,
    ) -> u32;
    fn sp_instance_transport(instance: *mut RawInstance, transport: *const Transport);
    fn sp_instance_exporting(instance: *mut RawInstance, on: c_int);
    fn sp_instance_midi_in(instance: *mut RawInstance, bytes: *const u8, length: u32, frame: u32) -> c_int;
    fn sp_instance_midi_out(instance: *mut RawInstance, events: *mut Midi, capacity: u32) -> u32;
    fn sp_instance_midi_dropped(instance: *mut RawInstance, count: u32);
    fn sp_midi_port() -> *const c_char;
    fn sp_instance_align_bars(instance: *mut RawInstance, on: c_int);
    fn sp_instance_time_warp(instance: *mut RawInstance, ms: f64);
    fn sp_instance_volume(instance: *mut RawInstance, volume: f64);
    fn sp_instance_drive(instance: *mut RawInstance, gain: f64);
    fn sp_instance_break_runtime(instance: *mut RawInstance);
    fn sp_instance_break_engine(instance: *mut RawInstance);
    fn sp_instance_run(instance: *mut RawInstance, code: *const c_char, group: c_int);
    fn sp_instance_run_as(instance: *mut RawInstance, code: *const c_char, group: c_int, label: *const c_char);
    fn sp_instance_armed(instance: *mut RawInstance, armed: *const RawArmed, count: std::ffi::c_uint);
    fn sp_instance_stop(instance: *mut RawInstance, midi_all_notes_off: c_int);
    fn sp_instance_stop_run(instance: *mut RawInstance, job: c_int, fade: f64);
    fn sp_instance_listen(instance: *mut RawInstance, listener: Option<Listener>, ctx: *mut c_void);
    fn sp_instance_earlier(instance: *mut RawInstance);
    fn sp_instance_copy(
        instance: *mut RawInstance,
        parts: u32,
        wants: *const u32,
        count: u32,
        out: *mut c_void,
        bytes: u32,
    ) -> u32;
}

/// An instance this side owns.
pub struct Instance(NonNull<RawInstance>);

/// Reads something whose size can grow between the call that gives its size and the call that fills a buffer of
/// that size. `call(out, bytes)` returns the size when `out` is null. Otherwise it returns the bytes it wrote, or 0
/// when `bytes` is now too few, and the size is read again: three times at most. None when the size is 0.
fn sized(mut call: impl FnMut(*mut c_void, u32) -> u32) -> Option<Vec<u8>> {
    for _ in 0..3 {
        let size = call(std::ptr::null_mut(), 0);
        if size == 0 {
            return None;
        }
        let mut out = vec![0u8; size as usize];
        let n = call(out.as_mut_ptr().cast(), size);
        if n != 0 {
            out.truncate(n as usize);
            return Some(out);
        }
    }
    None
}

/// A copy of `instance`'s engine, as the page's Clockwork reads it (clockwork_client_copy): `wants` is three numbers
/// a window (source, slot, frames). None when there is nothing to copy. The engine makes a copy as a block ends and
/// returns the latest one, so the copy can be larger than the size just read (`sized`).
///
/// # Safety
/// `instance` must be a live instance.
pub(crate) unsafe fn copy_of(instance: *mut RawInstance, parts: u32, wants: &[u32]) -> Option<Vec<u8>> {
    let count = (wants.len() / 3) as u32;
    // SAFETY: a live instance, as the caller promises; `wants` holds `count` wants; `out` is null or holds `bytes` bytes.
    sized(|out, bytes| unsafe { sp_instance_copy(instance, parts, wants.as_ptr(), count, out, bytes) })
}

// SAFETY: every call but render is any thread's (instance.h); render is the caller's to keep to one thread.
unsafe impl Send for Instance {}
unsafe impl Sync for Instance {}

/// The name of the host's port, in and out, as a program names it.
pub fn midi_port() -> &'static str {
    // SAFETY: a string literal of the C++ side's, which lasts as long as the library.
    unsafe { std::ffi::CStr::from_ptr(sp_midi_port()) }.to_str().unwrap_or_default()
}

/// instance.h's SpArmed.
#[repr(C)]
struct RawArmed {
    buffer: c_int,
    group: c_int,
    parent: c_int,
    fade: f64,
    code: *const c_char,
}

/// A buffer the host's transport starts and stops (instance.h's SpArmed).
#[derive(Clone, Debug, PartialEq)]
pub struct Armed {
    pub buffer: i32,
    pub group: i32,
    pub parent: i32,
    pub fade: f64,
    pub code: String,
}

/// The armed buffers as the page keeps them in its storage, under ARMED_KEY: a JSON list of
/// {buffer, group, parent, fade, code}. Anything else (no value, another shape, an entry short of a field) is no
/// armed buffers, or that entry left out: what the page wrote is all there is to go on, and nothing runs on a guess.
pub fn armed_from_json(json: &str) -> Vec<Armed> {
    let Ok(serde_json::Value::Array(list)) = serde_json::from_str::<serde_json::Value>(json) else {
        return Vec::new();
    };
    list.iter()
        .filter_map(|a| {
            let int = |k: &str| a[k].as_i64().and_then(|n| i32::try_from(n).ok());
            Some(Armed { buffer: int("buffer")?, group: int("group")?, parent: int("parent")?, fade: a["fade"].as_f64()?, code: a["code"].as_str()?.to_owned() })
        })
        .collect()
}

/// The key of the page's storage the armed buffers are under (main.js ARMED_KEY; plugin.cpp kArmedKey).
pub const ARMED_KEY: &str = "sp-daw-armed";

/// The armed buffers, to an instance (sp_instance_armed).
pub(crate) fn set_armed(instance: *mut RawInstance, armed: &[Armed]) {
    let codes: Vec<CString> = armed.iter().map(|a| CString::new(a.code.replace('\0', "")).unwrap_or_default()).collect();
    let raw: Vec<RawArmed> = armed
        .iter()
        .zip(&codes)
        .map(|(a, code)| RawArmed { buffer: a.buffer, group: a.group, parent: a.parent, fade: a.fade, code: code.as_ptr() })
        .collect();
    // SAFETY: a live instance; `raw` and the strings it points into last for the call, and the instance copies them.
    unsafe { sp_instance_armed(instance, raw.as_ptr(), raw.len() as std::ffi::c_uint) };
}

impl Instance {
    /// An engine at `sample_rate`, rendered in at most `max_frames` at a time, with Sonic Pi's files under
    /// `resources` (synthdefs/, samples/, buffers/). Blocks while the runtime boots.
    pub fn new(sample_rate: f64, max_frames: u32, resources: &str) -> Result<Instance, String> {
        Instance::with_origin(sample_rate, max_frames, resources, 0.0, 0)
    }

    /// An offline instance. Its time is `time_origin_ntp` (NTP seconds, not 0) plus the frames rendered so far, and
    /// it reads no clock. Each render first runs the Sonic Pi code due up to the end of its buffer, so render can
    /// block: use it for offline rendering and tests, not for live audio.
    pub fn offline(sample_rate: f64, max_frames: u32, resources: &str, time_origin_ntp: f64) -> Result<Instance, String> {
        Instance::with_origin(sample_rate, max_frames, resources, time_origin_ntp, 0)
    }

    /// An offline instance in `group` (not 0): the instances of one group are in one host, keep one clock and start
    /// from one timeline (`SpInstanceConfig::group`). For tests of several instances.
    pub fn offline_in_group(sample_rate: f64, max_frames: u32, resources: &str, time_origin_ntp: f64, group: u64) -> Result<Instance, String> {
        Instance::with_origin(sample_rate, max_frames, resources, time_origin_ntp, group)
    }

    /// A live instance in `group` (not 0), as `offline_in_group`: apart from the process's other instances. For tests.
    pub fn live_in_group(sample_rate: f64, max_frames: u32, resources: &str, group: u64) -> Result<Instance, String> {
        Instance::with_origin(sample_rate, max_frames, resources, 0.0, group)
    }

    fn with_origin(sample_rate: f64, max_frames: u32, resources: &str, time_origin_ntp: f64, group: u64) -> Result<Instance, String> {
        let resources = CString::new(resources).map_err(|_| "a NUL in the resources path".to_owned())?;
        let config = Config {
            struct_bytes: size_of::<Config>() as u32,
            sample_rate,
            max_frames,
            resources: resources.as_ptr(),
            time_origin_ntp,
            group,
        };
        let mut why = [0 as c_char; 512];
        // SAFETY: a config that says its own size, live for the call; `why` holds what it is told it holds.
        let raw = unsafe { sp_instance_new(&config, why.as_mut_ptr(), why.len() as u32) };
        NonNull::new(raw).map(Instance).ok_or_else(|| {
            // SAFETY: written NUL-terminated within its length, or left zeroed.
            unsafe { std::ffi::CStr::from_ptr(why.as_ptr()) }.to_string_lossy().into_owned()
        })
    }

    pub fn as_ptr(&self) -> *mut RawInstance {
        self.0.as_ptr()
    }

    /// Calls sp_instance_reconfigure with a new sample rate and largest buffer size, as vst3/shell.cpp does from
    /// setupProcessing. A new rate rebuilds the engine. Returns true on success.
    pub fn reconfigure(&self, sample_rate: f64, max_frames: u32) -> bool {
        // SAFETY: a live instance. Hosts call setupProcessing with audio stopped, so nothing is rendering it.
        unsafe { sp_instance_reconfigure(self.0.as_ptr(), sample_rate, max_frames) == 0 }
    }

    /// How many synthdefs and samples it has asked for that have neither loaded nor failed.
    pub fn loading(&self) -> u32 {
        // SAFETY: a live instance; the count is read under the instance's own lock.
        unsafe { sp_instance_loading(self.0.as_ptr()) }
    }

    /// Stereo out, no input: the audio thread's.
    pub fn render(&self, left: &mut [f32], right: &mut [f32]) {
        self.render_with(left, right, None);
    }

    /// Stereo out, from the host's stereo input when it has one: the audio thread's.
    pub fn render_with(&self, left: &mut [f32], right: &mut [f32], input: Option<(&[f32], &[f32])>) {
        let frames = left.len().min(right.len()).min(input.map_or(usize::MAX, |i| i.0.len().min(i.1.len()))) as u32;
        let out = [left.as_mut_ptr(), right.as_mut_ptr()];
        let ins = input.map(|i| [i.0.as_ptr(), i.1.as_ptr()]);
        let (in_ptr, in_channels) = ins.as_ref().map_or((std::ptr::null(), 0), |i| (i.as_ptr(), 2));
        // SAFETY: a live instance; every pointer names `frames` floats that live across the call.
        unsafe { sp_instance_render(self.as_ptr(), out.as_ptr(), 2, in_ptr, in_channels, frames) };
    }

    /// Every output the instance has: `out` holds one buffer for each, the main pair first. No input. The audio
    /// thread's.
    pub fn render_outputs(&self, out: &mut [Vec<f32>]) {
        let frames = out.iter().map(|c| c.len()).min().unwrap_or(0) as u32;
        let channels: Vec<*mut f32> = out.iter_mut().map(|c| c.as_mut_ptr()).collect();
        // SAFETY: a live instance; every pointer names `frames` floats that live across the call.
        unsafe { sp_instance_render(self.as_ptr(), channels.as_ptr(), channels.len() as u32, std::ptr::null(), 0, frames) };
    }

    /// Every output and every input the instance has: one buffer for each. The audio thread's.
    pub fn render_all(&self, out: &mut [Vec<f32>], input: &[Vec<f32>]) {
        let frames = out.iter().chain(input.iter()).map(|c| c.len()).min().unwrap_or(0) as u32;
        let outs: Vec<*mut f32> = out.iter_mut().map(|c| c.as_mut_ptr()).collect();
        let ins: Vec<*const f32> = input.iter().map(|c| c.as_ptr()).collect();
        // SAFETY: a live instance; every pointer names `frames` floats that live across the call.
        unsafe { sp_instance_render(self.as_ptr(), outs.as_ptr(), outs.len() as u32, ins.as_ptr(), ins.len() as u32, frames) };
    }

    /// The host's transport at the next render's first frame: the render's thread, before it.
    pub fn transport(&self, transport: &Transport) {
        // SAFETY: a live instance; the struct is read during the call.
        unsafe { sp_instance_transport(self.as_ptr(), transport) };
    }

    /// Whether the host is exporting, so renders wait for the code due in them: the render's thread, before one.
    pub fn exporting(&self, on: bool) {
        // SAFETY: a live instance.
        unsafe { sp_instance_exporting(self.as_ptr(), on as c_int) };
    }

    /// One whole channel message from the host for `frame` of the next render: the render's thread, before it.
    /// False for bytes that are not one, or more than the engine holds between renders.
    pub fn midi_in(&self, bytes: &[u8], frame: u32) -> bool {
        // SAFETY: a live instance; the bytes are read during the call.
        unsafe { sp_instance_midi_in(self.as_ptr(), bytes.as_ptr(), bytes.len() as u32, frame) != 0 }
    }

    /// What a program sent to the host's port that came due in the render just done, copied to `events`: how
    /// many. The render's thread; call again for more.
    pub fn midi_out(&self, events: &mut [Midi]) -> usize {
        // SAFETY: a live instance; `events` holds that many, written during the call.
        unsafe { sp_instance_midi_out(self.as_ptr(), events.as_mut_ptr(), events.len() as u32) as usize }
    }

    /// Reports that `count` of the events midi_out just returned were dropped, as a shell does when the host has no
    /// MIDI output (sp_instance_midi_dropped).
    pub fn midi_dropped(&self, count: u32) {
        // SAFETY: a live instance.
        unsafe { sp_instance_midi_dropped(self.as_ptr(), count) }
    }

    /// Whether the instance's beat follows its host's (as it starts) or only its tempo.
    pub fn align_bars(&self, on: bool) {
        // SAFETY: a live instance.
        unsafe { sp_instance_align_bars(self.as_ptr(), on as c_int) };
    }

    /// The global time warp, in milliseconds: every sound from then on is that much later (below 0, earlier).
    pub fn time_warp(&self, ms: f64) {
        // SAFETY: a live instance.
        unsafe { sp_instance_time_warp(self.as_ptr(), ms) };
    }

    /// Volume, 0 to 1: the studio's mixer after its limiter, at once.
    pub fn volume(&self, volume: f64) {
        // SAFETY: a live instance.
        unsafe { sp_instance_volume(self.as_ptr(), volume) };
    }

    /// Drive, a gain into the limiter (1 leaves the mix as it is): the studio's mixer at once.
    pub fn drive(&self, gain: f64) {
        // SAFETY: a live instance.
        unsafe { sp_instance_drive(self.as_ptr(), gain) };
    }

    /// For tests: makes the language runtime's module read outside its memory and trap (sp_instance_break_runtime).
    pub fn break_runtime(&self) {
        // SAFETY: a live instance.
        unsafe { sp_instance_break_runtime(self.as_ptr()) };
    }

    /// For tests: makes the engine's module trap during its next block (sp_instance_break_engine).
    pub fn break_engine(&self) {
        // SAFETY: a live instance.
        unsafe { sp_instance_break_engine(self.as_ptr()) };
    }

    pub fn run(&self, code: &str) {
        self.run_in(code, 0);
    }

    /// A program as a new run in `group` (the page's: a buffer's, the cards').
    pub fn run_in(&self, code: &str, group: i32) {
        let code = CString::new(code.replace('\0', "")).unwrap_or_default();
        // SAFETY: a live instance and a NUL-terminated string, copied before the call returns.
        unsafe { sp_instance_run(self.as_ptr(), code.as_ptr(), group) };
    }

    /// As run_in, with a label saying whose the run is (sp_instance_run_as).
    pub fn run_as(&self, code: &str, group: i32, label: &str) {
        let code = CString::new(code.replace('\0', "")).unwrap_or_default();
        let label = CString::new(label.replace('\0', "")).unwrap_or_default();
        // SAFETY: a live instance and NUL-terminated strings, copied before the call returns.
        unsafe { sp_instance_run_as(self.as_ptr(), code.as_ptr(), group, label.as_ptr()) };
    }

    /// The buffers the host's transport starts and stops, in place of any said before (sp_instance_armed).
    pub fn armed(&self, armed: &[Armed]) {
        set_armed(self.as_ptr(), armed);
    }

    /// One run stops, by its job, its sounds faded over `fade` seconds.
    pub fn stop_run(&self, job: i32, fade: f64) {
        // SAFETY: a live instance.
        unsafe { sp_instance_stop_run(self.as_ptr(), job, fade) };
    }

    /// Stop everything; with `midi_all_notes_off`, also send All Notes Off to the host's MIDI port on all 16 channels.
    pub fn stop(&self, midi_all_notes_off: bool) {
        // SAFETY: a live instance.
        unsafe { sp_instance_stop(self.as_ptr(), c_int::from(midi_all_notes_off)) };
    }

    /// A copy of the engine, as the page's Clockwork reads it (clockwork_client_copy): `wants` three numbers a window
    /// (source, slot, frames). Empty when there is nothing to copy.
    pub fn copy(&self, parts: u32, wants: &[u32]) -> Vec<u8> {
        // SAFETY: a live instance.
        unsafe { copy_of(self.as_ptr(), parts, wants) }.unwrap_or_default()
    }

    /// What came before, to the listener as SAYS_EARLIER (instance.h): for an editor that has just opened.
    pub fn earlier(&self) {
        // SAFETY: a live instance.
        unsafe { sp_instance_earlier(self.as_ptr()) };
    }

    /// # Safety
    /// `ctx` must stay valid for `listener` until this is called again with another, or with None.
    pub unsafe fn listen(&self, listener: Option<Listener>, ctx: *mut c_void) {
        // SAFETY: as the caller promises.
        unsafe { sp_instance_listen(self.as_ptr(), listener, ctx) };
    }
}

impl Drop for Instance {
    fn drop(&mut self) {
        // SAFETY: ours, freed once.
        unsafe { sp_instance_free(self.as_ptr()) };
    }
}

#[cfg(test)]
mod tests {
    use super::sized;

    #[test]
    fn a_copy_larger_than_the_size_just_read_is_read_again() {
        // 10 bytes when its size is read, 20 when it is taken: the engine made a larger copy in between.
        let mut calls = 0;
        let got = sized(|out, bytes| {
            calls += 1;
            match calls {
                1 => 10,
                2 => {
                    assert_eq!(bytes, 10);
                    0
                }
                3 => 20,
                _ => {
                    assert_eq!(bytes, 20);
                    // SAFETY: `out` holds `bytes` bytes.
                    unsafe { std::ptr::write_bytes(out.cast::<u8>(), 7, 20) };
                    20
                }
            }
        });
        assert_eq!(got, Some(vec![7u8; 20]));
        assert_eq!(calls, 4);
    }

    #[test]
    fn a_copy_that_keeps_growing_is_given_up_after_three_reads_of_its_size() {
        let mut calls = 0;
        let got = sized(|out, _| {
            calls += 1;
            if out.is_null() { 10 } else { 0 }
        });
        assert_eq!(got, None);
        assert_eq!(calls, 6);
    }

    #[test]
    fn nothing_to_copy_is_none() {
        assert_eq!(sized(|_, _| 0), None);
    }
}
