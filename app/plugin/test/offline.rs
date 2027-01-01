// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//! Offline instances: time is counted from rendered frames (Instance::offline), so these tests render in a plain
//! loop as fast as the machine goes and nothing they check depends on a clock. The same code must give the same
//! audio on every run, loads included: nothing here sleeps or reads a clock.

use sonic_pi_plugin::instance::{Armed, Instance, Transport, SAYS_ARMED};

mod common;
use common::{frequency, keep, logged, onsets, own_samples, own_synthdefs, peak, resources, Heard, BLOCK, RATE};

/// NTP seconds. Arbitrary, and nowhere near the real time, so a clock read by mistake shows up.
const ORIGIN: f64 = 1000.0;

/// A short beep with an instant attack, so its first loud frame marks when it was scheduled.
const BEEP: &str = "synth :beep, note: 84, attack: 0, sustain: 0, release: 0.05, amp: 0.8";

fn offline() -> Instance {
    Instance::offline(RATE, BLOCK as u32, &resources(), ORIGIN).expect("an offline instance")
}

/// Renders `blocks` buffers and returns the left channel.
fn render(instance: &Instance, blocks: usize) -> Vec<f32> {
    render_stereo(instance, blocks, None, None).0
}

/// Renders `blocks` buffers and returns both channels. `in_left`, `in_right`: the pitch of a sine at half scale
/// passed to the instance on that input, or None for silence. With both None the instance gets no input at all.
fn render_stereo(instance: &Instance, blocks: usize, in_left: Option<f64>, in_right: Option<f64>) -> (Vec<f32>, Vec<f32>) {
    let (mut left, mut right) = (vec![0.0f32; BLOCK], vec![0.0f32; BLOCK]);
    let (mut out_left, mut out_right) = (Vec::with_capacity(blocks * BLOCK), Vec::with_capacity(blocks * BLOCK));
    let tone = |pitch: Option<f64>, frame: u64| -> Vec<f32> {
        (0..BLOCK)
            .map(|i| match pitch {
                Some(p) => (0.5 * ((frame + i as u64) as f64 * p * std::f64::consts::TAU / RATE).sin()) as f32,
                None => 0.0,
            })
            .collect()
    };
    let mut frame = 0u64;
    for _ in 0..blocks {
        if in_left.is_none() && in_right.is_none() {
            instance.render(&mut left, &mut right);
        } else {
            let (l, r) = (tone(in_left, frame), tone(in_right, frame));
            instance.render_with(&mut left, &mut right, Some((&l, &r)));
        }
        frame += BLOCK as u64;
        out_left.extend_from_slice(&left);
        out_right.extend_from_slice(&right);
    }
    (out_left, out_right)
}

/// Renders until the instance has nothing left to load, and returns how many buffers that took. Offline, loading
/// is done as part of rendering (the files are read in the render call and the engine's answers collected after
/// it), so this needs no waiting and takes the same number of buffers every time. The limit only stops a run in
/// which loading never finishes.
fn render_until_loaded(instance: &Instance) -> usize {
    render_until_loaded_in(instance, BLOCK)
}

/// The same, in buffers of `frames`.
fn render_until_loaded_in(instance: &Instance, frames: usize) -> usize {
    for buffers in 1..=100_000 {
        render_in(instance, frames, &[frames]);
        if instance.loading() == 0 {
            return buffers;
        }
    }
    panic!("the instance was still loading after 100,000 buffers of {frames} frames");
}

fn seconds(s: f64) -> usize {
    (s * RATE / BLOCK as f64).ceil() as usize
}

/// An instance starts at 120 (instance.cpp START_BPM): two beats are a second, 48,000 frames, a whole number of the
/// engine's blocks, so the gaps are exact.
#[test]
fn three_beeps_two_beats_apart_start_exactly_48000_frames_apart() {
    let instance = offline();
    render_until_loaded(&instance);
    instance.run(&format!("3.times do\n  {BEEP}\n  sleep 2\nend\n"));
    let starts = onsets(&render(&instance, seconds(3.5)));
    assert_eq!(starts.len(), 3, "three beeps: {starts:?}");
    assert_eq!(starts[1] - starts[0], 48_000, "{starts:?}");
    assert_eq!(starts[2] - starts[1], 48_000, "{starts:?}");
}

#[test]
fn the_same_code_renders_bit_identical_audio_twice() {
    let play = || {
        let instance = offline();
        render_until_loaded(&instance);
        instance.run(&format!("use_bpm 90\n4.times do |i|\n  synth :beep, note: 60 + i * 7, release: 0.3\n  sleep 0.5\nend\n"));
        render(&instance, seconds(2.0))
    };
    let (first, second) = (play(), play());
    assert!(first.iter().any(|s| s.abs() > 0.01), "it sounds");
    assert!(first == second, "two renders of the same code differ");
}

#[test]
fn noise_synths_render_bit_identical_audio_twice() {
    // scsynth seeds its random generators from the clock unless it is given a seed
    let play = || {
        let instance = offline();
        render_until_loaded(&instance);
        instance.run("synth :noise, release: 0.3\nsleep 0.5\nsynth :bnoise, release: 0.3\nsleep 0.5\nsynth :cnoise, release: 0.3\n");
        render(&instance, seconds(2.0))
    };
    let (first, second) = (play(), play());
    assert!(first.iter().any(|s| s.abs() > 0.01), "it sounds");
    assert!(first == second, "two renders of the same noise differ");
}

/// Renders `frames` frames in buffers whose sizes repeat `sizes`, and returns the left channel.
fn render_in(instance: &Instance, frames: usize, sizes: &[usize]) -> Vec<f32> {
    let mut out = Vec::with_capacity(frames);
    let mut turn = 0;
    while out.len() < frames {
        let n = sizes[turn % sizes.len()].min(frames - out.len());
        let (mut left, mut right) = (vec![0.0f32; n], vec![0.0f32; n]);
        instance.render(&mut left, &mut right);
        out.extend_from_slice(&left);
        turn += 1;
    }
    out
}

#[test]
fn the_audio_is_the_same_whatever_sizes_of_buffer_the_host_asks_for() {
    let play = |sizes: &[usize]| {
        let instance = offline();
        render_in(&instance, 48_000 * 600, sizes);   // ten minutes in: time kept as a running sum of seconds has drifted by then
        assert_eq!(instance.loading(), 0);
        instance.run(&format!("live_loop :t do\n  {BEEP}\n  sleep 0.25\nend\n"));
        render_in(&instance, 192_000, sizes)
    };
    let whole = play(&[512]);
    assert!(onsets(&whole).len() >= 12, "it sounds");
    for sizes in [&[256][..], &[64], &[100, 412], &[441], &[37, 512, 3]] {
        let other = play(sizes);
        assert!(onsets(&whole) == onsets(&other), "buffers of {sizes:?}: the sounds start at {:?}, not {:?}", &onsets(&other)[..6], &onsets(&whole)[..6]);
        assert!(whole == other, "buffers of {sizes:?} give different audio from buffers of 512");
    }
}

#[test]
fn nothing_sounds_until_code_runs_and_rendering_does_not_wait_for_real_time() {
    let instance = offline();
    render_until_loaded(&instance);
    // Ten minutes of audio. Paced by a clock this would take ten minutes.
    let silent = render(&instance, seconds(600.0));
    assert!(silent.iter().all(|s| *s == 0.0), "an idle instance is silent");
    instance.run(&format!("{BEEP}\n"));
    assert_eq!(onsets(&render(&instance, seconds(1.0))).len(), 1);
}

#[test]
fn the_built_in_synthdefs_load_in_the_same_number_of_buffers_every_time() {
    let buffers: Vec<usize> = (0..3).map(|_| render_until_loaded(&offline())).collect();
    assert!(buffers.iter().all(|b| *b == buffers[0]), "buffers rendered until loaded, three times: {buffers:?}");
}

/// With 4096-frame buffers, SuperSonic's front could send up to 256 KB of synthdefs per buffer into the plugin's
/// 64 KB command ring. The ones that didn't fit were dropped, loading never finished, and no synth played. Found
/// while porting the plugin to Windows, where a host that renders straight away with no editor hit it every time.
#[test]
fn the_built_in_synthdefs_load_and_a_synth_sounds_when_the_host_renders_big_buffers() {
    const BIG: usize = 4096;
    let instance = Instance::offline(RATE, BIG as u32, &resources(), ORIGIN).expect("an offline instance");
    let (mut left, mut right) = (vec![0.0f32; BIG], vec![0.0f32; BIG]);
    let mut buffers = 0;
    loop {
        instance.render(&mut left, &mut right);
        buffers += 1;
        if instance.loading() == 0 {
            break;
        }
        assert!(buffers < 2_000, "still loading after 2,000 buffers of {BIG} frames");
    }
    instance.run(&format!("{BEEP}\n"));
    let mut out = Vec::new();
    for _ in 0..(RATE as usize / BIG + 2) {
        instance.render(&mut left, &mut right);
        out.extend_from_slice(&left);
    }
    assert!(peak(&out) > 0.1, "the beep after loading peaked at {}", peak(&out));
}

// ── The piano ─────────────────────────────────────────────────────────────────

/// As it was played in Ableton Live when the piano was found silent.
const PIANO: &str = "use_synth :piano\nplay 70\n";
/// The same note a second long (two beats at the 120 an instance starts at): long enough to read its pitch from.
const PIANO_HELD: &str = "use_synth :piano\nplay 70, release: 2\n";
/// Note 70's pitch, in Hz.
const NOTE_70: f64 = 466.16;

/// The FX whose synthdefs changed with the scsynth sync (they use local buffers and buses, which the synthdef format
/// now counts): each loads and passes sound. Their synthdefs and the audio code that reads them have to be from the
/// same side of that change.
#[test]
fn the_fx_with_local_buffers_and_buses_load_and_pass_sound() {
    for fx in ["flanger", "ping_pong", "autotuner"] {
        let instance = offline();
        render_until_loaded(&instance);
        instance.run(&format!("with_fx :{fx} do\n  {BEEP}\nend\n"));
        let heard = render(&instance, seconds(1.5));
        let peak = heard.iter().fold(0.0f32, |m, x| m.max(x.abs()));
        assert!(peak > 0.01, "a beep through with_fx :{fx} peaked at {peak}: the FX did not load, or passed nothing");
    }
}

/// The piano's samples are not inside the engine (SuperSonic keeps them out of its binary, for the boards too small
/// to hold them): until they are handed to it, :piano plays silence. The desktop app's server hands them over at
/// boot; until 28 November 2026 the plugin did not, and the piano was silent in every DAW. And at its pitch: a table
/// stretched on its way in (resampled to the engine's rate) would be read in the wrong places.
#[test]
fn the_piano_sounds_at_its_pitch() {
    let instance = offline();
    render_until_loaded(&instance);
    instance.run(PIANO_HELD);
    let out = render(&instance, seconds(1.0));
    let starts = onsets(&out);
    assert_eq!(starts.len(), 1, "one note: peak {}", peak(&out));
    let pitch = frequency(&out[starts[0] + 4_800..starts[0] + 28_800]);
    assert!((pitch - NOTE_70).abs() < NOTE_70 * 0.02, "note 70 plays at {pitch:.1} Hz, not {NOTE_70}");
}

/// A piano note played the moment the plugin starts, before its samples are in, waits for them as a sound waits for
/// its synthdef: it plays late, not silent.
#[test]
fn a_piano_note_played_as_the_plugin_starts_waits_for_its_samples() {
    let instance = offline();
    instance.run(PIANO);
    let out = render(&instance, seconds(2.0));
    assert_eq!(onsets(&out).len(), 1, "one note: peak {}", peak(&out));
}

/// A new sample rate rebuilds the engine, and the new one has no piano table: the plugin hands it over again.
#[test]
fn the_piano_sounds_after_a_new_sample_rate() {
    let instance = offline();
    render_until_loaded(&instance);
    assert!(instance.reconfigure(44_100.0, BLOCK as u32), "the instance takes the new rate");
    render_until_loaded(&instance);
    instance.run(PIANO);
    let out = render(&instance, seconds(1.0));
    assert_eq!(onsets(&out).len(), 1, "one note after the new rate: peak {}", peak(&out));
}

/// A host that renders 4096 frames at a time once filled the plugin's command ring with synthdefs as they loaded
/// (the_built_in_synthdefs_load_and_a_synth_sounds_when_the_host_renders_big_buffers). The piano's hand-over goes
/// into the same ring, at the same time, and a ring with no room refuses it ("ring full"): sent again, not lost.
#[test]
fn the_piano_sounds_when_the_host_renders_big_buffers() {
    const BIG: usize = 4096;
    let instance = Instance::offline(RATE, BIG as u32, &resources(), ORIGIN).expect("an offline instance");
    let heard = listening(&instance);
    render_until_loaded_in(&instance, BIG);
    instance.run(PIANO);
    let out = render_in(&instance, 48_000, &[BIG]);
    deaf(&instance);
    assert!(errors(&heard).is_empty(), "{:?}", errors(&heard));
    assert!(logged(&heard, "ring full").is_none(), "{:?}", logged(&heard, "ring full"));
    assert_eq!(onsets(&out).len(), 1, "one note: peak {}", peak(&out));
}

/// The new rate can come at any point of the loading (REAPER opens its audio device as a project loads): while the
/// table is read, while it is handed to the piano, or once it is in. For each buffer of the loading in turn, the
/// rebuild comes after it, and the piano still sounds, with no error.
#[test]
fn a_new_sample_rate_at_any_point_of_the_loading_keeps_the_piano() {
    let loading = render_until_loaded(&offline());
    for before in 0..=loading {
        let instance = offline();
        let heard = listening(&instance);
        render(&instance, before);
        assert!(instance.reconfigure(44_100.0, BLOCK as u32), "the instance takes the new rate");
        render_until_loaded(&instance);
        instance.run(PIANO);
        let out = render(&instance, seconds(1.0));
        deaf(&instance);
        assert!(errors(&heard).is_empty(), "rebuilt after {before} of {loading} buffers: {:?}", errors(&heard));
        assert_eq!(onsets(&out).len(), 1, "rebuilt after {before} of {loading} buffers: peak {}", peak(&out));
    }
}

#[test]
fn a_sample_named_in_the_code_plays_on_the_exact_frame_and_identically_twice() {
    let play = || {
        let instance = offline();
        render_until_loaded(&instance);
        instance.run("sample :bd_haus\nsleep 2\nsample :bd_haus\n");
        render(&instance, seconds(2.5))
    };
    let (first, second) = (play(), play());
    let starts = onsets(&first);
    assert_eq!(starts.len(), 2, "two kicks: {starts:?}");
    assert_eq!(starts[1] - starts[0], 48_000, "{starts:?}");
    assert!(first == second, "two renders of the same sample differ");
}

#[test]
fn a_sample_first_named_part_way_through_arrives_at_the_same_frame_every_time() {
    // The path is put together when the code runs, so nothing can ask for the file before the run starts: it is
    // loaded when the line is reached. Whatever that costs, it costs the same on every render.
    let play = || {
        let instance = offline();
        render_until_loaded(&instance);
        instance.run(&format!("{BEEP}\nsleep 1\nsample (\"bd_\" + \"haus\").to_sym\n"));
        onsets(&render(&instance, seconds(2.5)))
    };
    let (first, second) = (play(), play());
    assert_eq!(first.len(), 2, "a beep and a kick: {first:?}");
    assert_eq!(first, second);
}

/// A host's transport in 4/4, said before every buffer as a DAW says it.
struct Daw {
    bpm: f64,
    playing: bool,
    /// The beat the next buffer starts on.
    beat: f64,
}

impl Daw {
    /// Renders `blocks` buffers in this host and returns the left channel.
    fn render(&mut self, instance: &Instance, blocks: usize) -> Vec<f32> {
        let mut out = Vec::with_capacity(blocks * BLOCK);
        for _ in 0..blocks {
            instance.transport(&Transport { bpm: self.bpm, beat_in_bar: self.beat % 4.0, playing: self.playing as i32, meter_num: 4, meter_den: 4, block_time: 0.0, song_beat: self.beat });
            out.extend(render(instance, 1));
            if self.playing {
                self.beat += BLOCK as f64 * self.bpm / 60.0 / RATE;
            }
        }
        out
    }
}

/// The frames between consecutive onsets.
fn gaps(starts: &[usize]) -> Vec<usize> {
    starts.windows(2).map(|w| w[1] - w[0]).collect()
}

/// Whether every onset is within one engine block (64 frames) of a grid `beat` frames apart, counted from the
/// first. The engine starts a sound at the block its time falls in, so a beat that lands on a block's edge can
/// start in either neighbour; measuring each against the grid, not against the one before, also shows any drift.
fn on_the_beat(starts: &[usize], beat: usize) -> bool {
    starts.iter().enumerate().all(|(i, s)| (*s as i64 - (starts[0] + i * beat) as i64).abs() <= 64)
}

/// An instance starts at 120 and keeps to it until a host gives a tempo (instance.cpp START_BPM): two beats are a
/// second, to the frame.
#[test]
fn with_no_host_transport_the_tempo_is_120() {
    let instance = offline();
    render_until_loaded(&instance);
    instance.run(&format!("{BEEP}\nsleep 2\n{BEEP}\n"));
    assert_eq!(gaps(&onsets(&render(&instance, seconds(2.5)))), [48_000]);
}

/// A runtime started again after a trap starts at 60, as the first did, and is given the same 120 (instance.cpp
/// runtimeStopped).
#[test]
fn with_no_host_transport_the_tempo_is_120_after_break_runtime() {
    let instance = offline();
    render_until_loaded(&instance);
    instance.break_runtime();
    render(&instance, seconds(1.0));
    instance.run(&format!("{BEEP}\nsleep 2\n{BEEP}\n"));
    assert_eq!(gaps(&onsets(&render(&instance, seconds(2.5)))), [48_000]);
}

/// At 90, not the 120 an instance starts at: a beat is two thirds of a second only if the stopped host's tempo is
/// followed.
#[test]
fn a_stopped_host_at_90_makes_a_beat_two_thirds_of_a_second() {
    let instance = offline();
    let mut daw = Daw { bpm: 90.0, playing: false, beat: 0.0 };
    render_until_loaded(&instance);
    daw.render(&instance, seconds(1.0));
    instance.run(&format!("{BEEP}\nsleep 1\n{BEEP}\n"));
    let apart = gaps(&onsets(&daw.render(&instance, seconds(2.5))));
    // 32,000 frames, to within two of the engine's blocks
    assert!(apart.len() == 1 && apart[0].abs_diff(32_000) <= 128, "{apart:?}");
}

#[test]
fn a_loop_follows_a_playing_hosts_tempo_and_link_starts_it_on_a_bar() {
    let instance = offline();
    let mut daw = Daw { bpm: 120.0, playing: true, beat: 0.0 };
    render_until_loaded(&instance);
    daw.render(&instance, seconds(1.0));

    // Sonic Pi's own tempo is 60: at the host's 120 a beat is half a second, 24,000 frames
    let beat_at_run = daw.beat;
    instance.run(&format!("link\nlive_loop :t do\n  {BEEP}\n  sleep 1\nend\n"));
    let heard = daw.render(&instance, seconds(6.0));
    let starts = onsets(&heard);
    assert!(starts.len() >= 6, "the loop sounded {} times in six seconds", starts.len());
    assert!(on_the_beat(&starts, 24_000), "at 120: {:?}", gaps(&starts));

    // `link` waited for the host's bar line: the first sound is on a beat that is a multiple of 4, to within two
    // engine blocks (128 frames): one for the block the engine takes the host's beat in, one for the block it
    // starts the sound in
    let first_beat = beat_at_run + starts[0] as f64 * 120.0 / 60.0 / RATE;
    let from_bar = (first_beat % 4.0).min(4.0 - first_beat % 4.0);
    assert!(from_bar <= 128.0 * 120.0 / 60.0 / RATE, "the loop's first sound is at the host's beat {first_beat:.4}");

    // the host slows to 90: two thirds of a second a beat, 32,000 frames
    daw.bpm = 90.0;
    daw.render(&instance, seconds(1.5));
    let slower = onsets(&daw.render(&instance, seconds(5.0)));
    assert!(slower.len() >= 5 && on_the_beat(&slower, 32_000), "at 90: {:?}", gaps(&slower));
}

/// Link counts a quantum's phase from beat 0, and while the host plays beat 0 is the start of the host's song. So
/// `link 16, 4` waits for the beat of the host's that is 4 past a multiple of 16, wherever the host was when the
/// instance was made and wherever it is in its song.
#[test]
fn link_with_a_quantum_and_a_phase_waits_for_that_beat_of_the_hosts_song() {
    // the last is `link 1`: the host's next beat
    for (quantum, phase, start) in [(16.0, 4.0, 0.0), (16.0, 12.0, 0.0), (8.0, 0.0, 32.0), (8.0, 4.0, 3.5), (1.0, 0.0, 6.3)] {
        let instance = offline();
        let mut daw = Daw { bpm: 120.0, playing: true, beat: start };
        render_until_loaded(&instance);
        daw.render(&instance, seconds(1.0));
        let beat_at_run = daw.beat;
        instance.run(&format!("link {quantum}, {phase}\n{BEEP}\n"));
        let starts = onsets(&daw.render(&instance, seconds(9.5)));
        assert_eq!(starts.len(), 1, "link {quantum}, {phase} with the host from beat {start}: the sounds {starts:?}");
        let at = beat_at_run + starts[0] as f64 * 120.0 / 60.0 / RATE;
        let past = ((at - phase) % quantum + quantum) % quantum;
        // to within two engine blocks and the sound's own rise: 256 frames
        assert!(past.min(quantum - past) <= 256.0 * 120.0 / 60.0 / RATE,
                "link {quantum}, {phase} with the host from beat {start}: the sound is at the host's beat {at:.4}");
    }
}

/// A loop that is already running when the host starts is left alone: every sound comes when it would have. The
/// host's beat is not the loop's, which was started against the beat the instance kept while the host was stopped,
/// and the loop is not moved onto it.
#[test]
fn a_loop_already_running_is_left_alone_when_the_host_starts_and_when_its_playhead_jumps() {
    let instance = offline();
    let mut daw = Daw { bpm: 120.0, playing: false, beat: 0.0 };
    render_until_loaded(&instance);
    daw.render(&instance, seconds(1.0));
    instance.run(&format!("live_loop :t do\n  {BEEP}\n  sleep 1\nend\n"));
    let mut heard = daw.render(&instance, seconds(3.3));
    daw.playing = true;   // from the top of its song, a third of a beat or so into the loop's
    heard.extend(daw.render(&instance, seconds(4.2)));
    daw.beat = 61.37;     // and its playhead jumps, to nowhere near a beat
    heard.extend(daw.render(&instance, seconds(4.0)));
    let starts = onsets(&heard);
    assert!(starts.len() >= 20, "the loop sounded {} times", starts.len());
    assert!(on_the_beat(&starts, 24_000), "the loop's sounds, in frames apart: {:?}", gaps(&starts));
}

/// A loop that waits for a bar each time round (`link`) is on the host's bars once the host plays: that wait is
/// where a thread takes the host's beat.
#[test]
fn a_loop_that_calls_link_each_time_round_is_on_the_hosts_bars_once_it_plays() {
    let instance = offline();
    let mut daw = Daw { bpm: 120.0, playing: false, beat: 0.0 };
    render_until_loaded(&instance);
    daw.render(&instance, seconds(1.0));
    instance.run(&format!("live_loop :t do\n  link\n  {BEEP}\n  sleep 4\nend\n"));
    daw.render(&instance, seconds(5.3));
    daw.playing = true;
    daw.beat = 2.6;   // it starts mid-bar, and nowhere near the loop's own bars
    let beat_at_start = daw.beat;
    let starts = onsets(&daw.render(&instance, seconds(13.0)));
    // the sounds from the host's second bar line on: the first after it started may be one the loop already had coming
    let on_bars: Vec<f64> = starts.iter().map(|s| beat_at_start + *s as f64 * 120.0 / 60.0 / RATE).filter(|b| *b > 8.0 - 0.1).collect();
    assert!(on_bars.len() >= 3, "the loop's sounds once the host played, in its beats: {on_bars:?}");
    for b in &on_bars {
        let from_bar = (b % 4.0).min(4.0 - b % 4.0);
        assert!(from_bar <= 256.0 * 120.0 / 60.0 / RATE, "a sound at the host's beat {b:.4}, not on a bar line (all: {on_bars:?})");
    }
}

/// `link_sync` waits for the host to play and then for its bar line, as on the desktop it waits for the Link session
/// to play.
#[test]
fn link_sync_waits_for_the_host_to_play_and_then_for_its_bar_line() {
    let instance = offline();
    let mut daw = Daw { bpm: 120.0, playing: false, beat: 0.0 };
    render_until_loaded(&instance);
    daw.render(&instance, seconds(1.0));
    instance.run(&format!("link_sync\n{BEEP}\n"));
    let waiting = onsets(&daw.render(&instance, seconds(5.0)));
    assert!(waiting.is_empty(), "link_sync returned while the host was stopped: a sound at {waiting:?}");
    daw.playing = true;
    daw.beat = 9.0;   // the host starts a beat into its third bar
    let starts = onsets(&daw.render(&instance, seconds(4.5)));
    assert_eq!(starts.len(), 1, "after the host started: {starts:?}");
    let at = 9.0 + starts[0] as f64 * 120.0 / 60.0 / RATE;
    assert!((at - 12.0).abs() <= 256.0 * 120.0 / 60.0 / RATE, "the sound is at the host's beat {at:.4}, not its next bar line, 12");
}

/// A host that starts on a bar line: a thread that was waiting in `link_sync` starts with it, not a bar later. The
/// word that the host plays reaches the runtime after the host began, so the first sound is late by that much, as
/// an armed buffer's is, and the ones after it are on the host's beats.
#[test]
fn link_sync_starts_with_a_host_that_starts_on_a_bar_line() {
    let instance = offline();
    let mut daw = Daw { bpm: 120.0, playing: false, beat: 8.0 };
    render_until_loaded(&instance);
    daw.render(&instance, seconds(1.0));
    instance.run(&format!("link_sync\nlive_loop :t do\n  {BEEP}\n  sleep 1\nend\n"));
    assert!(onsets(&daw.render(&instance, seconds(2.7))).is_empty(), "nothing sounds while the host is stopped");
    daw.playing = true;
    let starts = onsets(&daw.render(&instance, seconds(3.2)));
    assert!(starts.len() >= 6, "once the host played: {starts:?}");
    // the first, within two of the host's buffers of the start; a bar later would be 96,000 frames on
    assert!(starts[0] <= 2 * BLOCK + 256, "the first sound is {} frames after the host began to play", starts[0]);
    // the rest, on the host's beats: 24,000 frames apart from the frame it began, to within the engine's blocks
    for s in &starts[1..] {
        let from_beat = (*s % 24_000).min(24_000 - *s % 24_000);
        assert!(from_beat <= 256, "a sound {s} frames after the host began to play is off its beats: {starts:?}");
    }
}

/// Past a change of meter the host's song position no longer counts its bars: after three bars of 3/4 its bar lines
/// are at beats 9, 13, 17. The plugin then says where the host is in its bar and not its beat number, and `link`
/// waits for the host's bar line, as it did before the plugin said a beat number at all.
#[test]
fn past_a_change_of_meter_link_waits_for_the_hosts_bar_line() {
    let instance = offline();
    render_until_loaded(&instance);
    let mut beat = 21.5;
    let mut heard = Vec::new();
    let mut beat_at_run = 0.0;
    for block in 0..seconds(7.0) {
        if block == seconds(1.0) {
            beat_at_run = beat;
            instance.run(&format!("link\n{BEEP}\n"));
            heard.clear();
        }
        instance.transport(&Transport { bpm: 120.0, beat_in_bar: (beat - 9.0) % 4.0, playing: 1, meter_num: 4, meter_den: 4, block_time: 0.0, song_beat: beat });
        heard.extend(render(&instance, 1));
        beat += BLOCK as f64 * 120.0 / 60.0 / RATE;
    }
    let starts = onsets(&heard);
    assert_eq!(starts.len(), 1, "link's sound: {starts:?}");
    let at = beat_at_run + starts[0] as f64 * 120.0 / 60.0 / RATE;
    let past = (at - 9.0) % 4.0;
    assert!(past.min(4.0 - past) <= 256.0 * 120.0 / 60.0 / RATE, "the sound is at the host's beat {at:.4}; its bar lines are at 25 and 29");
}

/// With the host already playing, `link_sync` is `link`. With a host that says nothing of a transport there is no
/// play to wait for, and it is `link` there too.
#[test]
fn link_sync_is_link_while_the_host_plays_and_where_no_host_says_a_transport() {
    let playing = offline();
    let mut daw = Daw { bpm: 120.0, playing: true, beat: 0.0 };
    render_until_loaded(&playing);
    daw.render(&playing, seconds(1.0));
    playing.run(&format!("link_sync\n{BEEP}\n"));
    assert_eq!(onsets(&daw.render(&playing, seconds(3.0))).len(), 1, "with the host playing");

    let alone = offline();
    render_until_loaded(&alone);
    alone.run(&format!("link_sync\n{BEEP}\n"));
    assert_eq!(onsets(&render(&alone, seconds(5.0))).len(), 1, "with no host transport");
}

/// The page's Global Time Warp reached nothing in the plugin: its session's setTimeWarp was empty, so the control
/// moved its number and no sound (0.1.0). The warp is the runtime's, as on the web and the desktop: every sound
/// that much later, or earlier.
#[test]
fn the_global_time_warp_moves_every_sound_by_its_milliseconds() {
    let first_sound = |warp: Option<f64>| {
        let instance = offline();
        render_until_loaded(&instance);
        if let Some(ms) = warp {
            instance.time_warp(ms);
        }
        render(&instance, seconds(0.5));
        instance.run(&format!("{BEEP}\n"));
        onsets(&render(&instance, seconds(1.5)))[0] as i64
    };
    // 100 ms is 4,800 frames, to within the engine block (64 frames) a sound starts in
    let plain = first_sound(None);
    let later = first_sound(Some(100.0)) - plain;
    assert!((later - 4_800).abs() <= 64, "a warp of 100 ms moved the sound {later} frames");
    assert_eq!(first_sound(Some(0.0)), plain);
    // no warp brings a run's first sound to before it was run: it comes as soon as it does with none
    assert_eq!(first_sound(Some(-100.0)), plain, "the first sound of a run, with a warp of -100 ms");
}

/// A warp below 0 moves a playing loop's sounds earlier by the whole of it, however short the schedule-ahead time:
/// the loop's thread runs that much ahead of the audio. With the schedule-ahead at 25 ms (20 November 2026) a warp
/// of -100 ms moved them 24 ms and no more, each sound reaching the engine after its time.
#[test]
fn a_time_warp_below_zero_moves_a_playing_loop_earlier_by_all_of_it() {
    let instance = offline();
    render_until_loaded(&instance);
    instance.run(&format!("live_loop :t do\n  {BEEP}\n  sleep 1\nend\n"));
    let mut heard = render(&instance, seconds(2.2));
    let before = onsets(&heard);
    assert!(before.len() >= 4 && on_the_beat(&before, 24_000), "the loop before the warp: {before:?}");
    instance.time_warp(-100.0);
    heard.extend(render(&instance, seconds(3.0)));
    let all = onsets(&heard);
    // the sounds from the second after the warp on, against the beats the loop kept before it
    let moved: Vec<i64> = all[before.len() + 1..].iter().enumerate()
        .map(|(i, s)| *s as i64 - (before[0] + (before.len() + 1 + i) * 24_000) as i64).collect();
    assert!(moved.len() >= 3, "the loop plays on after the warp: {all:?}");
    assert!(moved.iter().all(|m| (m + 4_800).abs() <= 64), "a warp of -100 ms moved the loop's sounds {moved:?} frames");
}

#[test]
fn a_time_warp_set_while_a_run_plays_moves_the_sounds_still_to_come() {
    let instance = offline();
    render_until_loaded(&instance);
    instance.run(&format!("{BEEP}\nsleep 2\n{BEEP}\nsleep 2\n{BEEP}\n"));
    let mut heard = render(&instance, seconds(0.5));
    instance.time_warp(100.0);
    heard.extend(render(&instance, seconds(1.0)));
    instance.time_warp(0.0);
    heard.extend(render(&instance, seconds(1.5)));
    let apart = gaps(&onsets(&heard));
    let within_a_block = |frames: usize, of: usize| (frames as i64 - of as i64).abs() <= 64;
    assert!(apart.len() == 2 && within_a_block(apart[0], 48_000 + 4_800) && within_a_block(apart[1], 48_000 - 4_800),
            "the second sound 100 ms late, the third back in its place: {apart:?}");
}

#[test]
fn an_editor_that_opens_later_is_told_the_time_warp_the_instance_keeps() {
    let instance = offline();
    render_until_loaded(&instance);
    instance.time_warp(-35.0);
    let heard = listening(&instance);
    instance.earlier();
    let told: Vec<f64> = heard.0.lock().unwrap().iter()
        .filter(|(kind, _)| *kind == sonic_pi_plugin::instance::SAYS_WARP)
        .map(|(_, bytes)| f64::from_le_bytes(bytes[..8].try_into().unwrap()))
        .collect();
    deaf(&instance);
    assert_eq!(told, [-35.0]);
}

/// The page times what it shows (a log line, a cue, a live loop's scope) against a clock, and drops what is more
/// than two seconds behind it. The instance's time is the audio rendered, which stops whenever the host renders
/// nothing, so the page must keep the instance's time and not the wall clock: 0.1.1's page kept the wall clock, and
/// after REAPER had been stopped a while it showed nothing at all. The instance says its time as it moves.
#[test]
fn the_instance_says_its_time_as_the_audio_moves_and_to_an_editor_that_opens() {
    let instance = offline();
    render_until_loaded(&instance);
    let heard = listening(&instance);
    let times = |heard: &Heard| -> Vec<f64> {
        heard.0.lock().unwrap().iter()
            .filter(|(kind, _)| *kind == sonic_pi_plugin::instance::SAYS_CLOCK)
            .map(|(_, bytes)| f64::from_le_bytes(bytes[..8].try_into().unwrap()))
            .collect()
    };
    render(&instance, seconds(1.0));
    let said = times(&heard);
    assert!(said.len() >= 10, "told {} times over a second of audio", said.len());
    assert!(said.windows(2).all(|w| w[1] - w[0] >= 0.05 && w[1] - w[0] < 0.11), "a twentieth of a second apart, or a little more: {said:?}");
    let last = *said.last().unwrap();
    instance.earlier();
    let now = *times(&heard).last().unwrap();
    deaf(&instance);
    assert!(now >= last && now - last < 0.06, "an editor that opens is told the time as it stands: {now} after {last}");
    assert!(now > ORIGIN && now < ORIGIN + 3600.0, "the instance's time, from its origin: {now}");
}

#[test]
fn two_instances_side_by_side_each_render_only_their_own_code() {
    let (a, b) = (offline(), offline());
    render_until_loaded(&a);
    render_until_loaded(&b);
    a.run(&format!("{BEEP}\n"));
    let (heard_a, heard_b) = (render(&a, seconds(1.0)), render(&b, seconds(1.0)));
    assert_eq!(onsets(&heard_a).len(), 1);
    assert!(heard_b.iter().all(|s| *s == 0.0), "the instance that ran nothing is silent");
}

#[test]
fn a_sample_by_its_path_and_one_from_a_folder_by_its_place_both_sound() {
    let dir = own_samples();
    for code in [format!("sample {:?}\n", dir.join("kick.flac").to_string_lossy()), format!("sample {:?}, 1\n", dir.to_string_lossy())] {
        let instance = offline();
        render_until_loaded(&instance);
        instance.run(&code);
        let heard = render(&instance, seconds(1.5));
        assert!(peak(&heard) > 0.05, "{code:?} sounds: peak {}", peak(&heard));
    }
}

/// The engine's area for samples starts at 4 MB and grows as samples load. Each of these four is a stereo sample
/// of 11 to 15 seconds, over 4 MB of frames on its own and about 18 MB together, so every one of them needs the
/// area to have grown. All four sound, and no load is refused.
#[test]
fn samples_larger_than_the_sample_area_starts_at_all_load_and_sound() {
    let instance = offline();
    render_until_loaded(&instance);
    let heard = listening(&instance);
    instance.run(
        "[:arovane_beat_a, :arovane_beat_b, :arovane_beat_d, :arovane_beat_e].each do |s|\n  sample s, finish: 0.02\n  sleep 1\nend\n",
    );
    let left = render(&instance, seconds(4.5));
    deaf(&instance);
    assert!(errors(&heard).is_empty(), "{:?}", errors(&heard));
    assert_eq!(onsets(&left).len(), 4, "four samples, a second apart: {:?}", onsets(&left));
}

/// A sample that cannot be read is an error naming it as the player would: its file's name for one of the player's
/// own, with the reason after it.
#[test]
fn a_sample_file_that_is_not_audio_is_an_error_naming_the_file() {
    let dir = std::env::temp_dir().join(format!("sonic-pi-plugin-test-{}", std::process::id()));
    std::fs::create_dir_all(&dir).expect("a folder for the file");
    let path = dir.join("not_audio.flac");
    std::fs::write(&path, b"this is text, not audio").expect("the file");
    let instance = offline();
    render_until_loaded(&instance);
    let heard = listening(&instance);
    instance.run(&format!("sample {:?}\n", path.to_string_lossy()));
    render(&instance, seconds(1.5));
    deaf(&instance);
    std::fs::remove_dir_all(&dir).ok();
    let shown = errors(&heard);
    assert!(
        shown.iter().any(|e| e.starts_with("The sample not_audio.flac could not be loaded: ") && e.ends_with('.') && !e.ends_with("..")),
        "{shown:?}"
    );
}

// ── A synthdef of the player's own: load_synthdef ─────────────────────────────

/// whoosh as a note of 440 Hz half a second long: long enough to measure its pitch.
const WHOOSH: &str = "use_external_synths true\nsynth :whoosh, note: 69, sustain: 0.5, release: 0.05, amp: 0.8\n";

fn load_synthdef(path: &std::path::Path) -> String {
    format!("load_synthdef {:?}\n", path.to_string_lossy())
}

/// A synthdef the player made, loaded by its path (instance.cpp loadSynthDefUrl), plays as a synth of their own,
/// and at its pitch: whoosh is Sonic Pi's beep under another name, so note 69 is 440 Hz.
#[test]
fn a_synthdef_of_the_players_own_loaded_by_its_path_plays_at_its_pitch() {
    let instance = offline();
    render_until_loaded(&instance);
    let heard = listening(&instance);
    instance.run(&format!("{}{WHOOSH}", load_synthdef(&own_synthdefs().join("whoosh.scsyndef"))));
    let out = render(&instance, seconds(1.5));
    deaf(&instance);
    assert!(errors(&heard).is_empty(), "{:?}", errors(&heard));
    let starts = onsets(&out);
    assert_eq!(starts.len(), 1, "one note: peak {}", peak(&out));
    let pitch = frequency(&out[starts[0] + 2_400..starts[0] + 21_600]);
    assert!((pitch - 440.0).abs() < 440.0 * 0.02, "note 69 plays at {pitch:.1} Hz, not 440");
}

/// whoosh with the default of its `release` control set to `seconds`, written as whoosh.scsyndef in a folder beside
/// the other test synthdefs: a synthdef whose note lasts `seconds` when the code gives no envelope opts. The file
/// holds one synthdef: its name, its constants, its controls' defaults, then each control's name and index. The
/// counts are 16 bits in a version 1 file and 32 bits in a version 2 one.
fn whoosh_with_release(seconds: f32) -> std::path::PathBuf {
    let mut bytes = std::fs::read(own_synthdefs().join("whoosh.scsyndef")).unwrap();
    assert_eq!(&bytes[0..4], b"SCgf");
    let wide = i32::from_be_bytes(bytes[4..8].try_into().unwrap()) >= 2;
    let count = |b: &[u8], at: usize| -> (usize, usize) {
        if wide {
            (i32::from_be_bytes(b[at..at + 4].try_into().unwrap()) as usize, 4)
        } else {
            (i16::from_be_bytes(b[at..at + 2].try_into().unwrap()) as usize, 2)
        }
    };
    let mut at = 10;                                   // after "SCgf", the version and the number of synthdefs
    at += 1 + bytes[at] as usize;                      // the synthdef's name
    let (constants, width) = count(&bytes, at);
    at += width + 4 * constants;
    let (controls, width) = count(&bytes, at);
    let defaults = at + width;
    at = defaults + 4 * controls;
    let (names, width) = count(&bytes, at);
    at += width;
    let mut release = None;
    for _ in 0..names {
        let len = bytes[at] as usize;
        let (index, width) = count(&bytes, at + 1 + len);
        if &bytes[at + 1..at + 1 + len] == b"release" {
            release = Some(index);
        }
        at += 1 + len + width;
    }
    let release = release.expect("whoosh has a release control");
    bytes[defaults + 4 * release..defaults + 4 * release + 4].copy_from_slice(&seconds.to_be_bytes());
    // Not inside own_synthdefs(): load_synthdefs_loads_every_synthdef_in_a_folder loads every file under that.
    let dir = own_synthdefs().with_file_name(format!("test-own-synthdef-release-{seconds}"));
    std::fs::create_dir_all(&dir).unwrap();
    let path = dir.join("whoosh.scsyndef");
    let part = dir.join(format!("whoosh.{:?}.part", std::thread::current().id()));
    std::fs::write(&part, bytes).unwrap();
    std::fs::rename(&part, &path).unwrap();
    path
}

/// A synthdef the player wrote plays to its end inside an fx. The runtime has the envelope defaults of the
/// synthdefs Sonic Pi ships and none for this one, so the opts do not give the note's length: the fx has to stay
/// until scsynth has ended the note. The note releases for 6 s. Played with no envelope opts, it must sound as it
/// does with `release: 6` written out, which gives the runtime the length.
#[test]
fn a_synthdef_of_the_players_own_plays_to_its_end_inside_an_fx() {
    let long = whoosh_with_release(6.0);
    let play = |opts: &str| {
        let instance = offline();
        render_until_loaded(&instance);
        let heard = listening(&instance);
        instance.run(&format!(
            "{}use_external_synths true\nwith_fx :lpf, cutoff: 130 do\n  synth :whoosh, note: 69, amp: 0.8{opts}\nend\n",
            load_synthdef(&long)
        ));
        let out = render(&instance, seconds(7.0));
        deaf(&instance);
        assert!(errors(&heard).is_empty(), "{:?}", errors(&heard));
        // the peak of each half second
        out.chunks(RATE as usize / 2).map(peak).collect::<Vec<f32>>()
    };
    let written_out = play(", release: 6");
    let by_default = play("");
    assert!(written_out[1] > 0.1 && written_out[10] > 0.01, "with release: 6 the note is heard for 6 s: {written_out:?}");
    for (half, (want, got)) in written_out.iter().zip(&by_default).enumerate().take(12) {
        assert!(
            (want - got).abs() <= 0.05 * want.max(0.01),
            "half second {half}: peak {got} with no envelope opts, {want} with release: 6\n  no opts:    {by_default:?}\n  release: 6: {written_out:?}"
        );
    }
}

/// What makes whoosh sound is loading it: not loaded, it is silent.
#[test]
fn a_synthdef_not_loaded_does_not_sound() {
    let instance = offline();
    render_until_loaded(&instance);
    instance.run(WHOOSH);
    let out = render(&instance, seconds(1.5));
    assert_eq!(peak(&out), 0.0, "nothing loaded, nothing sounds");
}

/// No whoosh.scsyndef is in the plugin's synthdefs folder and none has been loaded with load_synthdef, so
/// loadSynthDef finds no file. The player is shown one error naming the synth and the path that was looked at.
#[test]
fn a_synth_with_no_synthdef_file_shows_one_error() {
    let instance = offline();
    render_until_loaded(&instance);
    let heard = listening(&instance);
    instance.run("use_external_synths true\n3.times do\n  synth :whoosh, note: 69\n  sleep 0.25\nend\n");
    render(&instance, seconds(1.5));
    deaf(&instance);
    let shown = errors(&heard);
    assert_eq!(shown.len(), 1, "one error for the three notes: {shown:?}");
    assert!(
        shown[0].starts_with("The synth whoosh could not be loaded: nothing found at ") && shown[0].ends_with("whoosh.scsyndef"),
        "{shown:?}"
    );
}

/// The engine takes its messages from a queue of 2 MiB, which it empties as it renders each block
/// (clockwork/src/sandbox/sandbox_client.cpp). When a program sends more than the queue holds between two blocks,
/// SuperSonic refuses each message there is no room for and answers it with /clockwork/error <address> "ring full".
/// The player is shown one error for the messages refused in the same second, giving how many, and the log has no
/// line for each.
#[test]
fn messages_refused_because_the_engine_queue_is_full_show_one_error_giving_how_many() {
    let instance = offline();
    render_until_loaded(&instance);
    let heard = listening(&instance);
    // 60000 /n_set bundles for one note, all sent before the next block is rendered
    instance.run("s = synth :sine, note: 60, sustain: 20\n60000.times { control s, note: 61 }\n");
    render(&instance, seconds(0.5));
    deaf(&instance);
    let shown: Vec<String> = errors(&heard).into_iter().filter(|e| e.contains("dropped")).collect();
    assert_eq!(shown.len(), 1, "one error for the messages refused in the same second: {shown:?}");
    let dropped: u32 = shown[0].split(' ').next().and_then(|n| n.parse().ok()).unwrap_or(0);
    assert!(dropped > 1, "the error starts with how many were dropped: {shown:?}");
    assert_eq!(shown[0], format!("{dropped} messages to SuperSonic dropped: its ring buffer was full ({dropped} since start)"));
    // keep() stores the engine's lines as SAYS_LOG
    let each: Vec<String> = heard.0.lock().unwrap().iter()
        .filter(|(kind, _)| *kind == sonic_pi_plugin::instance::SAYS_LOG)
        .map(|(_, line)| String::from_utf8_lossy(line).into_owned())
        .filter(|line| line.contains("ring full"))
        .collect();
    assert!(each.is_empty(), "no line for each refused message: {} lines, the first {:?}", each.len(), each.first());
}

/// Loaded, but with external synths off (the Preferences' Enable external synths, or use_external_synths), it is
/// silent, and the error says what to turn on.
#[test]
fn a_loaded_synthdef_with_external_synths_off_says_what_to_turn_on() {
    let instance = offline();
    render_until_loaded(&instance);
    let heard = listening(&instance);
    instance.run(&format!("{}synth :whoosh, note: 69\n", load_synthdef(&own_synthdefs().join("whoosh.scsyndef"))));
    let out = render(&instance, seconds(1.5));
    deaf(&instance);
    assert_eq!(peak(&out), 0.0, "external synths off, nothing sounds");
    assert!(errors(&heard).iter().any(|e| e.contains("Enable external synths")), "{:?}", errors(&heard));
}

/// load_synthdefs given a folder loads every synthdef in it and in the folders in it (plain is in more/), as the
/// desktop's does, and passes over what is not one (whoosh's metadata).
#[test]
fn load_synthdefs_loads_every_synthdef_in_a_folder() {
    let instance = offline();
    render_until_loaded(&instance);
    let heard = listening(&instance);
    instance.run(&format!(
        "load_synthdefs {:?}\nuse_external_synths true\nsynth :whoosh, note: 69, release: 0.2\nsleep 2\nsynth :plain, note: 69, release: 0.2\n",
        own_synthdefs().to_string_lossy()
    ));
    let out = render(&instance, seconds(2.5));
    deaf(&instance);
    assert!(errors(&heard).is_empty(), "{:?}", errors(&heard));
    let starts = onsets(&out);
    assert_eq!(starts.len(), 2, "whoosh, then plain two beats later: {starts:?}");
    assert_eq!(starts[1] - starts[0], 48_000, "{starts:?}");
}

/// A path with nothing at it is an error naming the path, not silence.
#[test]
fn a_synthdef_path_with_nothing_there_is_an_error_naming_it() {
    let instance = offline();
    render_until_loaded(&instance);
    let heard = listening(&instance);
    instance.run(&format!("{}{WHOOSH}", load_synthdef(&own_synthdefs().join("gone.scsyndef"))));
    render(&instance, seconds(1.5));
    deaf(&instance);
    assert!(errors(&heard).iter().any(|e| e.contains("gone.scsyndef")), "{:?}", errors(&heard));
}

/// A new sample rate rebuilds the engine, and a synthdef of the player's own is kept, as the built-in ones are,
/// wherever in its loading the rebuild comes. For each buffer of the loading in turn, the rebuild comes after it, and
/// whoosh still sounds, with no error.
#[test]
fn a_new_sample_rate_at_any_point_of_loading_a_synthdef_of_the_players_own_keeps_it() {
    let path = own_synthdefs().join("whoosh.scsyndef");
    let loading = {
        let instance = offline();
        render_until_loaded(&instance);
        instance.run(&load_synthdef(&path));
        render_until_loaded(&instance)
    };
    for before in 0..=loading {
        let instance = offline();
        render_until_loaded(&instance);
        let heard = listening(&instance);
        instance.run(&load_synthdef(&path));
        render(&instance, before);
        assert!(instance.reconfigure(44_100.0, BLOCK as u32), "the instance takes the new rate");
        render_until_loaded(&instance);
        instance.run(WHOOSH);
        let out = render(&instance, seconds(1.5));
        deaf(&instance);
        assert!(errors(&heard).is_empty(), "rebuilt after {before} of {loading} buffers: {:?}", errors(&heard));
        assert_eq!(onsets(&out).len(), 1, "rebuilt after {before} of {loading} buffers: peak {}", peak(&out));
    }
}

#[test]
fn sound_out_plays_on_the_output_it_names_and_not_the_other() {
    let instance = offline();
    render_until_loaded(&instance);
    // on output 2 alone: amp: 0 keeps the fx from passing the sound on to both
    instance.run("with_fx :sound_out, output: 2, amp: 0 do\n  synth :sine, note: 69, sustain: 6, release: 0.2, amp: 0.5\nend\n");
    render(&instance, seconds(1.0));
    let (left, right) = render_stereo(&instance, seconds(1.0), None, None);
    assert!(peak(&right) > 0.05, "sound_out's sound is on output 2, peak {}", peak(&right));
    assert!((frequency(&right) - 440.0).abs() < 3.0, "output 2 plays the sine, heard {:.1} Hz", frequency(&right));
    assert!(peak(&left) < 1e-3, "and not on output 1, peak {}", peak(&left));
}

#[test]
fn the_hosts_input_is_heard_through_live_audio_and_only_while_it_is_asked_for() {
    let instance = offline();
    render_until_loaded(&instance);
    let quiet = render_stereo(&instance, seconds(0.5), Some(330.0), None).0;
    assert!(peak(&quiet) < 1e-6, "the host's input is not heard until a program asks for it, peak {}", peak(&quiet));

    instance.run("live_audio :in\n");
    render_stereo(&instance, seconds(1.0), Some(330.0), None);
    let heard = render_stereo(&instance, seconds(1.0), Some(330.0), None).0;
    assert!(peak(&heard) > 0.05, "live_audio plays the host's input, peak {}", peak(&heard));
    assert!((frequency(&heard) - 330.0).abs() < 3.0, "what live_audio plays is the input at 330 Hz, heard {:.1} Hz", frequency(&heard));

    instance.run("live_audio :in, :stop\n");
    render_stereo(&instance, seconds(1.0), Some(330.0), None);
    let after = render_stereo(&instance, seconds(0.5), Some(330.0), None).0;
    assert!(peak(&after) < 1e-3, "stopped, the input is not heard, peak {}", peak(&after));
}

#[test]
fn live_audio_run_again_with_a_new_amp_plays_on_at_the_new_level() {
    let instance = offline();
    render_until_loaded(&instance);
    let mut listen = |code: &str| {
        instance.run(code);
        let change = render_stereo(&instance, seconds(1.0), Some(330.0), None).0;
        (change, peak(&render_stereo(&instance, seconds(1.0), Some(330.0), None).0))
    };
    let (_, full) = listen("live_audio :in, amp: 1\n");
    assert!(full > 0.05, "live_audio plays the host's input, peak {full}");
    let (change, low) = listen("live_audio :in, amp: 0.25\n");
    assert!((low / full - 0.25).abs() < 0.02, "a quarter of the level, {full} then {low}");
    // it is one synth throughout: no stretch of the change is silent
    assert!(change.chunks(BLOCK).all(|block| peak(block) > low * 0.5), "the input is heard all through the change");
    let (_, inside) = listen("with_fx :level do\n  live_audio :in, amp: 0.5\nend\n");
    assert!((inside / full - 0.5).abs() < 0.02, "moved into an fx at half the level, {full} then {inside}");
    listen("live_loop :l do\n  live_audio :in, amp: 1\n  sleep 0.25\nend\n");
    let (_, edited) = listen("live_loop :l do\n  live_audio :in, amp: 0.25\n  sleep 0.25\nend\n");
    assert!((edited / full - 0.25).abs() < 0.02, "a live_loop's amp edited to a quarter, {full} then {edited}");
}

/// As many outputs as the plugin offers a host: the main pair and 15 more pairs.
const OUTPUTS: usize = 32;

/// Plays `code`, renders a second for it to start, then returns a second of every output.
fn outputs_after(code: &str) -> Vec<Vec<f32>> {
    let instance = offline();
    render_until_loaded(&instance);
    instance.run(code);
    let mut block = vec![vec![0.0f32; BLOCK]; OUTPUTS];
    let mut heard = vec![Vec::with_capacity(seconds(1.0) * BLOCK); OUTPUTS];
    for second in 0..2 {
        for _ in 0..seconds(1.0) {
            instance.render_outputs(&mut block);
            if second == 1 {
                for (all, now) in heard.iter_mut().zip(&block) {
                    all.extend_from_slice(now);
                }
            }
        }
    }
    heard
}

/// As many inputs as the plugin offers a host: 8 pairs.
const INPUTS: usize = 16;

/// The pitch of the sine a test puts on input `n`, counted from 1 as `input:` counts them: each its own, 40 Hz apart.
fn input_pitch(n: usize) -> f64 {
    200.0 + 40.0 * n as f64
}

/// Plays `code` with a sine of its own pitch on every input (input_pitch), renders a second for it to start, then
/// returns a second of the main pair.
fn main_pair_with_every_input(code: &str) -> (Vec<f32>, Vec<f32>) {
    let instance = offline();
    render_until_loaded(&instance);
    instance.run(code);
    let mut out = vec![vec![0.0f32; BLOCK]; 2];
    let mut input = vec![vec![0.0f32; BLOCK]; INPUTS];
    let (mut left, mut right) = (Vec::new(), Vec::new());
    for block in 0..2 * seconds(1.0) {
        for (i, channel) in input.iter_mut().enumerate() {
            for (f, sample) in channel.iter_mut().enumerate() {
                let frame = (block * BLOCK + f) as f64;
                *sample = (0.5 * (frame * input_pitch(i + 1) * std::f64::consts::TAU / RATE).sin()) as f32;
            }
        }
        instance.render_all(&mut out, &input);
        if block >= seconds(1.0) {
            left.extend_from_slice(&out[0]);
            right.extend_from_slice(&out[1]);
        }
    }
    (left, right)
}

#[test]
fn sound_in_plays_an_input_past_the_first_pair_and_no_other() {
    let (left, right) = main_pair_with_every_input("synth :sound_in, input: 5, sustain: 8, release: 0\n");
    assert_tone(&left, input_pitch(5), "input 5 on the left");
    assert_tone(&right, input_pitch(5), "input 5 on the right");
}

#[test]
fn live_audio_stereo_plays_a_later_pair_of_inputs_with_left_and_right_kept() {
    let (left, right) = main_pair_with_every_input("live_audio :in, input: 15, stereo: true\n");
    assert_tone(&left, input_pitch(15), "input 15 on the left");
    assert_tone(&right, input_pitch(16), "input 16 on the right");
}

#[test]
fn two_live_audios_play_two_inputs_at_once() {
    let (left, right) = main_pair_with_every_input("live_audio :a, input: 3, pan: -1\nlive_audio :b, input: 9, pan: 1\n");
    assert_tone(&left, input_pitch(3), "input 3, panned left");
    assert_tone(&right, input_pitch(9), "input 9, panned right");
}

#[test]
fn with_every_input_carrying_sound_nothing_is_heard_until_code_asks_for_one() {
    let (left, right) = main_pair_with_every_input("sleep 4\n");
    assert!(peak(&left) < 1e-3 && peak(&right) < 1e-3, "silent, peaks {} and {}", peak(&left), peak(&right));
}

/// The outputs that are not silent, counted from 1 as `output:` counts them.
fn sounding(outputs: &[Vec<f32>]) -> Vec<usize> {
    outputs.iter().enumerate().filter(|(_, o)| peak(o) > 1e-3).map(|(i, _)| i + 1).collect()
}

#[test]
fn sound_out_reaches_an_output_past_the_main_pair_and_no_other() {
    let outputs = outputs_after("with_fx :sound_out, output: 9, amp: 0 do\n  synth :sine, note: 69, sustain: 6, release: 0.2, amp: 0.5\nend\n");
    assert_eq!(sounding(&outputs), [9]);
    assert_tone(&outputs[8], 440.0, "output 9");
}

#[test]
fn sound_out_stereo_reaches_a_later_pair_with_left_and_right_kept() {
    let outputs = outputs_after(
        "with_fx :sound_out_stereo, output: 31, amp: 0 do\n  synth :sine, note: 69, pan: -1, sustain: 6, release: 0.2, amp: 0.5\n  synth :sine, note: 76, pan: 1, sustain: 6, release: 0.2, amp: 0.5\nend\n",
    );
    assert_eq!(sounding(&outputs), [31, 32]);
    assert_tone(&outputs[30], 440.0, "output 31, the left");
    assert_tone(&outputs[31], 659.26, "output 32, the right");
}

#[test]
fn two_loops_play_on_two_pairs_at_once_and_the_main_pair_has_neither() {
    let outputs = outputs_after(
        "live_loop :a do\n  with_fx :sound_out_stereo, output: 3, amp: 0 do\n    synth :sine, note: 69, sustain: 1, release: 0, amp: 0.5\n  end\n  sleep 1\nend\nlive_loop :b do\n  with_fx :sound_out_stereo, output: 5, amp: 0 do\n    synth :sine, note: 76, sustain: 1, release: 0, amp: 0.5\n  end\n  sleep 1\nend\n",
    );
    assert_eq!(sounding(&outputs), [3, 4, 5, 6]);
    assert_tone(&outputs[2], 440.0, "output 3, the first loop");
    assert_tone(&outputs[4], 659.26, "output 5, the second loop");
}

/// A live loop of one held sine, on the output `out:` names (none: where a loop plays without it).
fn held_loop(out: &str) -> String {
    format!("live_loop :a{out} do\n  synth :sine, note: 69, sustain: 8, release: 0, amp: 0.5\n  sleep 8\nend\n")
}

#[test]
fn a_live_loops_out_plays_on_that_pair_alone_as_loud_as_on_the_main_pair() {
    let main = outputs_after(&held_loop(""));
    assert_eq!(sounding(&main), [1, 2]);
    let second = outputs_after(&held_loop(", out: 3"));
    assert_eq!(sounding(&second), [3, 4]);
    assert_tone(&second[2], 440.0, "output 3");
    // the same mixers on the way out: a run's 0.3 and the studio's limiter
    let (there, here) = (peak(&second[2]), peak(&main[0]));
    assert!((there - here).abs() < here * 0.01, "peak {there} on the second pair, {here} on the main pair");
}

#[test]
fn a_live_loops_out_reaches_the_last_pair() {
    let outputs = outputs_after(&held_loop(", out: 31"));
    assert_eq!(sounding(&outputs), [31, 32]);
}

#[test]
fn an_out_past_the_last_pair_plays_on_the_main_pair() {
    let outputs = outputs_after(&held_loop(", out: 33"));
    assert_eq!(sounding(&outputs), [1, 2]);
}

#[test]
fn with_every_output_rendered_plain_sound_is_on_the_main_pair_alone() {
    let outputs = outputs_after("synth :sine, note: 69, sustain: 6, release: 0.2, amp: 0.5\n");
    assert_eq!(sounding(&outputs), [1, 2]);
    assert_tone(&outputs[0], 440.0, "output 1");
}

/// Plays `code`, renders a second for it to start, then returns a second of both outputs. The inputs carry 330 Hz on
/// the left and 440 Hz on the right, so a test can tell which input reached which output.
fn stereo_after(code: &str) -> (Vec<f32>, Vec<f32>) {
    let instance = offline();
    render_until_loaded(&instance);
    instance.run(code);
    render_stereo(&instance, seconds(1.0), Some(330.0), Some(440.0));
    render_stereo(&instance, seconds(1.0), Some(330.0), Some(440.0))
}

fn assert_tone(samples: &[f32], hz: f64, what: &str) {
    assert!(peak(samples) > 0.05, "{what}: silent, peak {}", peak(samples));
    let heard = frequency(samples);
    assert!((heard - hz).abs() < 3.0, "{what}: expected {hz} Hz, heard {heard:.1} Hz");
}

#[test]
fn sound_out_with_no_output_plays_on_output_1() {
    // amp: 0 keeps the fx from passing the sound on to both outputs
    let (left, right) = stereo_after("with_fx :sound_out, amp: 0 do\n  synth :sine, note: 69, sustain: 6, release: 0.2, amp: 0.5\nend\n");
    assert_tone(&left, 440.0, "output 1");
    assert!(peak(&right) < 1e-3, "output 2 is silent, peak {}", peak(&right));
}

#[test]
fn sound_out_stereo_plays_left_on_output_1_and_right_on_output_2() {
    let (left, right) = stereo_after(
        "with_fx :sound_out_stereo, output: 1, amp: 0 do\n  synth :sine, note: 69, pan: -1, sustain: 6, release: 0.2, amp: 0.5\n  synth :sine, note: 76, pan: 1, sustain: 6, release: 0.2, amp: 0.5\nend\n",
    );
    assert_tone(&left, 440.0, "output 1 (note 69 panned left)");
    assert_tone(&right, 659.3, "output 2 (note 76 panned right)");
}

#[test]
fn live_audio_stereo_keeps_the_left_input_on_the_left_and_the_right_on_the_right() {
    let (left, right) = stereo_after("live_audio :in, stereo: true\n");
    assert_tone(&left, 330.0, "left output (left input)");
    assert_tone(&right, 440.0, "right output (right input)");
}

#[test]
fn sound_in_stereo_keeps_the_left_input_on_the_left_and_the_right_on_the_right() {
    let (left, right) = stereo_after("synth :sound_in_stereo, sustain: 8, release: 0\n");
    assert_tone(&left, 330.0, "left output (left input)");
    assert_tone(&right, 440.0, "right output (right input)");
}

#[test]
fn sound_in_with_input_2_plays_the_right_input_on_both_outputs() {
    let (left, right) = stereo_after("synth :sound_in, input: 2, sustain: 8, release: 0\n");
    assert_tone(&left, 440.0, "left output (right input)");
    assert_tone(&right, 440.0, "right output (right input)");
}

/// Starts listening to `instance`. The returned Heard must outlive the listening: call `deaf` before it is dropped.
fn listening(instance: &Instance) -> Box<Heard> {
    let heard = Box::new(Heard(std::sync::Mutex::new(Vec::new())));
    // SAFETY: the box is not moved or dropped until `deaf` has stopped the listening.
    unsafe { instance.listen(Some(keep), (&*heard as *const Heard).cast_mut().cast()) };
    heard
}

fn deaf(instance: &Instance) {
    // SAFETY: no listener and no context.
    unsafe { instance.listen(None, std::ptr::null_mut()) };
}

/// Calls break_runtime(), which traps the runtime's module as a memory bug in mruby could, while a 60 s note plays.
/// The instance must free the note, send the "language runtime stopped" error, and play code that is run afterwards
/// in the new runtime.
#[test]
fn break_runtime_frees_the_playing_note_sends_an_error_and_the_next_run_plays() {
    let instance = offline();
    let heard = listening(&instance);
    render_until_loaded(&instance);
    instance.run("synth :beep, note: 72, attack: 0, sustain: 60, release: 0, amp: 0.5");
    let before = render(&instance, seconds(0.5));
    assert!(peak(&before) > 0.1, "the note is not playing before break_runtime(), peak {}", peak(&before));
    instance.break_runtime();
    render(&instance, seconds(0.5));
    let quiet = render(&instance, seconds(0.5));
    assert!(peak(&quiet) < 1e-3, "the note is still playing after the runtime trapped, peak {}", peak(&quiet));
    assert!(errors(&heard).iter().any(|e| e.contains("runtime stopped")), "no \"runtime stopped\" error: {:?}", errors(&heard));
    instance.run(BEEP);
    let after = render(&instance, seconds(0.5));
    deaf(&instance);
    assert_eq!(onsets(&after).len(), 1, "expected one beep after the runtime restarted, peak {}", peak(&after));
}

/// Calls break_engine() and renders until the instance has attached a new engine and loaded its synthdefs again.
/// break_engine() traps the sandboxed engine's module during its next block, as a memory bug in scsynth could.
fn break_engine_and_reload(instance: &Instance) {
    instance.break_engine();
    render(instance, seconds(0.1));
    assert!(instance.loading() > 0, "no loads were sent again after break_engine()");
    render_until_loaded(instance);
}

/// A 60 s note plays when the engine traps. The instance must attach a new engine, send the "audio stopped" error,
/// stop the run, and play code that is run afterwards.
#[test]
fn break_engine_ends_the_playing_note_sends_an_error_and_the_next_run_plays() {
    let instance = offline();
    let heard = listening(&instance);
    render_until_loaded(&instance);
    instance.run("synth :beep, note: 72, attack: 0, sustain: 60, release: 0, amp: 0.5");
    let before = render(&instance, seconds(0.5));
    assert!(peak(&before) > 0.1, "the note is not playing before break_engine(), peak {}", peak(&before));
    break_engine_and_reload(&instance);
    let quiet = render(&instance, seconds(0.5));
    assert!(peak(&quiet) < 1e-3, "the note is still playing on the new engine, peak {}", peak(&quiet));
    let started_again: Vec<String> = errors(&heard).into_iter().filter(|e| e.contains("has been started again")).collect();
    assert_eq!(started_again.len(), 1, "expected one \"started again\" error: {:?}", errors(&heard));
    instance.run(BEEP);
    let after = render(&instance, seconds(0.5));
    deaf(&instance);
    assert_eq!(onsets(&after).len(), 1, "expected one beep on the new engine, peak {}", peak(&after));
}

/// The new engine has no piano table. The instance must read the table and send it to the piano again.
#[test]
fn the_piano_sounds_at_its_pitch_after_break_engine() {
    let instance = offline();
    render_until_loaded(&instance);
    break_engine_and_reload(&instance);
    instance.run(PIANO_HELD);
    let out = render(&instance, seconds(1.0));
    let starts = onsets(&out);
    assert_eq!(starts.len(), 1, "one note on the new engine: peak {}", peak(&out));
    let pitch = frequency(&out[starts[0] + 4_800..starts[0] + 28_800]);
    assert!((pitch - NOTE_70).abs() < NOTE_70 * 0.02, "note 70 plays at {pitch:.1} Hz, not {NOTE_70}");
}

/// The runtime keeps the buffer number of a sample it has loaded and does not ask for the file again. The instance
/// must load every buffer in bufferFiles into the new engine.
#[test]
fn a_sample_loaded_before_break_engine_plays_after_it() {
    let instance = offline();
    render_until_loaded(&instance);
    instance.run("sample :bd_haus\n");
    let before = render(&instance, seconds(1.0));
    assert_eq!(onsets(&before).len(), 1, "the sample plays before break_engine(), peak {}", peak(&before));
    break_engine_and_reload(&instance);
    instance.run("sample :bd_haus\n");
    let after = render(&instance, seconds(1.0));
    assert_eq!(onsets(&after).len(), 1, "the sample plays on the new engine, peak {}", peak(&after));
}

/// A synthdef loaded with load_synthdef is not in synthdefs/, so /d_loadDir does not load it into the new engine.
/// The instance must send /d_load for its path again (defPaths).
#[test]
fn a_synthdef_loaded_by_its_path_before_break_engine_plays_after_it() {
    let instance = offline();
    render_until_loaded(&instance);
    instance.run(&load_synthdef(&own_synthdefs().join("whoosh.scsyndef")));
    render(&instance, seconds(0.5));
    render_until_loaded(&instance);
    break_engine_and_reload(&instance);
    let heard = listening(&instance);
    instance.run(WHOOSH);
    let out = render(&instance, seconds(1.5));
    deaf(&instance);
    assert!(errors(&heard).is_empty(), "{:?}", errors(&heard));
    assert_eq!(onsets(&out).len(), 1, "whoosh plays on the new engine, peak {}", peak(&out));
}

/// An engine that traps again less than 10 s of rendered time after a restart is not restarted a second time:
/// restarting loads every synthdef and sample again, and an engine that traps on one of those loads would be
/// restarted repeatedly. The instance sends the "could not be started again" error and renders silence.
#[test]
fn a_second_break_engine_within_ten_seconds_leaves_the_engine_stopped() {
    let instance = offline();
    let heard = listening(&instance);
    render_until_loaded(&instance);
    break_engine_and_reload(&instance);
    instance.break_engine();
    render(&instance, seconds(0.5));
    instance.run(BEEP);
    let out = render(&instance, seconds(0.5));
    deaf(&instance);
    assert!(peak(&out) == 0.0, "the stopped engine renders silence, peak {}", peak(&out));
    assert!(errors(&heard).iter().any(|e| e.contains("could not be started again")), "no \"could not be started again\" error: {:?}", errors(&heard));
}

/// clockwork_embed_reconfigure fails on a trapped engine, so reconfigure() stores the new rate and the new engine is
/// attached with it.
#[test]
fn a_new_sample_rate_between_break_engine_and_the_restart_is_accepted_and_the_next_run_plays() {
    let instance = offline();
    render_until_loaded(&instance);
    instance.break_engine();
    render_in(&instance, BLOCK, &[BLOCK]);
    assert!(instance.reconfigure(44_100.0, BLOCK as u32), "the instance takes the new rate while its engine is stopped");
    render(&instance, seconds(0.1));
    render_until_loaded(&instance);
    instance.run(BEEP);
    let out = render(&instance, seconds(0.5));
    assert_eq!(onsets(&out).len(), 1, "expected one beep on the new engine, peak {}", peak(&out));
}

// ── What the page is told of a run ────────────────────────────────────────────

/// The runs with something of theirs live in a process table the instance said, as the page reads it
/// (web/runtime.js liveRuns): a thread running, sleeping or waiting, an fx not yet freed, a sound sounding, each
/// counted to the run at the top of its tree. A row is PROCESS_FIELDS (15) doubles: uid, parent, job, kind, state, …
fn live_runs(bytes: &[u8]) -> Vec<i64> {
    const WIDTH: usize = 15;
    let t: Vec<f64> = bytes.chunks_exact(8).map(|c| f64::from_le_bytes(c.try_into().unwrap())).collect();
    let rows: std::collections::HashMap<u64, usize> = (0..t.len() / WIDTH).map(|r| (t[r * WIDTH].to_bits(), r * WIDTH)).collect();
    let mut live = std::collections::BTreeSet::new();
    for i in (0..t.len() / WIDTH).map(|r| r * WIDTH) {
        let (kind, state) = (t[i + 3], t[i + 4]);
        let counts = ((1.0..=5.0).contains(&kind) && state <= 2.0) || (kind == 6.0 && state < 3.0) || ((kind == 7.0 || kind == 8.0) && state == 0.0);
        if !counts {
            continue;
        }
        let mut at = Some(i);
        for _ in 0..64 {
            match at {
                Some(a) if t[a + 3] != 0.0 => at = rows.get(&t[a + 1].to_bits()).copied(),
                _ => break,
            }
        }
        if let Some(a) = at.filter(|a| t[a + 3] == 0.0) {
            live.insert(t[a + 2] as i64);
        }
    }
    live.into_iter().collect()
}

/// An example card plays its program in a scope_out of its own, in the cards' group (main.js play), and is playing
/// for as long as the process tables the instance says have its run live (ui/deck.js runs). So every table said after
/// the run's job has it live, whatever the host's buffers: 32 frames (Live renders an Audio Unit 32 at a time) or 512.
/// The page's side, that a card is handed its job only with such a table, is browser-check.mjs's.
#[test]
fn every_table_said_after_a_card_starts_has_its_run_live() {
    const CARD: &str = "with_fx :scope_out, scope_num: 1 do\nlive_loop :tron do\n  play 60, release: 0.2\n  sleep 1\nend\nend\n";
    for frames in [32, 512] {
        let instance = Instance::offline(RATE, frames as u32, &resources(), ORIGIN).expect("an offline instance");
        render_until_loaded_in(&instance, frames);
        let heard = listening(&instance);
        instance.run_in(CARD, 2000);
        render_in(&instance, 48_000 * 3, &[frames]);
        deaf(&instance);
        let said = heard.0.lock().unwrap().clone();
        let job = said.iter().find(|(k, _)| *k == sonic_pi_plugin::instance::SAYS_RUN)
            .map(|(_, b)| i32::from_le_bytes(b[..4].try_into().unwrap()) as i64)
            .unwrap_or_else(|| panic!("{frames} frames: no run was said"));
        let tables: Vec<Vec<i64>> = said.iter().skip_while(|(k, _)| *k != sonic_pi_plugin::instance::SAYS_RUN)
            .filter(|(k, _)| *k == SAYS_TABLE).map(|(_, b)| live_runs(b)).collect();
        assert!(!tables.is_empty(), "{frames} frames: no table was said after run {job} started");
        let without: Vec<(usize, &Vec<i64>)> = tables.iter().enumerate().filter(|(_, live)| !live.contains(&job)).collect();
        assert!(without.is_empty(), "{frames} frames: of {} tables said after run {job} started, these have it not live: {without:?}", tables.len());
    }
}

/// The page learns what a run it started left playing from the first table said after its start (sonic_pi.js
/// PluginSession run), so one is said after every start, whether or not the run changed the table: a run that
/// leaves nothing playing (a puts) changes nothing, and with no table the page would wait for one for ever.
#[test]
fn a_table_is_said_after_every_run_starts_changed_or_not() {
    let instance = offline();
    render_until_loaded(&instance);
    let heard = listening(&instance);
    for code in ["puts 1\n", "puts 2\n", "play 60, release: 0.1\n"] {
        instance.run_in(code, 2000);
        render(&instance, seconds(0.5));
    }
    deaf(&instance);
    let kinds: Vec<u32> = heard.0.lock().unwrap().iter().map(|(k, _)| *k)
        .filter(|k| *k == sonic_pi_plugin::instance::SAYS_RUN || *k == SAYS_TABLE).collect();
    let starts = kinds.iter().filter(|k| **k == sonic_pi_plugin::instance::SAYS_RUN).count();
    assert_eq!(starts, 3, "three runs started: {kinds:?}");
    for (i, k) in kinds.iter().enumerate() {
        if *k == sonic_pi_plugin::instance::SAYS_RUN {
            assert_eq!(kinds.get(i + 1), Some(&SAYS_TABLE), "a run's start is followed by a table: {kinds:?} (4 a start, 6 a table)");
        }
    }
}

/// The process table, as the instance says it (instance.h SP_SAYS_TABLE).
const SAYS_TABLE: u32 = 6;

/// The table is said as it changes, and with no editor open nobody hears it. An editor that opens on a program
/// already playing is told the table as it stands, or its page knows of no run until the table next changes: Stop
/// unlit over the sound, and the card or buffer playing shown at rest (10 December 2026).
#[test]
fn an_editor_that_opens_later_is_told_the_table_as_it_stands() {
    let tables = |heard: &Heard| -> Vec<Vec<u8>> {
        heard.0.lock().unwrap().iter().filter(|(kind, _)| *kind == SAYS_TABLE).map(|(_, bytes)| bytes.clone()).collect()
    };
    let instance = offline();
    render_until_loaded(&instance);
    // nothing has run: the editor is told so, with a table of no rows
    let heard = listening(&instance);
    instance.earlier();
    assert_eq!(tables(&heard), [Vec::<u8>::new()], "an empty table, said once");
    // a loop is started, and the editor closes while it plays
    instance.run_in("live_loop :a do\n  play 60, release: 0.1\n  sleep 1\nend\n", 2000);
    render(&instance, seconds(0.5));
    let last = tables(&heard).last().cloned().expect("a table after the run started");
    assert!(!last.is_empty(), "the loop is in the table");
    deaf(&instance);
    // it opens again: the same table, though nothing in it has changed since
    let heard = listening(&instance);
    instance.earlier();
    let told = tables(&heard);
    deaf(&instance);
    assert_eq!(told, [last], "the table as last said, once");
}

/// A live loop plays through a scope of its own, which the page draws beside the loop from the record of it the
/// runtime sends as the loop starts. A page made when the window opened again never had that record, and drew no
/// scope until the loop was defined again (10 December 2026). So the instance keeps each running thread's scope
/// record, as it keeps the thread's start, and says it to an editor that opens; a loop that has stopped has none.
#[test]
fn an_editor_that_opens_later_is_told_the_scope_of_each_live_loop_still_playing() {
    use sonic_pi_plugin::instance::{SAYS_EARLIER, SAYS_RECORD, SAYS_RUN};
    let has = |bytes: &[u8], text: &[u8]| bytes.windows(text.len()).any(|w| w == text);
    // the scope records among what an editor that opens is told: a kind byte and a number, then the record
    let scopes = |heard: &Heard| -> usize {
        heard.0.lock().unwrap().iter()
            .filter(|(kind, b)| *kind == SAYS_EARLIER && u32::from(b[0]) == SAYS_RECORD && b[9..].starts_with(b"/sonic-pi/synth\0") && has(b, b"sonic-pi-fx_scope_out"))
            .count()
    };
    let instance = offline();
    render_until_loaded(&instance);
    let heard = listening(&instance);
    instance.run_in("live_loop :a do\n  play 60, release: 0.1\n  sleep 1\nend\nlive_loop :b do\n  sleep 1\nend\n", 1001);
    render(&instance, seconds(0.5));
    let job = heard.0.lock().unwrap().iter().find(|(kind, _)| *kind == SAYS_RUN).map(|(_, b)| i32::from_le_bytes(b[..4].try_into().unwrap())).expect("the run started");
    deaf(&instance);
    let heard = listening(&instance);
    instance.earlier();
    deaf(&instance);
    assert_eq!(scopes(&heard), 2, "one for each loop");
    instance.stop_run(job, 0.0);
    render(&instance, seconds(0.5));
    let heard = listening(&instance);
    instance.earlier();
    deaf(&instance);
    assert_eq!(scopes(&heard), 0, "the loops have stopped");
}

/// A card's run is the card's to show as playing and to stop, and only the page that started it knew whose it
/// was: a page made when the window opened again showed the card at rest over its own sound (10 December 2026).
/// So a run may be given a label, which the instance keeps with the run's job and says to an editor that opens,
/// ahead of the table that says the run is live.
#[test]
fn an_editor_that_opens_later_is_told_whose_each_labelled_run_is_ahead_of_the_table() {
    use sonic_pi_plugin::instance::{SAYS_OWNER, SAYS_RUN};
    let instance = offline();
    render_until_loaded(&instance);
    let heard = listening(&instance);
    let looping = |name: &str| format!("live_loop :{name} do\n  play 60, release: 0.1\n  sleep 1\nend\n");
    instance.run_as(&looping("a"), 2000, r#"{"key":"acid"}"#);
    render(&instance, seconds(0.5));
    instance.run_in(&looping("b"), 1001);
    render(&instance, seconds(0.5));
    instance.run_as(&looping("c"), 2000, r#"{"key":"ocean"}"#);
    render(&instance, seconds(0.5));
    let jobs: Vec<i32> = heard.0.lock().unwrap().iter().filter(|(kind, _)| *kind == SAYS_RUN)
        .map(|(_, b)| i32::from_le_bytes(b[..4].try_into().unwrap())).collect();
    assert!(jobs.len() == 3 && jobs.iter().all(|job| *job >= 0), "three runs started: {jobs:?}");
    assert!(!heard.0.lock().unwrap().iter().any(|(kind, _)| *kind == SAYS_OWNER), "nothing of owners until an editor asks");
    deaf(&instance);
    let heard = listening(&instance);
    instance.earlier();
    deaf(&instance);
    let said = heard.0.lock().unwrap();
    let owners: Vec<(i32, String)> = said.iter().filter(|(kind, _)| *kind == SAYS_OWNER)
        .map(|(_, b)| (i32::from_le_bytes(b[..4].try_into().unwrap()), String::from_utf8_lossy(&b[4..]).into_owned())).collect();
    assert_eq!(owners, [(jobs[0], r#"{"key":"acid"}"#.to_string()), (jobs[2], r#"{"key":"ocean"}"#.to_string())], "the labelled runs, in the order they started");
    let last_owner = said.iter().rposition(|(kind, _)| *kind == SAYS_OWNER).unwrap();
    let table = said.iter().position(|(kind, _)| *kind == SAYS_TABLE).expect("the table is said");
    assert!(last_owner < table, "the owners are said before the table");
}

/// The errors the player was shown: the instance's own, and a run's (a /sonic-pi/error record: its class and
/// message), which the page shows in the same pane.
fn errors(heard: &Heard) -> Vec<String> {
    use sonic_pi_plugin::instance::{SAYS_ERROR, SAYS_RECORD};
    heard.0.lock().unwrap().iter()
        .filter_map(|(kind, b)| match *kind {
            SAYS_ERROR => Some(String::from_utf8_lossy(b).into_owned()),
            SAYS_RECORD if b.starts_with(b"/sonic-pi/error\0") => Some(osc_strings(b).join(": ")),
            _ => None,
        })
        .collect()
}

/// The string arguments of an OSC message, in order.
fn osc_strings(message: &[u8]) -> Vec<String> {
    // a string is padded with NULs to a multiple of 4 bytes, its first NUL included
    let string_at = |at: usize| -> (String, usize) {
        let end = at + message[at..].iter().position(|c| *c == 0).unwrap_or(message.len() - at);
        (String::from_utf8_lossy(&message[at..end]).into_owned(), (end + 4) & !3)
    };
    let (_, at) = string_at(0);
    let (tags, mut at) = string_at(at);
    let mut found = Vec::new();
    for tag in tags.chars().skip(1) {
        match tag {
            'i' | 'f' => at += 4,
            'd' | 'h' | 't' => at += 8,
            's' | 'S' => {
                let (s, next) = string_at(at);
                found.push(s);
                at = next;
            }
            'b' => at += 4 + ((u32::from_be_bytes(message[at..at + 4].try_into().unwrap()) as usize + 3) & !3),
            _ => {}   // N, T, F, I, [ and ]: no bytes
        }
    }
    found
}

/// The job number of the first run the instance reported.
fn job_of(heard: &Heard) -> i32 {
    heard.0.lock().unwrap().iter()
        .find_map(|(k, b)| (*k == sonic_pi_plugin::instance::SAYS_RUN).then(|| i32::from_le_bytes([b[0], b[1], b[2], b[3]])))
        .expect("the run reported its job")
}

/// Runs `code` as a card's run (group 2000), checks it sounds, stops it by its job with a 0.25 s fade, and checks
/// the last half second of the 2.5 s after that is silent.
fn runs_then_stops_by_its_job(code: &str, warm_up: f64) {
    let instance = offline();
    render_until_loaded(&instance);
    let heard = listening(&instance);
    instance.run_in(code, 2000);
    let playing = render(&instance, seconds(warm_up));
    let job = job_of(&heard);
    instance.stop_run(job, 0.25);
    let after = render(&instance, seconds(2.5));
    deaf(&instance);
    assert!(peak(&playing) > 0.05, "it sounds: peak {}", peak(&playing));
    let tail = &after[after.len() - 24_000..];
    assert!(peak(tail) < 1e-4, "stopped by its job (run {job}), it is silent: peak {}", peak(tail));
}

#[test]
fn a_cards_loop_stops_when_its_run_is_stopped_by_job() {
    runs_then_stops_by_its_job(
        "use_arg_checks true; __warn_unknown_opts true; with_fx :scope_out, scope_num: 1 do\n\
         live_loop :drone do\n  synth :saw, note: 50, sustain: 1, release: 0.1, amp: 0.4\n  sleep 1\nend\nend\n",
        1.5,
    );
}

#[test]
fn an_example_piece_stops_when_its_run_is_stopped_by_job() {
    let manifest = std::path::PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let example = std::fs::read_to_string(manifest.join("../../etc/examples/wizard/tilburg_2.rb")).unwrap();
    runs_then_stops_by_its_job(&format!("use_arg_checks true; __warn_unknown_opts true; with_fx :scope_out, scope_num: 1 do\n{example}\nend\n"), 3.0);
}

#[test]
fn a_hundred_reverbs_at_once_are_not_refused_by_the_engine() {
    let instance = offline();
    render_until_loaded(&instance);
    let heard = listening(&instance);
    instance.run("100.times do\n  with_fx :reverb, room: 0.9 do\n    play 60, release: 0.5, amp: 0.05\n  end\nend\n");
    let sound = render(&instance, seconds(1.5));
    deaf(&instance);
    assert_eq!(logged(&heard, "/fail"), None, "the engine refused nothing");
    assert!(peak(&sound) > 0.01, "they sound: peak {}", peak(&sound));
}

/// After a sample rate change (the host calls setupProcessing again) the engine is rebuilt. Synthdefs and samples
/// loaded before it are still there, because SuperSonic keeps them as assets. Check that a synth and a sample each
/// play once after the change. Before sp_instance_reconfigure called runtime.engineLost(), both were silent.
#[test]
fn a_new_sample_rate_after_loading_keeps_synths_and_samples_working() {
    let instance = offline();
    render_until_loaded(&instance);
    instance.run("sample :bd_haus");
    render_until_loaded(&instance);
    render(&instance, seconds(1.0));
    assert!(instance.reconfigure(44_100.0, BLOCK as u32), "the instance takes the new rate");
    render_until_loaded(&instance);
    instance.run(BEEP);
    let beep = render(&instance, seconds(1.0));
    assert_eq!(onsets(&beep).len(), 1, "a beep after the new rate: peak {}", peak(&beep));
    instance.run("sample :bd_haus");
    render_until_loaded(&instance);
    let kick = render(&instance, seconds(1.0));
    assert_eq!(onsets(&kick).len(), 1, "a sample after the new rate: peak {}", peak(&kick));
}

/// A sample rate change while the built-in synths are still loading, as when REAPER opens its audio device during a
/// project load. Render one buffer first, so some definitions are committed and the next batch is in flight when the
/// engine is rebuilt. The front then fails the /d_loadDir, and the plugin must resend it rather than show an error.
/// Before the fix, the user saw "Sonic Pi's synths could not be loaded", and each synth was then loaded separately
/// the first time code used it. Play zawa, because it is the last definition loaded (the front sorts a directory by
/// name).
#[test]
fn a_new_sample_rate_while_the_synths_load_does_not_lose_them() {
    const LAST: &str = "synth :zawa, note: 84, attack: 0, sustain: 0, release: 0.05, amp: 0.8";
    let instance = offline();
    let heard = listening(&instance);
    render(&instance, 1);
    assert!(instance.loading() > 0, "the built-in synths are still loading after one buffer");
    assert!(instance.reconfigure(44_100.0, BLOCK as u32), "the instance takes the new rate");
    render_until_loaded(&instance);
    instance.run(LAST);
    let zawa = render(&instance, seconds(1.0));
    deaf(&instance);
    assert!(errors(&heard).is_empty(), "no error for a /d_loadDir interrupted by the rebuild: {:?}", errors(&heard));
    assert!(logged(&heard, &format!("synthdefs: {} loaded", 120)).is_some(), "/d_loadDir reported all 120 synthdefs loaded");
    assert_eq!(onsets(&zawa).len(), 1, "zawa after the new rate: peak {}", peak(&zawa));
}

// ── MIDI: the host's port, `daw` ──────────────────────────────────────────────

use sonic_pi_plugin::instance::Midi;

/// Renders `blocks` buffers: the left channel, and what the instance sent to the host's MIDI port, each with its
/// frame counted from the first buffer.
fn render_midi(instance: &Instance, blocks: usize) -> (Vec<f32>, Vec<(usize, Vec<u8>)>) {
    let (mut left, mut right) = (vec![0.0f32; BLOCK], vec![0.0f32; BLOCK]);
    let mut out = Vec::with_capacity(blocks * BLOCK);
    let mut sent = Vec::new();
    let mut events = [Midi::default(); 64];
    for block in 0..blocks {
        instance.render(&mut left, &mut right);
        loop {
            let n = instance.midi_out(&mut events);
            for e in &events[..n] {
                assert!((e.frame as usize) < BLOCK, "a frame of the buffer just rendered: {}", e.frame);
                sent.push((block * BLOCK + e.frame as usize, e.bytes[..e.length as usize].to_vec()));
            }
            if n < events.len() {
                break;
            }
        }
        out.extend_from_slice(&left);
    }
    (out, sent)
}

/// A beat is 24,000 frames at the 120 an instance starts at (instance.cpp START_BPM).
#[test]
fn midi_notes_a_beat_apart_reach_the_host_exactly_24000_frames_apart() {
    let instance = offline();
    render_until_loaded(&instance);
    instance.run("3.times do\n  midi_note_on :e3, 100, channel: 2\n  sleep 1\nend\n");
    let (_, sent) = render_midi(&instance, seconds(3.5));
    assert_eq!(sent.len(), 3, "three notes: {sent:?}");
    for (_, bytes) in &sent {
        assert_eq!(bytes, &vec![0x91, 52, 100], "note on, channel 2, e3, velocity 100: {sent:?}");
    }
    assert_eq!(sent[1].0 - sent[0].0, 24_000, "{sent:?}");
    assert_eq!(sent[2].0 - sent[1].0, 24_000, "{sent:?}");
}

#[test]
fn a_midi_note_and_a_sound_played_together_reach_the_host_within_5_ms_the_note_first() {
    let instance = offline();
    render_until_loaded(&instance);
    instance.run(&format!("sleep 0.5\nmidi_note_on 60, 90, channel: 1\n{BEEP}\nsleep 1\nmidi_note_on 62, 90, channel: 1\n{BEEP}\n"));
    let (audio, sent) = render_midi(&instance, seconds(2.0));
    let starts = onsets(&audio);
    assert_eq!(starts.len(), 2, "two beeps: {starts:?}");
    assert_eq!(sent.len(), 2, "two notes: {sent:?}");
    for (beep, (note, _)) in starts.iter().zip(&sent) {
        // The note is on the frame of its time. The sound is heard a little after its own: it leaves through the
        // mixer, whose limiter looks 1.5 ms ahead, and an onset is the first frame loud enough to count. Measured
        // 18 November 2026: the first beep's onset 122 frames after its note, the second's 186.
        assert!(note <= beep && beep - note <= (0.005 * RATE) as usize, "the note at {note}, the beep at {beep}");
    }
    assert_eq!(sent[1].0 - sent[0].0, 24_000, "the notes are a beat apart exactly: {sent:?}");
}

#[test]
fn midi_plays_a_note_on_and_its_note_off_after_the_sustain() {
    let instance = offline();
    render_until_loaded(&instance);
    // a sustain of a beat: half a second at the 120 an instance starts at
    instance.run("midi :c4, sustain: 1, velocity: 80, channel: 1\n");
    let (_, sent) = render_midi(&instance, seconds(1.5));
    assert_eq!(sent.len(), 2, "a note on and a note off: {sent:?}");
    assert_eq!(sent[0].1, vec![0x90, 60, 80]);
    assert_eq!(sent[1].1[..2], [0x80, 60]);
    let held = sent[1].0 - sent[0].0;
    assert!(held.abs_diff((0.5 * RATE) as usize) <= (0.011 * RATE) as usize, "held for about the sustain, {held} frames");
}

/// Stop flushes the schedule, which drops the note off of a note that is still playing. With midi_all_notes_off,
/// Stop also sends All Notes Off on all 16 channels, after the note on; without it, Stop sends no MIDI.
#[test]
fn stop_sends_all_notes_off_on_all_16_channels_only_when_asked() {
    let bytes = |sent: &[(usize, Vec<u8>)]| sent.iter().map(|(_, b)| b.clone()).collect::<Vec<_>>();
    for notes_off in [true, false] {
        let instance = offline();
        render_until_loaded(&instance);
        instance.run("midi :c4, sustain: 8, velocity: 80, channel: 2\n");
        let (_, sent) = render_midi(&instance, seconds(0.5));
        assert_eq!(bytes(&sent), [vec![0x91, 60, 80]], "note on: {sent:?}");
        instance.stop(notes_off);
        let (_, sent) = render_midi(&instance, seconds(9.0));
        let want: Vec<Vec<u8>> = if notes_off { (0..16).map(|c| vec![0xB0 | c, 123, 0]).collect() } else { vec![] };
        assert_eq!(bytes(&sent), want, "midi_all_notes_off {notes_off}: {sent:?}");
    }
}

/// midi_all_notes_off, midi_sound_off and midi_reset send on all 16 channels unless the call passes channel:,
/// ignoring use_midi_defaults' channel (test_midi_channel.rb on the desktop).
#[test]
fn midi_all_notes_off_sound_off_and_reset_send_on_all_16_channels_unless_given_a_channel() {
    let instance = offline();
    render_until_loaded(&instance);
    instance.run("use_midi_defaults channel: 5\nmidi_all_notes_off\nmidi_sound_off\nmidi_reset\nmidi_all_notes_off channel: 2\n");
    let (_, sent) = render_midi(&instance, seconds(1.0));
    let mut got: Vec<Vec<u8>> = sent.into_iter().map(|(_, b)| b).collect();
    let mut want: Vec<Vec<u8>> = [123u8, 120, 121].iter().flat_map(|&cc| (0..16u8).map(move |c| vec![0xB0 | c, cc, 0])).collect();
    want.push(vec![0xB1, 123, 0]);
    got.sort();
    want.sort();
    assert_eq!(got, want);
}

/// MIDI with no channel goes on channel 1, as on the desktop (test_midi_channel.rb). It used to go on all 16, and a DAW
/// such as REAPER passes all 16 to the instrument, which then plays 16 notes for each one.
#[test]
fn midi_with_no_channel_is_sent_on_channel_1_with_star_on_all_16_and_with_another_port_not_at_all() {
    let instance = offline();
    render_until_loaded(&instance);
    instance.run("midi_note_on 60, 100\n");
    let (_, sent) = render_midi(&instance, seconds(1.0));
    assert_eq!(sent.iter().map(|(_, b)| b.clone()).collect::<Vec<_>>(), [vec![0x90, 60, 100]], "channel 1 alone: {sent:?}");

    instance.run("midi_note_on 60, 100, channel: \"*\"\n");
    let (_, sent) = render_midi(&instance, seconds(1.0));
    let channels: Vec<u8> = sent.iter().map(|(_, b)| b[0]).collect();
    assert_eq!(channels, (0x90..=0x9F).collect::<Vec<u8>>(), "every channel: {sent:?}");

    instance.run("midi_note_on 60, 100, channel: 1, port: \"some_other_port\"\nsleep 0.1\nmidi_note_on 61, 100, channel: 1, port: \"daw\"\n");
    let (_, sent) = render_midi(&instance, seconds(1.0));
    assert_eq!(sent.len(), 1, "only the note for the host's port: {sent:?}");
    assert_eq!(sent[0].1, vec![0x90, 61, 100]);
}

/// When the host has no MIDI output for the plugin (as with the AU in Ableton Live), the shell still takes the events
/// from sp_instance_midi_out, so none are held back and sent late, and reports them with sp_instance_midi_dropped.
/// The instance then logs one line about it. With a host that takes the MIDI, it logs nothing.
#[test]
fn a_host_with_no_midi_output_gets_one_log_line_and_a_host_with_one_gets_none() {
    const PROGRAM: &str = "8.times do\n  midi_note_on 60, 100, channel: 1\n  sleep 0.25\nend\n";
    // the MIDI out lines in the log (keep() has already removed each line's sequence number)
    let midi_out_lines = |heard: &Heard| -> Vec<String> {
        heard.0.lock().unwrap().iter()
            .filter(|(kind, _)| *kind == sonic_pi_plugin::instance::SAYS_LOG)
            .map(|(_, b)| String::from_utf8_lossy(b).into_owned())
            .filter(|text| text.starts_with("MIDI out"))
            .collect()
    };

    let with_output = offline();
    render_until_loaded(&with_output);
    let heard = listening(&with_output);
    with_output.run(PROGRAM);
    let (_, sent) = render_midi(&with_output, seconds(2.5));
    deaf(&with_output);
    assert_eq!(sent.len(), 8, "the host got eight notes: {sent:?}");
    assert!(midi_out_lines(&heard).is_empty(), "no MIDI out line: {:?}", midi_out_lines(&heard));

    let without_output = offline();
    render_until_loaded(&without_output);
    let heard = listening(&without_output);
    without_output.run(PROGRAM);
    let (mut left, mut right) = (vec![0.0f32; BLOCK], vec![0.0f32; BLOCK]);
    let mut events = [Midi::default(); 64];
    let mut dropped = 0;
    for _ in 0..seconds(2.5) {
        without_output.render(&mut left, &mut right);
        loop {
            let n = without_output.midi_out(&mut events);
            if n > 0 {
                without_output.midi_dropped(n as u32);
                dropped += n;
            }
            if n < events.len() {
                break;
            }
        }
    }
    deaf(&without_output);
    assert_eq!(dropped, 8, "midi_out still returned all eight notes");
    assert_eq!(midi_out_lines(&heard), ["MIDI out isn't working: the host hasn't connected the plugin's MIDI output."], "one line");
}

#[test]
fn the_same_midi_program_sends_the_same_notes_on_the_same_frames_twice() {
    let run = || {
        let instance = offline();
        render_until_loaded(&instance);
        instance.run("live_loop :m do\n  midi_note_on (ring 60, 64, 67).tick, 100, channel: 1\n  sleep 0.125\nend\n");
        render_midi(&instance, seconds(2.0)).1
    };
    let (first, second) = (run(), run());
    assert!(first.len() >= 15, "about 16 notes in two seconds: {}", first.len());
    assert_eq!(first, second);
}

#[test]
fn a_note_from_the_host_is_a_cue_a_program_can_sync_on() {
    let instance = offline();
    render_until_loaded(&instance);
    instance.run("live_loop :keys do\n  n, v = sync \"/midi:daw:3/note_on\"\n  synth :beep, note: n, attack: 0, sustain: 0.4, release: 0.1, amp: v / 127.0\nend\n");
    let before = render(&instance, seconds(0.5));
    assert!(peak(&before) < 1e-6, "nothing plays until a note comes, peak {}", peak(&before));

    // a5, on channel 3, half way through a buffer
    assert!(instance.midi_in(&[0x92, 81, 100], (BLOCK / 2) as u32));
    let heard = render(&instance, seconds(1.0));
    let starts = onsets(&heard);
    assert_eq!(starts.len(), 1, "one beep for one note: {starts:?}");
    let from = starts[0];
    let pitch = frequency(&heard[from..from + (0.2 * RATE) as usize]);
    assert!((pitch - 880.0).abs() < 5.0, "the beep is the note played, a5 at 880 Hz: heard {pitch:.1} Hz");

    // Another channel is another cue.
    assert!(instance.midi_in(&[0x90, 81, 100], 0));
    let other = render(&instance, seconds(1.0));
    assert!(onsets(&other).is_empty(), "a note on channel 1 does not wake a sync on channel 3");
}

/// Each note sounds the same time after it was played, wherever in a buffer that was: the gaps between the beeps are
/// the gaps between the notes. Until 26 December 2026 a note was timed from the end of its buffer.
#[test]
fn notes_from_the_host_sound_as_far_apart_as_they_were_played() {
    let instance = offline();
    render_until_loaded(&instance);
    instance.run(&format!("live_loop :keys do\n  sync \"/midi:daw:1/note_on\"\n  {BEEP}\nend\n"));
    render(&instance, seconds(0.5));
    // 20 buffers apart, each this many frames into its buffer: multiples of 128, the engine's block, as a sound
    // starts with a block
    let played = [0, 256, 128, 384];
    let mut heard = Vec::new();
    for frame in played {
        assert!(instance.midi_in(&[0x90, 60, 100], frame as u32));
        heard.extend(render(&instance, 20));
    }
    heard.extend(render(&instance, 20));
    let starts = onsets(&heard);
    let wanted: Vec<usize> = played.windows(2).map(|p| 20 * BLOCK + p[1] - p[0]).collect();
    assert_eq!(gaps(&starts), wanted, "{starts:?}");
}

/// Three notes on one frame are three cues, and a loop that syncs again without sleeping hears each of them, with
/// other loops running through the same buffer.
#[test]
fn a_loop_hears_every_note_of_a_chord_from_the_host() {
    use sonic_pi_plugin::instance::SAYS_RECORD;
    let instance = offline();
    render_until_loaded(&instance);
    let heard = listening(&instance);
    instance.run("live_loop :keys do\n  n, v = sync \"/midi:daw:1/note_on\"\n  puts \"key #{n}\"\nend\n\
                  live_loop :busy do\n  sleep 0.01\nend\n");
    render(&instance, seconds(0.5));
    for note in [60, 64, 67] {
        assert!(instance.midi_in(&[0x90, note, 100], (BLOCK / 2) as u32));
    }
    render(&instance, seconds(0.5));
    deaf(&instance);
    let keys: Vec<String> = heard.0.lock().unwrap().iter()
        .filter(|(kind, _)| *kind == SAYS_RECORD)
        .flat_map(|(_, b)| osc_strings(b))
        .filter(|text| text.starts_with("\"key "))
        .collect();
    assert_eq!(keys, ["\"key 60\"", "\"key 64\"", "\"key 67\""]);
}

/// A program that answers a note over time. The note is a cue with no beat of its own, and the thread that syncs on
/// it took that for its own beat: its first sleep went back to the session's start, the note was found again, and
/// the program never got past its first sound (26 November 2026, fixed in the runtime's sync).
#[test]
fn a_program_woken_by_a_note_from_the_host_sleeps_and_plays_on() {
    let instance = offline();
    render_until_loaded(&instance);
    // two beats apart, a second at the 120 an instance starts at: 48,000 frames is a whole number of the engine's
    // blocks, so the gaps are exact
    instance.run(&format!("live_loop :keys do\n  n, v = sync \"/midi:daw:1/note_on\"\n  3.times do\n    {BEEP}\n    sleep 2\n  end\nend\n"));
    render(&instance, seconds(2.0));
    assert!(instance.midi_in(&[0x90, 60, 100], 0));
    let starts = onsets(&render(&instance, seconds(3.5)));
    assert_eq!(starts.len(), 3, "three beeps for one note: {starts:?}");
    assert_eq!(gaps(&starts), vec![48_000, 48_000], "two beats apart, to the frame");

    // and it is waiting again: a second note is answered the same way
    assert!(instance.midi_in(&[0x90, 62, 100], 0));
    let again = onsets(&render(&instance, seconds(3.5)));
    assert_eq!(gaps(&again), vec![48_000, 48_000], "the second note's three: {again:?}");
}

/// The process table the instance last said (SAYS_TABLE, 6): a row of 15 doubles for each thread, fx and sound,
/// as the page's PROCESS_FIELDS has them.
fn last_table(heard: &Heard) -> Vec<[f64; 15]> {
    let said = heard.0.lock().unwrap();
    let bytes = said.iter().rev().find(|(k, _)| *k == 6).map(|(_, b)| b.clone()).unwrap_or_default();
    bytes.chunks_exact(8 * 15).map(|row| std::array::from_fn(|i| f64::from_le_bytes(row[i * 8..i * 8 + 8].try_into().unwrap()))).collect()
}

/// The page draws its tree of threads and sounds from the table the instance says. A loop that has answered a note
/// and waits on its sync again asks for no more ticks, and the sounds it started end, and leave the table, with the
/// runtime idle: the page is told all the same, or its tree keeps sounds that are long over.
#[test]
fn the_page_is_told_a_sound_has_ended_and_gone_while_the_program_only_waits() {
    const KIND: usize = 3;
    const STATE: usize = 4;
    let sounds = |table: &[[f64; 15]]| table.iter().filter(|r| r[KIND] == 7.0 || r[KIND] == 8.0).map(|r| r[STATE]).collect::<Vec<f64>>();
    let instance = offline();
    render_until_loaded(&instance);
    let heard = listening(&instance);
    instance.run(&format!("live_loop :keys do\n  n, v = sync \"/midi:daw:1/note_on\"\n  {BEEP}\nend\n"));
    render(&instance, seconds(1.0));
    assert!(instance.midi_in(&[0x90, 60, 100], 0));
    render(&instance, seconds(0.02));
    assert_eq!(sounds(&last_table(&heard)), vec![0.0], "the note's beep is in the table, sounding");

    // the beep lasts 0.05 s: well over, and not yet a second over (how long an ended sound stays shown)
    render(&instance, seconds(0.5));
    assert_eq!(sounds(&last_table(&heard)), vec![3.0], "half a second on the page has been told it ended");

    render(&instance, seconds(1.5));
    let table = last_table(&heard);
    deaf(&instance);
    assert_eq!(sounds(&table), Vec::<f64>::new(), "and a second after it ended, that it has gone");
    assert!(table.iter().any(|r| r[KIND] == 2.0 && r[STATE] == 2.0), "with the loop still there, waiting on its sync: {table:?}");
}

/// The engine reports each node's start and end to a client that has sent /notify, and the instance sends /notify
/// to every engine it starts. It passes each report to the runtime with the time the engine wrote it, and the runtime
/// records it on the node. The program here reads the reports back from the node `play` gave it. The engine starts
/// the node in the block the note is due in, and ends it in the block its envelope ends in: 0.2 s later (a release of
/// 0.4 beats at the 120 an instance starts at), which is also the end the runtime works out. A block of the engine's
/// is 64 frames, 1.3 ms.
#[test]
fn the_engines_reports_about_a_node_reach_the_runtime_with_the_engines_times() {
    let instance = offline();
    render_until_loaded(&instance);
    let heard = listening(&instance);
    instance.run("n = play 60, attack: 0, sustain: 0, release: 0.4\nsleep 2\n\
                  puts \"node #{n.engine_state} #{(n.engine_started_at - (n.ends_at - 0.2)).round(4)} #{(n.engine_ended_at - n.ends_at).round(4)}\"\n");
    render(&instance, seconds(1.5));
    deaf(&instance);
    use sonic_pi_plugin::instance::SAYS_RECORD;
    let lines: Vec<String> = heard.0.lock().unwrap().iter()
        .filter(|(kind, _)| *kind == SAYS_RECORD)
        .flat_map(|(_, b)| osc_strings(b))
        .filter(|text| text.starts_with("\"node "))
        .collect();
    assert_eq!(lines.len(), 1, "the program's line about its node: {lines:?}; errors: {:?}", errors(&heard));
    let words: Vec<&str> = lines[0].trim_matches('"').split(' ').collect();
    assert_eq!(words[1], "destroyed", "the engine reported the node's end: {lines:?}");
    let (started, ended): (f64, f64) = (words[2].parse().unwrap(), words[3].parse().unwrap());
    // in the block the note was due in: at most a block before its time
    assert!(started > -0.003 && started <= 0.0005, "the node started {started} s from the note's time: {lines:?}");
    // in the block the envelope ended in, or the one after
    assert!(ended > -0.003 && ended < 0.006, "the node ended {ended} s from the end the runtime worked out: {lines:?}");
}

/// A reverb whose tail lasts for seconds, round one short sound, with next to no kill_delay: the reverb is cut off
/// where the fx is freed, so the audio shows that moment.
fn reverb_round(sound: &str) -> String {
    format!("with_fx :reverb, room: 1, mix: 1, kill_delay: 0.05 do\n  {sound}\nend\n")
}

/// The first and the last frame at which the sound and its reverb are loud. After the fx is freed the mixer's
/// filters leave a faint tail for most of a second more, far below this level.
fn loud(audio: &[f32]) -> (usize, usize) {
    let is_loud = |s: &f32| s.abs() > 1e-3;
    (audio.iter().position(is_loud).expect("it sounds"), audio.iter().rposition(is_loud).expect("it sounds"))
}

/// A with_fx is freed once the engine has reported the end of the sounds inside it. The engine's reports reach the
/// runtime after the buffer they were made in has been rendered, so they arrive later with a long buffer than with
/// a short one. The runtime acts a fixed delay after the engine's time for the end, which is longer than a buffer,
/// so the fx is freed at the same frame whatever the buffers are.
#[test]
fn an_fx_is_freed_at_the_same_moment_whatever_sizes_of_buffer_the_host_asks_for() {
    let play = |sizes: &[usize]| {
        let instance = Instance::offline(RATE, 4096, &resources(), ORIGIN).expect("an offline instance");
        render_in(&instance, 48_000 * 4, sizes);
        assert_eq!(instance.loading(), 0);
        instance.run(&reverb_round("sample :bd_haus, amp: 2"));
        render_in(&instance, 144_000, sizes)
    };
    let whole = play(&[512]);
    let (first, last) = loud(&whole);
    // The engine ends the drum 0.25 s after it starts, and the fx is freed after the delay (0.25 s), the kill_delay
    // (0.05 s) and the schedule-ahead, which an instance made for 4096-frame buffers sets to 0.1 s: 0.65 s in all,
    // 31,200 frames from the drum's start.
    assert!(last - first > 30_000 && last - first < 33_000, "the reverb is cut off where its fx is freed: it is loud for {} frames", last - first);
    for sizes in [&[64][..], &[256], &[100, 412], &[2048], &[4096], &[37, 3000, 3]] {
        let other = play(sizes);
        assert!(loud(&other) == (first, last), "buffers of {sizes:?}: the sound is loud over frames {:?}, not {:?}", loud(&other), (first, last));
        assert!(whole == other, "buffers of {sizes:?} give different audio from buffers of 512");
    }
}

/// A program can ask whether a sound is still live, and act when it is not. The engine's report of the sound's end
/// reaches the runtime after the buffer it was made in, so sooner with short buffers than with long ones. The
/// runtime takes the sound as over a fixed delay after the engine's time for its end, by which time the report is
/// in at any buffer size: the program finds it over at the same moment, and what it plays then is at the same frame.
#[test]
fn a_program_finds_a_sound_over_at_the_same_moment_whatever_sizes_of_buffer_the_host_asks_for() {
    let play = |sizes: &[usize]| {
        let instance = Instance::offline(RATE, 4096, &resources(), ORIGIN).expect("an offline instance");
        render_in(&instance, 48_000 * 4, sizes);
        assert_eq!(instance.loading(), 0);
        // a low note, and a high blip as soon as the program finds the note over, looking every 5 ms
        instance.run("n = play 48, attack: 0, sustain: 0, release: 0.1, amp: 0.8\nloop do\n  sleep 0.005\n  next if n.live?\n  synth :beep, note: 96, attack: 0, sustain: 0, release: 0.05, amp: 0.8\n  stop\nend\n");
        render_in(&instance, 48_000, sizes)
    };
    let whole = play(&[512]);
    assert_eq!(onsets(&whole).len(), 2, "the note and then the blip: {:?}", onsets(&whole));
    for sizes in [&[64][..], &[256], &[100, 412], &[2048], &[4096], &[37, 3000, 3]] {
        let other = play(sizes);
        assert!(onsets(&whole) == onsets(&other), "buffers of {sizes:?}: the sounds start at {:?}, not {:?}", onsets(&other), onsets(&whole));
        assert!(whole == other, "buffers of {sizes:?} give different audio from buffers of 512");
    }
}

/// The length the runtime works out for a sound is wrong for some synths: it gives :sc808_congalo 18 s, and
/// the engine ends it in under a second. The fx round it goes when the engine has ended the sound.
#[test]
fn an_fx_goes_when_the_engine_has_ended_the_sound_inside_it() {
    let instance = offline();
    render_until_loaded(&instance);
    instance.run(&reverb_round("synth :sc808_congalo, amp: 2"));
    let out = render(&instance, seconds(4.0));
    // At this level the engine ends the drum after 0.82 s, and the fx is freed 0.35 s later: 1.17 s, 56,160 frames,
    // from the drum's start.
    let (first, last) = loud(&out);
    assert!(last - first > 52_000 && last - first < 57_500, "the reverb is cut off where its fx is freed: it is loud for {} frames", last - first);
}

/// No whoosh synthdef is loaded here, so loadSynthDef fails. The plugin still sends the synth's /s_new, scsynth
/// fails it and sends /supersonic/node/refused with the node's id, and the runtime ends that sound. A with_fx round
/// the refused synth and a drum must then be freed when the drum ends, at the same time as a with_fx round the drum
/// alone. The reverb is cut off where the fx is freed, so both renders are loud for the same number of frames.
#[test]
fn a_with_fx_round_a_refused_synth_is_freed_when_the_drum_inside_it_ends() {
    let loud_for = |sounds: &str| {
        let instance = offline();
        render_until_loaded(&instance);
        instance.run(&format!("use_external_synths true\n{}", reverb_round(sounds)));
        let (first, last) = loud(&render(&instance, seconds(4.0)));
        last - first
    };
    let alone = loud_for("sample :bd_haus, amp: 2");
    let beside_refused = loud_for("synth :whoosh, note: 69\n  sample :bd_haus, amp: 2");
    // scsynth ends the drum 0.25 s after it starts, and the fx is freed after NODE_END_DELAY (0.25 s), the
    // kill_delay (0.05 s) and the schedule-ahead: under 0.7 s. A reverb that is not freed stays loud for seconds.
    assert!(alone > 24_000 && alone < 33_000, "round the drum alone the reverb is cut off where its fx is freed: it is loud for {alone} frames");
    assert!(beside_refused.abs_diff(alone) < 500, "with a refused synth beside the drum the reverb is loud for {beside_refused} frames, and for {alone} round the drum alone");
}

/// In native Sonic Pi, Node#ctl sends nothing when the node is destroyed. The runtime sends no /n_set once the
/// thread's time has reached Scheduler#sound_end for the node: 0.25 s (NODE_END_DELAY) and the schedule-ahead after
/// scsynth ended it. The note here ends 0.05 s after it starts. The control at 0.15 s is still sent, and scsynth
/// replies /fail because the node has ended. The control at 0.65 s is not sent, so scsynth logs one failed /n_set,
/// not two.
#[test]
fn no_n_set_is_sent_for_a_node_once_its_sound_end_has_passed() {
    let instance = offline();
    render_until_loaded(&instance);
    let heard = listening(&instance);
    instance.run("n = play 60, attack: 0, sustain: 0, release: 0.05\nsleep 0.15\ncontrol n, note: 72\nsleep 0.5\ncontrol n, note: 74\n");
    render(&instance, seconds(1.5));
    deaf(&instance);
    // keep() stores scsynth's lines as SAYS_LOG
    let failed: Vec<String> = heard.0.lock().unwrap().iter()
        .filter(|(kind, _)| *kind == sonic_pi_plugin::instance::SAYS_LOG)
        .map(|(_, line)| String::from_utf8_lossy(line).into_owned())
        .filter(|line| line.starts_with("/fail /n_set"))
        .collect();
    assert_eq!(failed.len(), 1, "scsynth's failed /n_set lines: {failed:?}");
}

/// In native Sonic Pi, Node#kill sends nothing when the node is destroyed. The runtime sends no /n_free once the
/// thread's time has reached Scheduler#sound_end for the node. The note here ends 0.05 s after it starts and the
/// kill is 0.65 s after it starts, so scsynth logs no failed /n_free.
#[test]
fn no_n_free_is_sent_for_a_node_once_its_sound_end_has_passed() {
    let instance = offline();
    render_until_loaded(&instance);
    let heard = listening(&instance);
    instance.run("n = play 60, attack: 0, sustain: 0, release: 0.05\nsleep 0.65\nkill n\n");
    render(&instance, seconds(1.5));
    deaf(&instance);
    // keep() stores scsynth's lines as SAYS_LOG
    let failed: Vec<String> = heard.0.lock().unwrap().iter()
        .filter(|(kind, _)| *kind == sonic_pi_plugin::instance::SAYS_LOG)
        .map(|(_, line)| String::from_utf8_lossy(line).into_owned())
        .filter(|line| line.starts_with("/fail"))
        .collect();
    assert!(failed.is_empty(), "scsynth's failed messages: {failed:?}");
}

#[test]
fn a_note_off_from_the_host_is_a_cue_too_and_what_is_not_a_note_is_refused() {
    let instance = offline();
    render_until_loaded(&instance);
    instance.run(&format!("n, v = sync \"/midi:daw:1/note_off\"\n{BEEP}\n"));
    render(&instance, seconds(0.25));
    assert!(instance.midi_in(&[0x80, 60, 0], 0));
    assert_eq!(onsets(&render(&instance, seconds(1.0))).len(), 1, "the note off woke the sync");

    assert!(!instance.midi_in(&[0xF0, 1, 2, 0xF7], 0), "system exclusive is not carried");
    assert!(!instance.midi_in(&[60, 100], 0), "data with no status is no message");
}

/// How far ahead of its time a sound is handed to the engine follows the host's largest buffer: the buffer's length
/// and 15 ms, 25 ms at the least. The same beep, run at the same frame, starts that much later in a host of
/// 2048-frame buffers than in one of 512.
#[test]
fn the_schedule_ahead_time_follows_the_hosts_buffer() {
    let first_sound = |max_frames: u32| {
        let instance = Instance::offline(RATE, max_frames, &resources(), ORIGIN).expect("an offline instance");
        render(&instance, 400);
        assert_eq!(instance.loading(), 0, "loaded");
        instance.run(BEEP);
        *onsets(&render(&instance, seconds(0.5))).first().expect("the beep sounds")
    };
    let (small, large) = (first_sound(512), first_sound(2048));
    // 512 frames are 10.7 ms, so 25.7 ms: 1232 frames, and the engine's own 73 to 201 after a sound's time
    assert!((1232 + 73..=1232 + 201).contains(&small), "with 512-frame buffers the beep starts {small} frames after it was run");
    // 2048 frames are 42.7 ms, so 57.7 ms: 1536 frames more
    assert_eq!(large - small, 1536, "with 2048-frame buffers the beep starts {large} frames after it was run, with 512 {small}");
}

/// An armed buffer needs no editor: the instance itself runs it when the host begins to play, from that moment, and
/// stops it when the host stops. Before this the page did both, and nothing ran with the plugin's window closed.
#[test]
fn an_armed_buffer_runs_when_the_host_plays_and_stops_when_it_stops() {
    let instance = offline();
    let heard = Box::new(Heard(std::sync::Mutex::new(Vec::new())));
    // SAFETY: the box outlives the listening, which ends below
    unsafe { instance.listen(Some(keep), (&*heard as *const Heard).cast_mut().cast()) };
    let mut daw = Daw { bpm: 120.0, playing: false, beat: 0.0 };
    render_until_loaded(&instance);
    instance.armed(&[Armed { buffer: 3, group: 1003, parent: 999, fade: 0.05, code: format!("live_loop :armed do\n  {BEEP}\n  sleep 1\nend\n") }]);
    assert!(onsets(&daw.render(&instance, seconds(1.0))).is_empty(), "nothing runs while the host is stopped");

    daw.playing = true;
    let playing = daw.render(&instance, seconds(2.2));
    let starts = onsets(&playing);
    assert!(starts.len() >= 4, "the armed loop plays: {starts:?}");
    // at 120 a beat is 24,000 frames from the frame the host began, and the engine starts a sound 73 to 201 after
    for (beat, start) in starts.iter().enumerate().skip(1) {
        let after = *start as i64 - beat as i64 * 24_000;
        assert!((73..=201).contains(&after), "beat {beat} starts {after} frames after the host's beat: {starts:?}");
    }
    // the page is told which buffer's run it is
    let said: Vec<(i32, i32)> = heard.0.lock().unwrap().iter().filter(|(kind, _)| *kind == SAYS_ARMED)
        .map(|(_, b)| (i32::from_le_bytes(b[0..4].try_into().unwrap()), i32::from_le_bytes(b[4..8].try_into().unwrap()))).collect();
    assert!(said.len() == 1 && said[0].0 >= 0 && said[0].1 == 3, "one run, of buffer 3: {said:?}");

    // Its first sound is already due when the word of the host's Play comes, and leaves late. Nothing was loading,
    // and the log does not say something was: it once blamed the sound's synthdef for every late sound.
    let blamed = logged(&heard, "waited on");
    assert!(blamed.is_none(), "a load is blamed for a sound that waited on none: {blamed:?}");

    daw.playing = false;
    daw.render(&instance, seconds(0.5));
    assert!(onsets(&daw.render(&instance, seconds(2.0))).is_empty(), "the loop stopped with the host");

    // disarmed, the host's Play runs nothing
    instance.armed(&[]);
    daw.playing = true;
    assert!(onsets(&daw.render(&instance, seconds(1.5))).is_empty(), "nothing armed, nothing runs");
    unsafe { instance.listen(None, std::ptr::null_mut()) };
}

/// An armed buffer whose own code opens with `link 1` (the page's "Run on the next beat" switch adds none to a
/// buffer the host's transport starts: run-prefix.js). A host that starts on a beat starts the buffer with it. A host
/// that starts between two beats has the buffer start on its next beat, and every sound after is on its beats.
#[test]
fn an_armed_buffer_that_opens_with_link_1_starts_on_the_hosts_next_beat() {
    for (start, first_beat) in [(8.0, 8.0), (3.37, 4.0)] {
        let instance = offline();
        let mut daw = Daw { bpm: 120.0, playing: false, beat: start };
        render_until_loaded(&instance);
        let code = format!("use_arg_checks true; link 1; live_loop :armed do\n  {BEEP}\n  sleep 1\nend\n");
        instance.armed(&[Armed { buffer: 3, group: 1003, parent: 999, fade: 0.05, code }]);
        assert!(onsets(&daw.render(&instance, seconds(1.0))).is_empty(), "nothing runs while the host is stopped");
        daw.playing = true;
        let starts = onsets(&daw.render(&instance, seconds(2.6)));
        assert!(starts.len() >= 4, "host from beat {start}: the armed loop plays: {starts:?}");
        for (i, s) in starts.iter().enumerate() {
            // how many frames after its beat of the host's the sound starts
            let late = (start + *s as f64 * 120.0 / 60.0 / RATE - (first_beat + i as f64)) * 60.0 / 120.0 * RATE;
            // the first sound of a start on the beat is late by the word that the host plays, as any armed buffer's
            let most = if i == 0 && start == first_beat { 2.0 * BLOCK as f64 + 256.0 } else { 256.0 };
            assert!((-64.0..=most).contains(&late), "host from beat {start}: sound {i} is {late:.0} frames after its beat, {}: {starts:?}", first_beat + i as f64);
        }
    }
}

#[test]
fn the_armed_buffers_are_read_from_the_pages_storage_and_nothing_is_guessed() {
    use sonic_pi_plugin::instance::armed_from_json;
    let one = Armed { buffer: 2, group: 1002, parent: 999, fade: 0.05, code: "play 60\n".into() };
    assert_eq!(armed_from_json(r#"[{"buffer":2,"group":1002,"parent":999,"fade":0.05,"code":"play 60\n"}]"#), [one.clone()]);
    // an entry short of a field is left out, the rest kept
    assert_eq!(armed_from_json(r#"[{"buffer":1,"group":1001},{"buffer":2,"group":1002,"parent":999,"fade":0.05,"code":"play 60\n"}]"#), [one]);
    for none in ["", "null", "{}", "[]", "not json", r#"{"buffer":2}"#] {
        assert!(armed_from_json(none).is_empty(), "{none:?}");
    }
}

// ── link, against a host's bars ────────────────────────────────────────────────────────────────────────────────

/// A realistic session clock: NTP seconds for about now. At this size a double resolves about 0.5 microseconds. The
/// other tests' ORIGIN is 1000, where it resolves about 0.1 nanoseconds, so a rounding bug that needs a real clock
/// does not show in them.
const REAL_ORIGIN: f64 = 3_973_000_000.0;

fn offline_at(origin: f64) -> Instance {
    Instance::offline(RATE, BLOCK as u32, &resources(), origin).expect("an offline instance")
}

/// Converts onset frames to host beats, given the host's beat at frame 0.
fn beats_of(starts: &[usize], beat_at_0: f64, bpm: f64) -> Vec<f64> {
    starts.iter().map(|s| beat_at_0 + *s as f64 * bpm / 60.0 / RATE).collect()
}

/// `link` called exactly on a bar line must return at once. The loop sleeps one bar and calls `link`, so it should
/// sound every bar. Before the fix `link` recomputed the beat from the thread's time, and rounding could put it just
/// past the line, so it waited another bar (at 137 bpm the gaps were 4, 4, 4, 8, 8, 8 beats). Checked at four
/// tempos, with the clock at 1000 and at NTP size.
#[test]
fn link_on_a_bar_line_returns_at_once_at_every_tempo_and_clock_size() {
    for origin in [ORIGIN, REAL_ORIGIN] {
        for bpm in [120.0, 137.0, 93.7, 174.0] {
            let instance = offline_at(origin);
            let mut daw = Daw { bpm, playing: true, beat: 0.0 };
            render_until_loaded(&instance);
            daw.render(&instance, seconds(1.0));
            let beat_at_run = daw.beat;
            instance.run(&format!("live_loop :t do\n  link\n  {BEEP}\n  sleep 4\nend\n"));
            let beats = beats_of(&onsets(&daw.render(&instance, seconds(40.0))), beat_at_run, bpm);
            assert!(beats.len() >= 10, "the loop sounded {} times in forty seconds at {bpm}", beats.len());
            let gaps: Vec<f64> = beats.windows(2).map(|w| w[1] - w[0]).collect();
            // gaps of 4 beats, within one engine block at each end
            let block = 2.0 * 64.0 * bpm / 60.0 / RATE;
            assert!(gaps.iter().all(|g| (g - 4.0).abs() <= block), "at {bpm} bpm, clock {origin:e}: the bars between the loop's sounds were {:?}", gaps.iter().map(|g| format!("{g:.2}")).collect::<Vec<_>>());
            // each onset is on a host bar line
            assert!(beats.iter().all(|b| (b % 4.0).min(4.0 - b % 4.0) <= 5.0 * 64.0 * bpm / 60.0 / RATE), "at {bpm} bpm: {:?}", beats.iter().map(|b| format!("{b:.3}")).collect::<Vec<_>>());
        }
    }
}

/// Without host transport Sonic Pi uses its own timeline. The beat after a `link` must be one whole beat (24000
/// frames at the 120 an instance starts at). It was 24 ms short at this buffer size, because `link` used
/// DEFAULT_SCHED_AHEAD where the timeline uses the plugin's own schedule-ahead.
#[test]
fn without_host_transport_the_beat_after_link_is_one_whole_beat() {
    let instance = offline_at(REAL_ORIGIN);
    render_until_loaded(&instance);
    render(&instance, seconds(1.0));
    instance.run(&format!("link\n{BEEP}\nsleep 1\n{BEEP}\nsleep 1\n{BEEP}\n"));
    let starts = onsets(&render(&instance, seconds(8.0)));
    assert!(starts.len() == 3 && on_the_beat(&starts, 24_000), "after link, the beats were {:?} frames apart", gaps(&starts));
}

/// `link` called while the host is mid-bar waits for the host's next bar line, at tempos whose beats are not a
/// whole number of frames.
#[test]
fn link_called_mid_bar_waits_for_the_hosts_next_bar_line() {
    for (bpm, from) in [(120.0, 1.5), (137.0, 2.25), (93.7, 3.9)] {
        let instance = offline_at(REAL_ORIGIN);
        let mut daw = Daw { bpm, playing: true, beat: from };
        render_until_loaded(&instance);
        daw.render(&instance, seconds(1.0));
        let beat_at_run = daw.beat;
        instance.run(&format!("link\nlive_loop :t do\n  {BEEP}\n  sleep 1\nend\n"));
        let beats = beats_of(&onsets(&daw.render(&instance, seconds(8.0))), beat_at_run, bpm);
        let first = *beats.first().expect("the loop sounds");
        let line = (beat_at_run / 4.0).ceil() * 4.0;
        // the next bar line, or the one after it when the next is closer than the plugin's schedule-ahead (a few
        // hundredths of a second)
        assert!((first - line).abs() <= 0.02 || (first - line - 4.0).abs() <= 0.02, "at {bpm} bpm, run at the host's beat {beat_at_run:.3}: the first sound was on beat {first:.3}");
    }
}

// ── several instances in one host ──────────────────────────────────────────────────────────────────────────────

/// One host with several instances in it. Each audio cycle it gives every instance the same transport and the same
/// block time stamp, then renders one buffer in each.
struct Host {
    bpm: f64,
    playing: bool,
    /// The beat the next cycle starts on.
    beat: f64,
    cycle: u64,
}

impl Host {
    fn stopped(bpm: f64) -> Host {
        Host { bpm, playing: false, beat: 0.0, cycle: 0 }
    }

    /// Renders `blocks` cycles and returns each instance's left channel.
    fn render(&mut self, instances: &[&Instance], blocks: usize) -> Vec<Vec<f32>> {
        let mut out = vec![Vec::with_capacity(blocks * BLOCK); instances.len()];
        for _ in 0..blocks {
            let said = Transport {
                bpm: self.bpm,
                beat_in_bar: self.beat % 4.0,
                playing: self.playing as i32,
                meter_num: 4,
                meter_den: 4,
                block_time: 100.0 + self.cycle as f64 * BLOCK as f64 / RATE,
                song_beat: self.beat,
            };
            for (i, instance) in instances.iter().enumerate() {
                instance.transport(&said);
                out[i].extend(render(instance, 1));
            }
            self.cycle += 1;
            if self.playing {
                self.beat += BLOCK as f64 * self.bpm / 60.0 / RATE;
            }
        }
        out
    }

    /// Renders cycles until `new` has nothing left to load. The other instances keep rendering alongside it, as they
    /// do in a host.
    fn render_until_loaded(&mut self, instances: &[&Instance], new: &Instance) {
        for _ in 0..100_000 {
            self.render(instances, 1);
            if new.loading() == 0 {
                return;
            }
        }
        panic!("an instance was still loading after 100,000 cycles");
    }
}

/// A group number no other test uses: the tests run in one process, and instances of one group share a clock. They
/// start well above the number live instances use.
fn new_group() -> u64 {
    static NEXT: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(1000);
    NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
}

/// An offline instance in `group` whose clock starts at `origin`. Instances in a real host are made at different
/// moments, and each takes its clock's start from the wall clock then, so no two have the same origin.
fn in_group(group: u64, origin: f64) -> Instance {
    Instance::offline_in_group(RATE, BLOCK as u32, &resources(), origin, group).expect("an offline instance in a group")
}

/// `link`, then a beep every bar.
fn link_then_a_beep_every_bar() -> String {
    format!("link\nlive_loop :bar do\n  {BEEP}\n  sleep 4\nend\n")
}

/// Panics unless every sound in `later` starts on the very frame a sound in `first` starts on. The instances of a
/// group keep one clock and tick the same engine blocks, and a synth starts at the start of the block that holds its
/// time, so nearly the same time is not enough: a time a last bit apart, on a block boundary, is a block apart.
fn assert_on_the_same_frames(first: &[usize], later: &[usize], what: &str) {
    assert!(first.len() >= 3 && later.len() >= 3, "{what}: too few sounds to compare: {first:?} and {later:?}");
    for s in later {
        let nearest = first.iter().map(|x| (*x as i64 - *s as i64).abs()).min().unwrap();
        assert!(nearest == 0, "{what}: a sound at frame {s} is {nearest} frames from the nearest sound of the other instance (theirs: {first:?})");
    }
}

/// Two instances made at different times have different clocks. With the host stopped, and never played since they
/// were made, `link` in each must wait for the same bar line. The host renders the later instance after the first
/// in each cycle, or before it.
#[test]
fn two_instances_with_different_clocks_play_link_on_the_same_frames_while_the_host_is_stopped() {
    for (bpm, later_first) in [(120.0, false), (137.0, false), (137.0, true)] {
        let group = new_group();
        let mut host = Host::stopped(bpm);
        let a = in_group(group, REAL_ORIGIN);
        host.render_until_loaded(&[&a], &a);
        host.render(&[&a], seconds(1.3));
        let b = in_group(group, REAL_ORIGIN + 7.0373);
        // the order the host renders them in, and where each one's audio is in what render returns
        let (order, ia, ib): ([&Instance; 2], usize, usize) = if later_first { ([&b, &a], 1, 0) } else { ([&a, &b], 0, 1) };
        host.render_until_loaded(&order, &b);
        host.render(&order, seconds(0.4));
        a.run(&link_then_a_beep_every_bar());
        let before = host.render(&order, seconds(0.7));
        b.run(&link_then_a_beep_every_bar());
        let after = host.render(&order, seconds(16.0));
        let heard = |i: usize| onsets(&[&before[i][..], &after[i][..]].concat());
        assert_on_the_same_frames(&heard(ia), &heard(ib), &format!("host stopped at {bpm} bpm, the later instance rendered {}", if later_first { "first" } else { "second" }));
    }
}

/// The host changes its tempo while it is stopped, with both instances there, and then a third is made. `link` in
/// all three waits for the same bar line at the new tempo.
#[test]
fn instances_keep_the_same_bars_when_the_host_changes_tempo_while_stopped() {
    let group = new_group();
    let mut host = Host::stopped(120.0);
    let (a, b) = (in_group(group, REAL_ORIGIN), in_group(group, REAL_ORIGIN + 7.0373));
    host.render_until_loaded(&[&a, &b], &a);
    host.render_until_loaded(&[&a, &b], &b);
    host.render(&[&a, &b], seconds(0.9));
    host.bpm = 137.0;
    host.render(&[&a, &b], seconds(0.6));
    let c = in_group(group, REAL_ORIGIN + 21.9001);
    host.render_until_loaded(&[&a, &b, &c], &c);
    host.render(&[&a, &b, &c], seconds(0.4));
    a.run(&link_then_a_beep_every_bar());
    let before = host.render(&[&a, &b, &c], seconds(0.7));
    b.run(&link_then_a_beep_every_bar());
    c.run(&link_then_a_beep_every_bar());
    let after = host.render(&[&a, &b, &c], seconds(16.0));
    let heard = |i: usize| onsets(&[&before[i][..], &after[i][..]].concat());
    assert_on_the_same_frames(&heard(0), &heard(1), "after a tempo change while stopped, the second instance");
    assert_on_the_same_frames(&heard(0), &heard(2), "after a tempo change while stopped, an instance made after it");
    // a bar at 137 bpm is 84088 frames: the first instance's sounds are that far apart, so they are at the new tempo
    let bar = (4.0 * 60.0 / 137.0 * RATE) as i64;
    assert!(gaps(&heard(0)).iter().all(|g| (*g as i64 - bar).abs() <= 64), "the bars at the new tempo: {:?}", gaps(&heard(0)));
}

/// After the host has played and stopped, two instances that both heard it play keep its bars: `link` in each waits
/// for the same bar line.
#[test]
fn two_instances_play_link_on_the_same_frames_after_the_host_has_played_and_stopped() {
    let group = new_group();
    let mut host = Host::stopped(137.0);
    let (a, b) = (in_group(group, REAL_ORIGIN), in_group(group, REAL_ORIGIN + 7.0373));
    host.render_until_loaded(&[&a, &b], &a);
    host.render_until_loaded(&[&a, &b], &b);
    host.playing = true;
    host.render(&[&a, &b], seconds(2.2));
    host.playing = false;
    host.render(&[&a, &b], seconds(0.9));
    a.run(&link_then_a_beep_every_bar());
    let before = host.render(&[&a, &b], seconds(0.7));
    b.run(&link_then_a_beep_every_bar());
    let after = host.render(&[&a, &b], seconds(16.0));
    let heard = |i: usize| onsets(&[&before[i][..], &after[i][..]].concat());
    assert_on_the_same_frames(&heard(0), &heard(1), "after the host played and stopped");
}

/// An instance made after the host has played and stopped never heard it play. It must take the bars the others
/// have: `link` in it waits for the bar line theirs waits for.
#[test]
fn an_instance_made_after_the_host_stopped_plays_link_on_the_same_frames_as_the_others() {
    let group = new_group();
    let mut host = Host::stopped(137.0);
    let a = in_group(group, REAL_ORIGIN);
    host.render_until_loaded(&[&a], &a);
    host.playing = true;
    host.render(&[&a], seconds(2.2));
    host.playing = false;
    host.render(&[&a], seconds(0.9));
    let c = in_group(group, REAL_ORIGIN + 21.9001);
    host.render_until_loaded(&[&a, &c], &c);
    host.render(&[&a, &c], seconds(0.4));
    a.run(&link_then_a_beep_every_bar());
    let before = host.render(&[&a, &c], seconds(0.7));
    c.run(&link_then_a_beep_every_bar());
    let after = host.render(&[&a, &c], seconds(16.0));
    let heard = |i: usize| onsets(&[&before[i][..], &after[i][..]].concat());
    assert_on_the_same_frames(&heard(0), &heard(1), "an instance made after the host stopped");
}

/// Two instances, each with a loop that waits for every second bar (`link 8`), run at different moments while the
/// host plays from the middle of its song: both sound on the same frames, and those are the host's beats that are
/// multiples of 8.
#[test]
fn link_with_a_quantum_of_two_bars_is_the_same_beat_of_the_hosts_song_in_every_instance() {
    let group = new_group();
    let mut host = Host { bpm: 120.0, playing: true, beat: 37.25, cycle: 0 };
    let a = in_group(group, REAL_ORIGIN);
    host.render_until_loaded(&[&a], &a);
    let b = in_group(group, REAL_ORIGIN + 3.7);
    host.render_until_loaded(&[&a, &b], &b);
    host.render(&[&a, &b], seconds(0.6));
    let code = format!("live_loop :two_bars do\n  link 8\n  {BEEP}\n  sleep 8\nend\n");
    a.run(&code);
    host.render(&[&a, &b], seconds(2.3));
    b.run(&code);
    let from = host.beat;
    let heard = host.render(&[&a, &b], seconds(17.0));
    let (in_a, in_b) = (onsets(&heard[0]), onsets(&heard[1]));
    assert_on_the_same_frames(&in_a, &in_b, "link 8 in two instances");
    for s in &in_b {
        let at = from + *s as f64 * 120.0 / 60.0 / RATE;
        let past = at % 8.0;
        assert!(past.min(8.0 - past) <= 256.0 * 120.0 / 60.0 / RATE, "a sound at the host's beat {at:.4}, not a multiple of 8");
    }
}

/// The host starts while one instance has a loop running. That loop is left alone, and a loop run in another
/// instance with `link` is on the host's bar lines: the two instances keep one count, the host's, and only a wait
/// for it puts a thread on it.
#[test]
fn when_the_host_starts_a_running_loop_is_left_alone_and_link_in_another_instance_takes_the_hosts_bars() {
    let group = new_group();
    let mut host = Host::stopped(120.0);
    let a = in_group(group, REAL_ORIGIN);
    host.render_until_loaded(&[&a], &a);
    let b = in_group(group, REAL_ORIGIN + 2.1);
    host.render_until_loaded(&[&a, &b], &b);
    a.run(&format!("live_loop :t do\n  {BEEP}\n  sleep 1\nend\n"));
    let mut in_a = host.render(&[&a, &b], seconds(2.4)).remove(0);
    host.playing = true;
    host.beat = 16.0;
    // the second instance's run comes once the host plays: `link` reads the count as it is when it is called
    in_a.extend(host.render(&[&a, &b], seconds(0.3)).remove(0));
    b.run(&link_then_a_beep_every_bar());
    let from = host.beat;
    let mut heard = host.render(&[&a, &b], seconds(13.0));
    let in_b = onsets(&heard.remove(1));
    in_a.extend(heard.remove(0));
    let in_a = onsets(&in_a);
    assert!(in_a.len() >= 25, "the first instance's loop sounded {} times", in_a.len());
    assert!(on_the_beat(&in_a, 24_000), "the loop that was running, in frames apart: {:?}", gaps(&in_a));
    assert!(in_b.len() >= 3, "the second instance's loop: {in_b:?}");
    for s in &in_b {
        let at = from + *s as f64 * 120.0 / 60.0 / RATE;
        let past = at % 4.0;
        assert!(past.min(4.0 - past) <= 256.0 * 120.0 / 60.0 / RATE, "a sound at the host's beat {at:.4}, not on a bar line");
    }
}

// ── MIDI outlets (Clockwork's, clockwork_embed.h): channels of the Sonic Pis in a host, out of a track of its own ──

/// A live instance in a host that is exporting (Instance::exporting), its files loaded. They load on a thread of the
/// instance's own, so how many buffers that takes is the machine's; nothing after it is. Instances given one `group`
/// are in one host and keep one clock, so each test has a group of its own.
fn exporting(group: u64) -> Instance {
    let instance = Instance::live_in_group(RATE, BLOCK as u32, &resources(), group).expect("a live instance");
    instance.exporting(true);
    while instance.loading() != 0 {
        render(&instance, 1);
        std::thread::yield_now();
    }
    instance
}

/// Renders `blocks` buffers with no wait between them, giving the instance the note `played` says for a buffer, and
/// returns the left channel and the notes sent to the host: the frame and pitch of each.
fn export(instance: &Instance, blocks: usize, played: impl Fn(usize) -> Option<(u32, u8)>) -> (Vec<f32>, Vec<(usize, u8)>) {
    let (mut audio, mut notes) = (Vec::new(), Vec::new());
    for block in 0..blocks {
        if let Some((frame, note)) = played(block) {
            assert!(instance.midi_in(&[0x90, note, 100], frame));
        }
        audio.extend(render(instance, 1));
        let mut events = [Midi::default(); 64];
        let n = instance.midi_out(&mut events);
        notes.extend(events[..n].iter().filter(|e| e.bytes[0] == 0x90).map(|e| (block * BLOCK + e.frame as usize, e.bytes[1])));
    }
    (audio, notes)
}

/// The instance is a live one, whose code runs on a thread of its own: with nothing to hold the render to real time,
/// that thread is far behind unless the render waits for it.
#[test]
fn a_live_instance_keeps_every_note_on_its_frame_while_the_host_exports() {
    let instance = exporting(0xe1);
    instance.run(&format!("live_loop :a do\n  n = tick\n  midi_note_on n, 100, channel: 1\n  {BEEP}\n  sleep 2\nend\nlive_loop :b do\n  {}\n  sleep 0.25\nend\n", "(1..500).map { |x| Math.sin(x) }.sum"));
    let (audio, notes) = export(&instance, seconds(30.0), |_| None);
    assert!(notes.len() >= 29, "a note a second: {}", notes.len());
    for (i, pair) in notes.windows(2).enumerate() {
        assert_eq!((pair[1].0 - pair[0].0, pair[1].1), (48_000, i as u8 + 1), "after note {i}");
    }
    let starts = onsets(&audio);
    assert!(starts.len() >= 29, "a beep a second: {}", starts.len());
    assert!(starts.windows(2).all(|w| w[1] - w[0] == 48_000), "{starts:?}");
}

/// Two Sonic Pis in one host, rendered in turn as it exports: they keep one clock, and each waits for its own code.
#[test]
fn two_live_instances_in_one_host_both_keep_every_note_on_its_frame_while_it_exports() {
    let pair = [exporting(0xe3), exporting(0xe3)];
    for instance in &pair {
        instance.run("live_loop :a do\n  midi_note_on tick, 100, channel: 1\n  sleep 2\nend\n");
    }
    let mut notes = [Vec::new(), Vec::new()];
    for block in 0..seconds(30.0) {
        for (instance, notes) in pair.iter().zip(&mut notes) {
            notes.extend(export(instance, 1, |_| None).1.into_iter().map(|(frame, note)| (block * BLOCK + frame, note)));
        }
    }
    for notes in &notes {
        assert!(notes.len() >= 29, "a note a second: {}", notes.len());
        for pair in notes.windows(2) {
            assert_eq!((pair[1].0 - pair[0].0, pair[1].1), (48_000, pair[0].1 + 1), "{notes:?}");
        }
    }
}

/// A note from the host reaches the program within the export too: the answer to each is the same time after it.
#[test]
fn a_live_instance_answers_the_hosts_notes_on_time_while_it_exports() {
    let instance = exporting(0xe2);
    instance.run("live_loop :echo do\n  use_real_time\n  n, v = sync \"/midi:daw:1/note_on\"\n  midi_note_on n + 12, v, channel: 1\nend\n");
    export(&instance, 64, |_| None);
    let every = 40;
    let (_, notes) = export(&instance, every * 50, |b| (b % every == 0).then_some((100, (b / every) as u8)));
    assert_eq!(notes.len(), 50, "an answer to every note: {notes:?}");
    let lag = |i: usize| notes[i].0 - (i * every * BLOCK + 100);
    for i in 0..notes.len() {
        assert_eq!((notes[i].1, lag(i)), (i as u8 + 12, lag(0)), "the answer to note {i}");
    }
    assert!(lag(0) <= BLOCK * 2, "{} frames after it", lag(0));
}

#[cfg(sp_midi_outlets)]
mod outlets {
    use super::*;
    use sonic_pi_plugin::outlet::Outlet;

    /// What a part of the host sent it: each message with its frame, counted from the host's first cycle.
    type Sent = Vec<(usize, Vec<u8>)>;

    /// One of the plugins a host renders with each of its cycles.
    #[derive(Clone, Copy)]
    enum Part<'a> {
        Pi(&'a Instance),
        Out(&'a Outlet),
    }
    use Part::{Out, Pi};

    /// A stopped host. With each cycle it renders its parts in the order given, each with the cycle's time stamp.
    struct Set {
        cycle: usize,
    }

    impl Set {
        /// Renders `blocks` cycles and returns what each part sent the host.
        fn render(&mut self, parts: &[Part], blocks: usize) -> Vec<Sent> {
            let mut sent = vec![Sent::new(); parts.len()];
            let (mut left, mut right) = (vec![0.0f32; BLOCK], vec![0.0f32; BLOCK]);
            let mut events = [Midi::default(); 64];
            for _ in 0..blocks {
                let block_time = 100.0 + self.cycle as f64 * BLOCK as f64 / RATE;
                for (i, part) in parts.iter().enumerate() {
                    if let Pi(instance) = part {
                        instance.transport(&Transport { bpm: 120.0, beat_in_bar: -1.0, playing: 0, meter_num: 4, meter_den: 4, block_time, song_beat: f64::NAN });
                        instance.render(&mut left, &mut right);
                    }
                    loop {
                        let n = match part {
                            Pi(instance) => instance.midi_out(&mut events),
                            Out(outlet) => outlet.render(block_time, BLOCK as u32, &mut events),
                        };
                        for e in &events[..n] {
                            assert!((e.frame as usize) < BLOCK, "a frame of the buffer being rendered: {}", e.frame);
                            sent[i].push((self.cycle * BLOCK + e.frame as usize, e.bytes[..e.length as usize].to_vec()));
                        }
                        // an outlet's render is once a cycle; an instance is asked until it has no more
                        if n < events.len() || matches!(part, Out(_)) {
                            break;
                        }
                    }
                }
                self.cycle += 1;
            }
            sent
        }

        fn render_until_loaded(&mut self, parts: &[Part], new: &Instance) {
            for _ in 0..100_000 {
                self.render(parts, 1);
                if new.loading() == 0 {
                    return;
                }
            }
            panic!("an instance was still loading after 100,000 cycles");
        }
    }

    fn bytes(sent: &Sent) -> Vec<Vec<u8>> {
        sent.iter().map(|(_, b)| b.clone()).collect()
    }
    fn frames(sent: &Sent) -> Vec<usize> {
        sent.iter().map(|(f, _)| *f).collect()
    }

    /// The channels' bits, as an outlet is given them: bit 0 is channel 1.
    fn on(channels: &[u8]) -> u16 {
        channels.iter().fold(0, |mask, c| mask | 1 << (c - 1))
    }

    /// A Sonic Pi and an outlet that sends `channels` in a group of their own, loaded and on one clock. `outlet_first`: the
    /// host renders the outlet before the Sonic Pi in each cycle.
    struct Rig {
        set: Set,
        pi: Instance,
        outlet: Outlet,
        outlet_first: bool,
    }

    impl Rig {
        fn new(channels: &[u8], outlet_first: bool) -> Rig {
            let group = new_group();
            let mut set = Set { cycle: 0 };
            let pi = in_group(group, REAL_ORIGIN);
            set.render_until_loaded(&[Pi(&pi)], &pi);
            // made later than the Sonic Pi, as a plugin added to a set is, with a clock start of its own
            let outlet = Outlet::new(RATE, group, REAL_ORIGIN + 7.0373).expect("an outlet");
            outlet.set_channels(on(channels));
            let mut rig = Rig { set, pi, outlet, outlet_first };
            rig.render(seconds(0.1));
            rig
        }

        /// What the Sonic Pi and the outlet each sent the host in `blocks` cycles.
        fn render(&mut self, blocks: usize) -> (Sent, Sent) {
            let mut sent = if self.outlet_first {
                let mut sent = self.set.render(&[Out(&self.outlet), Pi(&self.pi)], blocks);
                sent.reverse();
                sent
            } else {
                self.set.render(&[Pi(&self.pi), Out(&self.outlet)], blocks)
            };
            let from_outlet = sent.pop().unwrap();
            (sent.pop().unwrap(), from_outlet)
        }
    }

    /// A note on the outlet's channel comes out of the outlet as well as out of the Sonic Pi, on the same frame,
    /// whichever of the two the host renders first. A note on another channel comes out of the Sonic Pi alone.
    #[test]
    fn a_note_on_an_outlets_channel_leaves_the_outlet_too_on_the_frame_the_sonic_pi_gives_it() {
        for outlet_first in [false, true] {
            let mut rig = Rig::new(&[3], outlet_first);
            rig.pi.run("4.times do\n  midi_note_on 60, 100, channel: 3\n  midi_note_on 72, 90, channel: 10\n  sleep 0.25\nend\n");
            let (from_pi, from_outlet) = rig.render(seconds(1.5));
            let order = if outlet_first { "first" } else { "second" };
            assert_eq!(bytes(&from_outlet), vec![vec![0x92, 60, 100]; 4], "the outlet rendered {order}: channel 3's notes and no others");
            let (same, other): (Sent, Sent) = from_pi.into_iter().partition(|(_, b)| b[0] == 0x92);
            assert_eq!(bytes(&same), vec![vec![0x92, 60, 100]; 4], "the Sonic Pi still sends channel 3's notes");
            assert_eq!(bytes(&other), vec![vec![0x99, 72, 90]; 4], "and channel 10's");
            assert_eq!(frames(&from_outlet), frames(&same), "the outlet rendered {order}: the same frames");
            // the host says 120 beats a minute, so a quarter of a beat is 6,000 frames
            assert_eq!(gaps(&frames(&from_outlet)), vec![6_000; 3], "a quarter of a beat apart");
            assert_eq!(rig.outlet.counts(), Default::default(), "none late, none lost");
        }
    }

    /// An outlet changes nothing the Sonic Pi sends: with an outlet that is off, on the note's channel, or gone, the
    /// note goes out of the Sonic Pi. The outlet sends it only while it is on the note's channel.
    #[test]
    fn an_outlet_takes_nothing_from_what_the_sonic_pi_sends_and_sends_only_its_channel() {
        let mut rig = Rig::new(&[], false);
        rig.pi.run("midi_note_on 60, 100, channel: 3\n");
        let (from_pi, from_outlet) = rig.render(seconds(0.5));
        assert_eq!(bytes(&from_pi), [vec![0x92, 60, 100]]);
        assert!(from_outlet.is_empty(), "an outlet that is off sends nothing: {from_outlet:?}");
        rig.outlet.set_channels(on(&[3]));
        assert_eq!(rig.outlet.channels(), 0b100);
        rig.pi.run("midi_note_on 61, 100, channel: 3\n");
        let (from_pi, from_outlet) = rig.render(seconds(0.5));
        assert_eq!(bytes(&from_pi), [vec![0x92, 61, 100]], "with an outlet on its channel");
        assert_eq!(bytes(&from_outlet), [vec![0x92, 61, 100]]);
        let Rig { mut set, pi, outlet, .. } = rig;
        drop(outlet);
        pi.run("midi_note_on 62, 100, channel: 3\n");
        let from_pi = set.render(&[Pi(&pi)], seconds(0.5)).remove(0);
        assert_eq!(bytes(&from_pi), [vec![0x92, 62, 100]], "with the outlet gone");
    }

    /// An outlet set to several channels sends each of them, with its channel, and no other.
    #[test]
    fn an_outlet_set_to_several_channels_sends_each_of_them() {
        let mut rig = Rig::new(&[3, 10, 16], false);
        rig.pi.run("[1, 3, 10, 11, 16].each do |c|\n  midi_note_on 60 + c, 100, channel: c\n  sleep 0.1\nend\n");
        let (from_pi, from_outlet) = rig.render(seconds(1.0));
        assert_eq!(bytes(&from_outlet), [vec![0x92, 63, 100], vec![0x99, 70, 100], vec![0x9F, 76, 100]]);
        assert_eq!(from_pi.len(), 5, "the Sonic Pi sends all five: {from_pi:?}");
        rig.outlet.set_channels(on(&[11]));
        rig.pi.run("[3, 11].each do |c|\n  midi_note_on 60 + c, 100, channel: c\n  sleep 0.1\nend\n");
        let (_, from_outlet) = rig.render(seconds(0.5));
        assert_eq!(bytes(&from_outlet), [vec![0x9A, 71, 100]], "with its channels changed");
    }

    /// What a watched outlet has been told of since it was last asked.
    fn seen(outlet: &Outlet) -> Vec<Vec<u8>> {
        let mut seen = [Midi::default(); 64];
        let n = outlet.seen(&mut seen);
        seen[..n].iter().map(|s| s.bytes[..s.length as usize].to_vec()).collect()
    }

    /// A watched outlet is told every channel message the Sonic Pi sends the host, on its own channels and the
    /// others, as each one's time comes: by the end of any cycle it has been told of the ones it sent in it. What
    /// it sends is as it is unwatched, and unwatched it is told nothing.
    #[test]
    fn a_watched_outlet_is_told_of_every_channel_as_each_messages_time_comes() {
        let mut rig = Rig::new(&[3], false);
        rig.pi.run("midi_note_on 59, 100, channel: 3\n");
        rig.render(seconds(0.5));
        assert!(seen(&rig.outlet).is_empty(), "unwatched, it is told nothing");
        rig.outlet.watch(true);
        rig.pi.run("4.times do\n  midi_note_on 60, 100, channel: 3\n  midi_note_on 72, 90, channel: 10\n  sleep 0.25\nend\nmidi_clock_tick\n");
        let (mut sent, mut told) = (Vec::new(), Vec::new());
        for _ in 0..seconds(1.5) {
            let (_, from_outlet) = rig.render(1);
            sent.extend(bytes(&from_outlet));
            told.extend(seen(&rig.outlet));
            let of_3 = told.iter().filter(|b| b[0] == 0x92).count();
            assert_eq!(of_3, sent.len(), "told of what it has sent, and of no more of its channel");
        }
        assert_eq!(sent, vec![vec![0x92, 60, 100]; 4], "it sends its channel alone");
        let pair = [vec![0x92, 60, 100], vec![0x99, 72, 90]];
        assert_eq!(told, (0..4).flat_map(|_| pair.clone()).collect::<Vec<_>>(), "told of both channels, in the order sent, and of nothing with no channel");
        // Stop: what it has not been told of yet is forgotten
        rig.pi.run("sleep 1\nmidi_note_on 61, 100, channel: 10\n");
        rig.render(seconds(0.25));
        rig.pi.stop(false);
        rig.render(seconds(1.5));
        assert!(seen(&rig.outlet).is_empty(), "nothing of a program stopped before its message's time");
        rig.outlet.watch(false);
        rig.pi.run("midi_note_on 62, 100, channel: 10\n");
        rig.render(seconds(0.5));
        rig.outlet.watch(true);
        assert!(seen(&rig.outlet).is_empty(), "and nothing of what was sent while it was not watched");
    }

    /// With no channel of its own, a watched outlet is still told, and sends nothing.
    #[test]
    fn a_watched_outlet_with_no_channels_is_told_and_sends_nothing() {
        let mut rig = Rig::new(&[], true);
        rig.outlet.watch(true);
        rig.pi.run("midi_cc 7, 99, channel: 16\n");
        let (from_pi, from_outlet) = rig.render(seconds(0.5));
        assert_eq!(bytes(&from_pi), [vec![0xBF, 7, 99]]);
        assert!(from_outlet.is_empty());
        assert_eq!(seen(&rig.outlet), [vec![0xBF, 7, 99]]);
    }

    /// Of a send on every channel the outlet sends its own channel's, and the Sonic Pi all sixteen, on one frame.
    #[test]
    fn of_a_send_on_every_channel_the_outlet_sends_its_own() {
        let mut rig = Rig::new(&[3], false);
        rig.pi.run("midi_note_on 60, 100, channel: \"*\"\n");
        let (from_pi, from_outlet) = rig.render(seconds(0.5));
        assert_eq!(bytes(&from_outlet), [vec![0x92, 60, 100]]);
        let want: Vec<Vec<u8>> = (0..16u8).map(|c| vec![0x90 | c, 60, 100]).collect();
        assert_eq!(bytes(&from_pi), want);
        assert!(frames(&from_pi).iter().all(|f| *f == from_outlet[0].0), "one frame: {from_pi:?} and {from_outlet:?}");
    }

    /// Every kind of channel message goes to the outlet as the bytes the Sonic Pi sends itself. A message with no
    /// channel (MIDI clock) does not, and neither does a send to a port that is not the host's.
    #[test]
    fn every_kind_of_channel_message_goes_to_the_outlet_and_what_has_no_channel_does_not() {
        let mut rig = Rig::new(&[3], false);
        rig.pi.run(
            "use_midi_defaults channel: 3\nmidi_note_on 60, 100\nsleep 0.05\nmidi_note_off 60, 64\nsleep 0.05\nmidi_cc 7, 99\nsleep 0.05\n\
             midi_pitch_bend 0.75\nsleep 0.05\nmidi_pc 5\nsleep 0.05\nmidi_channel_pressure 33\nsleep 0.05\nmidi_poly_pressure 60, 44\nsleep 0.05\n\
             midi_clock_tick\nsleep 0.05\nmidi_note_on 61, 100, port: \"some_other_port\"\n",
        );
        let (from_pi, from_outlet) = rig.render(seconds(1.0));
        let got = bytes(&from_outlet);
        assert_eq!(got.len(), 7, "{got:?}");
        assert_eq!(got[0], [0x92, 60, 100]);
        assert_eq!(got[1], [0x82, 60, 64]);
        assert_eq!(got[2], [0xB2, 7, 99]);
        assert_eq!(got[3][0], 0xE2, "a bend: {got:?}");
        assert_eq!(got[4], [0xC2, 5]);
        assert_eq!(got[5], [0xD2, 33]);
        assert_eq!(got[6], [0xA2, 60, 44]);
        let mut want = got.clone();
        want.push(vec![0xF8]);
        assert_eq!(bytes(&from_pi), want, "the Sonic Pi sends the same seven, then the clock tick, and nothing for a port the host has not got");
    }

    /// Stop discards what an outlet holds for the Sonic Pi that was stopped, as it discards what the Sonic Pi's own
    /// engine holds: the note off of a note still playing never comes. With midi_all_notes_off the outlet then sends
    /// All Notes Off on its channel, and the Sonic Pi sends it on all sixteen.
    #[test]
    fn stop_discards_what_the_outlet_holds_and_all_notes_off_follows_when_asked() {
        for notes_off in [true, false] {
            let mut rig = Rig::new(&[3], false);
            rig.pi.run("midi :c4, sustain: 8, velocity: 80, channel: 3\n");
            let (_, from_outlet) = rig.render(seconds(0.5));
            assert_eq!(bytes(&from_outlet), [vec![0x92, 60, 80]], "the note on");
            rig.pi.stop(notes_off);
            let (from_pi, from_outlet) = rig.render(seconds(9.0));
            let (want_outlet, want_pi): (Vec<Vec<u8>>, Vec<Vec<u8>>) = if notes_off {
                (vec![vec![0xB2, 123, 0]], (0..16u8).map(|c| vec![0xB0 | c, 123, 0]).collect())
            } else {
                (vec![], vec![])
            };
            assert_eq!(bytes(&from_outlet), want_outlet, "midi_all_notes_off {notes_off}: the outlet");
            assert_eq!(bytes(&from_pi), want_pi, "midi_all_notes_off {notes_off}: the Sonic Pi");
        }
    }

    /// Two Sonic Pis in one host both send on the outlet's channel, and both notes come out of it. An outlet in
    /// another host's group takes neither.
    #[test]
    fn the_outlet_takes_its_channel_from_every_sonic_pi_in_its_group_and_from_no_other() {
        let group = new_group();
        let mut set = Set { cycle: 0 };
        let a = in_group(group, REAL_ORIGIN);
        set.render_until_loaded(&[Pi(&a)], &a);
        let b = in_group(group, REAL_ORIGIN + 2.1);
        set.render_until_loaded(&[Pi(&a), Pi(&b)], &b);
        let outlet = Outlet::new(RATE, group, REAL_ORIGIN + 7.0373).expect("an outlet");
        outlet.set_channels(on(&[3]));
        let stranger = Outlet::new(RATE, new_group(), REAL_ORIGIN).expect("an outlet in another group");
        stranger.set_channels(on(&[3]));
        let parts = [Pi(&a), Out(&outlet), Pi(&b), Out(&stranger)];
        set.render(&parts, seconds(0.1));
        a.run("midi_note_on 60, 100, channel: 3\n");
        b.run("midi_note_on 64, 100, channel: 3\n");
        let sent = set.render(&parts, seconds(0.5));
        let mut got = bytes(&sent[1]);
        got.sort();
        assert_eq!(got, [vec![0x92, 60, 100], vec![0x92, 64, 100]], "both Sonic Pis' notes");
        assert_eq!((bytes(&sent[0]), bytes(&sent[2])), (vec![vec![0x92, 60, 100]], vec![vec![0x92, 64, 100]]), "each Sonic Pi still sends its own");
        assert!(sent[3].is_empty(), "the other group's outlet: {:?}", sent[3]);
    }

    /// A host can stop rendering an outlet and go on rendering the Sonic Pi. What is sent then goes out of the Sonic
    /// Pi alone: it logs that once, and shows no error, however much it sends. Rendered again, the outlet ends the
    /// note it left sounding, sends nothing from before, and sends what comes after on the Sonic Pi's frames.
    #[test]
    fn an_outlet_the_host_stops_rendering_misses_what_is_sent_and_is_itself_again_when_it_is_rendered() {
        let logged = |heard: &Heard| -> Vec<String> {
            heard.0.lock().unwrap().iter()
                .filter(|(kind, _)| *kind == sonic_pi_plugin::instance::SAYS_LOG)
                .map(|(_, line)| String::from_utf8_lossy(line).into_owned())
                .filter(|line| line.contains("Sonic Pi Tap"))
                .collect()
        };
        let mut rig = Rig::new(&[3], false);
        let heard = listening(&rig.pi);
        // a held note, and 200 messages a second: at 120 beats a minute a loop of 0.02 beats is 0.01 s
        rig.pi.run("midi_note_on 50, 100, channel: 3\nlive_loop :l do\n  midi 60, sustain: 0.01, channel: 3\n  sleep 0.02\nend\n");
        let (_, from_outlet) = rig.render(seconds(0.5));
        assert!(bytes(&from_outlet).contains(&vec![0x92, 50, 100]), "the held note comes out: {from_outlet:?}");
        assert!(logged(&heard).is_empty(), "{:?}", logged(&heard));

        let alone = rig.set.render(&[Pi(&rig.pi)], seconds(8.0)).remove(0);
        assert!(alone.len() > 1500, "the Sonic Pi sends more than an outlet holds: {}", alone.len());
        let counts = rig.outlet.counts();
        assert_eq!(counts.dropped, 0);
        assert!(counts.missed > 1024, "missed: {}", counts.missed);
        let shown: Vec<String> = errors(&heard).into_iter().filter(|e| e.contains("Sonic Pi Tap")).collect();
        assert!(shown.is_empty(), "no error: {shown:?}");
        const STOPPED: &str = "Sonic Pi Tap isn't running in your DAW, so it isn't sending MIDI. Check it's switched on.";
        assert_eq!(logged(&heard), [STOPPED]);

        let (from_pi, from_outlet) = rig.render(seconds(1.0));
        deaf(&rig.pi);
        assert_eq!(from_outlet[0].1, [0x82, 50, 0], "the held note ends first");
        let first = from_outlet.iter().position(|(_, b)| b[0] == 0x92).expect("a note after it");
        assert!(first <= 3, "and no burst of what it missed: {:?}", &from_outlet[..first]);
        let since: Sent = from_pi.into_iter().filter(|(f, _)| *f >= from_outlet[first].0).collect();
        assert!(since.len() > 150, "{} messages since", since.len());
        assert_eq!(from_outlet[first..], since[..], "from there it sends what the Sonic Pi sends, on the same frames");
        assert_eq!(logged(&heard), [STOPPED, "Sonic Pi Tap is running again."]);
    }

    /// An outlet holds 1024 messages. A program that sends more than that at once loses the rest: the outlet counts
    /// them, and the Sonic Pi shows an error that gives how many.
    #[test]
    fn messages_beyond_what_an_outlet_holds_are_counted_and_the_sonic_pi_shows_how_many() {
        let mut rig = Rig::new(&[3], false);
        let heard = listening(&rig.pi);
        rig.pi.run("1500.times do\n  midi_note_on 60, 100, channel: 3\nend\n");
        let (_, from_outlet) = rig.render(seconds(1.0));
        deaf(&rig.pi);
        let counts = rig.outlet.counts();
        assert_eq!(counts.dropped, 1500 - 1024, "the ones past 1024");
        assert_eq!(from_outlet.len(), 1024, "the rest came out");
        let line = errors(&heard).into_iter().find(|e| e.contains("Sonic Pi Tap"));
        assert_eq!(line.as_deref(), Some("476 MIDI messages to a Sonic Pi Tap dropped: it holds 1024 at once"), "{:?}", errors(&heard));
    }
}
