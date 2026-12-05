// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron

//! The plugin's file log: one file per host session in `~/Library/Logs/Sonic Pi Plugin/` (on Windows
//! `%LOCALAPPDATA%\Sonic Pi Plugin\Logs\`), keeping the last ten, as the native app keeps its own in `~/.sonic-pi/log`.
//! The folder is named for the plugin, so a user sent to it can't mistake it for the app's. A plugin before 1.1.2
//! wrote to `Sonic Pi` in place of `Sonic Pi Plugin`; those files are left there.
//! Each line starts with the milliseconds since the session began and a tag: `[2]` for instance 2 (its engine, its
//! runtime and the instance itself), `[2/5]` for the fifth editor opened this session, showing instance 2, and `[0]`
//! for the plugin as a whole. Instances write their lines whether or not an editor is open.
//!
//! Only a plugin loaded by a host writes to the log folder: each shell calls sp_log_enable with its format when the
//! host loads it. Tests write nothing, unless `SONIC_PI_PLUGIN_LOG` names a file to append to (the test host sets it).
//! The VST3 and the AU are separate binaries, so a host session that loads both writes two files. Each file's name and
//! first line give its format.

use std::collections::HashMap;
use std::ffi::{CStr, CString, c_char, c_uint};
use std::fs::{File, OpenOptions};
use std::io::Write;
use std::path::{Path, PathBuf};

use sonic_pi_licence::keeper;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Mutex, OnceLock};
use std::time::{Instant, SystemTime, UNIX_EPOCH};

const KEEP: usize = 10;
const PREFIX: &str = "plugin ";

static START: OnceLock<Instant> = OnceLock::new();
static FILE: OnceLock<Mutex<Option<File>>> = OnceLock::new();
static EDITORS: OnceLock<Mutex<HashMap<u32, u32>>> = OnceLock::new();
static ENABLED: AtomicBool = AtomicBool::new(false);
static FORMAT: OnceLock<CString> = OnceLock::new();

/// Called by each shell when a host loads the plugin. From then on this process's lines go to the user's log
/// folder, in a file whose name includes `format` ("VST3" or "AU"; null for none).
#[unsafe(no_mangle)]
pub extern "C" fn sp_log_enable(format: *const c_char) {
    if !format.is_null() {
        // SAFETY: a NUL-terminated string, for the call.
        let _ = FORMAT.set(unsafe { CStr::from_ptr(format) }.to_owned());
    }
    ENABLED.store(true, Ordering::Release);
}

/// Returns the format passed to sp_log_enable ("VST3" or "AU"), or "" if it hasn't been called, as in tests.
#[unsafe(no_mangle)]
pub extern "C" fn sp_log_format() -> *const c_char {
    FORMAT.get().map_or(c"".as_ptr(), |f| f.as_ptr())
}

fn format_name() -> String {
    FORMAT.get().map(|f| f.to_string_lossy().into_owned()).unwrap_or_default()
}

/// Writes a line tagged with instance `instance` (0 for the plugin as a whole).
pub fn instance_line(instance: u32, text: &str) {
    write(&format!("[{instance}]"), text);
}

/// Writes a line for editor `editor`, tagged `[instance/editor]` once editor_shows has recorded which instance it
/// shows, and `[editor]` before that.
pub fn editor_line(editor: u32, text: &str) {
    let instance = EDITORS.get_or_init(Default::default).lock().map(|m| m.get(&editor).copied()).ok().flatten();
    match instance {
        Some(n) => write(&format!("[{n}/{editor}]"), text),
        None => write(&format!("[{editor}]"), text),
    }
}

/// Records that editor `editor` shows instance `instance`, until editor_closed is called for it.
pub fn editor_shows(editor: u32, instance: u32) {
    if let Ok(mut m) = EDITORS.get_or_init(Default::default).lock() {
        m.insert(editor, instance);
    }
}

pub fn editor_closed(editor: u32) {
    if let Ok(mut m) = EDITORS.get_or_init(Default::default).lock() {
        m.remove(&editor);
    }
}

fn write(tag: &str, text: &str) {
    let ms = START.get_or_init(Instant::now).elapsed().as_millis();
    let file = FILE.get_or_init(|| Mutex::new(open()));
    if let Ok(mut file) = file.lock() {
        if let Some(f) = file.as_mut() {
            let _ = writeln!(f, "{ms} {tag} {text}");
        }
    }
}

fn open() -> Option<File> {
    if let Some(path) = std::env::var_os("SONIC_PI_PLUGIN_LOG") {
        return OpenOptions::new().create(true).append(true).open(path).ok();
    }
    if !ENABLED.load(Ordering::Acquire) {
        return None;
    }
    let dir = log_dir()?;
    std::fs::create_dir_all(&dir).ok()?;
    prune(&dir);
    let secs = SystemTime::now().duration_since(UNIX_EPOCH).map(|d| d.as_secs()).unwrap_or(0);
    let host = std::env::current_exe()
        .ok()
        .and_then(|p| p.file_stem().map(|s| s.to_string_lossy().into_owned()))
        .unwrap_or_else(|| "a host".to_owned());
    let pid = std::process::id();
    let format = format_name();
    let mut f = OpenOptions::new().create(true).append(true).open(dir.join(session_name(secs, &host, pid, &format))).ok()?;
    let _ = writeln!(f, "{}", first_line(&format, &host, pid, secs));
    Some(f)
}

/// The folder for the log files: the platform's usual place for an application's logs.
fn log_dir() -> Option<PathBuf> {
    let local = std::env::var_os("LOCALAPPDATA").map(PathBuf::from);
    log_dir_in(std::env::consts::OS, crate::home_folder().as_deref(), local.as_deref())
}

/// The log folder on `os` (std::env::consts::OS), given the user's home folder and, on Windows, their local
/// application data. None elsewhere: no log.
fn log_dir_in(os: &str, home: Option<&Path>, local: Option<&Path>) -> Option<PathBuf> {
    match os {
        "macos" => Some(home?.join("Library").join("Logs").join(keeper::FOLDER)),
        "windows" => Some(local?.join(keeper::FOLDER).join("Logs")),
        _ => None,
    }
}

/// Deletes old session files so that, with the new one, there are at most KEEP.
fn prune(dir: &Path) {
    let Ok(entries) = std::fs::read_dir(dir) else { return };
    let names: Vec<String> = entries.filter_map(|e| e.ok()?.file_name().into_string().ok()).collect();
    for name in to_remove(names, KEEP - 1) {
        let _ = std::fs::remove_file(dir.join(name));
    }
}

/// Returns the session files among `names` other than the newest `keep` (names sort by when the session began).
fn to_remove(names: Vec<String>, keep: usize) -> Vec<String> {
    let mut ours: Vec<String> = names.into_iter().filter(|n| n.starts_with(PREFIX) && n.ends_with(".log")).collect();
    ours.sort();
    let extra = ours.len().saturating_sub(keep);
    ours.truncate(extra);
    ours
}

/// Returns a session file's name, such as `plugin 2026-11-10 12.03.04Z REAPER 4242 VST3.log`: when the session
/// began (UTC), the host, its process id and the plugin's format.
fn session_name(secs: u64, host: &str, pid: u32, format: &str) -> String {
    let safe = |s: &str| -> String { s.chars().map(|c| if c.is_alphanumeric() || c == ' ' || c == '-' { c } else { '_' }).collect() };
    let format = if format.is_empty() { String::new() } else { format!(" {}", safe(format)) };
    format!("{PREFIX}{} {} {pid}{format}.log", utc(secs).replace(':', "."), safe(host))
}

/// Returns a log file's first line, such as
/// `Sonic Pi Plugin 1.0.2 (VST3) in REAPER (pid 4242), from 2026-11-10 12:03:04Z`.
fn first_line(format: &str, host: &str, pid: u32, secs: u64) -> String {
    let format = if format.is_empty() { String::new() } else { format!(" ({format})") };
    format!("Sonic Pi Plugin {}{format} in {host} (pid {pid}), from {}", env!("CARGO_PKG_VERSION"), utc(secs))
}

/// Formats seconds since 1970 as `2026-11-10 12:03:04Z` (UTC), using Howard Hinnant's civil-calendar algorithm.
fn utc(secs: u64) -> String {
    let days = (secs / 86_400) as i64;
    let rest = secs % 86_400;
    let z = days + 719_468;
    let era = z.div_euclid(146_097);
    let doe = z.rem_euclid(146_097);
    let yoe = (doe - doe / 1460 + doe / 36_524 - doe / 146_096) / 365;
    let doy = doe - (365 * yoe + yoe / 4 - yoe / 100);
    let mp = (5 * doy + 2) / 153;
    let d = doy - (153 * mp + 2) / 5 + 1;
    let m = if mp < 10 { mp + 3 } else { mp - 9 };
    let y = yoe + era * 400 + i64::from(m <= 2);
    format!("{y:04}-{m:02}-{d:02} {:02}:{:02}:{:02}Z", rest / 3600, rest % 3600 / 60, rest % 60)
}

/// Called by instance.cpp to write a line tagged with its instance number, whether or not an editor is open.
#[unsafe(no_mangle)]
pub extern "C" fn sp_log_line(instance: c_uint, text: *const c_char) {
    if text.is_null() {
        return;
    }
    // SAFETY: a NUL-terminated string, for the call.
    let text = unsafe { CStr::from_ptr(text) }.to_string_lossy();
    instance_line(instance, &text);
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_logs_go_in_the_plugins_own_folder_apart_from_the_apps() {
        let home = Path::new("/Users/ada");
        let local = Path::new("C:\\Users\\ada\\AppData\\Local");
        assert_eq!(log_dir_in("macos", Some(home), None), Some("/Users/ada/Library/Logs/Sonic Pi Plugin".into()));
        assert_eq!(log_dir_in("windows", None, Some(local)), Some(local.join("Sonic Pi Plugin").join("Logs")));
        assert_eq!(log_dir_in("linux", Some(home), None), None, "no log elsewhere");
        assert_eq!(log_dir_in("macos", None, None), None, "no home: no log");
    }

    #[test]
    fn a_session_is_named_for_when_it_began_its_host_its_process_and_the_format() {
        assert_eq!(session_name(1_793_000_000, "REAPER", 4242, "VST3"), "plugin 2026-10-26 07.33.20Z REAPER 4242 VST3.log");
        assert_eq!(session_name(1_793_000_000, "Live", 4242, "AU"), "plugin 2026-10-26 07.33.20Z Live 4242 AU.log");
        assert_eq!(session_name(1_793_000_000, "REAPER", 4242, ""), "plugin 2026-10-26 07.33.20Z REAPER 4242.log", "no format named");
        assert_eq!(utc(0), "1970-01-01 00:00:00Z");
        assert_eq!(utc(951_782_400), "2000-02-29 00:00:00Z", "a leap day");
        assert_eq!(session_name(0, "Live 12/Suite", 1, "AU"), "plugin 1970-01-01 00.00.00Z Live 12_Suite 1 AU.log", "no path in a host's name");
    }

    #[test]
    fn the_first_line_names_the_version_the_format_the_host_and_the_process() {
        let version = env!("CARGO_PKG_VERSION");
        assert_eq!(first_line("VST3", "Live", 36487, 0), format!("Sonic Pi Plugin {version} (VST3) in Live (pid 36487), from 1970-01-01 00:00:00Z"));
        assert_eq!(first_line("", "Live", 1, 0), format!("Sonic Pi Plugin {version} in Live (pid 1), from 1970-01-01 00:00:00Z"));
    }

    #[test]
    fn the_newest_sessions_are_kept_and_nothing_else_is_touched() {
        let mut names: Vec<String> = (0..12).map(|i| session_name(1_793_000_000 + i * 60, "REAPER", 1, "VST3")).collect();
        names.push("SonicPiPlugin.log".to_owned());
        names.push("plugin notes.txt".to_owned());
        names.reverse();
        let gone = to_remove(names, KEEP - 1);
        assert_eq!(gone.len(), 3, "twelve sessions, room for nine and the new one");
        assert_eq!(gone[0], session_name(1_793_000_000, "REAPER", 1, "VST3"), "the oldest go");
        assert!(gone.iter().all(|n| n.starts_with(PREFIX) && n.ends_with(".log")));
        assert!(to_remove(vec!["plugin a.log".into()], KEEP - 1).is_empty());
    }
}
