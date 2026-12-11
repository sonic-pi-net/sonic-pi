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
//! A user may send us their log, so it holds no one's name and none of the code they run. Every line goes through
//! write(), which writes a user's folder as `~` (private()) and keeps the rest of a path. The lines on what the page
//! sent give its kind or length (lib.rs not_taken()), and a refused URL loses its query and fragment (the lockdown's
//! shown()), as a share link carries code in its fragment. What the user's code prints, and its errors, go only to
//! the page.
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
static PATH: OnceLock<PathBuf> = OnceLock::new();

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
    let text = private(text, homes());
    #[cfg(test)]
    WRITTEN.with(|w| w.borrow_mut().push(format!("{tag} {text}")));
    let ms = START.get_or_init(Instant::now).elapsed().as_millis();
    let file = FILE.get_or_init(|| Mutex::new(open()));
    if let Ok(mut file) = file.lock() {
        if let Some(f) = file.as_mut() {
            let _ = writeln!(f, "{ms} {tag} {text}");
        }
    }
}

/// The user's home folders this process knows, shortest first: the account's (files::home) and the one the host
/// gives it, which a sandboxed host puts inside the account's. Shortest first, so that a path in the sandbox's home is
/// written from the account's, and `~` means one folder throughout a file.
fn homes() -> &'static [String] {
    static HOMES: OnceLock<Vec<String>> = OnceLock::new();
    HOMES.get_or_init(|| {
        let found = [crate::home_folder().map(PathBuf::into_os_string), std::env::var_os("HOME"), std::env::var_os("USERPROFILE")];
        let mut homes: Vec<String> = found.into_iter().flatten().map(|h| h.to_string_lossy().into_owned()).filter(|h| !h.is_empty()).collect();
        homes.sort_by(|a, b| a.len().cmp(&b.len()).then(a.cmp(b)));
        homes.dedup();
        homes
    })
}

/// A line as the file keeps it. A user may send us their log, so it holds no one's name: each of `homes`, then any
/// other folder in a system's folder of users (`/Users/ada`, `C:\Users\Ada`), is written as `~`. The rest of a path
/// is kept, as it is what tells us what happened.
fn private(text: &str, homes: &[String]) -> String {
    let mut text = text.to_owned();
    for home in homes {
        text = without_home(&text, home);
    }
    without_users_folders(&text)
}

/// Whether `c` can be in a folder's name, as far as finding where a name ends in a line goes: a separator, a space,
/// a quote, a bracket or a mark of punctuation other than `.`, `-`, `_` and `~` (Windows' short names) ends it.
fn in_name(c: char) -> bool {
    !(c.is_whitespace() || matches!(c, '/' | '\\' | '"' | '\'' | '`' | '(' | ')' | '[' | ']' | '{' | '}' | '<' | '>' | ',' | ';' | ':' | '|' | '*' | '?'))
}

fn separator(c: char) -> bool {
    c == '/' || c == '\\'
}

/// `text` with `home` written as `~` wherever a path starts with it. A Windows folder (one on a drive, or on the
/// network) matches in any case and with either slash, as Windows takes it. A folder at the top of a disk is not
/// taken as a home, which would make every path `~`.
fn without_home(text: &str, home: &str) -> String {
    let home = home.trim_end_matches(separator);
    let mut chars = home.chars();
    let windows = home.starts_with("\\\\") || matches!((chars.next(), chars.next()), (Some(d), Some(':')) if d.is_ascii_alphabetic());
    if home.is_empty() || (windows && home.len() <= 2) {
        return text.to_owned();
    }
    let same = |a: char, b: char| if windows { a.eq_ignore_ascii_case(&b) || (separator(a) && separator(b)) } else { a == b };
    let mut kept = String::with_capacity(text.len());
    let mut at = 0;
    while let Some(c) = text[at..].chars().next() {
        let mut rest = text[at..].char_indices();
        let matched = home.chars().all(|h| rest.next().is_some_and(|(_, c)| same(c, h)));
        let end = at + rest.next().map_or(text.len() - at, |(i, _)| i);
        if matched && !text[end..].chars().next().is_some_and(in_name) {
            kept.push('~');
            at = end;
        } else {
            kept.push(c);
            at += c.len_utf8();
        }
    }
    kept
}

/// `text` with any folder in a system's folder of users written as `~`: `/Users/<name>` on a Mac, and
/// `<drive>:\Users\<name>` on Windows, in any case and with either slash. The folders shared by all of a system's
/// users are left as they are.
fn without_users_folders(text: &str) -> String {
    let mut kept = String::with_capacity(text.len());
    let mut at = 0;
    while let Some(c) = text[at..].chars().next() {
        let rest = &text[at..];
        let after_word = text[..at].chars().next_back().is_some_and(|p| p.is_alphanumeric());
        // where the name starts, after `/Users/` or `C:\Users\`
        let start = if rest.starts_with("/Users/") {
            Some(7)
        } else {
            let b = rest.as_bytes();
            (!after_word && b.len() > 9 && b[0].is_ascii_alphabetic() && b[1] == b':' && separator(b[2] as char)
                && b[3..8].eq_ignore_ascii_case(b"users") && separator(b[8] as char))
                .then_some(9)
        };
        let shared: &[&str] = if start == Some(7) { &["Shared"] } else { &["public", "default", "all"] };
        if let Some(start) = start {
            let name: &str = &rest[start..rest[start..].find(|c: char| !in_name(c)).map_or(rest.len(), |n| start + n)];
            let everyones = shared.iter().any(|s| if start == 7 { name == *s } else { name.eq_ignore_ascii_case(s) });
            if !name.is_empty() && !everyones {
                kept.push('~');
                at += start + name.len();
                continue;
            }
        }
        kept.push(c);
        at += c.len_utf8();
    }
    kept
}

#[cfg(test)]
thread_local! {
    static WRITTEN: std::cell::RefCell<Vec<String>> = const { std::cell::RefCell::new(Vec::new()) };
}

/// The lines this thread has written since it last asked, as the file keeps them after their tag: for a test.
#[cfg(test)]
pub(crate) fn written() -> Vec<String> {
    WRITTEN.with(|w| w.take())
}

/// The file this process's lines go to, once a line has opened it: for the editor's notice (lib.rs notice), whose
/// button shows it.
pub fn path() -> Option<PathBuf> {
    PATH.get().cloned()
}

fn open() -> Option<File> {
    if let Some(path) = std::env::var_os("SONIC_PI_PLUGIN_LOG") {
        let file = OpenOptions::new().create(true).append(true).open(&path).ok()?;
        let _ = PATH.set(path.into());
        return Some(file);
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
    let path = dir.join(session_name(secs, &host, pid, &format));
    let mut f = OpenOptions::new().create(true).append(true).open(&path).ok()?;
    let _ = PATH.set(path);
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
/// `Sonic Pi plugin-v6.0.0 (VST3) in REAPER (pid 4242), from 2026-11-10 12:03:04Z`: the build's name with its
/// version in full, as its release's tag and the page's About have it.
fn first_line(format: &str, host: &str, pid: u32, secs: u64) -> String {
    let format = if format.is_empty() { String::new() } else { format!(" ({format})") };
    format!("Sonic Pi plugin-v{}{format} in {host} (pid {pid}), from {}", env!("CARGO_PKG_VERSION"), utc(secs))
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

    /// A user may send us their log, so it keeps no one's name. A user's folder is written as `~` wherever it is and
    /// however the path is written; the rest of the path stays, as it is what tells us what happened.
    #[test]
    fn a_users_folder_is_written_as_a_tilde() {
        let mac = ["/Users/ada".to_owned(), "/Users/ada/Library/Containers/com.apple.logic10/Data".to_owned()];
        for (line, kept) in [
            ("/Users/ada/Music/kick.wav", "~/Music/kick.wav"),
            ("loaded /Users/ada/a.wav, then /Users/ada/b.wav", "loaded ~/a.wav, then ~/b.wav"),
            ("home: /Users/ada", "home: ~"),
            // a sandboxed host's home is inside the account's, so `~` means one folder throughout
            ("/Users/ada/Library/Containers/com.apple.logic10/Data/tmp/x.wav", "~/Library/Containers/com.apple.logic10/Data/tmp/x.wav"),
            // another account's folder, and a user's folder in a file URL
            ("/Users/adam/x.wav", "~/x.wav"),
            ("file:///Users/ada/x.wav", "file://~/x.wav"),
            // the folder all of a Mac's users share holds no one's name
            ("/Users/Shared/Loops/a.wav", "/Users/Shared/Loops/a.wav"),
            ("/Library/Audio/Plug-Ins/VST3/Sonic Pi.vst3", "/Library/Audio/Plug-Ins/VST3/Sonic Pi.vst3"),
        ] {
            assert_eq!(private(line, &mac), kept, "{line}");
        }

        // Windows: a name may have spaces in it, and the folder may be written with either slash, in any case, or in
        // the short form Windows gives a long name
        let windows = [r"C:\Users\Ada Lovelace".to_owned()];
        for (line, kept) in [
            (r"C:\Users\Ada Lovelace\Music\kick 01.wav", r"~\Music\kick 01.wav"),
            ("c:/users/ada lovelace/Music/kick.wav", "~/Music/kick.wav"),
            (r"C:\Users\ADALOV~1\AppData\Local\Temp\x.wav", r"~\AppData\Local\Temp\x.wav"),
            (r"D:\Users\ada.lovelace\x.wav", r"~\x.wav"),
            (r"C:\Users\山田\Music\a.wav", r"~\Music\a.wav"),
            (r"C:\Users\Public\Music\a.wav", r"C:\Users\Public\Music\a.wav"),
            // a line from a real log (pluginval, 3 Dec 2026, plugin 1.0.2), with the bundle in a checkout in the
            // user's folder and both slashes in one path
            (
                r"engine: /fail /d_loadDir the engine was rebuilt while 'C:\Users\Ada Lovelace\Development\sonic-pi\app\plugin\dist\Sonic Pi.vst3\Contents/Resources/synthdefs' was loading (rebuilding)",
                r"engine: /fail /d_loadDir the engine was rebuilt while '~\Development\sonic-pi\app\plugin\dist\Sonic Pi.vst3\Contents/Resources/synthdefs' was loading (rebuilding)",
            ),
            (r"D:\Samples\kick.wav", r"D:\Samples\kick.wav"),
        ] {
            assert_eq!(private(line, &windows), kept, "{line}");
        }

        // a home folder somewhere else is the user's, and a folder whose name only starts with it is not
        let elsewhere = ["/Volumes/Homes/ada".to_owned()];
        assert_eq!(private("/Volumes/Homes/ada/x.wav", &elsewhere), "~/x.wav");
        assert_eq!(private("/Volumes/Homes/adam/x.wav", &elsewhere), "/Volumes/Homes/adam/x.wav");
        // a home folder at the top of the disk would make every path `~`, so it is not taken as one
        assert_eq!(private("/Library/x", &["/".to_owned()]), "/Library/x");
        assert_eq!(private(r"C:\x", &[r"C:\".to_owned()]), r"C:\x");
    }

    /// Every line goes into the file through one place, which writes a user's folder as `~`.
    #[test]
    fn every_line_is_written_with_a_users_folder_as_a_tilde() {
        written();
        instance_line(3, "the sample /Users/ada/Music/kick.wav could not be loaded");
        editor_line(4, r"page error: C:\Users\Ada\riff.rb");
        assert_eq!(written(), ["[3] the sample ~/Music/kick.wav could not be loaded", r"[4] page error: ~\riff.rb"]);
    }

    /// The folders written as `~` include the user's own home folder, and the one a sandboxed host gives the plugin.
    #[test]
    fn the_home_folders_are_the_accounts_and_the_one_the_host_gives() {
        let homes = homes();
        let account = crate::home_folder().expect("a home folder").to_string_lossy().into_owned();
        assert!(homes.contains(&account), "{homes:?}");
        if let Some(given) = std::env::var_os("HOME") {
            assert!(homes.contains(&given.to_string_lossy().into_owned()), "{homes:?}");
        }
        assert!(homes.windows(2).all(|w| w[0].len() <= w[1].len()), "shortest first: {homes:?}");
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
    fn the_first_line_names_the_build_the_format_the_host_and_the_process() {
        let version = env!("CARGO_PKG_VERSION");
        assert_eq!(first_line("VST3", "Live", 36487, 0), format!("Sonic Pi plugin-v{version} (VST3) in Live (pid 36487), from 1970-01-01 00:00:00Z"));
        assert_eq!(first_line("", "Live", 1, 0), format!("Sonic Pi plugin-v{version} in Live (pid 1), from 1970-01-01 00:00:00Z"));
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
