// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//! Sonic Pi as a plugin (a VST3, and on macOS an Audio Unit): the editor, which is Sonic Pi's web GUI in a web
//! view inside the host's window, talking to its own instance (instance.rs).
#![cfg(any(target_os = "macos", windows))]

use std::borrow::Cow;
use std::cell::{Cell, RefCell};
use std::ffi::{CStr, CString, OsStr, c_char, c_int, c_uint, c_void};
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::path::{Path, PathBuf};
use std::ptr::{self, NonNull};
use std::rc::Rc;
use std::sync::atomic::{AtomicPtr, AtomicU32, Ordering};
use std::sync::{Arc, Mutex};

#[cfg(target_os = "macos")]
use raw_window_handle::AppKitWindowHandle;
#[cfg(windows)]
use raw_window_handle::Win32WindowHandle;
use raw_window_handle::{HandleError, HasWindowHandle, RawWindowHandle, WindowHandle};
use wry::http::{Request, Response};
use sonic_pi_lockdown as lockdown;
use wry::{Rect, WebView, WebViewBuilder};
#[cfg(windows)]
use wry::WebViewExtWindows;

// The engine. rustc links a crate's archives only when the crate is named here: clockwork_sys holds the C++
// (Clockwork's sandboxed library and the engine module), and the C++ calls the other two crates, which decode
// sound files and read game controllers natively, and the crate that turns a MIDI send into its bytes.
use clockwork_audio_decode as _;
use clockwork_gamepad as _;
use clockwork_midi_wire as _;
use clockwork_sys as _;

mod filelog;
pub mod instance;
pub mod licence;
#[cfg(sp_midi_outlets)]
pub mod outlet;
#[cfg(sp_midi_outlets)]
mod outlet_view;
mod page_files;

/// The page's storage has the armed buffers under instance::ARMED_KEY, as `len` bytes of JSON at `json` (none: null
/// or 0): the instance takes them, in place of any it had. The plugin's shell calls this when it has an instance,
/// when a host hands it a project's state, and whenever the page writes the key, so the buffers follow the host's
/// transport with no editor open.
///
/// # Safety
/// `instance` is a live instance; `json` is `len` readable bytes, or null with `len` 0.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn sp_armed_from_store(instance: *mut instance::RawInstance, json: *const u8, len: usize) {
    if instance.is_null() {
        return;
    }
    // SAFETY: `len` bytes, as the caller says.
    let text = if json.is_null() || len == 0 { "" } else { std::str::from_utf8(unsafe { std::slice::from_raw_parts(json, len) }).unwrap_or("") };
    // unlicensed, nothing is armed: the host's transport starts no code
    let armed = if licence::licensed() { instance::armed_from_json(text) } else { Vec::new() };
    instance::set_armed(instance, &armed);
}

use instance::RawInstance;

unsafe extern "C" {
    fn sp_get_plugin_factory() -> *mut c_void;
    #[cfg(target_os = "macos")]
    fn sp_au_factory(description: *const c_void) -> *mut c_void;
    fn sp_monitor_install(host_view: *mut c_void, editor: *mut c_void) -> *mut c_void;
    fn sp_monitor_host_keys(monitor: *mut c_void, chords: *const c_char);
    fn sp_monitor_stop_keys(monitor: *mut c_void, chords: *const c_char);
    fn sp_monitor_take_key(monitor: *mut c_void, down: c_int) -> c_int;
    fn sp_monitor_remove(monitor: *mut c_void);
    fn sp_monitor_full_screen(monitor: *mut c_void, on: c_int) -> c_int;
    fn sp_monitor_is_full_screen(monitor: *mut c_void) -> c_int;
    fn sp_own_path() -> *const c_char;
    // The notice in place of the page when the page can't be shown (mac.mm, win.cpp): `text`, and if `file` isn't
    // null, a button labelled `button` that shows `file` in the system's file browser. Null if it couldn't be made.
    fn sp_notice_show(parent: *mut c_void, width: c_uint, height: c_uint, text: *const c_char, button: *const c_char, file: *const c_char) -> *mut c_void;
    fn sp_notice_resize(notice: *mut c_void, width: c_uint, height: c_uint);
    fn sp_notice_close(notice: *mut c_void);
    // The system's Save dialog, suggesting `name`, and its Open dialog, for files whose extension is one of `kinds`
    // (one to a line; none: any file), over the window the page of `monitor`'s editor is in (mac.mm, win.cpp).
    // `chosen` is called once, with `context`, when the dialog closes: with the path picked, in UTF-8 on Windows, or
    // with null when it was cancelled.
    fn sp_save_dialog(monitor: *mut c_void, name: *const c_char, chosen: unsafe extern "C" fn(*mut c_void, *const c_char), context: *mut c_void);
    fn sp_open_dialog(monitor: *mut c_void, kinds: *const c_char, chosen: unsafe extern "C" fn(*mut c_void, *const c_char), context: *mut c_void);
    fn sp_home_folder() -> *const c_char;
    fn sp_instance_run_as(instance: *mut RawInstance, code: *const c_char, group: c_int, label: *const c_char);
    fn sp_instance_stop(instance: *mut RawInstance, midi_all_notes_off: c_int);
    fn sp_instance_time_warp(instance: *mut RawInstance, ms: f64);
    fn sp_instance_volume(instance: *mut RawInstance, volume: f64);
    fn sp_instance_drive(instance: *mut RawInstance, gain: f64);
    fn sp_instance_stop_run(instance: *mut RawInstance, job: c_int, fade: f64);
    fn sp_instance_stop_group(instance: *mut RawInstance, group: c_int, fade: f64);
    fn sp_instance_group_under(instance: *mut RawInstance, group: c_int, parent: c_int);
    fn sp_instance_listen(instance: *mut RawInstance, listener: Option<instance::Listener>, ctx: *mut c_void);
    fn sp_instance_earlier(instance: *mut RawInstance);
    fn sp_instance_number(instance: *const RawInstance) -> c_uint;
    // The page's storage, kept by the plugin with its state (plugin.cpp): `host` is the plugin the editor belongs to.
    fn sp_host_store_put(host: *mut c_void, key: *const u8, key_len: usize, value: *const u8, value_len: usize, remove: c_int);
    fn sp_host_store_clear(host: *mut c_void);
    fn sp_host_resize_start(host: *mut c_void);
    fn sp_host_resize_by(host: *mut c_void, dx: c_int, dy: c_int);
    fn sp_host_store_each(host: *mut c_void, each: unsafe extern "C" fn(*mut c_void, *const u8, usize, *const u8, usize), ctx: *mut c_void);
    // The page's zoom in percent, kept with the state as the editor's size is.
    fn sp_host_zoom(host: *mut c_void) -> c_int;
    fn sp_host_format(host: *mut c_void) -> *const c_char;
    fn sp_host_keep_zoom(host: *mut c_void, percent: c_int);
    // The address the page was last at, kept while the plugin lives and not in its state: `take` is handed its bytes.
    fn sp_host_place(host: *mut c_void, take: unsafe extern "C" fn(*mut c_void, *const u8, usize), ctx: *mut c_void);
    fn sp_host_keep_place(host: *mut c_void, place: *const u8, length: usize);
}

/// The longest label a run is given, in bytes (a card's place, key and scope slot as JSON): a longer one is dropped.
const MAX_LABEL: usize = 256;

/// Whether `place` is an address the page may be put back at: a file of the page's by its name, with or without an
/// anchor, and nothing else (the page's place.js reads it the same way, and knows which files are its own).
fn is_place(place: &str) -> bool {
    let (file, anchor) = place.split_once('#').map_or((place, None), |(f, a)| (f, Some(a)));
    let word = |s: &str, more: &str| !s.is_empty() && s.chars().all(|c| c.is_ascii_alphanumeric() || more.contains(c));
    place.len() <= MAX_LABEL && file.strip_suffix(".html").is_some_and(|name| word(name, "-_")) && anchor.is_none_or(|a| word(a, "-_."))
}

/// The address the page was last at, as JSON for its init script: a string, or null when none is kept.
fn place_json(host: *mut c_void) -> String {
    unsafe extern "C" fn take(ctx: *mut c_void, place: *const u8, length: usize) {
        // SAFETY: the string below, and the plugin's bytes for the length of the call.
        let kept = unsafe { &mut *ctx.cast::<String>() };
        *kept = String::from_utf8_lossy(if length == 0 { &[] } else { unsafe { std::slice::from_raw_parts(place, length) } }).into_owned();
    }
    let mut kept = String::new();
    if !host.is_null() {
        // SAFETY: a live plugin (it holds the editor), on the main thread.
        unsafe { sp_host_place(host, take, (&mut kept as *mut String).cast()) };
    }
    if is_place(&kept) { serde_json::Value::String(kept).to_string() } else { "null".into() }
}

/// The interface's sizes, a browser's (WebKit's): Cmd-= and Cmd-- step through them, Cmd-0 is 100.
const ZOOMS: [c_int; 11] = [50, 75, 85, 100, 115, 125, 150, 175, 200, 250, 300];

/// How long after sp_editor_stop a "stop" message from the page counts as the same key press.
const KEY_STOP_WINDOW: std::time::Duration = std::time::Duration::from_secs(1);

/// Returns true if a "stop" message from the page arrives within KEY_STOP_WINDOW of sp_editor_stop stopping the
/// instance for the same Stop key. The instance is already stopped, so the message is not acted on again (a second
/// stop would send MIDI All Notes Off twice).
fn page_stop_repeats_key_stop(key_stop_at: Option<std::time::Instant>, now: std::time::Instant) -> bool {
    key_stop_at.is_some_and(|at| now.duration_since(at) < KEY_STOP_WINDOW)
}

/// The size `step` from `now`: 1 larger, -1 smaller, 0 as it was.
fn zoom_after(now: c_int, step: c_int) -> c_int {
    match step {
        0 => 100,
        s if s > 0 => ZOOMS.iter().copied().find(|&z| z > now).unwrap_or(ZOOMS[ZOOMS.len() - 1]),
        _ => ZOOMS.iter().rev().copied().find(|&z| z < now).unwrap_or(ZOOMS[0]),
    }
}

/// The paths of files a person dropped on the page, for the names the page has (bridge.js droppedPaths): for each
/// name, the first path in the drop with that file name that hasn't been given already, or "" when there is none.
fn paths_named(names: &[&str], drop: &[PathBuf]) -> Vec<String> {
    let mut given = vec![false; drop.len()];
    names
        .iter()
        .map(|name| {
            let Some(i) = (0..drop.len()).find(|&i| !given[i] && drop[i].file_name() == Some(OsStr::new(name))) else {
                return String::new();
            };
            given[i] = true;
            drop[i].to_str().unwrap_or("").to_owned()
        })
        .collect()
}

/// A path as the page is told it: a folder's ends in a slash, which is how the page knows it for one (drop.js). One
/// slash, after the folder's name, however its path ended: Windows may give one that ends in a backslash already. A
/// drive keeps the backslash that makes it one ("C:\/", which drop.js writes as "C:/").
fn told(path: &Path) -> String {
    if path.as_os_str().is_empty() || !path.is_dir() {
        return path.to_str().unwrap_or("").to_owned();
    }
    // its parts put together again: as it was, without a separator after the last of them
    let said = path.components().collect::<PathBuf>().to_str().unwrap_or("").to_owned();
    if said.is_empty() || said.ends_with('/') { said } else { said + "/" }
}

/// Whether a message from the page asks the plugin anything (page_message). One doesn't: on Windows the page hands
/// over the files dropped on it beside a message of their own (bridge.js droppedPaths), which says nothing more. The
/// files are taken where WebView2 gives them (attach, lockdown's dropped.rs); wry gives the IPC handler the message.
fn asks(body: &str) -> bool {
    #[cfg(windows)]
    if body == lockdown::FILES_MESSAGE {
        return false;
    }
    let _ = body;
    true
}

/// Tells the page what files are being dragged over it (bridge.js dragIs): their paths, or none once they have left
/// or been dropped.
#[cfg(target_os = "macos")]
fn dragging(mailbox: &Mailbox, paths: Option<&[PathBuf]>) {
    let editor = mailbox.editor.load(Ordering::Acquire);
    if editor.is_null() {
        return;
    }
    let said = match paths {
        Some(paths) => serde_json::to_string(&paths.iter().map(|p| told(p)).collect::<Vec<_>>()).unwrap_or_else(|_| "null".into()),
        None => "null".into(),
    };
    // SAFETY: set and cleared on this thread, while the editor lives.
    let _ = unsafe { &(*editor).webview }.evaluate_script(&format!("window.__sonicPiPlugin&&__sonicPiPlugin.dragIs({said})"));
}

/// The plugin's format as the page names it ("VST", "AU"), from the shell that made the plugin (plugin.h).
fn format_name(plugin: *mut c_void) -> String {
    if plugin.is_null() {
        return "VST".into();
    }
    // SAFETY: a plugin's format is a literal's text, for as long as the binary is loaded.
    unsafe { CStr::from_ptr(sp_host_format(plugin)) }.to_string_lossy().into_owned()
}

/// The page's storage as the plugin keeps it, as a JSON object of strings: the editor's seed (bridge.js).
fn store_json(host: *mut c_void) -> String {
    unsafe extern "C" fn each(ctx: *mut c_void, key: *const u8, key_len: usize, value: *const u8, value_len: usize) {
        // SAFETY: the map below, and the plugin's bytes for the length of the call.
        let map = unsafe { &mut *ctx.cast::<serde_json::Map<String, serde_json::Value>>() };
        let text = |p: *const u8, n: usize| String::from_utf8_lossy(if n == 0 { &[] } else { unsafe { std::slice::from_raw_parts(p, n) } }).into_owned();
        map.insert(text(key, key_len), serde_json::Value::String(text(value, value_len)));
    }
    let mut map = serde_json::Map::new();
    if !host.is_null() {
        // SAFETY: a live plugin (it holds the editor), on the main thread.
        unsafe { sp_host_store_each(host, each, (&mut map as *mut serde_json::Map<String, serde_json::Value>).cast()) };
    }
    serde_json::Value::Object(map).to_string()
}

/// What the plugin tells the page itself, beside what the instance says (instance.h's kinds start at 1).
const SAYS_HELLO: u32 = 0;

static NEXT_ID: AtomicU32 = AtomicU32::new(1);

/// What a shell holds for its editor (sp_view_attach): the page, or, when the page can't be shown, a notice in its
/// place saying why, with a button that shows the log. Either way the host gets a view and the shell's calls work,
/// so the host never shows an empty window.
enum View {
    Page(*mut Editor),
    Notice(*mut c_void),
}

/// One open editor. Lives on the host's main thread.
struct Editor {
    id: u32,
    webview: WebView,
    instance: *mut RawInstance,
    plugin: *mut c_void,
    mailbox: Arc<Mailbox>,
    monitor: *mut c_void,
    zoom: Cell<c_int>,
    /// The page's "Send All Notes Off on Stop" setting, from its last "stopKeys" message. Used by sp_editor_stop.
    stop_notes_off: Cell<bool>,
    /// When sp_editor_stop last stopped the instance for a Stop key. The page receives the same key and sends a "stop"
    /// message, which page_message skips (page_stop_repeats_key_stop).
    key_stop_at: Cell<Option<std::time::Instant>>,
}

/// The path the page fetches its instance's messages from (bridge.js pump). serve() returns pending_frames() for it.
const MESSAGES_PATH: &str = "__plugin/messages";
/// Message kinds where the page only needs the newest one. A newer message replaces a queued older one.
const LATEST_ONLY: [u32; 3] = [instance::SAYS_TABLE, instance::SAYS_CLOCK, instance::SAYS_TEMPO];
/// The most messages queued for a page that is not fetching them. Over this, the oldest records are dropped.
const PENDING_LIMIT: usize = 20_000;

/// The instance's messages that the page has not fetched yet (pending_frames).
#[derive(Default)]
struct Pending {
    queue: Vec<(u32, Vec<u8>)>,
    /// For each LATEST_ONLY kind, the index in `queue` of its queued message, if there is one.
    latest: [Option<usize>; 3],
    /// How many messages push() has dropped since take() was last called.
    dropped: u64,
}

impl Pending {
    /// Queues a message. A LATEST_ONLY kind replaces its queued message in place. When the queue is over PENDING_LIMIT
    /// it drops the oldest half of the SAYS_RECORD messages (flashes, cues, log records), and after that the oldest
    /// messages of any kind, so a page that has stopped fetching cannot make the plugin's memory grow without end.
    fn push(&mut self, kind: u32, bytes: Vec<u8>) {
        if let Some(slot) = LATEST_ONLY.iter().position(|&k| k == kind) {
            if let Some(at) = self.latest[slot] {
                self.queue[at].1 = bytes;
                return;
            }
            self.latest[slot] = Some(self.queue.len());
        }
        self.queue.push((kind, bytes));
        if self.queue.len() <= PENDING_LIMIT {
            return;
        }
        let before = self.queue.len();
        let mut records = self.queue.iter().filter(|(k, _)| *k == instance::SAYS_RECORD).count() / 2;
        self.queue.retain(|(k, _)| {
            let drop = *k == instance::SAYS_RECORD && records > 0;
            records -= usize::from(drop);
            !drop
        });
        if self.queue.len() > PENDING_LIMIT {
            let over = self.queue.len() - PENDING_LIMIT;
            self.queue.drain(..over);
        }
        self.dropped += (before - self.queue.len()) as u64;
        for (slot, kind) in LATEST_ONLY.iter().enumerate() {
            self.latest[slot] = self.queue.iter().position(|(k, _)| k == kind);
        }
    }

    /// Returns every queued message and the number dropped since the last call, and empties the queue.
    fn take(&mut self) -> (Vec<(u32, Vec<u8>)>, u64) {
        self.latest = [None; 3];
        (std::mem::take(&mut self.queue), std::mem::take(&mut self.dropped))
    }
}

/// Encodes messages as the body bridge.js reads: for each, [kind u32][length u32][bytes], little-endian.
fn frames(messages: &[(u32, Vec<u8>)]) -> Vec<u8> {
    let mut out = Vec::with_capacity(messages.iter().map(|(_, b)| 8 + b.len()).sum());
    for (kind, bytes) in messages {
        out.extend_from_slice(&kind.to_le_bytes());
        out.extend_from_slice(&(bytes.len() as u32).to_le_bytes());
        out.extend_from_slice(bytes);
    }
    out
}

/// One editor's queue of messages from its instance. `heard` fills it on the instance's threads. The page empties
/// it by fetching /__plugin/messages (pending_frames), on the main thread.
struct Mailbox {
    pending: Mutex<Pending>,
    editor: AtomicPtr<Editor>,
}

/// The view the host handed us, as the window handle wry asks for.
struct HostView(NonNull<c_void>);

impl HasWindowHandle for HostView {
    fn window_handle(&self) -> Result<WindowHandle<'_>, HandleError> {
        #[cfg(target_os = "macos")]
        let raw = RawWindowHandle::AppKit(AppKitWindowHandle::new(self.0));
        // The host's HWND, which is never 0 (NonNull).
        #[cfg(windows)]
        let raw = RawWindowHandle::Win32(Win32WindowHandle::new(
            std::num::NonZeroIsize::new(self.0.as_ptr() as isize).ok_or(HandleError::Unavailable)?,
        ));
        // The host keeps the view alive between attached() and removed().
        Ok(unsafe { WindowHandle::borrow_raw(raw) })
    }
}

/// WebView2's folder (its cache, its settings): the user's, as a DAW's own folder may not be written to, which is
/// where WebView2 would otherwise put it. None on macOS, where WebKit keeps its own. The lockdown starts WebView2's
/// browser with its own arguments and the plugin's scheme (lockdown/src/win.rs). If a browser is already running on
/// this folder with different ones, for another version of the plugin open in another DAW, WebView2 refuses to create
/// the web view: the editor doesn't open until that DAW quits, and the log has the error (attach failed). A plugin
/// before 1.1.2 used `Sonic Pi\Plugin\WebView2`, so it never shares a browser with this one; that folder is left there.
fn webview2_folder() -> Option<PathBuf> {
    let local = std::env::var_os("LOCALAPPDATA").map(PathBuf::from);
    webview2_folder_in(std::env::consts::OS, local.as_deref())
}

/// WebView2's folder on `os` (std::env::consts::OS), given the user's local application data.
fn webview2_folder_in(os: &str, local: Option<&Path>) -> Option<PathBuf> {
    if os != "windows" {
        return None;
    }
    Some(local?.join(sonic_pi_licence::keeper::FOLDER).join("WebView2"))
}

/// A line for the plugin's file log (filelog.rs): editor `id`'s, or the plugin's own for 0.
fn log(id: u32, line: &str) {
    if id == 0 { filelog::instance_line(0, line) } else { filelog::editor_line(id, line) }
}

/// Shows the system's Save or Open dialog for the page (lockdown::create's `ask`), over the window the page of
/// `mailbox`'s editor is in, and picks `picked` when the dialog closes: the path picked, or None when it was cancelled.
/// With no editor nothing is shown, and `picked` is dropped, which the lockdown takes as a dialog cancelled.
fn show_dialog(mailbox: &Mailbox, dialog: lockdown::Dialog<'_>, picked: lockdown::Picked) {
    unsafe extern "C" fn chosen(context: *mut c_void, path: *const c_char) {
        fence((), || {
            // SAFETY: `context` is the Picked show_dialog boxed, given back here once.
            let picked = unsafe { Box::from_raw(context.cast::<lockdown::Picked>()) };
            // SAFETY: `path` is null or the dialog's C string, alive for the call.
            let path = (!path.is_null()).then(|| unsafe { CStr::from_ptr(path) });
            #[cfg(target_os = "macos")]
            let path = path.map(|path| PathBuf::from(<OsStr as std::os::unix::ffi::OsStrExt>::from_bytes(path.to_bytes())));
            #[cfg(windows)]
            let path = path.map(|path| PathBuf::from(path.to_string_lossy().into_owned()));
            picked.pick(path);
        })
    }
    let editor = mailbox.editor.load(Ordering::Acquire);
    let text = match dialog {
        lockdown::Dialog::Save { name } => name.replace('\0', ""),
        lockdown::Dialog::Open { kinds } => kinds.join("\n"),
    };
    let (false, Ok(text)) = (editor.is_null(), CString::new(text)) else { return };
    let context = Box::into_raw(Box::new(picked)).cast::<c_void>();
    // SAFETY: on the editor's thread, where the lockdown asks, while the editor lives; the dialog calls `chosen` once.
    unsafe {
        let monitor = (*editor).monitor;
        match dialog {
            lockdown::Dialog::Save { .. } => sp_save_dialog(monitor, text.as_ptr(), chosen, context),
            lockdown::Dialog::Open { .. } => sp_open_dialog(monitor, text.as_ptr(), chosen, context),
        }
    }
}

/// No panic may unwind into the host.
fn fence<T>(fallback: T, body: impl FnOnce() -> T) -> T {
    catch_unwind(AssertUnwindSafe(body)).unwrap_or_else(|_| {
        log(0, "panic stopped at the plugin boundary");
        fallback
    })
}

/// The editor's size as VST3 gives it: points on macOS, pixels on Windows (a host there sizes a view in its
/// window's pixels).
fn bounds(width: u32, height: u32) -> Rect {
    #[cfg(target_os = "macos")]
    use wry::dpi::{LogicalPosition as Position, LogicalSize as Size};
    #[cfg(windows)]
    use wry::dpi::{PhysicalPosition as Position, PhysicalSize as Size};
    Rect {
        position: Position::new(0, 0).into(),
        size: Size::new(width, height).into(),
    }
}

/// The user's home folder from files::home, the folder `~` expands to in a program. Returns None when files::home
/// returns an empty string.
pub(crate) fn home_folder() -> Option<PathBuf> {
    // SAFETY: sp_home_folder returns a static string that lives as long as the process.
    let home = unsafe { CStr::from_ptr(sp_home_folder()) }.to_str().ok()?;
    (!home.is_empty()).then(|| PathBuf::from(home))
}

/// The page's folder, `<bundle>/Contents/Resources/page`, found from this binary's own path.
fn page_root() -> Result<PathBuf, String> {
    let own = unsafe { CStr::from_ptr(sp_own_path()) }.to_str().map_err(|_| "cannot find the plugin's own folder")?;
    page_in(Path::new(own))
}

/// The page's folder in the bundle whose binary is at `own`, if the page is there: a bundle copied in part, or whose
/// page an antivirus took away, would otherwise show the host an empty window.
fn page_in(own: &Path) -> Result<PathBuf, String> {
    let contents = own.parent().and_then(Path::parent).ok_or("cannot find the plugin's own folder")?;
    let root = contents.join("Resources").join("page");
    if root.join("code.html").is_file() {
        Ok(root)
    } else {
        Err(format!("the interface's files are missing from {}", contents.parent().unwrap_or(contents).display()))
    }
}

/// The first line of the notice in place of the page, when the page can't be shown.
const SORRY: &str = "Sorry - Sonic Pi is having issues loading its interface.";

/// The notice's text: SORRY, then why the page can't be shown, as attach() said it.
fn notice_text(why: &str) -> String {
    let mut chars = why.chars();
    let Some(first) = chars.next() else { return SORRY.to_owned() };
    let stop = if why.ends_with(['.', '!', '?']) { "" } else { "." };
    format!("{SORRY}\n{}{}{stop}", first.to_uppercase(), chars.as_str())
}

fn mime(path: &Path) -> &'static str {
    match path.extension().and_then(|e| e.to_str()).unwrap_or("") {
        "html" => "text/html",
        "js" | "mjs" => "text/javascript",
        "css" => "text/css",
        "json" | "webmanifest" => "application/json",
        "wasm" => "application/wasm",
        "svg" => "image/svg+xml",
        "png" => "image/png",
        "jpg" | "jpeg" => "image/jpeg",
        "woff2" => "font/woff2",
        "woff" => "font/woff",
        "ttf" => "font/ttf",
        _ => "application/octet-stream",
    }
}

/// A copy of the instance's engine, as the page's Clockwork asks for one (copy.js: `parts`, and `wants` three numbers
/// a window): `/__engine/copy?parts=3&wants=1,4,1200,2,0,2048`. None for a question that is not one, or no engine.
fn engine_copy(instance: *mut RawInstance, query: &str) -> Option<Vec<u8>> {
    if instance.is_null() {
        return None;
    }
    let mut parts = 0u32;
    let mut wants = Vec::new();
    for pair in query.split('&') {
        match pair.split_once('=') {
            Some(("parts", v)) => parts = v.parse().ok()?,
            Some(("wants", v)) if !v.is_empty() => {
                for w in v.split(',') {
                    wants.push(w.parse::<u32>().ok()?);
                }
            }
            _ => {}
        }
    }
    if wants.len() % 3 != 0 || wants.len() > 3 * 256 {
        return None;
    }
    // SAFETY: a live instance, which the processor owns and which outlives this editor; on the main thread, where
    // the page's every request is answered, so one at a time.
    unsafe { instance::copy_of(instance, parts, &wants) }
}

/// A file from the bundle, a copy of the engine (engine_copy), or the instance's queued messages (pending_frames). Only
/// plain relative paths are served (page_files).
fn serve(root: &Path, id: u32, instance: *mut RawInstance, mailbox: &Mailbox, request: Request<Vec<u8>>) -> Response<Cow<'static, [u8]>> {
    let relative = page_files::asked(request.uri().path());
    let found = if relative == "__engine/copy" {
        engine_copy(instance, request.uri().query().unwrap_or(""))
    } else if relative == MESSAGES_PATH {
        Some(pending_frames(mailbox, id))
    } else {
        page_files::read(root, &relative)
    };

    // The CSP blocks every load from outside the bundle, and bridge.js logs each one it blocks. It's one of the
    // defences in lockdown.
    let response = Response::builder()
        .header("Cross-Origin-Opener-Policy", "same-origin")
        .header("Cross-Origin-Embedder-Policy", "require-corp")
        .header("Content-Security-Policy", lockdown::CSP);
    match found {
        Some(bytes) => response
            .status(200)
            .header("Content-Type", mime(Path::new(&relative)))
            .body(Cow::Owned(bytes))
            .unwrap(),
        None => {
            log(id, &format!("404 /{relative}"));
            response.status(404).body(Cow::Owned(Vec::new())).unwrap()
        }
    }
}

/// Queues a message for the page. With no editor open there is no page to fetch it, so the message is discarded.
/// A page that loads later sends "earlier", and sp_instance_earlier then sends the log lines and thread table again.
fn post(mailbox: &Arc<Mailbox>, kind: u32, bytes: Vec<u8>) {
    if mailbox.editor.load(Ordering::Acquire).is_null() {
        return;
    }
    mailbox.pending.lock().unwrap().push(kind, bytes);
}

/// Returns the response body for the page's GET /__plugin/messages (bridge.js pump): every message queued since the
/// last request, encoded by frames(). Logs each SAYS_RUN message and the number of messages that push() dropped.
fn pending_frames(mailbox: &Mailbox, id: u32) -> Vec<u8> {
    let (messages, dropped) = mailbox.pending.lock().unwrap().take();
    if dropped > 0 {
        log(id, &format!("page: {dropped} messages dropped, the page was not fetching them"));
    }
    for (kind, bytes) in &messages {
        if *kind == instance::SAYS_RUN && bytes.len() == 4 {
            log(id, &format!("instance: run {} started", i32::from_le_bytes([bytes[0], bytes[1], bytes[2], bytes[3]])));
        }
    }
    frames(&messages)
}

/// The callback attach() passes to sp_instance_listen. The instance calls it on its threads with each message, and
/// it queues the message for the page (post).
unsafe extern "C" fn heard(ctx: *mut c_void, kind: u32, bytes: *const u8, size: u32) {
    fence((), || {
        // SAFETY: the editor's mailbox, whose count the listening holds (attach); the instance stops calling
        // before detach gives it back.
        let mailbox = std::mem::ManuallyDrop::new(unsafe { Arc::from_raw(ctx.cast::<Mailbox>()) });
        // SAFETY: `size` bytes, for the call.
        let bytes = if size == 0 { Vec::new() } else { unsafe { std::slice::from_raw_parts(bytes, size as usize) }.to_vec() };
        post(&mailbox, kind, bytes);
    })
}

/// What the log says of a message from the page that the plugin doesn't act on: its kind, or its length if it isn't
/// JSON. It is given nothing else of the message, which can hold the user's code.
fn not_taken(kind: Option<&str>, length: usize) -> String {
    match kind {
        Some(kind) => format!("page asked for {kind} with no instance"),
        None => format!("page sent {length} bytes that are not JSON"),
    }
}

/// What the page asked of its instance.
fn page_message(id: u32, instance: *mut RawInstance, host: *mut c_void, mailbox: &Arc<Mailbox>, last_drop: &RefCell<Vec<PathBuf>>, body: &str) {
    let Ok(m) = serde_json::from_str::<serde_json::Value>(body) else {
        log(id, &not_taken(None, body.len()));
        return;
    };
    let int = |k: &str| m[k].as_i64().unwrap_or(0) as c_int;
    let num = |k: &str| m[k].as_f64().unwrap_or(0.0);
    match m["t"].as_str().unwrap_or("") {
        "hello" => {
            let hello = if instance.is_null() {
                r#"{"ready":false,"why":"the host has not started the plugin's audio yet"}"#
            } else {
                r#"{"ready":true}"#
            };
            post(mailbox, SAYS_HELLO, hello.as_bytes().to_vec());
        }
        "page-error" => log(id, &format!("page error: {}", m["text"].as_str().unwrap_or(""))),
        // the licence: how the plugin stands, asked for as the page opens; and a licence a person entered, with how
        // the plugin stands after it. The page's storage has the armed buffers, which a newly licensed plugin takes.
        "licence" => {
            let standing = licence::standing();
            if !standing.licensed() {
                let (found, behaviour) = licence::copied();
                log(id, &format!("unlicensed; the clipboard: {} (the system's word on reading it: {behaviour})", if found.is_some() { "holds a licence" } else { "no licence read" }));
            }
            post(mailbox, instance::SAYS_LICENCE, licence::said(&standing).into_bytes());
        }
        "licenceEnter" | "licenceUseCopied" => {
            let standing = if m["t"] == "licenceUseCopied" { licence::enter_copied() } else { licence::enter(m["text"].as_str().unwrap_or("")) };
            log(id, &format!("a licence was entered: {}", if standing.licensed() { "taken" } else { "refused" }));
            post(mailbox, instance::SAYS_LICENCE, licence::said(&standing).into_bytes());
        }
        // an editor that has just opened: what its instance said before it, its log's lines and the threads running
        "earlier" if !instance.is_null() => unsafe { sp_instance_earlier(instance) },
        // Stop's keys and the page's "Send All Notes Off on Stop" setting (main.js sendStopKeys). mac.mm calls
        // sp_editor_stop when one of the keys is pressed.
        "stopKeys" => {
            let editor = mailbox.editor.load(Ordering::Acquire);
            let keys: Vec<&str> = m["keys"].as_array().map(|a| a.iter().filter_map(|k| k.as_str()).collect()).unwrap_or_default();
            if let (false, Ok(list)) = (editor.is_null(), CString::new(keys.join("\n"))) {
                // SAFETY: set and cleared on this thread, while the editor lives.
                unsafe {
                    (*editor).stop_notes_off.set(m["midiAllNotesOff"].as_bool().unwrap_or(true));
                    sp_monitor_stop_keys((*editor).monitor, list.as_ptr());
                }
            }
        }
        // the keys the host keeps (shortcuts.js), which the page is never to see
        "hostKeys" => {
            let editor = mailbox.editor.load(Ordering::Acquire);
            let keys: Vec<&str> = m["keys"].as_array().map(|a| a.iter().filter_map(|k| k.as_str()).collect()).unwrap_or_default();
            if let (false, Ok(list)) = (editor.is_null(), CString::new(keys.join("\n"))) {
                // SAFETY: set and cleared on this thread, while the editor lives.
                unsafe { sp_monitor_host_keys((*editor).monitor, list.as_ptr()) };
            }
        }
        // the page full screen, in a window of the plugin's own, or back in the host's (mac.mm, win.cpp); the page
        // is told what came of it (sp_editor_full_screen)
        "fullScreen" => {
            let editor = mailbox.editor.load(Ordering::Acquire);
            if !editor.is_null() {
                // SAFETY: set and cleared on this thread, while the editor lives.
                unsafe { sp_monitor_full_screen((*editor).monitor, c_int::from(m["on"].as_bool() == Some(true))) };
            }
        }
        // the paths of the files just dropped on the page, for the names it has (bridge.js droppedPaths): given once,
        // for that drop only, so the page learns no path but those of files the person dropped on it
        "droppedPaths" => {
            let names: Vec<&str> = m["names"].as_array().map(|a| a.iter().map(|n| n.as_str().unwrap_or("")).collect()).unwrap_or_default();
            let drop = std::mem::take(&mut *last_drop.borrow_mut());
            let paths: Vec<String> = paths_named(&names, &drop).iter().map(|p| told(Path::new(p))).collect();
            log(id, &format!("{} file(s) dropped on the page: {} given their path", names.len(), paths.iter().filter(|p| !p.is_empty()).count()));
            let editor = mailbox.editor.load(Ordering::Acquire);
            if !editor.is_null() {
                let script = format!(
                    "window.__sonicPiPlugin&&__sonicPiPlugin.droppedPathsFound({},{})",
                    m["id"].as_u64().unwrap_or(0),
                    serde_json::to_string(&paths).unwrap_or_else(|_| "[]".into())
                );
                // SAFETY: set and cleared on this thread, while the editor lives.
                if let Err(error) = unsafe { &(*editor).webview }.evaluate_script(&script) {
                    log(id, &format!("could not give the page the dropped files' paths: {error}"));
                }
            }
        }
        // the page's resize grip (plugin-grip.js): a drag begins, and how far the pointer has gone since
        // SAFETY (each): a live plugin, on the main thread
        "resizeStart" if !host.is_null() => unsafe { sp_host_resize_start(host) },
        "resizeBy" if !host.is_null() => unsafe { sp_host_resize_by(host, num("dx").round() as c_int, num("dy").round() as c_int) },
        // a write to the page's storage, kept by the plugin (bridge.js)
        "store" if !host.is_null() => {
            if m["clear"].as_bool() == Some(true) {
                // SAFETY (each): a live plugin, on the main thread
                unsafe { sp_host_store_clear(host) };
            } else if let Some(key) = m["key"].as_str() {
                let value = m["value"].as_str();
                let v = value.unwrap_or("");
                unsafe { sp_host_store_put(host, key.as_ptr(), key.len(), v.as_ptr(), v.len(), c_int::from(value.is_none())) };
            }
        }
        // the address the page is at now (place.js), for the page the next window makes to be put back at
        "place" if !host.is_null() => {
            if let Some(place) = m["place"].as_str().filter(|p| is_place(p)) {
                // SAFETY: a live plugin, on the main thread; the bytes are copied before the call returns.
                unsafe { sp_host_keep_place(host, place.as_ptr(), place.len()) };
            }
        }
        "clock" => {
            let ours = std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH).map(|d| d.as_secs_f64()).unwrap_or(0.0) + 2_208_988_800.0;
            log(id, &format!("page clock {:+.3} s from the plugin's; the page's wall clock {:+.3} s", num("page") - ours, num("wall") - ours));
        }
        _ if instance.is_null() => log(id, &not_taken(Some(m["t"].as_str().unwrap_or("?")), body.len())),
        // SAFETY (each below): a live instance, which the processor owns and which outlives this editor.
        "run" if !licence::licensed() => {
            log(id, "page asked to run code: refused, the plugin is not licensed");
            post(mailbox, instance::SAYS_LICENCE, licence::said(&licence::standing()).into_bytes());
        }
        "run" => {
            log(id, &format!("page runs code in group {}", int("group")));
            let code = std::ffi::CString::new(m["code"].as_str().unwrap_or("").replace('\0', "")).unwrap_or_default();
            // whose the run is, as the page says it (a card's: ui/deck.js): kept by the instance for a page that opens later
            let label = std::ffi::CString::new(m["label"].as_str().filter(|l| l.len() <= MAX_LABEL).unwrap_or("").replace('\0', "")).unwrap_or_default();
            unsafe { sp_instance_run_as(instance, code.as_ptr(), int("group"), label.as_ptr()) };
        }
        "stop" => {
            // the page's "Send All Notes Off on Stop" setting; on if the message leaves it out
            let notes_off = m["midiAllNotesOff"].as_bool().unwrap_or(true);
            let editor = mailbox.editor.load(Ordering::Acquire);
            // SAFETY: set and cleared on this thread, while the editor lives.
            let key_stop_at = if editor.is_null() { None } else { unsafe { (*editor).key_stop_at.take() } };
            if page_stop_repeats_key_stop(key_stop_at, std::time::Instant::now()) {
                log(id, "page stops everything: already stopped for the Stop key");
            } else {
                log(id, &format!("page stops everything{}", if notes_off { ", MIDI All Notes Off" } else { "" }));
                unsafe { sp_instance_stop(instance, c_int::from(notes_off)) }
            }
        }
        "stopRun" => {
            log(id, &format!("page stops run {} over {} s", int("job"), num("fade")));
            unsafe { sp_instance_stop_run(instance, int("job"), num("fade")) }
        }
        "stopGroup" => {
            log(id, &format!("page stops group {} over {} s", int("group"), num("fade")));
            unsafe { sp_instance_stop_group(instance, int("group"), num("fade")) }
        }
        "timeWarp" => {
            log(id, &format!("page sets the global time warp to {} ms", num("ms")));
            unsafe { sp_instance_time_warp(instance, num("ms")) }
        }
        // Volume and Drive: not logged, as the warp is, since a drag sends one for every step
        "volume" => unsafe { sp_instance_volume(instance, num("volume")) },
        "drive" => unsafe { sp_instance_drive(instance, num("gain")) },
        "groupUnder" => unsafe { sp_instance_group_under(instance, int("group"), int("parent")) },
        // the test host's probe (probe.js) and anything else: kept in the log as it came
        _ => log(id, &format!("page {body}")),
    }
}

fn attach(parent: *mut c_void, width: u32, height: u32, instance: *mut RawInstance, plugin: *mut c_void) -> Result<*mut Editor, String> {
    let host = NonNull::new(parent).ok_or("the host gave no view")?;
    let root = page_root()?;
    let id = NEXT_ID.fetch_add(1, Ordering::Relaxed);
    let mailbox = Arc::new(Mailbox { pending: Mutex::new(Pending::default()), editor: AtomicPtr::new(ptr::null_mut()) });

    let for_page = mailbox.clone();
    let instance_addr = instance as usize;
    let plugin_addr = plugin as usize;
    let mut builder = WebViewBuilder::new()
        .with_bounds(bounds(width, height))
        // wry's default activates the whole application, which here is the DAW.
        .with_focused(false)
        .with_accept_first_mouse(true)
        // the page's storage as the plugin keeps it, before the bridge that serves it to the page
        .with_initialization_script(&format!("window.__sonicPiPluginSeed = {};", store_json(plugin)))
        // The plugin's version from Cargo.toml, shown in the page's About card (bridge.js: __sonicPiPlugin.version)
        .with_initialization_script(concat!("window.__sonicPiPluginVersion = \"", env!("CARGO_PKG_VERSION"), "\";"))
        // The address the last window's page was at, which this one goes back to (bridge.js: __sonicPiPlugin.place)
        .with_initialization_script(&format!("window.__sonicPiPluginPlace = {};", place_json(plugin)))
        // The plugin's format, shown beside the versions (bridge.js: __sonicPiPlugin.format)
        .with_initialization_script(&format!("window.__sonicPiPluginFormat = {};", serde_json::to_string(&format_name(plugin)).unwrap_or_default()))
        // The host's MIDI port by its name, for the page's preferences and its completion of port: (bridge.js)
        .with_initialization_script(&format!("window.__sonicPiPluginMidiPort = {};", serde_json::to_string(instance::midi_port()).unwrap_or_default()))
        // Full screen is the plugin's own to do (mac.mm, win.cpp), not the web view's
        .with_initialization_script("window.__sonicPiPluginFullScreen = true;")
        .with_initialization_script(include_str!("bridge.js"));
    // Escape leaves full screen when the page left it (a handler that takes it stops it, or prevents its default):
    // WebView2 hands back no key the page left, as WebKit does (mac.mm), so the page says so itself. Asked once
    // every listener has had it; out of full screen the asking does nothing (win.cpp setFullScreen).
    #[cfg(windows)]
    {
        builder = builder.with_initialization_script(
            "if (window.top === window) addEventListener('keydown', (e) => { if (e.key !== 'Escape' || e.isComposing) return; \
             setTimeout(() => { if (!e.defaultPrevented) window.ipc.postMessage(JSON.stringify({ t: 'fullScreen', on: false })); }, 0); });",
        );
    }
    // The test host's view of the page (test/host.mm): what reaches it, in the log. Never in a host's process
    // unless asked for.
    if std::env::var_os("SONIC_PI_PLUGIN_PROBE").is_some() {
        builder = builder.with_initialization_script(include_str!("../test/probe.js"));
    }
    // The paths of files dragged onto the page, which a page is never told. While they are over it the page is told
    // them (dragging), so the editor can show what they will put in where they would land; once they are dropped they
    // are kept here for the page to ask for by name (page_message droppedPaths), so a sample goes in by its path. The
    // drag itself still goes on to the page (false), which takes it as a browser does. Not on Windows: there wry would
    // replace WebView2's drag and drop, and the page's own dragging (an example card onto the code) would stop working.
    // There the page hands the plugin the dropped files itself (further down), and while they are only being dragged
    // it knows nothing of them, as in a browser.
    let last_drop: Rc<RefCell<Vec<PathBuf>>> = Rc::default();
    #[cfg(target_os = "macos")]
    {
        let last_drop = last_drop.clone();
        let for_drag = mailbox.clone();
        builder = builder.with_drag_drop_handler(move |event| {
            fence((), || match event {
                wry::DragDropEvent::Enter { paths, .. } => dragging(&for_drag, Some(&paths)),
                wry::DragDropEvent::Drop { paths, .. } => {
                    *last_drop.borrow_mut() = paths;
                    dragging(&for_drag, None);
                }
                wry::DragDropEvent::Leave => dragging(&for_drag, None),
                _ => {}
            });
            false
        });
    }
    // On Windows the page hands the dropped files over itself, and WebView2 gives their paths (below, once there is a
    // web view): kept in the same place, for the same asking.
    #[cfg(windows)]
    let handed_over = last_drop.clone();
    let builder = builder
        // The bridge's messages run code and write the user's stored buffers, so only accept them from the page's
        // own files.
        .with_ipc_handler(move |request: Request<String>| {
            fence((), || {
                let from = request.uri().to_string();
                if !asks(request.body()) {
                    // the message dropped files came beside (Windows): the files are taken below, and it asks nothing
                } else if lockdown::from_page(&from) {
                    page_message(id, instance_addr as *mut RawInstance, plugin_addr as *mut c_void, &for_page, &last_drop, request.body());
                } else {
                    log(id, &format!("refused a message from {from}"));
                }
            })
        });
    // Create the web view with every defence that stops the page connecting to anything outside the bundle
    // (lockdown), serving the page at sonic-pi://app/, a secure context. If the lockdown can't be put in place, there's
    // no web view and the editor doesn't open.
    let for_files = mailbox.clone();
    let page_files = move |request| {
        fence(Response::builder().status(500).body(Cow::Owned(Vec::new())).unwrap(), || {
            serve(&root, id, instance_addr as *mut RawInstance, &for_files, request)
        })
    };
    let url = format!("{}code.html", lockdown::PAGE);
    // the system's Save and Open dialogs, for the files the page saves and opens
    let for_dialogs = mailbox.clone();
    let ask = move |dialog: lockdown::Dialog<'_>, picked: lockdown::Picked| {
        let mailbox = &for_dialogs;
        fence((), move || show_dialog(mailbox, dialog, picked))
    };
    let webview = lockdown::create(builder, &HostView(host), &url, page_files, move |line| log(id, line), webview2_folder().as_deref(), ask)?;
    // Windows: the files the page hands over when they are dropped on it, with the paths WebView2 has for them, kept
    // as macOS keeps a drop's for the page to ask for by name (page_message droppedPaths). The page hands them over
    // just before it asks. Without this the editor still opens: files dropped on it go in as they would in a browser.
    #[cfg(windows)]
    if let Err(error) = lockdown::files_from_page(&webview, move |paths| fence((), || *handed_over.borrow_mut() = paths)) {
        log(id, &error);
    }

    // the size the interface was left at
    let zoom = if plugin.is_null() { 100 } else { unsafe { sp_host_zoom(plugin) } };
    if zoom != 100 {
        let _ = webview.zoom(f64::from(zoom) / 100.0);
    }
    let editor = Box::into_raw(Box::new(Editor {
        id,
        webview,
        instance,
        plugin,
        mailbox: mailbox.clone(),
        monitor: ptr::null_mut(),
        zoom: Cell::new(zoom),
        stop_notes_off: Cell::new(true),
        key_stop_at: Cell::new(None),
    }));
    // SAFETY: just made, on this thread; the monitor is removed (detach) before the editor is freed.
    unsafe { (*editor).monitor = sp_monitor_install(parent, editor.cast()) };
    mailbox.editor.store(editor, Ordering::Release);
    // SAFETY: a live instance, or none.
    filelog::editor_shows(id, if instance.is_null() { 0 } else { unsafe { sp_instance_number(instance) } });
    if !instance.is_null() {
        // The listening holds a count of the mailbox, given back at detach once the instance has stopped calling.
        let ctx = Arc::into_raw(mailbox).cast_mut().cast::<c_void>();
        unsafe { sp_instance_listen(instance, Some(heard), ctx) };
    }
    log(id, &format!("attached {width}x{height}{}", if instance.is_null() { ", no instance yet" } else { "" }));
    Ok(editor)
}

#[unsafe(no_mangle)]
pub extern "C" fn sp_view_attach(
    parent: *mut c_void,
    width: c_uint,
    height: c_uint,
    instance: *mut RawInstance,
    plugin: *mut c_void,
) -> *mut c_void {
    fence(ptr::null_mut(), || {
        let view = match attach(parent, width, height, instance, plugin) {
            Ok(editor) => View::Page(editor),
            Err(why) => {
                log(0, &format!("attach failed: {why}"));
                match notice(parent, width, height, &why) {
                    Some(notice) => View::Notice(notice),
                    None => return ptr::null_mut(),
                }
            }
        };
        Box::into_raw(Box::new(view)).cast()
    })
}

/// Puts the notice in `parent` in place of the page, which can't be shown for `why`, filling `width` by `height`.
/// Its button shows the log, which has `why` and the rest of what we need to see what went wrong.
fn notice(parent: *mut c_void, width: u32, height: u32, why: &str) -> Option<*mut c_void> {
    if parent.is_null() {
        return None;
    }
    let text = CString::new(notice_text(why)).ok()?;
    let file = filelog::path().and_then(|p| CString::new(p.to_string_lossy().into_owned()).ok());
    // SAFETY: the host's view, on its main thread; the strings are copied before the call returns.
    let notice = unsafe { sp_notice_show(parent, width, height, text.as_ptr(), c"Show the log".as_ptr(), file.as_ref().map_or(ptr::null(), |f| f.as_ptr())) };
    if notice.is_null() {
        log(0, "the notice could not be shown either");
        return None;
    }
    Some(notice)
}

impl View {
    /// The page, if this view has one.
    fn page(&self) -> Option<&Editor> {
        match self {
            // SAFETY: attach made the editor, and sp_view_detach frees it with its view, so it lives as long.
            View::Page(editor) => Some(unsafe { &**editor }),
            View::Notice(_) => None,
        }
    }
}

/// The plugin took a state from the host (a project, a preset) with this editor open: the page starts again on it.
#[unsafe(no_mangle)]
pub extern "C" fn sp_view_store_replaced(view: *mut c_void) {
    fence((), || {
        // SAFETY: a view sp_view_attach made and sp_view_detach has not yet freed, on the main thread.
        let Some(editor) = unsafe { &*view.cast::<View>() }.page() else { return };
        let script = format!("window.__sonicPiPlugin&&__sonicPiPlugin.replaceStore({})", store_json(editor.plugin));
        if let Err(error) = editor.webview.evaluate_script(&script) {
            log(editor.id, &format!("the page could not take the new state: {error}"));
        }
    })
}

#[unsafe(no_mangle)]
pub extern "C" fn sp_view_resize(view: *mut c_void, width: c_uint, height: c_uint) {
    fence((), || {
        // SAFETY: a view sp_view_attach made and sp_view_detach has not yet freed, on the main thread.
        let editor = match unsafe { &*view.cast::<View>() } {
            View::Page(editor) => unsafe { &**editor },
            View::Notice(notice) => return unsafe { sp_notice_resize(*notice, width, height) },
        };
        // full screen, the page is not in the host's view: it takes that view's size when it comes back (mac.mm, win.cpp)
        if unsafe { sp_monitor_is_full_screen(editor.monitor) } != 0 {
            return;
        }
        if let Err(error) = editor.webview.set_bounds(bounds(width, height)) {
            log(editor.id, &format!("resize failed: {error}"));
        }
    })
}

#[unsafe(no_mangle)]
pub extern "C" fn sp_view_detach(view: *mut c_void) {
    fence((), || {
        // SAFETY: a view sp_view_attach made, freed here once, on the main thread.
        let editor = match *unsafe { Box::from_raw(view.cast::<View>()) } {
            View::Page(editor) => unsafe { Box::from_raw(editor) },
            View::Notice(notice) => {
                unsafe { sp_notice_close(notice) };
                return log(0, "the notice was closed");
            }
        };
        // Stop the instance calling `heard` for this editor (sp_instance_listen returns once any call under way has
        // finished) and release the mailbox reference that the listener held.
        if !editor.instance.is_null() {
            unsafe {
                sp_instance_listen(editor.instance, None, ptr::null_mut());
                drop(Arc::from_raw(Arc::as_ptr(&editor.mailbox)));
            }
        }
        editor.mailbox.editor.store(ptr::null_mut(), Ordering::Release);
        // The monitor holds the view, so it goes first.
        unsafe { sp_monitor_remove(editor.monitor) };
        log(editor.id, "detached");
        filelog::editor_closed(editor.id);
    })
}

/// A key the host offered through VST3's own entry point. Non-zero: ours.
#[unsafe(no_mangle)]
pub extern "C" fn sp_host_key(view: *mut c_void, down: c_int, _key: c_int, _code: c_int, _mods: c_int) -> c_int {
    fence(0, || {
        if view.is_null() {
            return 0;
        }
        // Delivering a key can close the editor, so nothing of it is used afterwards.
        // SAFETY: a view sp_view_attach made and sp_view_detach has not yet freed, on the main thread.
        let Some(editor) = unsafe { &*view.cast::<View>() }.page() else { return 0 };
        let monitor = editor.monitor;
        unsafe { sp_monitor_take_key(monitor, down) }
    })
}

/// Called by mac.mm when a Stop key is pressed, before the key goes to the page. Stops everything in the editor's
/// instance, so Stop does not depend on the page responding.
#[unsafe(no_mangle)]
pub extern "C" fn sp_editor_stop(view: *mut c_void) {
    fence((), || {
        if view.is_null() {
            return;
        }
        // SAFETY: the monitor's editor, which removes the monitor before it is freed, on the main thread.
        let editor = unsafe { &*view.cast::<Editor>() };
        if editor.instance.is_null() {
            return;
        }
        let notes_off = editor.stop_notes_off.get();
        log(editor.id, &format!("Stop key: stops everything{}", if notes_off { ", MIDI All Notes Off" } else { "" }));
        editor.key_stop_at.set(Some(std::time::Instant::now()));
        // SAFETY: a live instance, on the main thread.
        unsafe { sp_instance_stop(editor.instance, c_int::from(notes_off)) }
    })
}

/// Cmd-=, Cmd-- or Cmd-0 that the page left, as a browser's zoom (mac.mm): the interface larger, smaller or as it was.
#[unsafe(no_mangle)]
pub extern "C" fn sp_editor_zoom(view: *mut c_void, step: c_int) {
    fence((), || {
        if view.is_null() {
            return;
        }
        // SAFETY: the monitor's editor, which removes the monitor before it is freed, on the main thread.
        let editor = unsafe { &*view.cast::<Editor>() };
        let zoom = zoom_after(editor.zoom.get(), step);
        editor.zoom.set(zoom);
        if let Err(error) = editor.webview.zoom(f64::from(zoom) / 100.0) {
            log(editor.id, &format!("zoom failed: {error}"));
        }
        if !editor.plugin.is_null() {
            // SAFETY: a live plugin (it holds the editor), on the main thread.
            unsafe { sp_host_keep_zoom(editor.plugin, zoom) };
        }
    })
}

/// The web view into another window, or back into the host's (win.cpp, for full screen): under `parent`, filling
/// `width` by `height` of its pixels, and with the keyboard if `focus`. Non-zero: it is there.
#[cfg(windows)]
#[unsafe(no_mangle)]
pub extern "C" fn sp_editor_place(view: *mut c_void, parent: *mut c_void, width: c_uint, height: c_uint, focus: c_int) -> c_int {
    fence(0, || {
        if view.is_null() || parent.is_null() {
            return 0;
        }
        // SAFETY: the monitor's editor, which removes the monitor before it is freed, on the main thread.
        let editor = unsafe { &*view.cast::<Editor>() };
        if let Err(error) = editor.webview.reparent(parent as isize) {
            log(editor.id, &format!("the page could not be moved to another window: {error}"));
            return 0;
        }
        // WebView2 is sized with wry's window, which does not size it of its own accord.
        if let Err(error) = editor.webview.set_bounds(bounds(width, height)) {
            log(editor.id, &format!("resize failed: {error}"));
        }
        if focus != 0 {
            if let Err(error) = editor.webview.focus() {
                log(editor.id, &format!("the page could not be given the keyboard: {error}"));
            }
        }
        1
    })
}

/// The page went full screen or came back (mac.mm, win.cpp), by its own asking or by Escape: it is told, for its
/// button.
#[unsafe(no_mangle)]
pub extern "C" fn sp_editor_full_screen(view: *mut c_void, on: c_int) {
    fence((), || {
        if view.is_null() {
            return;
        }
        // SAFETY: the monitor's editor, which removes the monitor before it is freed, on the main thread.
        let editor = unsafe { &*view.cast::<Editor>() };
        let script = format!("window.__sonicPiPlugin&&__sonicPiPlugin.fullScreenChanged&&__sonicPiPlugin.fullScreenChanged({})", on != 0);
        if let Err(error) = editor.webview.evaluate_script(&script) {
            log(editor.id, &format!("the page could not be told of full screen: {error}"));
        }
    })
}

#[unsafe(no_mangle)]
pub extern "C" fn sp_host_note(text: *const c_char) {
    fence((), || log(0, &unsafe { CStr::from_ptr(text) }.to_string_lossy()))
}

#[unsafe(no_mangle)]
#[allow(non_snake_case)]
pub extern "C" fn GetPluginFactory() -> *mut c_void {
    unsafe { sp_get_plugin_factory() }
}

/// The Audio Unit's factory, which its bundle's Info.plist names (au/shell.mm): the same binary is the VST3 and the
/// Audio Unit, each in a bundle of its own.
///
/// # Safety
/// Called by the system's Audio Unit host code, with the component's description or null.
#[cfg(target_os = "macos")]
#[unsafe(no_mangle)]
#[allow(non_snake_case)]
pub unsafe extern "C" fn SonicPiAUFactory(description: *const c_void) -> *mut c_void {
    // SAFETY: the factory reads nothing of the description.
    unsafe { sp_au_factory(description) }
}

#[unsafe(no_mangle)]
#[allow(non_snake_case)]
pub extern "C" fn bundleEntry(_bundle: *mut c_void) -> bool {
    true
}

#[unsafe(no_mangle)]
#[allow(non_snake_case)]
pub extern "C" fn bundleExit() -> bool {
    true
}

#[cfg(test)]
mod tests {
    use super::{KEY_STOP_WINDOW, MESSAGES_PATH, PENDING_LIMIT, Pending, frames, instance, not_taken, notice_text, page_in, page_stop_repeats_key_stop, paths_named, webview2_folder_in, zoom_after};
    use std::path::{Path, PathBuf};
    use std::time::{Duration, Instant};

    #[test]
    fn webview2_keeps_its_data_in_the_plugins_own_folder() {
        let local = Path::new("C:\\Users\\ada\\AppData\\Local");
        assert_eq!(webview2_folder_in("windows", Some(local)), Some(local.join("Sonic Pi Plugin").join("WebView2")));
        assert_eq!(webview2_folder_in("macos", Some(local)), None, "WebKit keeps its own");
        assert_eq!(webview2_folder_in("windows", None), None);
    }

    #[test]
    fn push_replaces_the_queued_message_of_a_latest_only_kind_and_keeps_the_others_in_order() {
        let mut pending = Pending::default();
        pending.push(instance::SAYS_TABLE, vec![1]);
        pending.push(instance::SAYS_RECORD, vec![10]);
        pending.push(instance::SAYS_TABLE, vec![2]);
        pending.push(instance::SAYS_CLOCK, vec![3]);
        pending.push(instance::SAYS_RECORD, vec![11]);
        pending.push(instance::SAYS_CLOCK, vec![4]);
        let (messages, dropped) = pending.take();
        assert_eq!(dropped, 0);
        assert_eq!(
            messages,
            [(instance::SAYS_TABLE, vec![2]), (instance::SAYS_RECORD, vec![10]), (instance::SAYS_CLOCK, vec![4]), (instance::SAYS_RECORD, vec![11])]
        );
        // after take() a LATEST_ONLY message is queued again, not written over a message that has gone
        pending.push(instance::SAYS_TABLE, vec![5]);
        assert_eq!(pending.take().0, [(instance::SAYS_TABLE, vec![5])]);
    }

    #[test]
    fn push_over_the_limit_drops_the_oldest_records_and_keeps_errors() {
        let mut pending = Pending::default();
        pending.push(instance::SAYS_ERROR, vec![9]);
        for n in 0..=PENDING_LIMIT as u32 {
            pending.push(instance::SAYS_RECORD, n.to_le_bytes().to_vec());
        }
        let (messages, dropped) = pending.take();
        assert_eq!(dropped, (PENDING_LIMIT as u64 + 1) / 2);
        assert_eq!(messages.len() as u64 + dropped, PENDING_LIMIT as u64 + 2);
        assert_eq!(messages[0], (instance::SAYS_ERROR, vec![9]), "the error is kept");
        assert_eq!(messages[1].1, ((PENDING_LIMIT as u32 + 1) / 2).to_le_bytes().to_vec(), "the oldest records are the ones dropped");
        assert_eq!(messages.last().unwrap().1, (PENDING_LIMIT as u32).to_le_bytes().to_vec());
    }

    #[test]
    fn frames_are_kind_then_length_then_bytes_little_endian() {
        assert_eq!(frames(&[(2, vec![104, 105]), (0x0102_0304, vec![])]), [2, 0, 0, 0, 2, 0, 0, 0, 104, 105, 4, 3, 2, 1, 0, 0, 0, 0]);
        assert!(frames(&[]).is_empty());
    }

    #[test]
    fn bridge_js_fetches_the_path_that_serve_matches() {
        assert!(include_str!("bridge.js").contains(&format!("fetch(\"/{MESSAGES_PATH}\"")));
    }

    #[test]
    fn a_page_stop_is_skipped_only_within_the_window_after_a_key_stop() {
        let key_stop = Instant::now();
        assert!(page_stop_repeats_key_stop(Some(key_stop), key_stop + Duration::from_millis(20)));
        assert!(!page_stop_repeats_key_stop(Some(key_stop), key_stop + KEY_STOP_WINDOW));
        assert!(!page_stop_repeats_key_stop(None, key_stop));
    }

    /// The notice says why in a sentence of its own, as attach() said it.
    #[test]
    fn the_notice_says_sorry_then_why() {
        assert_eq!(
            notice_text("Microsoft Edge WebView2 isn't installed"),
            "Sorry - Sonic Pi is having issues loading its interface.\nMicrosoft Edge WebView2 isn't installed."
        );
        assert_eq!(notice_text("the host gave no view"), "Sorry - Sonic Pi is having issues loading its interface.\nThe host gave no view.");
        assert_eq!(notice_text("it stopped."), "Sorry - Sonic Pi is having issues loading its interface.\nIt stopped.");
        assert_eq!(notice_text(""), "Sorry - Sonic Pi is having issues loading its interface.");
    }

    /// A bundle without its page (a copy cut short, a file an antivirus took away) can't show it, and says where it
    /// looked, on each system's layout of a bundle.
    #[test]
    fn a_bundle_without_its_page_says_where_it_looked() {
        let bundle = std::env::temp_dir().join(format!("sonic-pi-page-{}", std::process::id())).join("Sonic Pi.vst3");
        let contents = bundle.join("Contents");
        let page = contents.join("Resources").join("page");
        for own in [contents.join("MacOS").join("Sonic Pi"), contents.join("x86_64-win").join("Sonic Pi.vst3")] {
            std::fs::create_dir_all(&page).unwrap();
            let _ = std::fs::remove_file(page.join("code.html"));
            assert_eq!(page_in(&own), Err(format!("the interface's files are missing from {}", bundle.display())), "{}", own.display());
            std::fs::write(page.join("code.html"), "").unwrap();
            assert_eq!(page_in(&own), Ok(page.clone()), "{}", own.display());
        }
        std::fs::remove_dir_all(bundle.parent().unwrap()).unwrap();
    }

    /// What the page sends can hold the user's code: a run's, or anything in a message that isn't JSON. The log says
    /// what kind of message it was, or how long, and never what it held.
    #[test]
    fn the_log_keeps_none_of_what_the_page_sent() {
        assert_eq!(not_taken(Some("run"), 120), "page asked for run with no instance");
        assert_eq!(not_taken(None, 18), "page sent 18 bytes that are not JSON");
    }

    #[test]
    fn a_dropped_file_is_given_the_path_with_its_name() {
        let drop = [PathBuf::from("/Users/me/samples/kick.wav"), PathBuf::from("/Users/me/riff.rb")];
        assert_eq!(paths_named(&["riff.rb", "kick.wav"], &drop), ["/Users/me/riff.rb", "/Users/me/samples/kick.wav"]);
        // a name not in the drop has no path: the page puts it in as a browser would
        assert_eq!(paths_named(&["snare.wav"], &drop), [""]);
        // no drop seen, no paths
        assert_eq!(paths_named(&["kick.wav"], &[]), [""]);
    }

    #[test]
    fn the_page_is_told_a_folder_by_the_slash_its_path_ends_in() {
        let folder = std::env::temp_dir();
        let said = super::told(&folder);
        assert!(said.ends_with('/'), "{said}");
        assert_eq!(super::told(std::path::Path::new(&said)), said, "one slash, however it is said");
        // a file, or a path with nothing at it, is told as it is
        let file = folder.join("no-such-sample.wav");
        assert_eq!(super::told(&file), file.to_str().unwrap());
        assert_eq!(super::told(std::path::Path::new("")), "");
    }

    #[test]
    fn two_dropped_files_with_one_name_are_each_given_their_own_path() {
        let drop = [PathBuf::from("/a/kick.wav"), PathBuf::from("/b/kick.wav")];
        assert_eq!(paths_named(&["kick.wav", "kick.wav"], &drop), ["/a/kick.wav", "/b/kick.wav"]);
        assert_eq!(paths_named(&["kick.wav", "kick.wav", "kick.wav"], &drop), ["/a/kick.wav", "/b/kick.wav", ""]);
    }

    // Windows, where a path is told with its backslashes (drop.js writes them as /) and WebView2 gives the paths
    #[cfg(windows)]
    #[test]
    fn a_file_dropped_on_windows_is_given_the_path_with_its_name() {
        let drop = [PathBuf::from(r"C:\Users\me\samples\kick 01.wav"), PathBuf::from(r"C:\Users\me\samples\drums"), PathBuf::from(r"\\studio\share\riff.rb")];
        assert_eq!(
            paths_named(&["riff.rb", "drums", "kick 01.wav"], &drop),
            [r"\\studio\share\riff.rb", r"C:\Users\me\samples\drums", r"C:\Users\me\samples\kick 01.wav"]
        );
        // a name is the whole of a path's last part, not the end of it
        assert_eq!(paths_named(&["01.wav", "samples"], &drop), ["", ""]);
        let same = [PathBuf::from(r"C:\a\kick.wav"), PathBuf::from(r"D:\b\kick.wav")];
        assert_eq!(paths_named(&["kick.wav", "kick.wav"], &same), [r"C:\a\kick.wav", r"D:\b\kick.wav"]);
    }

    #[cfg(windows)]
    #[test]
    fn a_windows_folder_is_told_with_one_slash_after_its_name_however_its_path_ends() {
        let folder = std::env::temp_dir().join(format!("sonic-pi-told-{}", std::process::id()));
        std::fs::create_dir_all(&folder).unwrap();
        let plain = folder.to_str().unwrap().trim_end_matches(['\\', '/']).to_owned();
        let want = format!("{plain}/");
        // as WebView2 gives a dropped folder, and as a path that ends in a separator already (temp_dir()'s does)
        for said in [plain.clone(), format!("{plain}\\"), format!("{plain}/"), format!("{plain}\\/")] {
            assert_eq!(super::told(std::path::Path::new(&said)), want, "{said}");
        }
        // a drive keeps the backslash that makes it one, before the slash that says it is a folder (drop.js quoted
        // writes the two as "C:/")
        let drive = &plain[..3];
        assert_eq!(super::told(std::path::Path::new(drive)), format!("{drive}/"), "{drive}");
        std::fs::remove_dir_all(&folder).unwrap();
    }

    #[cfg(windows)]
    #[test]
    fn the_message_dropped_files_are_handed_over_beside_asks_the_plugin_nothing() {
        assert!(!super::asks(sonic_pi_lockdown::FILES_MESSAGE));
        // every other message does, the request for those files' paths among them
        assert!(super::asks(r#"{"t":"droppedPaths","id":1,"names":["kick.wav"]}"#));
        assert!(super::asks(r#"{"t":"hello"}"#));
        assert!(super::asks(""));
    }

    #[test]
    fn a_place_is_a_file_of_the_pages_and_an_anchor_and_nothing_else() {
        for good in ["code.html", "examples.html#example-acid", "tutorial-02.html#a.b_c-d"] {
            assert!(super::is_place(good), "{good}");
        }
        for bad in ["", "code", ".html", "#x", "https://example.com/x.html", "//example.com/x.html", "../x.html", "a/b.html", "x.html?y=1", "x.html#a b", "x.html#", "x.html#a#b", "x.htm"] {
            assert!(!super::is_place(bad), "{bad}");
        }
        assert!(!super::is_place(&format!("{}.html", "a".repeat(300))));
    }

    #[test]
    fn the_interface_steps_through_a_browsers_sizes() {
        assert_eq!(zoom_after(100, 1), 115);
        assert_eq!(zoom_after(100, -1), 85);
        assert_eq!(zoom_after(175, 0), 100);
        // at either end it stays
        assert_eq!(zoom_after(300, 1), 300);
        assert_eq!(zoom_after(50, -1), 50);
        // a size between two steps goes to the next one
        assert_eq!(zoom_after(110, 1), 115);
        assert_eq!(zoom_after(110, -1), 100);
    }
}
