// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//! The files the page saves and opens. Both go through the plugin, which shows the system's own Save and Open dialogs
//! (crate::create's `ask`), over the plugin's window, so the page needs neither downloads nor the web view's own Open
//! dialog.
//!
//! Saving: the page sends the file's bytes to crate::SAVE in a POST, with the file's name and size in the query
//! (save() in the plugin's core/bridge.js). The bytes go as an ArrayBuffer: WebKit gives the handler of the plugin's
//! scheme no body at all for a Blob, so a file whose bytes don't all arrive is refused, never saved short. The plugin is
//! asked where to put it (Dialog::Save), the file is written there, and the page is told whether it was saved, and as
//! what. The page saves every file this way, so create() refuses every download: in a plugin's web view, which shows
//! no download bar, a download would go to the Downloads folder without a word.
//!
//! Opening: the page sends a POST to crate::OPEN, with the kinds of file it takes in the query (open() in
//! bridge.js). The plugin is asked which file (Dialog::Open), and the answer is the file's bytes with its name, or no
//! file when the dialog was cancelled.
//!
//! The dialogs aren't shown inside the web view's handler for the request. WebView2 doesn't support a modal dialog in
//! one of its event handlers ("Such reentrancy isn't supported in WebView2", Microsoft's guide to WebView2's threading
//! model), and WebKit calls its handler from its own message handling. So the request is answered once the handler
//! has returned: later() runs the rest from the thread's run loop, which is the host's. One dialog is shown at a time,
//! for all the host's editors, which share the thread: the next waits until the one open has closed.

use std::borrow::Cow;
use std::cell::{Cell, RefCell};
use std::collections::VecDeque;
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::path::{Path, PathBuf};
use std::rc::Rc;

use serde_json::{Value, json};
use wry::http::Response;

/// What a request to save or open a file is answered with: the answer for the page.
pub(crate) type Answer = Response<Cow<'static, [u8]>>;

/// The header of an opened file's answer that gives the file's name, encoded as encodeURIComponent encodes.
pub const NAME_HEADER: &str = "X-File-Name";

/// The largest file the page may open: 16 MB. The page opens code, sets, shortcuts and licences, all far smaller.
const OPEN_MOST: u64 = 16 << 20;

/// A dialog the plugin is asked to show for the page (crate::create's `ask`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Dialog<'a> {
    /// The Save dialog, suggesting the file's name.
    Save { name: &'a str },
    /// The Open dialog, for files with one of these extensions (without their dots), or any file if there are none.
    Open { kinds: &'a [String] },
}

/// Given to the plugin with each dialog it is asked to show: pick() it with the path picked, or None when the dialog
/// was cancelled. Dropped without being picked, the dialog was cancelled. Until it is picked or dropped, no other dialog
/// is asked for.
pub struct Picked {
    then: Option<Box<dyn FnOnce(Option<PathBuf>)>>,
    // after `then`: the next dialog waits until the page has its answer
    _turn: Option<Turn>,
}

impl Picked {
    fn new(then: impl FnOnce(Option<PathBuf>) + 'static, turn: Option<Turn>) -> Self {
        Picked { then: Some(Box::new(then)), _turn: turn }
    }

    /// The dialog has closed, with `path` picked, or None when it was cancelled.
    pub fn pick(mut self, path: Option<PathBuf>) {
        if let Some(then) = self.then.take() {
            then(path);
        }
    }
}

impl Drop for Picked {
    fn drop(&mut self) {
        if let Some(then) = self.then.take() {
            then(None);
        }
    }
}

/// Shows a dialog for the page, and picks its Picked when it closes.
type Ask = dyn FnMut(Dialog<'_>, Picked);

/// The files the page saves and opens: `ask` shows the dialogs, and `log` gets a line for each file.
#[derive(Clone)]
pub(crate) struct Files {
    ask: Rc<RefCell<Ask>>,
    log: Rc<dyn Fn(&str)>,
}

impl Files {
    pub(crate) fn new(ask: impl FnMut(Dialog<'_>, Picked) + 'static, log: impl Fn(&str) + 'static) -> Self {
        Files { ask: Rc::new(RefCell::new(ask)), log: Rc::new(log) }
    }

    /// Answers the page's request to `uri`, with `body`, which handles() took: once the handler this is called from
    /// has returned, and once the dialog it asks for has closed. `answer` is given the answer for the page.
    pub(crate) fn later(&self, uri: String, body: Vec<u8>, answer: impl FnOnce(Answer) + 'static) {
        let this = self.clone();
        later(Box::new(move |now| {
            let opens = is_at(&uri, crate::OPEN);
            let turn = match now {
                Now::Later(turn) => turn,
                Now::Never if opens => return answer(not_opened(&*this.log, "the plugin could not wait to ask which file to open")),
                Now::Never => return answer(not_saved(&*this.log, "the plugin could not wait to ask where to save it")),
            };
            let mut ask = this.ask.borrow_mut();
            if opens {
                open(&uri, &mut *ask, this.log.clone(), Some(turn), answer);
            } else {
                save(&uri, body, &mut *ask, this.log.clone(), Some(turn), answer);
            }
        }));
    }
}

/// Whether a request is the page saving or opening a file: a POST to SAVE or OPEN.
pub(crate) fn handles(method: &str, uri: &str) -> bool {
    method.eq_ignore_ascii_case("POST") && (is_at(uri, crate::SAVE) || is_at(uri, crate::OPEN))
}

/// Whether `uri` is the address `at`, with or without a query.
fn is_at(uri: &str, at: &str) -> bool {
    uri.strip_prefix(at).is_some_and(|rest| rest.is_empty() || rest.starts_with('?'))
}

/// Saves `bytes`, the file the page sent to `uri`: `ask` is asked where, with the Save dialog, by the name the page
/// gave the file, and the file is written there. `answer` is given the answer for the page, in JSON:
/// `{"saved":true,"name":<the file's name>}`, `{"saved":false}` when the dialog was cancelled, or
/// `{"saved":false,"error":<why>}` when the file couldn't be written, or its bytes didn't all arrive (nothing is asked
/// then). `log` gets which, and never the file's name or folder. `turn` is held until the page has its answer.
fn save(uri: &str, bytes: Vec<u8>, ask: &mut dyn FnMut(Dialog<'_>, Picked), log: Rc<dyn Fn(&str)>, turn: Option<Turn>, answer: impl FnOnce(Answer) + 'static) {
    match query(uri, "size").parse::<usize>() {
        Ok(size) if size == bytes.len() => {}
        Ok(size) => return answer(not_saved(&*log, &format!("only {} of its {size} bytes arrived", bytes.len()))),
        Err(_) => return answer(not_saved(&*log, "its size wasn't given")),
    }
    let name = name_of(uri);
    let picked = Picked::new(
        move |path| {
            answer(match path {
                None => {
                    log("a file from the page was not saved");
                    json_answer(json!({ "saved": false }))
                }
                Some(path) => match std::fs::write(&path, &bytes) {
                    Ok(()) => {
                        log(&format!("saved a file of {} bytes from the page", bytes.len()));
                        json_answer(json!({ "saved": true, "name": path.file_name().map(|name| name.to_string_lossy()).unwrap_or_default() }))
                    }
                    Err(why) => not_saved(&*log, &why.to_string()),
                },
            })
        },
        turn,
    );
    ask(Dialog::Save { name: &name }, picked);
}

/// Opens a file for the page, which asked `uri` for one: `ask` is asked which, with the Open dialog, for the kinds of
/// file the page takes. `answer` is given the answer for the page: the file's bytes, with its name in NAME_HEADER;
/// a 204 with nothing when the dialog was cancelled; or a 500 with `{"error":<why>}` in JSON when the file couldn't be
/// read, or is larger than OPEN_MOST. `log` gets which, and never the file's name or folder. `turn` is held until the
/// page has its answer.
fn open(uri: &str, ask: &mut dyn FnMut(Dialog<'_>, Picked), log: Rc<dyn Fn(&str)>, turn: Option<Turn>, answer: impl FnOnce(Answer) + 'static) {
    let kinds = kinds_of(uri);
    let picked = Picked::new(
        move |path| {
            answer(match path {
                None => {
                    log("no file was opened for the page");
                    Response::builder().status(204).body(Cow::Borrowed(&[][..])).expect("a status that is valid")
                }
                Some(path) => read_for_page(&path, &*log),
            })
        },
        turn,
    );
    ask(Dialog::Open { kinds: &kinds }, picked);
}

/// The file at `path` as the answer for the page: its bytes, with its name in NAME_HEADER.
fn read_for_page(path: &Path, log: &dyn Fn(&str)) -> Answer {
    // its size first, so a file too large is never read
    match std::fs::metadata(path) {
        Ok(found) if found.len() > OPEN_MOST => return not_opened(log, &format!("it is larger than {} MB", OPEN_MOST >> 20)),
        Ok(_) => {}
        Err(why) => return not_opened(log, &why.to_string()),
    }
    match std::fs::read(path) {
        Ok(bytes) => {
            log(&format!("opened a file of {} bytes for the page", bytes.len()));
            let name = path.file_name().map(|name| name.to_string_lossy().into_owned()).unwrap_or_default();
            Response::builder()
                .status(200)
                .header("Content-Type", "application/octet-stream")
                .header(NAME_HEADER, encoded(&name))
                .body(Cow::Owned(bytes))
                .expect("a status and headers that are valid")
        }
        Err(why) => not_opened(log, &why.to_string()),
    }
}

/// The answer for a file that wasn't saved, for `why`.
fn not_saved(log: &dyn Fn(&str), why: &str) -> Answer {
    log(&format!("a file from the page was not saved: {why}"));
    json_answer(json!({ "saved": false, "error": why }))
}

/// The answer for a file that wasn't opened, for `why`.
fn not_opened(log: &dyn Fn(&str), why: &str) -> Answer {
    log(&format!("a file was not opened for the page: {why}"));
    Response::builder()
        .status(500)
        .header("Content-Type", "application/json")
        .body(Cow::Owned(json!({ "error": why }).to_string().into_bytes()))
        .expect("a status and a header that are valid")
}

/// `body` as the page's answer.
fn json_answer(body: Value) -> Answer {
    Response::builder().status(200).header("Content-Type", "application/json").body(Cow::Owned(body.to_string().into_bytes())).expect("a status and a header that are valid")
}

/// The value of `key` in `uri`'s query, decoded. Empty if it has none.
fn query(uri: &str, key: &str) -> String {
    let query = uri.split_once('?').map_or("", |(_, query)| query.split('#').next().unwrap_or(""));
    decoded(query.split('&').find_map(|pair| pair.strip_prefix(key)?.strip_prefix('=')).unwrap_or(""))
}

/// The name the page gave the file: the query's `name`, decoded, without any folder in it. "sonic-pi" if it has none.
/// A character Windows refuses in a file's name (? * : " < > | and the control characters) is a _ instead, on every
/// system: the Save dialog there won't take a name with one, and a file saved on a Mac is opened on Windows too.
fn name_of(uri: &str) -> String {
    let name = query(uri, "name");
    let refused = |c: char| c.is_control() || matches!(c, '?' | '*' | ':' | '"' | '<' | '>' | '|');
    match name.rsplit(['/', '\\']).next().map(str::trim) {
        Some(name) if !name.is_empty() => name.replace(refused, "_"),
        _ => "sonic-pi".to_owned(),
    }
}

/// The kinds of file the page takes: the query's `kinds`, extensions separated by commas, each in lower case without
/// its dot. Only one of letters and digits is an extension: anything else is left out.
fn kinds_of(uri: &str) -> Vec<String> {
    let mut kinds: Vec<String> = Vec::new();
    for kind in query(uri, "kinds").split(',').map(|kind| kind.trim().trim_start_matches('.').to_ascii_lowercase()) {
        if !kind.is_empty() && kind.len() <= 16 && kind.bytes().all(|b| b.is_ascii_alphanumeric()) && !kinds.contains(&kind) {
            kinds.push(kind);
        }
    }
    kinds
}

/// `text` with each %XX in it made the byte it stands for, read as UTF-8 (encodeURIComponent's encoding). A % with no
/// two hex digits after it stays as it is.
fn decoded(text: &str) -> String {
    let bytes = text.as_bytes();
    let mut out = Vec::with_capacity(bytes.len());
    let mut at = 0;
    while at < bytes.len() {
        let hex = bytes.get(at + 1..at + 3).filter(|hex| bytes[at] == b'%' && hex.iter().all(u8::is_ascii_hexdigit));
        match hex.and_then(|hex| u8::from_str_radix(std::str::from_utf8(hex).ok()?, 16).ok()) {
            Some(byte) => {
                out.push(byte);
                at += 3;
            }
            None => {
                out.push(bytes[at]);
                at += 1;
            }
        }
    }
    String::from_utf8_lossy(&out).into_owned()
}

/// `text` encoded as encodeURIComponent encodes it, which decodeURIComponent undoes: a header's value is ASCII.
fn encoded(text: &str) -> String {
    text.bytes().map(|b| if b.is_ascii_alphanumeric() || b"-_.!~*'()".contains(&b) { char::from(b).to_string() } else { format!("%{b:02X}") }).collect()
}

/// When something waiting runs: once the handler that asked for it has returned, with the turn to show its dialog, or
/// never, as there is no way to wait.
enum Now {
    Later(Turn),
    Never,
}

/// Something to run once the handler that asked for it has returned.
type Waiting = Box<dyn FnOnce(Now)>;

thread_local! {
    /// What is to run once the handler that asked for it has returned, in order.
    static WAITING: RefCell<VecDeque<Waiting>> = RefCell::default();
    /// Whether a dialog is open: the rest wait until its turn is given back.
    static SHOWING: Cell<bool> = const { Cell::new(false) };
}

/// A dialog's turn. While it is held the dialog is open and the rest wait; dropped, it lets the next run.
struct Turn(());

impl Drop for Turn {
    fn drop(&mut self) {
        SHOWING.with(|showing| showing.set(false));
        if WAITING.with(|waiting| waiting.borrow().is_empty()) || wake() {
            return;
        }
        // no way to wait for the next: each is told so
        while let Some(then) = WAITING.with(|waiting| waiting.borrow_mut().pop_front()) {
            let _ = catch_unwind(AssertUnwindSafe(|| then(Now::Never)));
        }
    }
}

/// Runs `then` on this thread with Now::Later once the handler this is called from has returned, from the thread's run
/// loop, and once no dialog is open. If there is no way to wait, it runs now, with Now::Never.
fn later(then: Waiting) {
    WAITING.with(|waiting| waiting.borrow_mut().push_back(then));
    if !wake()
        && let Some(then) = WAITING.with(|waiting| waiting.borrow_mut().pop_back())
    {
        then(Now::Never);
    }
}

/// Runs the first of what is waiting, with the turn to show its dialog, unless a dialog is open: the open one's turn,
/// given back, wakes this again.
fn run_waiting() {
    if SHOWING.with(Cell::get) {
        return;
    }
    let Some(then) = WAITING.with(|waiting| waiting.borrow_mut().pop_front()) else { return };
    SHOWING.with(|showing| showing.set(true));
    let turn = Turn(());
    // no panic may unwind into the host's run loop; the turn is given back as it unwinds
    let _ = catch_unwind(AssertUnwindSafe(move || then(Now::Later(turn))));
}

/// macOS: run_waiting() runs from the main queue, which the main thread's run loop serves. Always true.
#[cfg(all(target_os = "macos", not(test)))]
fn wake() -> bool {
    dispatch2::DispatchQueue::main().exec_async(run_waiting);
    true
}

/// Windows: run_waiting() runs from a timer's message, which the thread's message loop delivers. False if there is no
/// timer to be had.
#[cfg(all(windows, not(test)))]
fn wake() -> bool {
    use windows::Win32::Foundation::HWND;
    use windows::Win32::UI::WindowsAndMessaging::{KillTimer, SetTimer};

    unsafe extern "system" fn fired(_: HWND, _: u32, timer: usize, _: u32) {
        // SAFETY: this thread's own timer, which fires once.
        let _ = unsafe { KillTimer(None, timer) };
        run_waiting();
    }
    // SAFETY: a timer of this thread's, which calls `fired` on this thread.
    unsafe { SetTimer(None, 0, 0, Some(fired)) != 0 }
}

#[cfg(test)]
thread_local! {
    /// Whether the unit tests' wake() says there is a way to wait. A test that waits runs run_waiting() itself.
    static CAN_WAIT: Cell<bool> = const { Cell::new(false) };
}

/// The unit tests have no run loop: there is a way to wait only for a test that runs what waits itself.
#[cfg(test)]
fn wake() -> bool {
    CAN_WAIT.with(Cell::get)
}

#[cfg(test)]
mod tests {
    use super::*;

    const PAGE_SAVE: &str = "sonic-pi://app/__plugin/save";
    const PAGE_OPEN: &str = "sonic-pi://app/__plugin/open";

    /// A dialog as it was asked for.
    #[derive(Debug, PartialEq)]
    enum Shown {
        Save(String),
        Open(Vec<String>),
    }

    impl From<Dialog<'_>> for Shown {
        fn from(dialog: Dialog<'_>) -> Self {
            match dialog {
                Dialog::Save { name } => Shown::Save(name.to_owned()),
                Dialog::Open { kinds } => Shown::Open(kinds.to_vec()),
            }
        }
    }

    /// What a test keeps a list of.
    type Kept<T> = Rc<RefCell<Vec<T>>>;

    /// A log that keeps its lines: the lines, and the log.
    type Log = (Kept<String>, Rc<dyn Fn(&str)>);

    fn log() -> Log {
        let lines: Kept<String> = Rc::default();
        let into = lines.clone();
        (lines, Rc::new(move |line: &str| into.borrow_mut().push(line.to_owned())))
    }

    /// Where an answer goes, and the answer once it has come.
    fn answered() -> (Rc<RefCell<Option<Answer>>>, impl FnOnce(Answer) + 'static) {
        let answer: Rc<RefCell<Option<Answer>>> = Rc::default();
        let into = answer.clone();
        (answer, move |given| *into.borrow_mut() = Some(given))
    }

    /// A dialog that is shown and closes at once, with `path` picked: what it was asked for goes in `shown`.
    fn closes_with(path: Option<PathBuf>, shown: &RefCell<Vec<Shown>>) -> impl FnMut(Dialog<'_>, Picked) + '_ {
        move |dialog, picked| {
            shown.borrow_mut().push(dialog.into());
            picked.pick(path.clone());
        }
    }

    /// The page's file saved through `ask`: the answer, if one came.
    fn saved(uri: &str, bytes: &[u8], ask: &mut dyn FnMut(Dialog<'_>, Picked), log: Rc<dyn Fn(&str)>) -> Option<Answer> {
        let (answer, into) = answered();
        save(uri, bytes.to_vec(), ask, log, None, into);
        answer.borrow_mut().take()
    }

    /// A file opened for the page through `ask`: the answer, if one came.
    fn opened(uri: &str, ask: &mut dyn FnMut(Dialog<'_>, Picked), log: Rc<dyn Fn(&str)>) -> Option<Answer> {
        let (answer, into) = answered();
        open(uri, ask, log, None, into);
        answer.borrow_mut().take()
    }

    /// The answer as JSON, and that it is a 200 of JSON.
    fn read(answer: Option<Answer>) -> Value {
        let answer = answer.expect("an answer");
        assert_eq!(answer.status(), 200);
        assert_eq!(answer.headers()["Content-Type"], "application/json");
        serde_json::from_slice(answer.body()).unwrap()
    }

    /// A folder of its own for one test, removed when it's dropped.
    struct Folder(PathBuf);

    impl Folder {
        fn new(test: &str) -> Self {
            let folder = std::env::temp_dir().join(format!("sonic-pi-lockdown-{test}-{}", std::process::id()));
            std::fs::create_dir_all(&folder).unwrap();
            Folder(folder)
        }
    }

    impl Drop for Folder {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }

    #[test]
    fn a_save_and_an_open_are_posts_to_their_addresses() {
        assert_eq!(crate::SAVE, PAGE_SAVE);
        assert_eq!(crate::OPEN, PAGE_OPEN);
        for uri in [
            "sonic-pi://app/__plugin/save?name=a.txt&size=1",
            "sonic-pi://app/__plugin/save",
            "sonic-pi://app/__plugin/open?kinds=txt,rb",
            "sonic-pi://app/__plugin/open",
        ] {
            assert!(handles("POST", uri), "{uri}");
            assert!(handles("post", uri), "{uri}");
            assert!(!handles("GET", uri), "{uri}");
            assert!(!handles("PUT", uri), "{uri}");
        }
        for uri in [
            "sonic-pi://app/__plugin/saved?name=a.txt",
            "sonic-pi://app/__plugin/save/a.txt",
            "sonic-pi://app/__plugin/opened",
            "sonic-pi://app/__plugin/open/a.txt",
            "sonic-pi://app/save?name=a.txt",
            "sonic-pi://app/__plugin/messages",
            "https://app/__plugin/save?name=a.txt",
            "https://app/__plugin/open",
        ] {
            assert!(!handles("POST", uri), "{uri}");
        }
    }

    #[test]
    fn the_files_name_is_the_querys_name_decoded_without_a_folder() {
        let name = |query: &str| name_of(&format!("{PAGE_SAVE}?{query}"));
        assert_eq!(name("name=buffer_0.txt"), "buffer_0.txt");
        // encodeURIComponent("live loop ♪ & 100% #1.txt")
        assert_eq!(name("name=live%20loop%20%E2%99%AA%20%26%20100%25%20%231.txt"), "live loop ♪ & 100% #1.txt");
        // a character Windows refuses in a file's name is a _ on every system: encodeURIComponent("what? a*b: \"c\" <d>|e\tf.txt")
        assert_eq!(name("name=what%3F%20a*b%3A%20%22c%22%20%3Cd%3E%7Ce%09f.txt"), "what_ a_b_ _c_ _d__e_f.txt");
        assert_eq!(name("from=menu&name=a%2Bb.txt"), "a+b.txt");
        assert_eq!(name("name=..%2F..%2Fetc%2Fhosts"), "hosts");
        assert_eq!(name("name=C%3A%5CUsers%5Cx.txt"), "x.txt");
        assert_eq!(name("name=100%.txt"), "100%.txt");
        assert_eq!(name("name=%zz%4"), "%zz%4");
        assert_eq!(name("name=%E2%99"), "\u{fffd}");
        assert_eq!(name_of(&format!("{PAGE_SAVE}?name=a.txt#b")), "a.txt");
        for none in ["", "name=", "name=%20", "name=a%2F", "other=a.txt"] {
            assert_eq!(name(none), "sonic-pi", "{none}");
        }
        assert_eq!(name_of(PAGE_SAVE), "sonic-pi");
        // a key is the whole key
        assert_eq!(name("filename=a.txt&name=b.txt"), "b.txt");
        assert_eq!(query(&format!("{PAGE_SAVE}?name=a.txt&size=12"), "size"), "12");
    }

    #[test]
    fn the_kinds_of_file_are_the_querys_extensions_in_lower_case() {
        let kinds = |query: &str| kinds_of(&format!("{PAGE_OPEN}?{query}"));
        assert_eq!(kinds("kinds=txt,rb,sonicpi"), ["txt", "rb", "sonicpi"]);
        assert_eq!(kinds("kinds=.TXT,%20rb%20,.Sonicpi"), ["txt", "rb", "sonicpi"]);
        assert_eq!(kinds("kinds=txt,txt,TXT"), ["txt"]);
        // only letters and digits make an extension
        assert_eq!(kinds("kinds=txt,..%2Fx,a%20b,*,tar.gz,%E2%99%AA,mp3"), ["txt", "mp3"]);
        assert_eq!(kinds("kinds=abcdefghijklmnopq,ini"), ["ini"]);
        for none in ["", "kinds=", "kinds=,", "other=txt"] {
            assert!(kinds(none).is_empty(), "{none}");
        }
        assert!(kinds_of(PAGE_OPEN).is_empty());
    }

    #[test]
    fn an_opened_files_name_is_encoded_as_encode_uri_component_encodes_it() {
        assert_eq!(encoded("buffer_0.txt"), "buffer_0.txt");
        // encodeURIComponent("live loop ♪ & 100% #1?.txt")
        assert_eq!(encoded("live loop ♪ & 100% #1?.txt"), "live%20loop%20%E2%99%AA%20%26%20100%25%20%231%3F.txt");
        assert_eq!(encoded("a-b_c.d!e~f*g'h(i)j"), "a-b_c.d!e~f*g'h(i)j");
        assert_eq!(decoded(&encoded("ünïcödé ♪.sonicpi")), "ünïcödé ♪.sonicpi");
    }

    #[test]
    fn a_file_whose_bytes_dont_all_arrive_is_not_saved_and_the_page_is_told_why() {
        for (query, why) in [
            ("name=a.txt&size=8", "only 7 of its 8 bytes arrived"),
            ("name=a.txt&size=6", "only 7 of its 6 bytes arrived"),
            ("name=a.txt", "its size wasn't given"),
            ("name=a.txt&size=seven", "its size wasn't given"),
        ] {
            let (shown, (lines, log)) = (RefCell::new(Vec::new()), log());
            let answer = saved(&format!("{PAGE_SAVE}?{query}"), b"play 60", &mut closes_with(None, &shown), log);
            assert_eq!(read(answer), json!({ "saved": false, "error": why }), "{query}");
            assert!(shown.borrow().is_empty(), "{query}: the Save dialog isn't shown for a file that can't be saved whole");
            assert_eq!(*lines.borrow(), [format!("a file from the page was not saved: {why}")]);
        }
    }

    #[test]
    fn a_file_goes_where_the_save_dialog_says_and_the_page_is_told_its_name() {
        let folder = Folder::new("saved");
        let (shown, (lines, log)) = (RefCell::new(Vec::new()), log());
        let answer = saved(&format!("{PAGE_SAVE}?name=code%20%E2%99%AA.txt&size=7"), b"play 60", &mut closes_with(Some(folder.0.join("picked.txt")), &shown), log);
        assert_eq!(read(answer), json!({ "saved": true, "name": "picked.txt" }));
        assert_eq!(*shown.borrow(), [Shown::Save("code ♪.txt".into())]);
        assert_eq!(std::fs::read(folder.0.join("picked.txt")).unwrap(), b"play 60");
        assert_eq!(*lines.borrow(), ["saved a file of 7 bytes from the page"]);
    }

    #[test]
    fn a_file_whose_save_dialog_is_cancelled_or_dropped_is_saved_nowhere_and_the_page_is_told() {
        let folder = Folder::new("put-off");
        let (shown, (lines, log)) = (RefCell::new(Vec::new()), log());
        let answer = saved(&format!("{PAGE_SAVE}?name=a.txt&size=7"), b"play 60", &mut closes_with(None, &shown), log.clone());
        assert_eq!(read(answer), json!({ "saved": false }));
        // a dialog the plugin drops without picking, as when it couldn't be shown, is one cancelled
        let answer = saved(&format!("{PAGE_SAVE}?name=a.txt&size=7"), b"play 60", &mut |_: Dialog<'_>, picked: Picked| drop(picked), log);
        assert_eq!(read(answer), json!({ "saved": false }));
        assert_eq!(shown.borrow().len(), 1);
        assert_eq!(std::fs::read_dir(&folder.0).unwrap().count(), 0);
        assert_eq!(*lines.borrow(), ["a file from the page was not saved", "a file from the page was not saved"]);
    }

    #[test]
    fn a_file_that_cant_be_written_is_not_saved_and_the_page_is_told_why() {
        let folder = Folder::new("unwritable");
        let (shown, (lines, log)) = (RefCell::new(Vec::new()), log());
        let nowhere = folder.0.join("no such folder").join("a.txt");
        let answer = read(saved(&format!("{PAGE_SAVE}?name=a.txt&size=7"), b"play 60", &mut closes_with(Some(nowhere.clone()), &shown), log));
        assert_eq!(answer["saved"], false);
        // the system's words for it: "No such file or directory (os error 2)" on macOS
        let why = answer["error"].as_str().unwrap();
        assert!(why.contains("os error"), "{why}");
        // the log says why, and not where
        let folder_name = folder.0.file_name().unwrap().to_string_lossy().into_owned();
        assert_eq!(*lines.borrow(), [format!("a file from the page was not saved: {why}")]);
        assert!(!lines.borrow()[0].contains(&folder_name), "{:?}", lines.borrow());
        assert!(!nowhere.exists());
    }

    #[test]
    fn an_opened_file_is_the_answer_its_bytes_with_its_name() {
        let folder = Folder::new("opened");
        let name = "live loop ♪ & 100% #1.sonicpi";
        let bytes: Vec<u8> = (0..70_000).map(|i| (i % 251) as u8).collect();
        std::fs::write(folder.0.join(name), &bytes).unwrap();
        let (shown, (lines, log)) = (RefCell::new(Vec::new()), log());
        let answer = opened(&format!("{PAGE_OPEN}?kinds=txt,rb,sonicpi"), &mut closes_with(Some(folder.0.join(name)), &shown), log).expect("an answer");
        assert_eq!(*shown.borrow(), [Shown::Open(vec!["txt".into(), "rb".into(), "sonicpi".into()])]);
        assert_eq!(answer.status(), 200);
        assert_eq!(answer.headers()["Content-Type"], "application/octet-stream");
        assert_eq!(decoded(answer.headers()[NAME_HEADER].to_str().unwrap()), name);
        assert_eq!(answer.body().as_ref(), &bytes[..]);
        // the log says how much, and not what or where
        assert_eq!(*lines.borrow(), ["opened a file of 70000 bytes for the page"]);
    }

    #[test]
    fn an_open_dialog_cancelled_or_dropped_is_answered_with_no_file() {
        let (shown, (lines, log)) = (RefCell::new(Vec::new()), log());
        for answer in [
            opened(&format!("{PAGE_OPEN}?kinds=ini"), &mut closes_with(None, &shown), log.clone()),
            opened(&format!("{PAGE_OPEN}?kinds=ini"), &mut |_: Dialog<'_>, picked: Picked| drop(picked), log),
        ] {
            let answer = answer.expect("an answer");
            assert_eq!(answer.status(), 204);
            assert!(answer.body().is_empty());
        }
        assert_eq!(*shown.borrow(), [Shown::Open(vec!["ini".into()])]);
        assert_eq!(*lines.borrow(), ["no file was opened for the page", "no file was opened for the page"]);
    }

    /// The answer for a file not opened: a 500, with why in JSON.
    fn why_not_opened(answer: Option<Answer>) -> String {
        let answer = answer.expect("an answer");
        assert_eq!(answer.status(), 500);
        assert_eq!(answer.headers()["Content-Type"], "application/json");
        assert!(answer.headers().get(NAME_HEADER).is_none());
        let said: Value = serde_json::from_slice(answer.body()).unwrap();
        said["error"].as_str().unwrap().to_owned()
    }

    #[test]
    fn a_file_that_cant_be_read_is_not_opened_and_the_page_is_told_why() {
        let folder = Folder::new("unreadable");
        let (shown, (lines, log)) = (RefCell::new(Vec::new()), log());
        let why = why_not_opened(opened(PAGE_OPEN, &mut closes_with(Some(folder.0.join("no such file.txt")), &shown), log));
        assert!(why.contains("os error"), "{why}");
        let folder_name = folder.0.file_name().unwrap().to_string_lossy().into_owned();
        assert_eq!(*lines.borrow(), [format!("a file was not opened for the page: {why}")]);
        assert!(!lines.borrow()[0].contains(&folder_name), "{:?}", lines.borrow());
    }

    #[test]
    fn a_file_larger_than_the_most_the_page_opens_is_not_read() {
        let folder = Folder::new("too-large");
        let (shown, (lines, log)) = (RefCell::new(Vec::new()), log());
        // sparse: no disk is taken
        let (most, over) = (folder.0.join("most.txt"), folder.0.join("over.txt"));
        std::fs::File::create(&most).unwrap().set_len(OPEN_MOST).unwrap();
        std::fs::File::create(&over).unwrap().set_len(OPEN_MOST + 1).unwrap();
        let why = why_not_opened(opened(PAGE_OPEN, &mut closes_with(Some(over), &shown), log.clone()));
        assert_eq!(why, "it is larger than 16 MB");
        let answer = opened(PAGE_OPEN, &mut closes_with(Some(most), &shown), log).expect("an answer");
        assert_eq!((answer.status().as_u16(), answer.body().len() as u64), (200, OPEN_MOST));
        assert_eq!(*lines.borrow(), ["a file was not opened for the page: it is larger than 16 MB".to_owned(), format!("opened a file of {OPEN_MOST} bytes for the page")]);
    }

    /// Files whose dialogs stay open until the test picks them, as a sheet does: what was asked for, and the Picked.
    fn held_open() -> (Files, Kept<Shown>, Kept<Picked>, Kept<String>) {
        let (shown, open): (Kept<Shown>, Kept<Picked>) = Default::default();
        let (into_shown, into_open) = (shown.clone(), open.clone());
        let (lines, log) = log();
        let files = Files::new(
            move |dialog, picked| {
                into_shown.borrow_mut().push(dialog.into());
                into_open.borrow_mut().push(picked);
            },
            move |line: &str| log(line),
        );
        (files, shown, open, lines)
    }

    #[test]
    fn one_dialog_is_shown_at_a_time_and_the_next_once_the_page_has_the_first_ones_answer() {
        CAN_WAIT.with(|can| can.set(true));
        let folder = Folder::new("one-at-a-time");
        let (files, shown, open, _) = held_open();
        let order: Rc<RefCell<Vec<String>>> = Rc::default();
        let (first, second) = (order.clone(), order.clone());
        files.later(format!("{PAGE_SAVE}?name=a.txt&size=7"), b"play 60".to_vec(), move |answer| first.borrow_mut().push(format!("saved {}", answer.status().as_u16())));
        files.later(format!("{PAGE_OPEN}?kinds=txt"), Vec::new(), move |answer| second.borrow_mut().push(format!("opened {}", answer.status().as_u16())));
        assert!(shown.borrow().is_empty(), "nothing is shown inside the handler that asked");
        run_waiting();
        assert_eq!(*shown.borrow(), [Shown::Save("a.txt".into())]);
        // the run loop wakes it again while the Save dialog is open: the Open dialog waits
        run_waiting();
        assert_eq!(shown.borrow().len(), 1);
        let picked = open.borrow_mut().remove(0);
        picked.pick(Some(folder.0.join("a.txt")));
        assert_eq!(*order.borrow(), ["saved 200"]);
        run_waiting();
        assert_eq!(*shown.borrow(), [Shown::Save("a.txt".into()), Shown::Open(vec!["txt".into()])]);
        drop(open.borrow_mut().remove(0));
        assert_eq!(*order.borrow(), ["saved 200", "opened 204"]);
        assert!(WAITING.with(|waiting| waiting.borrow().is_empty()));
        assert!(!SHOWING.with(Cell::get));
    }

    #[test]
    fn with_no_way_to_wait_the_page_is_told_and_no_dialog_is_shown() {
        // the unit tests' wake() has no run loop to wait in
        let (files, shown, _, lines) = held_open();
        let answers: Rc<RefCell<Vec<Answer>>> = Rc::default();
        let (first, second) = (answers.clone(), answers.clone());
        files.later(format!("{PAGE_SAVE}?name=a.txt&size=7"), b"play 60".to_vec(), move |answer| first.borrow_mut().push(answer));
        files.later(format!("{PAGE_OPEN}?kinds=txt"), Vec::new(), move |answer| second.borrow_mut().push(answer));
        let mut answers = answers.borrow_mut().drain(..).collect::<Vec<_>>().into_iter();
        assert_eq!(read(answers.next()), json!({ "saved": false, "error": "the plugin could not wait to ask where to save it" }));
        assert_eq!(why_not_opened(answers.next()), "the plugin could not wait to ask which file to open");
        assert!(shown.borrow().is_empty());
        assert_eq!(lines.borrow().len(), 2);
    }

    #[test]
    fn when_a_dialog_closes_with_no_way_to_wait_for_the_next_the_page_is_told() {
        CAN_WAIT.with(|can| can.set(true));
        let (files, shown, open, _) = held_open();
        let answers: Rc<RefCell<Vec<Answer>>> = Rc::default();
        let (first, second) = (answers.clone(), answers.clone());
        files.later(format!("{PAGE_OPEN}?kinds=txt"), Vec::new(), move |answer| first.borrow_mut().push(answer));
        files.later(format!("{PAGE_SAVE}?name=a.txt&size=7"), b"play 60".to_vec(), move |answer| second.borrow_mut().push(answer));
        run_waiting();
        CAN_WAIT.with(|can| can.set(false));
        drop(open.borrow_mut().remove(0));
        let mut answers = answers.borrow_mut().drain(..).collect::<Vec<_>>().into_iter();
        assert_eq!(answers.next().map(|answer| answer.status().as_u16()), Some(204));
        assert_eq!(read(answers.next()), json!({ "saved": false, "error": "the plugin could not wait to ask where to save it" }));
        assert_eq!(shown.borrow().len(), 1);
        assert!(WAITING.with(|waiting| waiting.borrow().is_empty()));
    }
}
