// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//! Checks that the files the page saves and opens go through the plugin's dialogs, in a real web view (WebKit on
//! macOS, WebView2 on Windows) with the lockdown in place. The test stands in for the plugin: it is asked to show each
//! dialog (lockdown::create's `ask`) and picks a path, or none, without showing anything.
//!
//! Saving, as the plugin's page saves (save() in the plugin's core/bridge.js): the page sends the file's bytes to
//! lockdown::SAVE in a POST, as an ArrayBuffer, with the file's name and size in the query, and reads the answer. The
//! checks, for a buffer's code (its name in characters a URL must encode) and for a file of 8 MB, as a long recording
//! is:
//!
//! - the plugin is asked for the Save dialog, once, with the name the page gave the file;
//! - the file is written at the path picked, byte for byte;
//! - the page is told it was saved, and the name of the file it was saved as.
//!
//! When the Save dialog is cancelled: the page is told the file wasn't saved, and nothing is written. When the file
//! can't be written at the path picked: the page is told it wasn't saved, and why. Sent as a Blob, for which WebKit
//! gives the plugin no bytes, a file is saved whole or the page is told it wasn't saved, never saved short. A GET of
//! the same address saves nothing. A download, which a page starts with a link to a blob, is refused: no dialog is asked
//! for, and nothing is written in the downloads folder.
//!
//! Opening, as the plugin's page opens (open() in bridge.js): the page sends a POST to lockdown::OPEN, with the kinds
//! of file it takes in the query, and reads the answer. The checks, for a set (its name in characters a header must
//! encode) and for a file of 8 MB:
//!
//! - the plugin is asked for the Open dialog, once, with the kinds of file the page takes;
//! - the page gets the file's name and its bytes, every one.
//!
//! When the Open dialog is cancelled the page gets no file. When the file picked can't be read, the page is told why.
//!
//! A dialog that stays open, as a sheet does: while it is open no other dialog is asked for, and the next is asked for
//! once the first has closed and the page has its answer.
//!
//! The web view's window is never shown, so the test doesn't take the screen or the keyboard. The exit code is 1 if
//! any check failed.

#[cfg(any(target_os = "macos", windows))]
fn main() {
    test::main();
}

#[cfg(not(any(target_os = "macos", windows)))]
fn main() {}

#[cfg(any(target_os = "macos", windows))]
mod test {
    use std::borrow::Cow;
    use std::cell::{Cell, RefCell};
    use std::path::{Path, PathBuf};
    use std::rc::Rc;
    use std::time::{Duration, Instant};

    use serde_json::{Value, json};
    use sonic_pi_lockdown as lockdown;
    use wry::http::{Request, Response};
    use wry::{Rect, WebView, WebViewBuilder};

    use super::window::{Parent, pump};

    /// The page. save(id, name, bytes) saves the bytes as a file called name, as the plugin's page does, and says the
    /// answer with `id`; saveBlob() sends them as a Blob instead. A made file's byte i is i % 251, so a byte lost or
    /// moved shows. openFile(id, kinds) asks for a file of those kinds, as the plugin's page does, and says the
    /// answer with `id`: the file's name, its size and sum() of its bytes.
    const PAGE: &str = r#"<!doctype html><meta charset="utf-8"><body><script>
const say = (m) => window.ipc.postMessage(JSON.stringify(m));
const at = (name, size) => `/__plugin/save?name=${encodeURIComponent(name)}&size=${size}`;
const send = async (id, name, size, body) => {
  try {
    const r = await fetch(at(name, size), { method: 'POST', body });
    say({ t: 'answer', id, status: r.status, answer: await r.json().catch(() => null) });
  } catch (e) { say({ t: 'answer', id, error: String(e) }); }
};
window.save = async (id, name, bytes) => send(id, name, bytes.length, await new Blob([bytes]).arrayBuffer());
window.saveBlob = (id, name, text) => { const blob = new Blob([text]); return send(id, name, blob.size, blob); };
window.saveText = (id, name, text) => window.save(id, name, new TextEncoder().encode(text));
window.saveMade = (id, name, size) => { const b = new Uint8Array(size); for (let i = 0; i < size; i++) b[i] = i % 251; return window.save(id, name, b); };
window.get = async (id, name) => {
  try { const r = await fetch(at(name, 0)); say({ t: 'answer', id, status: r.status }); } catch (e) { say({ t: 'answer', id, error: String(e) }); }
};
window.download = (name) => {
  const a = document.createElement('a');
  a.href = URL.createObjectURL(new Blob(['a download'])); a.download = name; a.click();
};
const sum = (b) => { let s = 0; for (let i = 0; i < b.length; i++) s = (Math.imul(s, 31) + b[i]) >>> 0; return s; };
window.openFile = async (id, kinds) => {
  try {
    const r = await fetch(`/__plugin/open?kinds=${kinds.join(',')}`, { method: 'POST' });
    const name = r.headers.get('X-File-Name');
    const bytes = new Uint8Array(await r.arrayBuffer());
    const m = { t: 'answer', id, status: r.status, name: name === null ? null : decodeURIComponent(name), size: bytes.length, sum: sum(bytes) };
    if (!r.ok) m.why = JSON.parse(new TextDecoder().decode(bytes)).error;
    say(m);
  } catch (e) { say({ t: 'answer', id, error: String(e) }); }
};
say({ t: 'ready' });
</script>"#;

    /// The size of the large file: 8 MB.
    const LARGE: usize = 8 << 20;

    pub fn main() {
        let mut failed = 0;
        let mut check = |what: &str, ok: bool, detail: &str| {
            if !ok {
                failed += 1;
            }
            println!("{}  {what}{}{detail}", if ok { "ok    " } else { "FAILED" }, if detail.is_empty() { "" } else { ": " });
        };

        let pid = std::process::id();
        let folder = std::env::temp_dir().join(format!("sonic-pi-files-{pid}"));
        std::fs::create_dir_all(&folder).expect("the test's folder");
        // the names the page gives its files: the process's id in each, so none is in the downloads folder already
        let code = format!("sonic-pi-files-{pid} live loop ♪ & 100% #1?.txt");
        let large = format!("sonic-pi-files-{pid} recording.wav");
        let put_off = format!("sonic-pi-files-{pid} put off.txt");
        let nowhere = format!("sonic-pi-files-{pid} nowhere.txt");
        let got = format!("sonic-pi-files-{pid} got.txt");
        let downloaded = format!("sonic-pi-files-{pid} downloaded.txt");

        // COM, as a host has it by the time it opens a plugin's editor: WebView2 is made of it
        #[cfg(windows)]
        // SAFETY: once, on this thread, before any COM call.
        let _ = unsafe { windows::Win32::System::Com::CoInitializeEx(None, windows::Win32::System::Com::COINIT_APARTMENTTHREADED) };
        let parent = Parent::new();
        let said: Rc<RefCell<Vec<Value>>> = Rc::default();
        let logged: Rc<RefCell<Vec<String>>> = Rc::default();
        // the dialogs the plugin is asked for ("save <name>", "open <kinds>"), and the path its next one closes with
        // (None: cancelled)
        let asked: Rc<RefCell<Vec<String>>> = Rc::default();
        let pick: Rc<RefCell<Option<PathBuf>>> = Rc::default();
        // while `hold` is set a dialog stays open, as a sheet does: its Picked is kept in `open` for the test to pick
        let hold = Rc::new(Cell::new(false));
        let open: Rc<RefCell<Vec<lockdown::Picked>>> = Rc::default();

        let builder = {
            let said = said.clone();
            WebViewBuilder::new()
                .with_bounds(Rect { position: wry::dpi::LogicalPosition::new(0, 0).into(), size: wry::dpi::LogicalSize::new(800, 600).into() })
                .with_focused(false)
                .with_ipc_handler(move |request: Request<String>| said.borrow_mut().push(serde_json::from_str(request.body()).unwrap_or(Value::Null)))
        };
        let log = {
            let logged = logged.clone();
            move |line: &str| logged.borrow_mut().push(line.to_owned())
        };
        let ask = {
            let (asked, pick, hold, open) = (asked.clone(), pick.clone(), hold.clone(), open.clone());
            move |dialog: lockdown::Dialog<'_>, picked: lockdown::Picked| {
                asked.borrow_mut().push(match dialog {
                    lockdown::Dialog::Save { name } => format!("save {name}"),
                    lockdown::Dialog::Open { kinds } => format!("open {}", kinds.join(",")),
                });
                if hold.get() {
                    open.borrow_mut().push(picked);
                } else {
                    picked.pick(pick.borrow().clone());
                }
            }
        };
        let url = format!("{}index.html", lockdown::PAGE);
        let webview = match lockdown::create(builder, &parent, &url, serve, log, Some(&folder.join("WebView2")), ask) {
            Ok(webview) => webview,
            Err(why) => {
                check("create the web view and add the lockdown", false, &why);
                finish(&folder, &downloads_folder(), pid, failed);
            }
        };

        if !wait(&said, |m| m["t"] == "ready", 30) {
            check("the page loads", false, &format!("nothing from it in 30 s; lockdown log: {:?}", logged.borrow()));
            drop(webview);
            finish(&folder, &downloads_folder(), pid, failed);
        }
        let downloads = downloads_folder();
        // Has the page save or open a file with `script`, which says its answer with `id`. The dialogs the plugin was
        // asked for meanwhile, and the answer (Null if none came in 30 s).
        let mut id = 0;
        let mut ask_page = |script: String| {
            id += 1;
            let before = asked.borrow().len();
            run(&webview, &script.replace("ID", &id.to_string()));
            let answered = wait(&said, |m| m["t"] == "answer" && m["id"] == id, 30);
            let answer = if answered { said.borrow().iter().rev().find(|m| m["id"] == id).cloned().unwrap_or(Value::Null) } else { Value::Null };
            (asked.borrow()[before..].to_vec(), answer)
        };

        // ── saving ──
        // a buffer's code, and a large file
        let text = "live_loop :drums do\n  sample :bd_haus # ♪\n  sleep 0.5\nend\n";
        let made: Vec<u8> = (0..LARGE).map(|i| (i % 251) as u8).collect();
        for (name, script, bytes, put) in [
            (&code, format!("saveText(ID, {}, {})", js(&code), js(text)), text.as_bytes(), "code.txt"),
            (&large, format!("saveMade(ID, {}, {LARGE})", js(&large)), &made[..], "recording.wav"),
        ] {
            let at = folder.join(put);
            *pick.borrow_mut() = Some(at.clone());
            let (asked_now, answer) = ask_page(script);
            // the ? in the code's name is one Windows refuses in a file's name: the dialog is given a _ for it
            let suggested = name.replace('?', "_");
            check(&format!("the plugin is asked for the Save dialog for {name:?}, once, with the name {suggested:?}"), asked_now == [format!("save {suggested}")], &format!("asked for {asked_now:?}"));
            let written = std::fs::read(&at).ok();
            check(
                &format!("{name:?} is written at the path picked, byte for byte"),
                written.as_deref() == Some(bytes),
                &match written {
                    None => format!("no file at {}; lockdown log: {:?}", at.display(), logged.borrow()),
                    Some(written) if written == bytes => String::new(),
                    Some(written) => format!("{} bytes, which aren't the {} saved", written.len(), bytes.len()),
                },
            );
            let told = json!({ "t": "answer", "status": 200, "answer": { "saved": true, "name": put } });
            check(&format!("the page is told {name:?} was saved, as {put:?}"), without_id(&answer) == told, &answer.to_string());
        }

        // a Save dialog that is cancelled
        *pick.borrow_mut() = None;
        let (asked_now, answer) = ask_page(format!("saveText(ID, {}, {})", js(&put_off), js(text)));
        check(&format!("the plugin is asked for the Save dialog for {put_off:?}"), asked_now == [format!("save {put_off}")], &format!("asked for {asked_now:?}"));
        let told = json!({ "t": "answer", "status": 200, "answer": { "saved": false } });
        check("the page is told a file whose Save dialog was cancelled wasn't saved", without_id(&answer) == told, &answer.to_string());

        // a file that can't be written at the path picked
        *pick.borrow_mut() = Some(folder.join("no such folder").join("nowhere.txt"));
        let (asked_now, answer) = ask_page(format!("saveText(ID, {}, {})", js(&nowhere), js(text)));
        check(&format!("the plugin is asked for the Save dialog for {nowhere:?}"), asked_now == [format!("save {nowhere}")], &format!("asked for {asked_now:?}"));
        let why = answer["answer"]["error"].as_str().unwrap_or("");
        check(
            "the page is told the file that couldn't be written wasn't saved, and why",
            answer["status"] == 200 && answer["answer"]["saved"] == false && !why.is_empty(),
            &answer.to_string(),
        );

        // a file sent as a Blob: saved whole, or not at all
        let blob = format!("sonic-pi-files-{pid} blob.txt");
        let at = folder.join("blob.txt");
        *pick.borrow_mut() = Some(at.clone());
        let (_, answer) = ask_page(format!("saveBlob(ID, {}, {})", js(&blob), js(text)));
        let whole = answer["answer"] == json!({ "saved": true, "name": "blob.txt" }) && std::fs::read(&at).ok().as_deref() == Some(text.as_bytes());
        let refused = answer["answer"]["saved"] == false && answer["answer"]["error"].as_str().is_some_and(|why| why.contains("bytes arrived")) && !at.exists();
        check("a file sent as a Blob is saved whole, or the page is told it wasn't saved", whole || refused, &answer.to_string());
        println!("        a Blob was {}", if whole { "saved whole" } else { "refused" });
        let _ = std::fs::remove_file(&at);

        // a GET of the same address
        *pick.borrow_mut() = Some(folder.join("got.txt"));
        let (asked_now, answer) = ask_page(format!("get(ID, {})", js(&got)));
        check("a GET of the address saves nothing", asked_now.is_empty() && answer["status"] == 404, &format!("asked for {asked_now:?}; {answer}"));

        // a download
        let before = asked.borrow().len();
        run(&webview, &format!("download({})", js(&downloaded)));
        let refused = |line: &String| line.starts_with("refused a download of blob:sonic-pi://app/");
        let until = Instant::now() + Duration::from_secs(5);
        while !logged.borrow().iter().any(refused) && Instant::now() < until {
            pump(0.05);
        }
        pump(1.0);
        let asked_now = asked.borrow()[before..].to_vec();
        check("a download is refused, and no dialog is asked for", asked_now.is_empty() && logged.borrow().iter().any(refused), &format!("asked for {asked_now:?}; lockdown log: {:?}", logged.borrow()));

        // what is written where
        let mut in_folder: Vec<String> = std::fs::read_dir(&folder)
            .map(|entries| entries.flatten().map(|e| e.file_name().to_string_lossy().into_owned()).filter(|name| name != "WebView2").collect())
            .unwrap_or_default();
        in_folder.sort();
        check("only the files saved are in the test's folder", in_folder == ["code.txt", "recording.wav"], &format!("the folder has {in_folder:?}"));
        let ours = format!("sonic-pi-files-{pid} ");
        let in_downloads: Vec<String> = std::fs::read_dir(&downloads)
            .map(|entries| entries.flatten().map(|e| e.file_name().to_string_lossy().into_owned()).filter(|name| name.starts_with(&ours)).collect())
            .unwrap_or_default();
        check("no file the page saved is in the downloads folder", in_downloads.is_empty(), &format!("{} has {in_downloads:?}", downloads.display()));

        // ── opening ──
        // a set, its name in characters a header must encode, and a large file: the two just saved are the bytes
        let set = "my set ♪ & 100% #1.sonicpi";
        std::fs::copy(folder.join("code.txt"), folder.join(set)).expect("the set to open");
        for (name, bytes) in [(set, text.as_bytes()), ("recording.wav", &made[..])] {
            *pick.borrow_mut() = Some(folder.join(name));
            let (asked_now, answer) = ask_page("openFile(ID, ['txt', 'rb', 'sonicpi'])".into());
            check(&format!("the plugin is asked for the Open dialog for {name:?}, once, with the kinds the page takes"), asked_now == ["open txt,rb,sonicpi"], &format!("asked for {asked_now:?}"));
            let told = json!({ "t": "answer", "status": 200, "name": name, "size": bytes.len(), "sum": sum(bytes) });
            check(&format!("the page gets {name:?}: its name and every byte"), without_id(&answer) == told, &format!("{answer}, which isn't {told}"));
        }

        // an Open dialog that is cancelled
        *pick.borrow_mut() = None;
        let (asked_now, answer) = ask_page("openFile(ID, ['ini'])".into());
        let told = json!({ "t": "answer", "status": 204, "name": null, "size": 0, "sum": 0 });
        check("the page gets no file when the Open dialog is cancelled", asked_now == ["open ini"] && without_id(&answer) == told, &format!("asked for {asked_now:?}; {answer}"));

        // a file that can't be read
        *pick.borrow_mut() = Some(folder.join("no such file.txt"));
        let (_, answer) = ask_page("openFile(ID, ['txt'])".into());
        check(
            "the page is told why a file that can't be read wasn't opened",
            answer["status"] == 500 && answer["name"].is_null() && answer["why"].as_str().is_some_and(|why| !why.is_empty()),
            &answer.to_string(),
        );

        // ── a dialog that stays open ──
        hold.set(true);
        let before = asked.borrow().len();
        let held_at = folder.join("held.txt");
        run(&webview, &format!("saveText(901, {}, {})", js("held.txt"), js(text)));
        let until = Instant::now() + Duration::from_secs(10);
        while open.borrow().is_empty() && Instant::now() < until {
            pump(0.05);
        }
        // the Save dialog is open: now the page asks for a file to open
        run(&webview, "openFile(902, ['txt'])");
        pump(1.0);
        let asked_now = asked.borrow()[before..].to_vec();
        check("while a Save dialog is open, the Open dialog asked for after it waits", asked_now == ["save held.txt"], &format!("asked for {asked_now:?}"));
        check("the page has no answer while the Save dialog is open", !said.borrow().iter().any(|m| m["id"] == 901 || m["id"] == 902), "");
        let first = open.borrow_mut().pop();
        if let Some(picked) = first {
            picked.pick(Some(held_at.clone()));
        }
        let answered = wait(&said, |m| m["id"] == 901, 30);
        check("the page is told its file was saved once the Save dialog closes", answered && std::fs::read(&held_at).ok().as_deref() == Some(text.as_bytes()), &format!("{:?}", said.borrow().last()));
        let until = Instant::now() + Duration::from_secs(10);
        while open.borrow().is_empty() && Instant::now() < until {
            pump(0.05);
        }
        let asked_now = asked.borrow()[before..].to_vec();
        check("the Open dialog is asked for once the Save dialog has closed", asked_now == ["save held.txt", "open txt"], &format!("asked for {asked_now:?}"));
        // dropped without a pick, as a dialog that couldn't be shown: cancelled
        open.borrow_mut().clear();
        let answered = wait(&said, |m| m["id"] == 902 && m["status"] == 204, 30);
        check("a dialog the plugin drops without picking is one cancelled", answered, &format!("{:?}", said.borrow().last()));
        hold.set(false);

        let other: Vec<String> = logged.borrow().iter().filter(|line| line.contains("refused") && !refused(line)).cloned().collect();
        check("the lockdown refused nothing else", other.is_empty(), &format!("{other:?}"));

        drop(webview);
        pump(0.5);
        finish(&folder, &downloads, pid, failed);
    }

    /// The page's sum() of `bytes`.
    fn sum(bytes: &[u8]) -> u32 {
        bytes.iter().fold(0u32, |sum, &byte| sum.wrapping_mul(31).wrapping_add(u32::from(byte)))
    }

    /// Runs `script` in the page.
    fn run(webview: &WebView, script: &str) {
        if let Err(why) = webview.evaluate_script(script) {
            println!("        the page could not run {script:.60}: {why}");
        }
    }

    /// Runs the web view until the page has said something `wanted` matches, or `seconds` have passed. Whether it has.
    fn wait(said: &RefCell<Vec<Value>>, wanted: impl Fn(&Value) -> bool, seconds: u64) -> bool {
        let until = Instant::now() + Duration::from_secs(seconds);
        while !said.borrow().iter().any(&wanted) {
            if Instant::now() > until {
                return false;
            }
            pump(0.05);
        }
        true
    }

    /// `value` as a JavaScript literal.
    fn js(value: &str) -> String {
        serde_json::to_string(value).unwrap()
    }

    /// The page's answer without its id, to compare with what it should be.
    fn without_id(answer: &Value) -> Value {
        let mut answer = answer.clone();
        if let Some(fields) = answer.as_object_mut() {
            fields.remove("id");
        }
        answer
    }

    /// Where the web view saves a download when nothing says where: the user's Downloads folder.
    fn downloads_folder() -> PathBuf {
        PathBuf::from(std::env::var_os(if cfg!(windows) { "USERPROFILE" } else { "HOME" }).unwrap_or_default()).join("Downloads")
    }

    /// The test's files are removed, with any the web view saved in the downloads folder (their names start with the
    /// process's id), and the process ends: 1 if any check failed.
    fn finish(folder: &Path, downloads: &Path, pid: u32, failed: u32) -> ! {
        let _ = std::fs::remove_dir_all(folder);
        let ours = format!("sonic-pi-files-{pid} ");
        for entry in std::fs::read_dir(downloads).into_iter().flatten().flatten() {
            if entry.file_name().to_string_lossy().starts_with(&ours) {
                let _ = std::fs::remove_file(entry.path());
            }
        }
        println!("{failed} failed");
        std::process::exit(i32::from(failed != 0));
    }

    /// Serves the page as the plugin serves its own: with the plugin's CSP, and cross-origin isolated. Anything else
    /// is a 404, as it is from the plugin.
    fn serve(request: Request<Vec<u8>>) -> Response<Cow<'static, [u8]>> {
        match request.uri().path() {
            "/index.html" => Response::builder()
                .status(200)
                .header("Content-Type", "text/html")
                .header("Content-Security-Policy", lockdown::CSP)
                .header("Cross-Origin-Opener-Policy", "same-origin")
                .header("Cross-Origin-Embedder-Policy", "require-corp")
                .body(Cow::Borrowed(PAGE.as_bytes()))
                .unwrap(),
            _ => Response::builder().status(404).body(Cow::Borrowed(&[][..])).unwrap(),
        }
    }
}

#[cfg(any(target_os = "macos", windows))]
#[path = "common/window.rs"]
mod window;
