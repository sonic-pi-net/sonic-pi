// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//! Windows: checks that the plugin learns the paths of files dropped on the page in a real WebView2, with the lockdown
//! in place (lockdown::files_from_page, src/dropped.rs).
//!
//! The test serves a page from the plugin's own URL that does what the plugin's page does with a drop (the plugin's
//! bridge.js droppedPaths): it hands WebView2 the dropped File objects, then sends a message of its own. A file and a
//! folder are then dropped on it, by Chromium's own drag events (the DevTools protocol's Input.dispatchDragEvent), so
//! the page gets real File objects, as from Explorer. The checks:
//!
//! - the plugin is given the path of each, in the order they were dropped;
//! - it has them before the page's next message arrives, which is when the plugin's page asks for them;
//! - files beside any other message are not taken.
//!
//! The web view's window is never shown, so the test doesn't take the screen or the keyboard. The exit code is 1 if
//! any check failed.

#[cfg(windows)]
fn main() {
    test::main();
}

#[cfg(not(windows))]
fn main() {}

#[cfg(windows)]
mod test {
    use std::borrow::Cow;
    use std::cell::RefCell;
    use std::path::{Path, PathBuf};
    use std::rc::Rc;
    use std::time::{Duration, Instant};

    use serde_json::{Value, json};
    use sonic_pi_lockdown as lockdown;
    use webview2_com::CallDevToolsProtocolMethodCompletedHandler;
    use windows::Win32::System::Com::{COINIT_APARTMENTTHREADED, CoInitializeEx};
    use windows_core::HSTRING;
    use wry::http::{Request, Response};
    use wry::{Rect, WebView, WebViewBuilder, WebViewExtWindows};

    use super::window::{Parent, pump};

    /// What happened, in order: the files the plugin was given, and what the page said.
    #[derive(Debug, PartialEq)]
    enum Heard {
        Files(Vec<PathBuf>),
        Said(Value),
    }

    /// The page: on a drop it hands the files over as the plugin's page does, then says what it was given. `other`
    /// hands the last drop's files over beside another message.
    const PAGE: &str = r#"<!doctype html><meta charset="utf-8"><body style="margin:0"><div style="width:100vw;height:100vh"></div><script>
const say = (m) => window.ipc.postMessage(JSON.stringify(m));
let last = [];
addEventListener('dragenter', (e) => e.preventDefault());
addEventListener('dragover', (e) => e.preventDefault());
addEventListener('drop', (e) => {
  e.preventDefault();
  last = [...e.dataTransfer.files];
  try { window.chrome.webview.postMessageWithAdditionalObjects('{"t":"droppedFiles"}', last); } catch (error) { say({ t: 'threw', why: String(error) }); }
  say({ t: 'dropped', names: last.map((f) => f.name) });
});
window.other = () => {
  window.chrome.webview.postMessageWithAdditionalObjects('{"t":"somethingElse"}', last);
  say({ t: 'other' });
};
say({ t: 'ready' });
</script>"#;

    pub fn main() {
        let mut failed = 0;
        let mut check = |what: &str, ok: bool, detail: &str| {
            if !ok {
                failed += 1;
            }
            println!("{}  {what}{}{detail}", if ok { "ok    " } else { "FAILED" }, if detail.is_empty() { "" } else { ": " });
        };

        // what is dropped: a sound and a folder, with a space in a name as samples have
        let folder = std::env::temp_dir().join(format!("sonic-pi-dropped-{}", std::process::id()));
        let sound = folder.join("kick 01.wav");
        let pack = folder.join("drum pack");
        std::fs::create_dir_all(&pack).expect("a folder to drop");
        std::fs::write(&sound, b"RIFF\0\0\0\0WAVE").expect("a file to drop");

        // COM, as a host has it by the time it opens a plugin's editor: WebView2 is made of it
        // SAFETY: once, on this thread, before any COM call.
        let _ = unsafe { CoInitializeEx(None, COINIT_APARTMENTTHREADED) };
        let parent = Parent::new();
        let heard: Rc<RefCell<Vec<Heard>>> = Rc::default();
        let logged: Rc<RefCell<Vec<String>>> = Rc::default();
        let builder = {
            let heard = heard.clone();
            WebViewBuilder::new()
                .with_bounds(Rect { position: wry::dpi::LogicalPosition::new(0, 0).into(), size: wry::dpi::LogicalSize::new(800, 600).into() })
                .with_focused(false)
                .with_ipc_handler(move |request: Request<String>| heard.borrow_mut().push(Heard::Said(serde_json::from_str(request.body()).unwrap_or(Value::Null))))
        };
        let url = format!("{}index.html", lockdown::PAGE);
        let log = {
            let logged = logged.clone();
            move |line: &str| logged.borrow_mut().push(line.to_owned())
        };
        let webview = match lockdown::create(builder, &parent, &url, serve, log, Some(&folder.join("WebView2"))) {
            Ok(webview) => webview,
            Err(why) => {
                check("create the web view and add the lockdown", false, &why);
                finish(&folder, failed);
            }
        };
        let taken = {
            let heard = heard.clone();
            lockdown::files_from_page(&webview, move |paths| heard.borrow_mut().push(Heard::Files(paths)))
        };
        check("the plugin listens for the files the page hands over", taken.is_ok(), taken.as_ref().err().map_or("", String::as_str));

        let said = |t: &str| heard.borrow().iter().any(|h| matches!(h, Heard::Said(m) if m["t"] == t));
        let wait = |t: &str, seconds: u64| {
            let until = Instant::now() + Duration::from_secs(seconds);
            while !said(t) && Instant::now() < until {
                pump(0.05);
            }
            said(t)
        };
        if !wait("ready", 30) {
            check("the page loads", false, &format!("nothing from it in 30 s; lockdown log: {:?}", logged.borrow()));
            drop(webview);
            finish(&folder, failed);
        }

        // the drop, as Chromium makes one of files dragged in from outside
        let dropping = [sound.clone(), pack.clone()];
        for kind in ["dragEnter", "dragOver", "drop"] {
            if let Err(why) = drag(&webview, kind, &dropping) {
                check("a file and a folder are dropped on the page", false, &why);
            }
        }
        let dropped = wait("dropped", 10);
        pump(0.5);
        check("a file and a folder are dropped on the page", dropped, &format!("{:?}; lockdown log: {:?}", heard.borrow(), logged.borrow()));
        if dropped {
            let names = heard.borrow().iter().find_map(|h| match h {
                Heard::Said(m) if m["t"] == "dropped" => Some(m["names"].clone()),
                _ => None,
            });
            check("the page is given them as files, by name only", names == Some(json!(["kick 01.wav", "drum pack"])), &format!("{names:?}"));
            let given: Vec<Vec<PathBuf>> = heard.borrow().iter().filter_map(|h| if let Heard::Files(paths) = h { Some(paths.clone()) } else { None }).collect();
            check("the plugin is given the path of each, in the order they were dropped", given == [dropping.to_vec()], &format!("{given:?}"));
            let place = |wanted: &dyn Fn(&Heard) -> bool| heard.borrow().iter().position(|h| wanted(h));
            let files_at = place(&|h| matches!(h, Heard::Files(_)));
            let message_at = place(&|h| matches!(h, Heard::Said(m) if m["t"] == "dropped"));
            check(
                "the plugin has the paths before the page's next message arrives",
                files_at.is_some() && files_at < message_at,
                &format!("files at {files_at:?}, the next message at {message_at:?}"),
            );

            // the same files beside any other message are not the plugin's to take
            let before = heard.borrow().iter().filter(|h| matches!(h, Heard::Files(_))).count();
            let _ = webview.evaluate_script("window.other()");
            let other = wait("other", 10);
            pump(0.5);
            let after = heard.borrow().iter().filter(|h| matches!(h, Heard::Files(_))).count();
            check("files beside any other message are not taken", other && after == before, &format!("{:?}", heard.borrow()));
        }
        drop(webview);
        pump(0.5);
        finish(&folder, failed);
    }

    /// The test's files are removed, and the process ends: 1 if any check failed.
    fn finish(folder: &Path, failed: u32) -> ! {
        let _ = std::fs::remove_dir_all(folder);
        println!("{failed} failed");
        std::process::exit(i32::from(failed != 0));
    }

    fn serve(request: Request<Vec<u8>>) -> Response<Cow<'static, [u8]>> {
        match request.uri().path() {
            "/index.html" => Response::builder()
                .status(200)
                .header("Content-Type", "text/html")
                .header("Content-Security-Policy", lockdown::CSP)
                .body(Cow::Borrowed(PAGE.as_bytes()))
                .unwrap(),
            _ => Response::builder().status(404).body(Cow::Borrowed(&[][..])).unwrap(),
        }
    }

    /// One of Chromium's drag events (`kind`: dragEnter, dragOver, drop) over the middle of the page, carrying `files`.
    /// Waits for Chromium to have made it.
    fn drag(webview: &WebView, kind: &str, files: &[PathBuf]) -> Result<(), String> {
        let files: Vec<&str> = files.iter().filter_map(|f| f.to_str()).collect();
        // dragOperationsMask 1: a copy, as a drag from Explorer offers
        let event = json!({ "type": kind, "x": 400, "y": 300, "data": { "items": [], "files": files, "dragOperationsMask": 1 } });
        let done: Rc<RefCell<Option<Result<(), String>>>> = Rc::default();
        let answer = done.clone();
        // SAFETY: a WebView2 call on the web view's thread, with a live web view; the handler runs on this thread
        // while pump() handles its messages.
        unsafe {
            webview
                .webview()
                .CallDevToolsProtocolMethod(
                    &HSTRING::from("Input.dispatchDragEvent"),
                    &HSTRING::from(event.to_string()),
                    &CallDevToolsProtocolMethodCompletedHandler::create(Box::new(move |result, _| {
                        *answer.borrow_mut() = Some(result.map_err(|e| e.to_string()));
                        Ok(())
                    })),
                )
                .map_err(|e| format!("{kind} could not be asked for: {e}"))?;
        }
        let until = Instant::now() + Duration::from_secs(10);
        while done.borrow().is_none() && Instant::now() < until {
            pump(0.05);
        }
        done.borrow_mut().take().unwrap_or_else(|| Err("no answer in 10 s".into())).map_err(|why| format!("{kind}: {why}"))
    }
}

/// The web view's parent window, which is never shown, and pump(), which handles the thread's messages for a while
/// (as tests/outbound.rs has them).
#[cfg(windows)]
mod window {
    use std::num::NonZeroIsize;
    use std::time::{Duration, Instant};

    use raw_window_handle::{HandleError, HasWindowHandle, RawWindowHandle, Win32WindowHandle, WindowHandle};
    use windows::Win32::Foundation::{HWND, LPARAM, LRESULT, WPARAM};
    use windows::Win32::System::LibraryLoader::GetModuleHandleW;
    use windows::Win32::UI::WindowsAndMessaging::{
        CreateWindowExW, DefWindowProcW, DispatchMessageW, MSG, PM_REMOVE, PeekMessageW, RegisterClassW, TranslateMessage, WINDOW_EX_STYLE,
        WNDCLASSW, WS_OVERLAPPEDWINDOW,
    };
    use windows::core::w;

    pub struct Parent(HWND);

    unsafe extern "system" fn answer(window: HWND, message: u32, w: WPARAM, l: LPARAM) -> LRESULT {
        unsafe { DefWindowProcW(window, message, w, l) }
    }

    impl Parent {
        pub fn new() -> Parent {
            // SAFETY: Win32 calls on this thread; the class name is a static string.
            unsafe {
                let instance = GetModuleHandleW(None).expect("this module");
                let class = WNDCLASSW { lpfnWndProc: Some(answer), hInstance: instance.into(), lpszClassName: w!("SonicPiDroppedTest"), ..Default::default() };
                RegisterClassW(&class);
                let window = CreateWindowExW(
                    WINDOW_EX_STYLE(0),
                    w!("SonicPiDroppedTest"),
                    w!("dropped files test"),
                    WS_OVERLAPPEDWINDOW,
                    0,
                    0,
                    800,
                    600,
                    None,
                    None,
                    Some(instance.into()),
                    None,
                )
                .expect("a window, never shown");
                Parent(window)
            }
        }
    }

    impl HasWindowHandle for Parent {
        fn window_handle(&self) -> Result<WindowHandle<'_>, HandleError> {
            let raw = RawWindowHandle::Win32(Win32WindowHandle::new(NonZeroIsize::new(self.0.0 as isize).ok_or(HandleError::Unavailable)?));
            // SAFETY: the window lives as long as the process.
            Ok(unsafe { WindowHandle::borrow_raw(raw) })
        }
    }

    pub fn pump(seconds: f64) {
        let until = Instant::now() + Duration::from_secs_f64(seconds);
        while Instant::now() < until {
            let mut message = MSG::default();
            // SAFETY: this thread's messages, on this thread.
            unsafe {
                while PeekMessageW(&mut message, None, 0, 0, PM_REMOVE).as_bool() {
                    let _ = TranslateMessage(&message);
                    DispatchMessageW(&message);
                }
            }
            std::thread::sleep(Duration::from_millis(5));
        }
    }
}
