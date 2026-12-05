// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//! Windows: the paths of files a person dropped on the page, which a page is never told.
//!
//! On macOS the plugin sees a drop before the page does (wry's drag and drop handler, the plugin's lib.rs). On Windows
//! that handler would replace WebView2's own drag and drop, and the page's own dragging would stop working. So there
//! the page hands the dropped File objects over instead: WebView2 lets a page post a message with DOM objects beside
//! it (chrome.webview.postMessageWithAdditionalObjects), and gives native code each File with its path.
//!
//! This widens nothing for the page. It can only hand over File objects it already holds, which are files a person
//! dropped on it or chose for it, and it is told nothing back here: the plugin answers the page's own request with
//! those paths (lib.rs droppedPaths), as it does on macOS. Messages from anywhere but the page's own files are left
//! alone (crate::from_page), as the plugin's IPC handler leaves them. tests/dropped.rs drops a file and a folder on a
//! real WebView2 and checks the paths arrive.

use std::path::PathBuf;

use webview2_com::Microsoft::Web::WebView2::Win32::{ICoreWebView2File, ICoreWebView2WebMessageReceivedEventArgs, ICoreWebView2WebMessageReceivedEventArgs2};
use webview2_com::{WebMessageReceivedEventHandler, take_pwstr};
use windows_core::{Interface, PWSTR};
use wry::{WebView, WebViewExtWindows};

/// The message the page posts with the dropped files beside it (the plugin's bridge.js droppedPaths), exactly. wry's
/// IPC handler is given it too, as it is given every message, so the plugin takes it quietly (lib.rs page_message).
pub const FILES_MESSAGE: &str = r#"{"t":"droppedFiles"}"#;

/// Whether a message from `source` saying `message` is the page handing over files.
fn hands_over(source: &str, message: &str) -> bool {
    crate::from_page(source) && message == FILES_MESSAGE
}

/// From now on, `take` is given the paths of the files the page hands over, each time it does: only files with a path
/// (one the page made itself has none), in the order the page had them. The page's messages reach wry's IPC handler
/// first and this after it, so the paths are there before the page's next message is handled.
pub fn files_from_page(webview: &WebView, take: impl Fn(Vec<PathBuf>) + 'static) -> Result<(), String> {
    let mut token = 0i64;
    // SAFETY: a WebView2 call on the thread that created the web view, which is live; the handler runs on that thread,
    // with that event's arguments.
    unsafe {
        webview
            .webview()
            .add_WebMessageReceived(
                &WebMessageReceivedEventHandler::create(Box::new(move |_, args| {
                    if let Some(paths) = args.as_ref().and_then(|args| handed_over(args)) {
                        take(paths);
                    }
                    Ok(())
                })),
                &mut token,
            )
            .map_err(|e| format!("the page's dropped files could not be listened for: {e}"))
    }
}

/// The paths of the files beside a message, if it is the page handing files over: None for any other message, and
/// for one from anywhere but the page's own files.
///
/// # Safety
/// On the web view's thread, in its WebMessageReceived handler, with that event's `args`.
unsafe fn handed_over(args: &ICoreWebView2WebMessageReceivedEventArgs) -> Option<Vec<PathBuf>> {
    // SAFETY (each): WebView2 calls, as the caller says; each string is WebView2's to give and ours to free (take_pwstr).
    unsafe {
        let mut source = PWSTR::null();
        args.Source(&mut source).ok()?;
        let source = take_pwstr(source);
        // a message that isn't a string is not this one: the call fails for it
        let mut message = PWSTR::null();
        args.TryGetWebMessageAsString(&mut message).ok()?;
        if !hands_over(&source, &take_pwstr(message)) {
            return None;
        }
        // WebView2 before 1.0.1518 has no objects beside a message; the lockdown needs one far newer (ICoreWebView2_22 in
        // win.rs handle_requests())
        let objects = args.cast::<ICoreWebView2WebMessageReceivedEventArgs2>().ok()?.AdditionalObjects().ok()?;
        let mut count = 0u32;
        objects.Count(&mut count).ok()?;
        let mut paths = Vec::new();
        for i in 0..count {
            // only a File has a path: anything else the page put beside the message is passed over
            let Some(file) = objects.GetValueAtIndex(i).ok().and_then(|object| object.cast::<ICoreWebView2File>().ok()) else {
                continue;
            };
            let mut path = PWSTR::null();
            if file.Path(&mut path).is_ok() {
                let path = take_pwstr(path);
                if !path.is_empty() {
                    paths.push(PathBuf::from(path));
                }
            }
        }
        Some(paths)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_the_pages_own_files_hand_files_over_and_only_by_that_message() {
        assert!(hands_over("sonic-pi://app/code.html", FILES_MESSAGE));
        assert!(hands_over(crate::PAGE, FILES_MESSAGE));
        // a frame the page made (blob:, data:), or anything else that got into the web view, has no reason to
        for source in ["blob:sonic-pi://app/1234", "data:text/html,x", "about:blank", "https://example.com/", "sonic-pi://other/", ""] {
            assert!(!hands_over(source, FILES_MESSAGE), "{source}");
        }
        // any other message is the plugin's IPC handler's alone, whatever is beside it
        for message in ["", "{}", r#"{"t":"droppedPaths","id":1,"names":[]}"#, r#"{"t":"droppedFiles","more":1}"#, r#" {"t":"droppedFiles"}"#, "droppedFiles"] {
            assert!(!hands_over(crate::PAGE, message), "{message}");
        }
    }

    #[test]
    fn the_message_is_the_one_the_page_makes() {
        // bridge.js posts this very text; JSON.stringify({ t: "droppedFiles" }) makes it too
        assert_eq!(FILES_MESSAGE, "{\"t\":\"droppedFiles\"}");
    }
}
