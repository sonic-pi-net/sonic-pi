// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//! Stops the page in the plugin's web view connecting to anything outside the plugin's bundle: the internet, the
//! local network, or other services on this machine. The page holds the user's code buffers and can ask the plugin to
//! run code, so if a script we didn't write ever ran in it, it mustn't be able to send anything out.
//!
//! create() makes the web view with all the defences in place. ALLOWED lists the URL prefixes the page may use.
//!
//! - The page's address is `sonic-pi://app/`, the plugin's own URL scheme, on both platforms, never a domain name.
//! - CSP: the Content-Security-Policy the plugin sends with each page file (serve() in the plugin's lib.rs).
//! - A navigation handler that refuses any URL not in ALLOWED.
//! - On macOS, the web view is created with no network hosts allowed, and with WebRTC, media devices (the microphone,
//!   the camera and the screen) and speech recognition off (mac.rs).
//! - A permission handler (permission()) that denies the microphone, the camera, the screen and every other
//!   permission but reading the clipboard.
//! - On Windows, all of WebView2's traffic goes to a proxy that refuses connections, WebRTC may connect only through
//!   that proxy, and a request filter answers every request not in ALLOWED with a 403. WebView2 lists only fake
//!   microphones and cameras, and reads only fake audio from a microphone (win.rs).
//! - The files the page saves and opens go through the plugin, which shows the system's Save and Open dialogs
//!   (files.rs). Every download is refused.
//!
//! Only add to ALLOWED with a comment giving the reason. The unit test below checks the exact list, so a new entry
//! needs a test change too. tests/outbound.rs creates a real web view and checks that none of 21 ways of connecting
//! out gets through.
#![cfg(any(target_os = "macos", windows))]

use std::borrow::Cow;
use std::path::Path;

use raw_window_handle::HasWindowHandle;
use wry::http::{Request, Response};
use wry::{PermissionKind, PermissionResponse, WebView, WebViewBuilder};

#[cfg(target_os = "macos")]
mod mac;
#[cfg(target_os = "macos")]
use mac as platform;
#[cfg(windows)]
mod win;
#[cfg(windows)]
use win as platform;
// Windows: the paths of files a person dropped on the page, which the page hands over itself (dropped.rs says why).
#[cfg(windows)]
mod dropped;
#[cfg(windows)]
pub use dropped::{FILES_MESSAGE, files_from_page};
// The files the page saves and opens, through the system's dialogs, which the plugin shows (files.rs).
mod files;
pub use files::{Dialog, NAME_HEADER, Picked};

/// The plugin's own URL scheme, which the page's files are served under. On macOS wry serves it. On Windows wry would
/// turn it into an https:// address with a domain name, so win.rs registers it with WebView2 itself and serves it.
pub const SCHEME: &str = "sonic-pi";

/// The URL of the page's own files.
pub const PAGE: &str = "sonic-pi://app/";

/// Where the page sends a file it saves, in a POST, with the file's name and size in the query (files.rs). Under
/// /__plugin/, with the plugin's other addresses, which are none of the page's files.
pub const SAVE: &str = "sonic-pi://app/__plugin/save";

/// Where the page asks for a file to open, in a POST, with the kinds of file it takes in the query (files.rs).
pub const OPEN: &str = "sonic-pi://app/__plugin/open";

/// The prefix of blob URLs the page creates: blob: followed by the page's origin.
const BLOB: &str = "blob:sonic-pi://app/";

/// The URL prefixes the page may use, each with the reason. None of them reaches a network.
pub const ALLOWED: [(&str, &str); 3] = [
    (PAGE, "the page's own files, which the plugin serves from its bundle"),
    (BLOB, "blob URLs the page creates, for a file it saves or a worker's script"),
    ("data:", "data URLs in the page itself, for its fonts and images"),
];

/// Whether `url` starts with one of the prefixes in ALLOWED.
pub fn allowed(url: &str) -> bool {
    ALLOWED.iter().any(|(start, _)| url.starts_with(start))
}

/// Whether a message to the plugin comes from one of the page's own files. The plugin's IPC handler (attach() in the
/// plugin's lib.rs) only accepts messages for which this is true. Stricter than allowed(): blob: and data: iframes
/// have no reason to message the plugin.
pub fn from_page(url: &str) -> bool {
    url.starts_with(PAGE)
}

/// The Content-Security-Policy the plugin sends with each page file. Its sources are the ones in ALLOWED (sonic-pi: is
/// the plugin's own URL scheme, which only the plugin serves). 'unsafe-inline' and 'wasm-unsafe-eval' let the page run
/// its own inline scripts and WebAssembly.
pub const CSP: &str = "default-src sonic-pi: blob: data: 'unsafe-inline' 'wasm-unsafe-eval'; \
    connect-src sonic-pi: blob: data:; worker-src sonic-pi: blob:";

/// Creates the page's web view as a child of `parent`, with every defence in place, and loads `url`, which must be one
/// of the page's own. `serve` answers requests for the page's files. `log` gets each navigation and request the
/// defences refuse, and on Windows a line as each step of starting WebView2 starts and ends, with the time it took.
/// `webview2_folder` is WebView2's data folder on Windows; WebKit on macOS keeps its own. `ask` is asked to show the
/// system's Save or Open dialog for each file the page saves or opens (files.rs), one at a time, and picks the Picked
/// it is given when the dialog closes.
///
/// Give the builder no URL, HTML or custom protocol of its own: create() adds the page's. New windows need no handler:
/// wry denies every new-window request when none is set, on both platforms. Err: no web view is created.
pub fn create(
    builder: WebViewBuilder<'_>,
    parent: &impl HasWindowHandle,
    url: &str,
    serve: impl Fn(Request<Vec<u8>>) -> Response<Cow<'static, [u8]>> + Send + Sync + 'static,
    log: impl Fn(&str) + Clone + 'static,
    webview2_folder: Option<&Path>,
    ask: impl FnMut(Dialog<'_>, Picked) + 'static,
) -> Result<WebView, String> {
    if !allowed(url) {
        return Err(format!("{url} is not one of the page's own"));
    }
    let (refused, refused_download) = (log.clone(), log.clone());
    let builder = builder
        .with_navigation_handler(move |url| {
            let ours = allowed(&url);
            if !ours {
                refused(&format!("refused navigation to {}", shown(&url)));
            }
            ours
        })
        .with_permission_handler(permission)
        // the page saves its files through the plugin (files.rs), never as downloads
        .with_download_started_handler(move |url, _| {
            refused_download(&format!("refused a download of {}", shown(&url)));
            false
        });
    platform::create(builder, parent, url, serve, files::Files::new(ask, log.clone()), log, webview2_folder)
}

/// The answer to the page's request for a permission. It may read the clipboard, for the editor's paste: WebView2 asks
/// for that, and WebKit asks no handler. Saving with the system's Save dialog (showSaveFilePicker, which WebView2 has)
/// can ask for file access, which gets WebView2's own prompt, as it does without a handler. Everything else is denied,
/// including kinds wry adds later: the plugin's page uses no microphone, camera, screen capture, location, MIDI (the
/// plugin's MIDI comes from the DAW), notifications or sensors, and a script we didn't write mustn't get them. Without
/// a handler, wry grants the microphone and the camera on macOS.
pub fn permission(kind: PermissionKind) -> PermissionResponse {
    match kind {
        PermissionKind::ClipboardRead => PermissionResponse::Allow,
        PermissionKind::FileSystemAccess => PermissionResponse::Default,
        _ => PermissionResponse::Deny,
    }
}

/// A URL as the log has it: no query or fragment, as a share link carries the user's code in its fragment. What it
/// had in their place is marked `?…` or `#…`.
pub(crate) fn shown(url: &str) -> String {
    match url.find(['?', '#']) {
        Some(at) => format!("{}{}…", &url[..at], &url[at..=at]),
        None => url.to_owned(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_url_in_the_log_keeps_none_of_its_query_or_fragment() {
        assert_eq!(shown("https://sonic-pi.net/code.html#code=cGxheSA2MA"), "https://sonic-pi.net/code.html#…");
        assert_eq!(shown("https://example.com/find?name=ada#top"), "https://example.com/find?…");
        assert_eq!(shown("https://example.com/a.js"), "https://example.com/a.js");
    }

    #[test]
    fn allowed_accepts_only_the_bundle_blob_and_data_urls() {
        // If this list changes, give the reason beside the new entry in ALLOWED.
        assert_eq!(ALLOWED.map(|(start, _)| start), ["sonic-pi://app/", "blob:sonic-pi://app/", "data:"]);

        for page in ["code.html", "tutorial-03.html#intro", "info/license.html?from=about", ""] {
            assert!(allowed(&format!("{PAGE}{page}")), "{PAGE}{page}");
        }
        assert!(allowed(&format!("{BLOB}6c1f0e7a-2b1d-4c6e-9a51-1f0d2c3b4a59")), "a blob URL the page created");
        assert!(allowed("data:font/woff2;base64,d09GMgABAAAAAA"), "a font in the page");

        // URLs that start like the page's but have another host, and the addresses the page used to have
        let host = PAGE.trim_end_matches('/');
        let elsewhere = [
            format!("{host}.example.com/code.html"),
            format!("{host}@example.com/code.html"),
            format!("{host}lication/code.html"),
            format!("{host}:8080/code.html"),
            format!("blob:{BLOB}6c1f0e7a"),
            "sonicpi://app/code.html".to_owned(),
            "https://sonicpi.app/code.html".to_owned(),
            "https://sonic-pi.app/code.html".to_owned(),
            "https://sonic-pi.net/".to_owned(),
            "https://www.youtube.com/embed/abc".to_owned(),
            "sonic-pi://elsewhere/code.html".to_owned(),
            "http://127.0.0.1:4557/".to_owned(),
            "ws://localhost:8080/".to_owned(),
            "file:///etc/passwd".to_owned(),
            "javascript:alert(1)".to_owned(),
            "about:blank".to_owned(),
            "blob:https://example.com/6c1f0e7a".to_owned(),
            "blob:null/6c1f0e7a".to_owned(),
            String::new(),
        ];
        for url in &elsewhere {
            assert!(!allowed(url), "{url}");
            assert!(!from_page(url), "{url}");
        }

        // the plugin only accepts messages from the page's own files
        assert!(from_page(&format!("{PAGE}code.html")));
        assert!(!from_page(&format!("{BLOB}6c1f0e7a")), "a blob URL the page created");
        assert!(!from_page("data:text/html,<script>window.ipc.postMessage('{}')</script>"), "a data: iframe");
    }

    #[test]
    fn permission_allows_clipboard_reads_prompts_for_file_access_and_denies_the_rest() {
        assert_eq!(permission(PermissionKind::ClipboardRead), PermissionResponse::Allow);
        assert_eq!(permission(PermissionKind::FileSystemAccess), PermissionResponse::Default);
        for kind in [
            PermissionKind::Microphone,
            PermissionKind::Camera,
            PermissionKind::DisplayCapture,
            PermissionKind::Geolocation,
            PermissionKind::Midi,
            PermissionKind::Notifications,
            PermissionKind::Sensors,
            PermissionKind::MediaKeySystemAccess,
            PermissionKind::LocalFonts,
            PermissionKind::WindowManagement,
            PermissionKind::PointerLock,
            PermissionKind::AutomaticDownloads,
            PermissionKind::Autoplay,
            PermissionKind::Other,
        ] {
            assert_eq!(permission(kind), PermissionResponse::Deny, "{kind}");
        }
    }

    #[test]
    fn csp_sources_are_all_in_allowed() {
        let mut sources = 0;
        for directive in CSP.split(';') {
            for source in directive.split_whitespace().skip(1) {
                if source.starts_with('\'') {
                    assert!(["'unsafe-inline'", "'wasm-unsafe-eval'"].contains(&source), "{source}");
                    continue;
                }
                // each source is a scheme that covers no more than an entry in ALLOWED
                assert!(["sonic-pi:", "blob:", "data:"].contains(&source), "{source}");
                sources += 1;
            }
        }
        assert_eq!(sources, 8, "every source in the CSP was checked");
        for directive in ["default-src", "connect-src", "worker-src"] {
            assert!(CSP.split(';').any(|d| d.trim_start().starts_with(directive)), "{directive}");
        }
    }
}
