// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//! The window of Sonic Pi Tap: one small page (outlet.html) in a web view made as the editor's is, with every
//! defence of the lockdown. The page shows the channels the outlet sends and turns each on or off, and lists what the
//! Sonic Pis send. The channels are the plugin's parameters (vst3/shell.cpp), which the host can change too, so the page
//! asks for them and keeps none.

use std::borrow::Cow;
use std::ffi::{c_int, c_uint, c_void};
use std::path::Path;
use std::ptr::{self, NonNull};

use sonic_pi_lockdown as lockdown;
use wry::http::{Request, Response};
use wry::{WebView, WebViewBuilder};

use super::instance::Midi as Seen;
use super::{HostView, NEXT_ID, bounds, fence, log, mime, page_files, page_root, webview2_folder};

/// The page, compiled in: it needs nothing of the bundle but the fonts' and themes' folder, and shows without them.
const PAGE: &str = include_str!("outlet.html");
/// Where the page asks what the channels are and what has been sent since it last asked.
const STATE_PATH: &str = "__plugin/outlet";

/// The outlet a window is for, as the shell hands it over (vst3/shell.cpp). `state` is any thread's; `set` is called
/// on the main thread. Both are good until sp_outlet_view_detach returns.
#[repr(C)]
#[derive(Clone, Copy)]
pub struct OutletHost {
    ctx: *mut c_void,
    /// The channels the outlet sends, bit 0 for channel 1, and in bit 16 whether the window's list is shown.
    state: unsafe extern "C" fn(ctx: *mut c_void) -> u32,
    /// The person turned a channel, 1 to 16, on or off.
    set: unsafe extern "C" fn(ctx: *mut c_void, channel: c_int, on: c_int),
    /// The person showed (1) or hid (0) the list of what is sent: the shell asks the host for the window's other size.
    list: unsafe extern "C" fn(ctx: *mut c_void, shown: c_int),
    /// The person showed (1) or hid (0) the help: the window is its taller size while it is shown.
    help: unsafe extern "C" fn(ctx: *mut c_void, shown: c_int),
    /// The window is shown (1), or no longer (0): only while it is does the outlet keep what `seen` gives.
    watch: unsafe extern "C" fn(ctx: *mut c_void, watched: c_int),
    /// The channel messages the Sonic Pis have sent the host since this was last asked, oldest first: how many of
    /// `capacity` were filled. Any thread.
    seen: unsafe extern "C" fn(ctx: *mut c_void, seen: *mut Seen, capacity: u32) -> u32,
}

struct OutletView {
    id: u32,
    webview: WebView,
    host: OutletHost,
}

/// The most messages one answer to the page lists: the rest come with the next.
const SEEN_AT_ONCE: usize = 256;

/// What the page is told when it asks for the state: the channels the outlet sends and whether the list is shown
/// (OutletHost::state), and the messages sent since it last asked, each its bytes.
fn state_json(state: u32, seen: &[Seen]) -> String {
    let seen: Vec<String> = seen.iter().map(|s| format!("{:?}", &s.bytes[..usize::from(s.length).min(3)])).collect();
    format!("{{\"channels\":{},\"list\":{},\"seen\":[{}]}}", state & 0xFFFF, state & (1 << 16) != 0, seen.join(","))
}

/// What a message from the page asks for.
#[derive(Debug, PartialEq)]
enum Picked {
    /// A channel, 1 to 16, turned on or off.
    Channel(c_int, bool),
    /// The list of what is sent, shown or hidden.
    List(bool),
    /// The help, shown or hidden.
    Help(bool),
}

/// What a message from the page asks for. None for anything else.
fn picked(body: &str) -> Option<Picked> {
    let message: serde_json::Value = serde_json::from_str(body).ok()?;
    match message.get("t")?.as_str()? {
        "channel" => {
            let channel = message.get("n")?.as_i64()?;
            let on = message.get("on")?.as_bool()?;
            (1..=16).contains(&channel).then_some(Picked::Channel(channel as c_int, on))
        }
        "list" => Some(Picked::List(message.get("shown")?.as_bool()?)),
        "help" => Some(Picked::Help(message.get("shown")?.as_bool()?)),
        _ => None,
    }
}

/// The answer to a request of the page's for `relative` (page_files::asked): the page itself, the state, and from
/// the bundle's page folder only the themes and the fonts. None: not one of its files.
fn answer(root: Option<&Path>, relative: &str, state: impl FnOnce() -> (u32, Vec<Seen>)) -> Option<(Vec<u8>, &'static str)> {
    match relative {
        "outlet.html" => Some((PAGE.as_bytes().to_vec(), "text/html")),
        STATE_PATH => {
            let (channels, seen) = state();
            Some((state_json(channels, &seen).into_bytes(), "application/json"))
        }
        "theme/themes.json" => Some((page_files::read(root?, relative)?, "application/json")),
        font if font.starts_with("fonts/") => Some((page_files::read(root?, font)?, mime(Path::new(font)))),
        _ => None,
    }
}

fn attach(parent: *mut c_void, width: u32, height: u32, host: OutletHost) -> Result<*mut OutletView, String> {
    let parent = NonNull::new(parent).ok_or("the host gave no view")?;
    // without the bundle's page folder the window still shows, in its own colours
    let root = page_root().ok();
    let id = NEXT_ID.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    let (ctx, state, set, list, help, seen) = (host.ctx as usize, host.state, host.set, host.list, host.help, host.seen);
    let builder = WebViewBuilder::new()
        .with_bounds(bounds(width, height))
        // wry's default activates the whole application, which here is the DAW.
        .with_focused(false)
        .with_accept_first_mouse(true)
        .with_ipc_handler(move |request: Request<String>| {
            fence((), || {
                let from = request.uri().to_string();
                if !lockdown::from_page(&from) {
                    return log(id, &format!("refused a message from {from}"));
                }
                match picked(request.body()) {
                    // SAFETY (all three): the shell's outlet, good until detach, on the main thread.
                    Some(Picked::Channel(channel, on)) => unsafe { set(ctx as *mut c_void, channel, c_int::from(on)) },
                    Some(Picked::List(shown)) => unsafe { list(ctx as *mut c_void, c_int::from(shown)) },
                    Some(Picked::Help(shown)) => unsafe { help(ctx as *mut c_void, c_int::from(shown)) },
                    None => log(id, "a message from the outlet's window that asks for nothing it can"),
                }
            })
        });
    let files = move |request: Request<Vec<u8>>| {
        fence(Response::builder().status(500).body(Cow::Owned(Vec::new())).unwrap(), || {
            let relative = page_files::asked(request.uri().path());
            let found = answer(root.as_deref(), &relative, || {
                let mut sent = [Seen::default(); SEEN_AT_ONCE];
                // SAFETY: the shell's outlet, good until detach; `state` and `seen` are any thread's, and `sent`
                // holds what it is said to hold.
                let (channels, n) = unsafe { (state(ctx as *mut c_void), seen(ctx as *mut c_void, sent.as_mut_ptr(), SEEN_AT_ONCE as u32)) };
                (channels, sent[..(n as usize).min(SEEN_AT_ONCE)].to_vec())
            });
            let response = Response::builder().header("Content-Security-Policy", lockdown::CSP);
            match found {
                Some((bytes, kind)) => response.status(200).header("Content-Type", kind).header("Cache-Control", "no-store").body(Cow::Owned(bytes)).unwrap(),
                None => {
                    log(id, &format!("404 /{relative}"));
                    response.status(404).body(Cow::Owned(Vec::new())).unwrap()
                }
            }
        })
    };
    let url = format!("{}outlet.html", lockdown::PAGE);
    // the page saves and opens no file: a dialog asked for is cancelled (the Picked is dropped)
    let no_dialogs = |_: lockdown::Dialog<'_>, _: lockdown::Picked| {};
    let webview = lockdown::create(builder, &HostView(parent), &url, files, move |line| log(id, line), webview2_folder().as_deref(), no_dialogs)?;
    // SAFETY: the shell's outlet, good until detach.
    unsafe { (host.watch)(host.ctx, 1) };
    log(id, &format!("the Tap window attached {width}x{height}"));
    Ok(Box::into_raw(Box::new(OutletView { id, webview, host })))
}

/// Shows the outlet's window in the host's view `parent`. Null when it could not be shown: the log says why.
#[unsafe(no_mangle)]
pub extern "C" fn sp_outlet_view_attach(parent: *mut c_void, width: c_uint, height: c_uint, host: OutletHost) -> *mut c_void {
    fence(ptr::null_mut(), || match attach(parent, width, height, host) {
        Ok(view) => view.cast(),
        Err(why) => {
            log(0, &format!("the Tap window could not be shown: {why}"));
            ptr::null_mut()
        }
    })
}

#[unsafe(no_mangle)]
pub extern "C" fn sp_outlet_view_resize(view: *mut c_void, width: c_uint, height: c_uint) {
    fence((), || {
        // SAFETY: a view sp_outlet_view_attach made and sp_outlet_view_detach has not yet freed, or null.
        let Some(view) = (unsafe { view.cast::<OutletView>().as_ref() }) else { return };
        if let Err(error) = view.webview.set_bounds(bounds(width, height)) {
            log(view.id, &format!("resize failed: {error}"));
        }
    })
}

#[unsafe(no_mangle)]
pub extern "C" fn sp_outlet_view_detach(view: *mut c_void) {
    fence((), || {
        if view.is_null() {
            return;
        }
        // SAFETY: a view sp_outlet_view_attach made, freed here once, on the main thread.
        let view = unsafe { Box::from_raw(view.cast::<OutletView>()) };
        // SAFETY: the shell's outlet, good until this returns.
        unsafe { (view.host.watch)(view.host.ctx, 0) };
        log(view.id, "the Tap window detached");
    })
}

#[cfg(test)]
mod tests {
    use super::{PAGE, Picked, STATE_PATH, Seen, answer, picked, state_json};

    #[test]
    fn the_page_is_told_the_channels_the_outlet_sends_and_what_has_been_sent() {
        assert_eq!(state_json(0, &[]), r#"{"channels":0,"list":false,"seen":[]}"#);
        assert_eq!(state_json(1 << 16, &[]), r#"{"channels":0,"list":true,"seen":[]}"#);
        // channels 1 and 16, a note on channel 3 and a program change on channel 10
        let seen = [Seen { frame: 0, bytes: [0x92, 60, 100], length: 3 }, Seen { frame: 0, bytes: [0xC9, 5, 0], length: 2 }];
        assert_eq!(state_json(0x8001, &seen), r#"{"channels":32769,"list":false,"seen":[[146, 60, 100],[201, 5]]}"#);
    }

    #[test]
    fn a_message_turns_a_channel_from_1_to_16_on_or_off_or_shows_or_hides_the_list_and_no_other_is_taken() {
        assert_eq!(picked(r#"{"t":"channel","n":1,"on":true}"#), Some(Picked::Channel(1, true)));
        assert_eq!(picked(r#"{"t":"channel","n":16,"on":false}"#), Some(Picked::Channel(16, false)));
        assert_eq!(picked(r#"{"t":"list","shown":false}"#), Some(Picked::List(false)));
        assert_eq!(picked(r#"{"t":"list","shown":true}"#), Some(Picked::List(true)));
        assert_eq!(picked(r#"{"t":"help","shown":true}"#), Some(Picked::Help(true)));
        assert_eq!(picked(r#"{"t":"help","shown":false}"#), Some(Picked::Help(false)));
        for not in [r#"{"t":"channel","n":0,"on":true}"#, r#"{"t":"channel","n":17,"on":true}"#, r#"{"t":"channel","n":3.5,"on":true}"#,
                    r#"{"t":"channel","n":"3","on":true}"#, r#"{"t":"channel","n":3}"#, r#"{"t":"channel","n":3,"on":1}"#,
                    r#"{"t":"channel","on":true}"#, r#"{"t":"run","n":3,"on":true}"#, r#"{"n":3,"on":true}"#,
                    r#"{"t":"list"}"#, r#"{"t":"list","shown":1}"#, r#"{"t":"help"}"#, "3", "", "not json"] {
            assert_eq!(picked(not), None, "{not:?}");
        }
    }

    #[test]
    fn the_window_is_served_its_page_its_state_and_from_the_bundle_only_the_themes_and_fonts() {
        let root = std::env::temp_dir().join(format!("sp-outlet-view-{}", std::process::id()));
        std::fs::create_dir_all(root.join("fonts")).unwrap();
        std::fs::create_dir_all(root.join("theme")).unwrap();
        std::fs::write(root.join("fonts/Hack-Regular.woff2"), b"font").unwrap();
        std::fs::write(root.join("theme/themes.json"), b"{}").unwrap();
        std::fs::write(root.join("code.html"), b"the editor").unwrap();
        std::fs::create_dir_all(root.join("data/toolbar")).unwrap();
        std::fs::write(root.join("data/toolbar/help.png"), b"png").unwrap();
        let ask = |relative: &str| answer(Some(&root), relative, || (3, Vec::new()));
        assert_eq!(ask("outlet.html"), Some((PAGE.as_bytes().to_vec(), "text/html")));
        assert_eq!(ask(STATE_PATH), Some((br#"{"channels":3,"list":false,"seen":[]}"#.to_vec(), "application/json")));
        assert_eq!(ask("fonts/Hack-Regular.woff2"), Some((b"font".to_vec(), "font/woff2")));
        assert_eq!(ask("theme/themes.json"), Some((b"{}".to_vec(), "application/json")));
        // the editor's own page and the rest of the bundle are not this window's
        for not in ["data/toolbar/help.png", "code.html", "app.js", "fonts/../code.html", "__plugin/messages", "__engine/copy", ""] {
            assert_eq!(ask(not), None, "{not:?}");
        }
        // with no page folder the page and its state are still served
        assert!(answer(None, "outlet.html", || (0, Vec::new())).is_some());
        assert!(answer(None, STATE_PATH, || (0, Vec::new())).is_some());
        assert_eq!(answer(None, "theme/themes.json", || (0, Vec::new())), None);
        std::fs::remove_dir_all(&root).unwrap();
    }

    /// The window's icons are drawn as the main page draws its own: the paths its icons.js has, with
    /// its stroke. The help's question mark is the one typed character, in the prose font.
    #[test]
    fn the_windows_icons_are_drawn_as_the_main_pages_are() {
        let icons = include_str!("../../web/app/src/icons.js");
        let from_icons = |name: &str, key: String| {
            let from = icons.find(&key).unwrap_or_else(|| panic!("icons.js has no {name}")) + key.len();
            icons[from..from + icons[from..].find('\'').unwrap()].to_owned()
        };
        let paths = [("x", from_icons("x", "  x: '".into())), ("chevron-right", from_icons("chevron-right", "\"chevron-right\": '".into())),
                     ("chevron-down", from_icons("chevron-down", "\"chevron-down\": '".into()))];
        for (name, path) in paths {
            assert!(PAGE.contains(&format!("stroke-width=\"2\" stroke-linecap=\"butt\" stroke-linejoin=\"miter\" stroke-miterlimit=\"2\" aria-hidden=\"true\">{path}</svg>")), "{name}: {path}");
        }
        // no CSS shape and no typed cross for an icon (icons.js)
        assert!(!PAGE.contains("border-color: transparent") && !PAGE.contains('×'));
    }

    /// The window's sizes, corner and fonts are the main page's own, by name: it sets no size of its own.
    #[test]
    fn the_windows_type_and_corners_are_the_main_pages() {
        let shared = include_str!("../../web/app/src/shared.css");
        let style = include_str!("../../web/app/src/style.css");
        assert!(shared.contains("--t-lead: 19px; --t-ui: 15px; --t-small: 13px; --t-label: 11px;") && shared.contains("--r-s: 4px;"));
        assert!(PAGE.contains(":root { --t-lead: 19px; --t-ui: 15px; --t-small: 13px; --t-label: 11px; --r-s: 4px; }"));
        for font in ["--prose-font: \"IBM Plex Sans\", system-ui, -apple-system, \"Segoe UI\", Roboto, sans-serif;",
                     "--code-font: \"Hack\", \"Cascadia Mono\", \"SF Mono\", Menlo, Consolas, \"Liberation Mono\", monospace;"] {
            assert!(style.contains(font) && PAGE.contains(font), "{font}");
        }
        // a kicker is the main page's
        assert!(shared.contains("font: 700 var(--t-label) / 1.4 var(--prose-font); letter-spacing: 0.1em; text-transform: uppercase;"));
        assert!(PAGE.contains("h2, #toggle { font: 700 var(--t-label)/1.4 var(--prose-font); letter-spacing: 0.1em; text-transform: uppercase;"));
        let sheet = &PAGE[PAGE.find("<style>").unwrap()..PAGE.find("</style>").unwrap()];
        for line in sheet.lines().filter(|l| !l.contains("@font-face") && !l.contains("--prose-font:")) {
            assert!(!line.contains("font-size:"), "a size of its own: {line}");
            if let Some(at) = line.find("font: ") {
                let font = &line[at..];
                assert!(font.starts_with("font: inherit") || (font.contains("var(--t-") && font.contains("-font)")), "a font of its own: {line}");
            }
            assert!(!line.contains("border-radius: ") || line.contains("border-radius: var(--r-s)") || line.contains("border-radius: 50%"), "a corner of its own: {line}");
        }
    }

    #[test]
    fn the_page_asks_for_its_state_at_the_path_it_is_served_at_and_sends_the_message_that_is_read() {
        assert!(PAGE.contains(&format!("fetch(\"/{STATE_PATH}\")")));
        assert!(PAGE.contains(r#"JSON.stringify({ t: "channel", n, on })"#));
        assert!(PAGE.contains(r#"JSON.stringify({ t: "list", shown })"#));
        assert!(PAGE.contains(r#"JSON.stringify({ t: "help", shown })"#));
    }
}
