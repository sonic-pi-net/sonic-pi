// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//! macOS: everything is set in the configuration create() makes the web view from.
//!
//! - No network hosts allowed, so WebKit's loader refuses every http, https, ws and wss request (WebCore's
//!   NetworkLoadPolicy). The page's own scheme, blob: and data: aren't affected.
//! - WebRTC off: no other defence covers it, and an RTCPeerConnection sends packets to whatever address the page gives
//!   it.
//! - Media devices off: navigator.mediaDevices is gone, and with it getUserMedia (the microphone and the camera),
//!   getDisplayMedia (the screen) and enumerateDevices.
//! - Speech recognition off: SpeechRecognition records from the microphone itself, without getUserMedia.
//!
//! With these off, the page has no way to the microphone, the camera or the screen, whatever script runs in it.
//! The permission handler (crate::permission) denies them as well, should any of them come back.
//!
//! WebKit has no public setting for any of these, so locked_configuration() uses WKWebViewConfiguration's private
//! _setAllowedNetworkHosts: (macOS 12+) and WKPreferences' private _setPeerConnectionEnabled:,
//! _setMediaDevicesEnabled: and _setSpeechRecognitionEnabled:. They only take effect when the web view is created from
//! the configuration, which is why create() hands it to wry (with_webview_configuration) rather than changing the web
//! view afterwards. If a macOS version doesn't have one of them, create() returns Err and no web view is created, and
//! tests/outbound.rs fails on that version.

use std::borrow::Cow;
use std::path::Path;

use dispatch2::MainThreadBound;
use objc2::rc::Retained;
use objc2::{MainThreadMarker, msg_send, sel};
use objc2_foundation::{NSObjectProtocol, NSSet, NSString};
use objc2_web_kit::{WKPreferences, WKWebViewConfiguration};
use raw_window_handle::HasWindowHandle;
use wry::http::{Request, Response};
use wry::{WebView, WebViewBuilder, WebViewBuilderExtMacos};

use crate::files::Files;

/// Creates the web view from locked_configuration(), with `serve` answering the plugin's scheme (through wry) and
/// `files` the files the page saves and opens (crate::files), and loads `url`.
pub(crate) fn create(
    builder: WebViewBuilder<'_>,
    parent: &impl HasWindowHandle,
    url: &str,
    serve: impl Fn(Request<Vec<u8>>) -> Response<Cow<'static, [u8]>> + Send + Sync + 'static,
    files: Files,
    _log: impl Fn(&str) + Clone + 'static,
    _webview2_folder: Option<&Path>,
) -> Result<WebView, String> {
    let mtm = MainThreadMarker::new().ok_or("the web view must be created on the main thread")?;
    // wry's handler may be sent between threads, and `files` may not: WebKit calls the handler on the main thread
    let files = MainThreadBound::new(files, mtm);
    let webview = builder
        .with_webview_configuration(locked_configuration()?)
        .with_asynchronous_custom_protocol(crate::SCHEME.to_owned(), move |_, request, responder| {
            let uri = request.uri().to_string();
            match MainThreadMarker::new() {
                Some(mtm) if crate::files::handles(request.method().as_str(), &uri) => {
                    files.get(mtm).later(uri, request.into_body(), move |answer| responder.respond(answer));
                }
                _ => responder.respond(serve(request)),
            }
        })
        .build_as_child(parent)
        .map_err(|e| e.to_string())?;
    webview.load_url(url).map_err(|e| format!("the page could not be loaded: {e}"))?;
    Ok(webview)
}

/// A configuration with no network hosts allowed, and WebRTC, media devices and speech recognition off. Err if this
/// macOS's WebKit doesn't have one of the settings, or a setting didn't take.
fn locked_configuration() -> Result<Retained<WKWebViewConfiguration>, String> {
    let mtm = MainThreadMarker::new().ok_or("the web view must be created on the main thread")?;
    // SAFETY: on the main thread; each private selector is checked before it's sent, and takes and returns what
    // WebKit's WKWebViewConfigurationPrivate.h declares (an NSSet of NSString).
    unsafe {
        let config = WKWebViewConfiguration::new(mtm);
        if !config.respondsToSelector(sel!(_setAllowedNetworkHosts:)) || !config.respondsToSelector(sel!(_allowedNetworkHosts)) {
            return Err("this macOS's WebKit has no setting to allow no network hosts".into());
        }
        let none = NSSet::<NSString>::new();
        let _: () = msg_send![&*config, _setAllowedNetworkHosts: &*none];
        // nil would mean every host is allowed
        let hosts: Option<Retained<NSSet<NSString>>> = msg_send![&*config, _allowedNetworkHosts];
        if hosts.is_none_or(|hosts| hosts.count() != 0) {
            return Err("the web view's configuration still allows network hosts".into());
        }
        features_off(&config.preferences())?;
        Ok(config)
    }
}

/// Turns one of WebKit's features off in a WKPreferences with its private setter, then checks its getter reads NO.
/// Err if this WebKit has neither selector, or the feature stayed on.
macro_rules! turn_off {
    ($preferences:expr, $set:ident, $get:ident, $what:literal) => {{
        let preferences: &WKPreferences = $preferences;
        if !preferences.respondsToSelector(sel!($set:)) || !preferences.respondsToSelector(sel!($get)) {
            Err(concat!("this macOS's WebKit has no setting to turn ", $what, " off").to_owned())
        } else {
            let _: () = msg_send![preferences, $set: false];
            let on: bool = msg_send![preferences, $get];
            if on { Err(concat!($what, " stayed on").to_owned()) } else { Ok(()) }
        }
    }};
}

/// Turns WebRTC, media devices and speech recognition off in `preferences`, for the page and its iframes.
fn features_off(preferences: &WKPreferences) -> Result<(), String> {
    // SAFETY: on the main thread; each setter takes a BOOL and each getter returns one, and both are checked before
    // they're sent.
    unsafe {
        turn_off!(preferences, _setPeerConnectionEnabled, _peerConnectionEnabled, "WebRTC")?;
        turn_off!(preferences, _setMediaDevicesEnabled, _mediaDevicesEnabled, "media devices")?;
        turn_off!(preferences, _setSpeechRecognitionEnabled, _speechRecognitionEnabled, "speech recognition")?;
    }
    Ok(())
}
