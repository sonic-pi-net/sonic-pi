// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//! macOS: two defences, both set in the configuration create() makes the web view from.
//!
//! - No network hosts allowed, so WebKit's loader refuses every http, https, ws and wss request (WebCore's
//!   NetworkLoadPolicy). The page's own scheme, blob: and data: aren't affected.
//! - WebRTC off: no other defence covers it, and an RTCPeerConnection sends packets to whatever address the page gives
//!   it.
//!
//! WebKit has no public setting for either, so locked_configuration() uses WKWebViewConfiguration's private
//! _setAllowedNetworkHosts: (macOS 12+) and WKPreferences' private _setPeerConnectionEnabled:. Both only take effect
//! when the web view is created from the configuration, which is why create() hands it to wry
//! (with_webview_configuration) rather than changing the web view afterwards. If a macOS version doesn't have them,
//! create() returns Err and no web view is created, and tests/outbound.rs fails on that version.

use std::borrow::Cow;
use std::path::Path;

use objc2::rc::Retained;
use objc2::{MainThreadMarker, msg_send, sel};
use objc2_foundation::{NSObjectProtocol, NSSet, NSString};
use objc2_web_kit::{WKPreferences, WKWebViewConfiguration};
use raw_window_handle::HasWindowHandle;
use wry::http::{Request, Response};
use wry::{WebView, WebViewBuilder, WebViewBuilderExtMacos};

/// Creates the web view from a configuration with no network hosts allowed and WebRTC off, with `serve` answering
/// the plugin's scheme (through wry), and loads `url`.
pub(crate) fn create(
    builder: WebViewBuilder<'_>,
    parent: &impl HasWindowHandle,
    url: &str,
    serve: impl Fn(Request<Vec<u8>>) -> Response<Cow<'static, [u8]>> + Send + Sync + 'static,
    _log: impl Fn(&str) + Clone + 'static,
    _webview2_folder: Option<&Path>,
) -> Result<WebView, String> {
    let webview = builder
        .with_webview_configuration(locked_configuration()?)
        .with_custom_protocol(crate::SCHEME.to_owned(), move |_, request| serve(request))
        .build_as_child(parent)
        .map_err(|e| e.to_string())?;
    webview.load_url(url).map_err(|e| format!("the page could not be loaded: {e}"))?;
    Ok(webview)
}

/// A configuration with no network hosts allowed and WebRTC off. Err if this macOS's WebKit doesn't have either
/// setting, or a setting didn't take.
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
        webrtc_off(&config.preferences())?;
        Ok(config)
    }
}

/// Turns WebRTC off in `preferences`, for the page and its iframes. Err if this WebKit has no setting for it.
fn webrtc_off(preferences: &WKPreferences) -> Result<(), String> {
    // SAFETY: on the main thread; the preferences respond to both selectors (checked).
    unsafe {
        if !preferences.respondsToSelector(sel!(_setPeerConnectionEnabled:)) || !preferences.respondsToSelector(sel!(_peerConnectionEnabled)) {
            return Err("this macOS's WebKit has no setting to turn WebRTC off".into());
        }
        let _: () = msg_send![preferences, _setPeerConnectionEnabled: false];
        let on: bool = msg_send![preferences, _peerConnectionEnabled];
        if on { Err("WebRTC stayed on".into()) } else { Ok(()) }
    }
}
