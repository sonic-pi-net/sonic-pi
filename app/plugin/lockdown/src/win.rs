// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//! Windows: create() makes WebView2's environment itself, so it can:
//!
//! - register the plugin's scheme (crate::SCHEME) with WebView2, as a secure context with a host part, so the page's
//!   address is sonic-pi://app/ as on macOS. wry has no support for WebView2's own custom schemes: it serves a scheme
//!   from an https:// address made from the scheme's name, which is a domain name that anyone could register.
//! - start WebView2's browser with ARGS: all its network traffic goes to a proxy that refuses every connection,
//!   loopback addresses included, and WebRTC only connects through that proxy. The microphones and cameras it lists
//!   are fake ones, and the audio it reads from a microphone is too. Microsoft's WebView2 documentation lists the proxy
//!   flags and --use-fake-device-for-media-stream but says not to use browser flags in production, and doesn't list
//!   the WebRTC flag. tests/outbound.rs is what shows they hold, all but --disable-audio-input, which no page can show
//!   (see the unit test below).
//!
//! Then one request handler, for every request from the page or its workers: it serves sonic-pi://app/ from the
//! plugin's files and answers every other request whose URL isn't in ALLOWED with a 403, before it reaches the network.
//!
//! The proxy and the request handler don't see WebRTC, which sends UDP from WebView2's network service. The
//! --webrtc-ip-handling-policy flag in ARGS blocks it: WebRTC may then connect only through the proxy, which refuses
//! every connection. CI's lockdown job runs tests/outbound.rs in the runner's WebView2 and in the older WebView2 156,
//! and checks that WebRTC reaches none of its listeners in either.

use std::borrow::Cow;
use std::fmt::Write as _;
use std::path::Path;
use std::sync::mpsc;
use std::time::Instant;

use raw_window_handle::HasWindowHandle;
use webview2_com::Microsoft::Web::WebView2::Win32::{
    COREWEBVIEW2_WEB_RESOURCE_CONTEXT_ALL, COREWEBVIEW2_WEB_RESOURCE_REQUEST_SOURCE_KINDS_ALL, CreateCoreWebView2EnvironmentWithOptions,
    ICoreWebView2_22, ICoreWebView2CustomSchemeRegistration, ICoreWebView2Environment, ICoreWebView2EnvironmentOptions,
    ICoreWebView2WebResourceRequest, ICoreWebView2WebResourceResponse,
};
use webview2_com::{
    CoreWebView2CustomSchemeRegistration, CoreWebView2EnvironmentOptions, CreateCoreWebView2EnvironmentCompletedHandler,
    WebResourceRequestedEventHandler, take_pwstr, wait_with_pump,
};
use windows::Win32::Foundation::{E_POINTER, E_UNEXPECTED, ERROR_FILE_NOT_FOUND};
use windows::Win32::UI::Shell::SHCreateMemStream;
use windows_core::{HSTRING, Interface, PCWSTR, PWSTR, w};
use wry::http::{Request, Response};
use wry::{WebView, WebViewBuilder, WebViewBuilderExtWindows, WebViewExtWindows};

use crate::files::Files;

/// Arguments for WebView2's browser process. Setting any replaces wry's defaults, so they're repeated first.
const ARGS: &str = concat!(
    // wry's defaults: no mini menu over selected text or in PDFs, and no SmartScreen, which sends each URL to Microsoft
    "--disable-features=msWebOOUI,msPdfOOUI,msSmartScreenProtection",
    // Send every connection to a proxy on a port where nothing listens, so the connection is refused. Chromium skips
    // the proxy for loopback addresses by default; <-loopback> removes that exception.
    " --proxy-server=http://127.0.0.1:1 --proxy-bypass-list=<-loopback>",
    // WebRTC may only connect through the proxy, so it can't connect at all. Chromium's browser layer reads this one;
    // --force-webrtc-ip-handling-policy is read only by its test shell and headless mode, and did nothing here.
    " --webrtc-ip-handling-policy=disable_non_proxied_udp",
    // Chromium lists only fake microphones and cameras, never the machine's own, so the page can't ask for a real one.
    // A request for one still goes to permission(), which refuses it.
    " --use-fake-device-for-media-stream",
    // Every audio input stream Chromium opens is a fake one, in its audio service too, so the real microphone can't
    // be opened even if a permission were granted.
    " --disable-audio-input",
);

/// Creates the web view in an environment of our own (environment()), adds the request handler, and loads `url`.
pub(crate) fn create(
    builder: WebViewBuilder<'_>,
    parent: &impl HasWindowHandle,
    url: &str,
    serve: impl Fn(Request<Vec<u8>>) -> Response<Cow<'static, [u8]>> + Send + Sync + 'static,
    files: Files,
    log: impl Fn(&str) + Clone + 'static,
    webview2_folder: Option<&Path>,
) -> Result<WebView, String> {
    // Two waits for WebView2, neither with a time limit: for its environment, then for the web view, which waits for
    // WebView2's browser to start. The log gets a line before and after each, so if one never ends, the log shows
    // which.
    let started = Instant::now();
    log("creating WebView2's environment");
    let environment = environment(webview2_folder)?;
    let version = browser_version(&environment)?;
    log(&format!("WebView2 {version}: the environment was ready after {} ms; creating the web view", started.elapsed().as_millis()));
    let webview = builder.with_environment(environment.clone()).build_as_child(parent).map_err(|e| e.to_string())?;
    log(&format!("the web view was ready after {} ms", started.elapsed().as_millis()));
    handle_requests(&webview, environment, &version, serve, files, log)?;
    webview.load_url(url).map_err(|e| format!("the page could not be loaded: {e}"))?;
    Ok(webview)
}

/// A WebView2 environment with the plugin's scheme registered and the browser started with ARGS, using `folder` for
/// its data. Every editor's environment has the same options: a browser already running on the folder with different
/// ones refuses to create another.
fn environment(folder: Option<&Path>) -> Result<ICoreWebView2Environment, String> {
    let options = CoreWebView2EnvironmentOptions::default();
    let scheme = CoreWebView2CustomSchemeRegistration::new(crate::SCHEME.to_owned());
    let (sender, receiver) = mpsc::channel();
    // SAFETY (each): WebView2 calls on this thread, with live objects; the completion handler runs on this thread while
    // wait_with_pump() pumps its messages.
    unsafe {
        options.set_additional_browser_arguments(ARGS.to_owned());
        // a secure context, as https is, so the page can be cross-origin isolated; with a host part, so the page's
        // origin is sonic-pi://app
        scheme.set_treat_as_secure(true);
        scheme.set_has_authority_component(true);
        let scheme: ICoreWebView2CustomSchemeRegistration = scheme.into();
        options.set_scheme_registrations(vec![Some(scheme)]);
        let folder = folder.map(|f| HSTRING::from(f.as_os_str())).unwrap_or_default();
        CreateCoreWebView2EnvironmentWithOptions(
            PCWSTR::null(),
            &folder,
            &ICoreWebView2EnvironmentOptions::from(options),
            &CreateCoreWebView2EnvironmentCompletedHandler::create(Box::new(move |result, environment| {
                let environment = result.and_then(|()| environment.ok_or_else(|| windows_core::Error::from(E_POINTER)));
                sender.send(environment).map_err(|_| windows_core::Error::from(E_UNEXPECTED))
            })),
        )
        .map_err(environment_failed)?;
    }
    wait_with_pump(receiver)
        .map_err(|e| format!("WebView2's environment could not be created: {e:?}"))?
        .map_err(environment_failed)
}

/// Why WebView2's environment couldn't be created, in the words the editor shows (lib.rs notice_text) and the log
/// has. WebView2 answers HRESULT_FROM_WIN32(ERROR_FILE_NOT_FOUND) when it finds no WebView2 Runtime, as its
/// documentation for CreateCoreWebView2EnvironmentWithOptions says, and that is said as what it is.
fn environment_failed(e: windows_core::Error) -> String {
    if e.code() == ERROR_FILE_NOT_FOUND.to_hresult() {
        "Microsoft Edge WebView2 isn't installed".to_owned()
    } else {
        failed("WebView2's environment could not be created")(e)
    }
}

/// `environment`'s WebView2 version, for the log.
fn browser_version(environment: &ICoreWebView2Environment) -> Result<String, String> {
    // SAFETY: a WebView2 call on the thread that created the environment, which is live.
    unsafe {
        let mut version = PWSTR::null();
        environment.BrowserVersionString(&mut version).map_err(failed("WebView2's version could not be read"))?;
        Ok(take_pwstr(version))
    }
}

/// Adds a handler for every request from the page or its workers: a file the page saves or opens goes to `files`, requests
/// for the page's files go to `serve`, and every other request whose URL isn't in ALLOWED gets a 403 and is passed to
/// `log`. WebView2 handles blob: and data: URLs itself.
fn handle_requests(
    webview: &WebView,
    environment: ICoreWebView2Environment,
    version: &str,
    serve: impl Fn(Request<Vec<u8>>) -> Response<Cow<'static, [u8]>> + Send + Sync + 'static,
    files: Files,
    log: impl Fn(&str) + 'static,
) -> Result<(), String> {
    let core = webview.webview();
    // Only ICoreWebView2_22's filter also covers requests from workers, so refuse to use an older WebView2.
    let filtered = core.cast::<ICoreWebView2_22>().map_err(|_| too_old(version))?;
    // SAFETY (each): WebView2 calls, on the thread that created the web view, with live objects.
    unsafe {
        filtered
            .AddWebResourceRequestedFilterWithRequestSourceKinds(w!("*"), COREWEBVIEW2_WEB_RESOURCE_CONTEXT_ALL, COREWEBVIEW2_WEB_RESOURCE_REQUEST_SOURCE_KINDS_ALL)
            .map_err(failed("the filter on every request could not be added"))?;
        let mut token = 0i64;
        core.add_WebResourceRequested(
            &WebResourceRequestedEventHandler::create(Box::new(move |_, args| {
                let Some(args) = args else { return Ok(()) };
                let request = args.Request()?;
                let uri = {
                    let mut uri = PWSTR::null();
                    request.Uri(&mut uri)?;
                    take_pwstr(uri)
                };
                let response = if crate::from_page(&uri) {
                    let method = {
                        let mut method = PWSTR::null();
                        request.Method(&mut method)?;
                        take_pwstr(method)
                    };
                    if crate::files::handles(&method, &uri) {
                        // answered once the event has returned, after the Save or Open dialog (crate::files)
                        let deferral = args.GetDeferral()?;
                        let (args, environment) = (args.clone(), environment.clone());
                        // (the unsafe block this is in covers the closure) SAFETY: on the web view's thread, where
                        // later() runs, with the event's arguments, which WebView2 keeps until the deferral is completed.
                        files.later(uri, body_of(&request), move |answer| {
                            if let Ok(response) = respond(&environment, &answer) {
                                let _ = args.SetResponse(&response);
                            }
                            let _ = deferral.Complete();
                        });
                        return Ok(());
                    }
                    // serve() in the plugin's lib.rs reads the path and the query, and the page's other requests
                    // are GETs, so the request goes without its headers and body
                    match Request::builder().method(method.as_str()).uri(uri.as_str()).body(Vec::new()) {
                        Ok(request) => respond(&environment, &serve(request))?,
                        Err(_) => refuse(&environment, 400, w!("Bad Request"))?,
                    }
                } else if !crate::allowed(&uri) {
                    log(&format!("refused a request for {}", crate::shown(&uri)));
                    refuse(&environment, 403, w!("Forbidden"))?
                } else {
                    return Ok(());
                };
                args.SetResponse(&response)?;
                Ok(())
            })),
            &mut token,
        )
        .map_err(failed("the filter on every request could not be added"))?;
    }
    Ok(())
}

/// The body of a request from the page, read to its end: the bytes of a file the page saves. Empty if it has none.
///
/// # Safety
/// On the web view's thread, during the request's event.
unsafe fn body_of(request: &ICoreWebView2WebResourceRequest) -> Vec<u8> {
    let mut body = Vec::new();
    // SAFETY (each): as the caller says; `buffer` has room for what Read is asked for.
    let Ok(content) = (unsafe { request.Content() }) else { return body };
    let mut buffer = vec![0u8; 1 << 16];
    loop {
        let mut read = 0u32;
        if unsafe { content.Read(buffer.as_mut_ptr().cast(), buffer.len() as u32, Some(&mut read)) }.is_err() || read == 0 {
            return body;
        }
        body.extend_from_slice(&buffer[..read as usize]);
    }
}

/// WebView2's response for `response`: its status, headers and body.
///
/// # Safety
/// On the web view's thread, with a live environment.
unsafe fn respond(environment: &ICoreWebView2Environment, response: &Response<Cow<'static, [u8]>>) -> windows_core::Result<ICoreWebView2WebResourceResponse> {
    let mut headers = String::new();
    for (name, value) in response.headers() {
        if let Ok(value) = value.to_str() {
            let _ = writeln!(headers, "{name}: {value}");
        }
    }
    let body = response.body();
    let reason = HSTRING::from(response.status().canonical_reason().unwrap_or("OK"));
    // SAFETY: as the caller says; the stream copies the body.
    unsafe {
        let stream = if body.is_empty() { None } else { SHCreateMemStream(Some(body)) };
        environment.CreateWebResourceResponse(stream.as_ref(), i32::from(response.status().as_u16()), &reason, &HSTRING::from(headers))
    }
}

/// An empty response with `status`.
///
/// # Safety
/// On the web view's thread, with a live environment.
unsafe fn refuse(environment: &ICoreWebView2Environment, status: i32, reason: PCWSTR) -> windows_core::Result<ICoreWebView2WebResourceResponse> {
    // SAFETY: as the caller says.
    unsafe { environment.CreateWebResourceResponse(None, status, reason, w!("")) }
}

/// Why the editor can't use the WebView2 of `version`: it has no ICoreWebView2_22, whose request filter is the one
/// that covers the page's workers.
fn too_old(version: &str) -> String {
    format!("Microsoft Edge WebView2 {version} is too old")
}

/// The error message for a failed WebView2 call: `what` and the error.
fn failed(what: &'static str) -> impl Fn(windows_core::Error) -> String {
    move |e| format!("{what}: {e}")
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The two ways the editor most often can't use WebView2 are said as what they are, in the words the editor
    /// shows; any other failure is given as WebView2 gave it.
    #[test]
    fn a_missing_or_old_webview2_is_said_as_it_is() {
        let missing = windows_core::Error::from(ERROR_FILE_NOT_FOUND.to_hresult());
        assert_eq!(environment_failed(missing), "Microsoft Edge WebView2 isn't installed");
        let other = environment_failed(windows_core::Error::from(E_UNEXPECTED));
        assert!(other.starts_with("WebView2's environment could not be created: "), "{other}");
        assert_eq!(too_old("121.0.2277.128"), "Microsoft Edge WebView2 121.0.2277.128 is too old");
    }

    #[test]
    fn args_keep_the_microphone_fake() {
        // tests/outbound.rs shows --use-fake-device-for-media-stream holds: on a machine with no microphone, a request
        // for one still reaches permission(). Nothing the page can do shows --disable-audio-input, so this checks it's
        // still there.
        let args: Vec<&str> = ARGS.split(' ').collect();
        assert!(args.contains(&"--use-fake-device-for-media-stream"), "{ARGS}");
        assert!(args.contains(&"--disable-audio-input"), "{ARGS}");
    }
}
