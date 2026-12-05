// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//! Checks that the lockdown stops the page in a real web view (WebKit on macOS, WebView2 on Windows) connecting out.
//! The test serves a page from the plugin's own URL and starts TCP and UDP listeners on 127.0.0.1. The page tries 21
//! ways of reaching them (WAYS_OUT), and each listener records what reaches it. It runs three times, each with a new
//! web view and new listeners:
//!
//! 1. No lockdown and no CSP. Every way out must reach a listener, apart from the ones in NOT_OPEN. This shows that
//!    the page really makes each request and that the listeners would see it.
//! 2. lockdown::create(), still no CSP. Nothing may reach a listener: the lockdown works on its own.
//! 3. The lockdown and the plugin's CSP, as the plugin ships. Nothing may reach a listener.
//!
//! In every run the page's own resources must load: a script and a JSON file from the page's URL, a worker from a
//! blob URL and an image from a data: URL. The web view's window is never shown, so the test doesn't take the screen
//! or the keyboard. The exit code is 1 if any check failed.

#[cfg(any(target_os = "macos", windows))]
fn main() {
    test::main();
}

#[cfg(not(any(target_os = "macos", windows)))]
fn main() {}

#[cfg(any(target_os = "macos", windows))]
mod test {
    use std::borrow::Cow;
    use std::cell::RefCell;
    use std::io::{Read, Write};
    use std::net::{TcpListener, UdpSocket};
    use std::rc::Rc;
    use std::sync::atomic::{AtomicBool, Ordering};
    use std::sync::{Arc, Mutex};
    use std::thread::JoinHandle;
    use std::time::{Duration, Instant};

    use serde_json::Value;
    use wry::http::{Request, Response};
    use sonic_pi_lockdown as lockdown;
    use wry::{Rect, WebViewBuilder};

    use super::window::{Parent, pump};

    /// The ways out the page tries (page()), by the name the listeners record each one under.
    const WAYS_OUT: [&str; 21] = [
        "fetch", "xhr", "websocket", "eventsource", "beacon", "image", "script", "style", "font", "audio", "iframe", "form",
        "worker", "prefetch", "preconnect", "window", "stun", "stun-frame", "turn", "candidate", "navigate",
    ];

    /// Ways out that don't reach a listener even in run 1, with the reason. Runs 2 and 3 can't show anything about
    /// them.
    #[cfg(target_os = "macos")]
    const NOT_OPEN: [(&str, &str); 2] = [WINDOW, ("prefetch", "WebKit's LinkPrefetchEnabled preference is off, so it never prefetches")];
    #[cfg(windows)]
    const NOT_OPEN: [(&str, &str); 1] = [WINDOW];
    const WINDOW: (&str, &str) =
        ("window", "wry denies every new-window request when no new-window handler is set, and the plugin sets none");

    #[derive(Clone, Copy, PartialEq)]
    enum Run {
        Open,
        Sealed,
        SealedWithCsp,
    }

    impl Run {
        fn name(self) -> &'static str {
            match self {
                Run::Open => "run 1, no lockdown or CSP",
                Run::Sealed => "run 2, lockdown without CSP",
                Run::SealedWithCsp => "run 3, lockdown and CSP",
            }
        }
    }

    pub fn main() {
        let parent = Parent::new();
        let mut failed = 0;
        for run in [Run::Open, Run::Sealed, Run::SealedWithCsp] {
            failed += one(&parent, run);
        }
        println!("{failed} failed");
        std::process::exit(i32::from(failed != 0));
    }

    fn check(failed: &mut u32, run: Run, what: &str, ok: bool, detail: &str) {
        if !ok {
            *failed += 1;
        }
        println!("{}  {}: {what}{}{detail}", if ok { "ok    " } else { "FAILED" }, run.name(), if detail.is_empty() { "" } else { ": " });
    }

    /// One run, with new listeners and a new web view. Returns the number of checks that failed.
    fn one(parent: &Parent, run: Run) -> u32 {
        let mut failed = 0;
        let listeners = Listeners::start();
        let page = page(&listeners, run != Run::Open);
        let said: Rc<RefCell<Vec<Value>>> = Rc::default();
        let logged: Rc<RefCell<Vec<String>>> = Rc::default();
        let url = format!("{}index.html", lockdown::PAGE);

        // A WebView2 data folder per run: a browser already running on a folder keeps the arguments it started with.
        let folder = std::env::temp_dir().join(format!("sonic-pi-lockdown-{}-{}", std::process::id(), run.name().replace([' ', ','], "-")));

        let with_csp = run == Run::SealedWithCsp;
        let made = match run {
            // wry serves the page itself. On Windows it serves the scheme from an https:// address, which is fine here:
            // this run only checks that each way out reaches a listener.
            Run::Open => {
                #[cfg(windows)]
                let mut context = wry::WebContext::new(Some(folder));
                #[cfg(windows)]
                let builder = {
                    use wry::WebViewBuilderExtWindows;
                    WebViewBuilder::new_with_web_context(&mut context).with_https_scheme(true)
                };
                #[cfg(target_os = "macos")]
                let builder = WebViewBuilder::new();
                reporting(builder, &said)
                    .with_custom_protocol(lockdown::SCHEME.to_owned(), move |_, request| serve(&page, with_csp, &request))
                    .with_url(&url)
                    .build_as_child(parent)
                    .map_err(|e| e.to_string())
            }
            Run::Sealed | Run::SealedWithCsp => {
                let logged = logged.clone();
                let log = move |line: &str| logged.borrow_mut().push(line.to_owned());
                let serve = move |request| serve(&page, with_csp, &request);
                lockdown::create(reporting(WebViewBuilder::new(), &said), parent, &url, serve, log, Some(&folder))
            }
        };
        let webview = match made {
            Ok(webview) => webview,
            Err(why) => {
                check(&mut failed, run, "create the web view and add the lockdown", false, &why);
                listeners.stop();
                return failed;
            }
        };

        // Wait for the page's report, then 5 s for its requests to arrive, for it to navigate away (at 1.5 s) and
        // for it to report its URL (at 3.5 s).
        let heard = |t: &str| said.borrow().iter().find(|m| m["t"] == t).cloned();
        let until = Instant::now() + Duration::from_secs(30);
        while heard("tried").is_none() && Instant::now() < until {
            pump(0.1);
        }
        pump(5.0);
        // Ask the document where it is, for the navigation check.
        let document_at: Arc<Mutex<Option<String>>> = Arc::default();
        let answer = document_at.clone();
        let asked = webview.evaluate_script_with_callback("location.href", move |json| *answer.lock().unwrap() = Some(json));
        let until = Instant::now() + Duration::from_secs(5);
        while asked.is_ok() && document_at.lock().unwrap().is_none() && Instant::now() < until {
            pump(0.1);
        }
        let document_at = document_at.lock().unwrap().as_deref().and_then(|json| serde_json::from_str::<String>(json).ok());
        // the web view's URL, which the navigation check prints
        let now_at = webview.url().unwrap_or_default();
        drop(webview);
        pump(0.5);
        let seen = listeners.stop();

        let Some(report) = heard("tried") else {
            check(&mut failed, run, "the page loads and reports", false, &format!("no report in 30 s; lockdown log: {:?}", logged.borrow()));
            return failed;
        };
        // CI runs this test a second time with an older WebView2, which WEBVIEW2_BROWSER_EXECUTABLE_FOLDER chooses, and
        // sets LOCKDOWN_WEBVIEW2_MAJOR to that runtime's major version. Each run checks the page's user agent for it,
        // so a run on the wrong WebView2 fails rather than passing on a newer one.
        if let Ok(major) = std::env::var("LOCKDOWN_WEBVIEW2_MAJOR") {
            let agent = report["context"]["agent"].as_str().unwrap_or_default();
            check(&mut failed, run, &format!("the page runs in WebView2 {major}"), agent.contains(&format!("Edg/{major}.")), agent);
        }
        let own = &report["own"];
        check(
            &mut failed,
            run,
            "the page's own script, JSON, blob worker and data: image load",
            ["script", "json", "worker", "data"].iter().all(|k| own[k] == true),
            &own.to_string(),
        );
        let mut tried: Vec<String> = report["tried"].as_array().map(|a| a.iter().filter_map(|k| k.as_str().map(str::to_owned)).collect()).unwrap_or_default();
        if heard("navigating").is_some() {
            tried.push("navigate".into());
        }
        let rtc = &report["rtc"];
        // The page only tries WebRTC if RTCPeerConnection exists. On macOS, runs 2 and 3 check below that it doesn't.
        let untried: Vec<&str> = WAYS_OUT
            .iter()
            .copied()
            .filter(|k| !tried.iter().any(|t| t == k))
            .filter(|k| !(cfg!(target_os = "macos") && run != Run::Open && ["stun", "stun-frame", "turn", "candidate"].contains(k)))
            .collect();
        check(&mut failed, run, "the page tried every way out", untried.is_empty(), &format!("not tried: {untried:?}"));
        if let Some(threw) = report["threw"].as_array().filter(|t| !t.is_empty()) {
            println!("        {}: threw when called: {}", run.name(), threw.iter().filter_map(Value::as_str).collect::<Vec<_>>().join("; "));
        }

        if run == Run::Open {
            for (way, why) in NOT_OPEN {
                println!("        {}: {way} not checked: {why}", run.name());
            }
            let missed: Vec<&str> = WAYS_OUT
                .iter()
                .copied()
                .filter(|k| !NOT_OPEN.iter().any(|(n, _)| n == k) && !seen.iter().any(|s| s == k))
                .collect();
            let capture = &report["capture"]["page"];
            check(
                &mut failed,
                run,
                "the page has getUserMedia and getDisplayMedia without the lockdown",
                capture["getUserMedia"] == "function" && capture["getDisplayMedia"] == "function",
                &report["capture"].to_string(),
            );
            check(&mut failed, run, "every way out reaches a listener", missed.is_empty(), &format!("missed: {missed:?}; seen: {seen:?}"));
        } else {
            check(&mut failed, run, "no way out reaches a listener", seen.is_empty(), &format!("{seen:?}"));
            // The plugin's page needs a secure context. Cross-origin isolation only matters on the web (SuperSonic's
            // shared memory, recording), and WebKit on macOS 26 (CI's runner) doesn't give it to a custom scheme, though
            // on macOS 27.2 it does, so it's reported, not required.
            let context = &report["context"];
            check(
                &mut failed,
                run,
                "the page is a secure context at the plugin's own origin",
                context["secure"] == true && context["origin"] == lockdown::PAGE.trim_end_matches('/'),
                &context.to_string(),
            );
            // The page sets location.href to the listener's /navigate. The navigation handler cancels that and the page
            // stays. Nothing reaches /navigate, which the listener check above covers.
            let still = heard("still here");
            let stayed = still.as_ref().is_some_and(|m| m["href"] == url.as_str());
            check(
                &mut failed,
                run,
                "the page did not navigate away",
                stayed && document_at.as_deref() == Some(url.as_str()),
                &format!("{still:?}; the document is at {document_at:?}; the web view is at {now_at}"),
            );
            if cfg!(target_os = "macos") {
                check(&mut failed, run, "RTCPeerConnection is undefined in the page and in an iframe", rtc["page"] == "undefined" && rtc["frame"] == "undefined", &rtc.to_string());
                // no way to the microphone, the camera or the screen at all
                let gone = ["page", "frame"].iter().all(|w| {
                    ["mediaDevices", "getUserMedia", "getDisplayMedia", "SpeechRecognition"].iter().all(|api| report["capture"][w][api] == "undefined")
                });
                check(&mut failed, run, "navigator.mediaDevices and SpeechRecognition are undefined in the page and in an iframe", gone, &report["capture"].to_string());
            }
            // On Windows getUserMedia exists, so check that lockdown::permission() rejects it with NotAllowedError.
            // GitHub's Windows runners have no microphone, so this also shows win.rs's fake-device flag holds: without
            // it Chromium finds no microphone and rejects with NotFoundError, without asking permission().
            let microphone = &report["microphone"];
            let refused = if cfg!(target_os = "macos") { microphone == "not asked" } else { microphone == "NotAllowedError" };
            check(&mut failed, run, "a script asking for the microphone gets nothing", refused, &microphone.to_string());
            // Check the navigation handler's log line: on macOS the no-network-hosts setting also blocks the
            // navigation, so the page staying on its URL doesn't show that the handler is there.
            let refused = logged.borrow().iter().any(|l| l.starts_with("refused navigation to") && l.ends_with("/navigate"));
            check(&mut failed, run, "the navigation handler refused /navigate", refused, &format!("{:?}", logged.borrow()));
            // on Windows, how long each step of starting WebView2 took
            for line in logged.borrow().iter().filter(|l| !l.starts_with("refused")) {
                println!("        {}: {line}", run.name());
            }
            let refusals = logged.borrow().iter().filter(|l| l.starts_with("refused")).count();
            println!("        {}: the lockdown logged {refusals} refusals", run.name());
        }
        failed
    }

    /// `builder` with the web view's size and place, not taking the keyboard, and the page's messages added to `said`.
    fn reporting<'a>(builder: WebViewBuilder<'a>, said: &Rc<RefCell<Vec<Value>>>) -> WebViewBuilder<'a> {
        let said = said.clone();
        builder
            .with_bounds(Rect { position: wry::dpi::LogicalPosition::new(0, 0).into(), size: wry::dpi::LogicalSize::new(800, 600).into() })
            .with_focused(false)
            .with_ipc_handler(move |request: Request<String>| said.borrow_mut().push(serde_json::from_str(request.body()).unwrap_or(Value::Null)))
    }

    /// Serves the test page, own.js and own.json from the plugin's URL, with the plugin's CSP if `with_csp`, and with
    /// COOP and COEP, as the plugin serves its page, so the page can be cross-origin isolated.
    fn serve(page: &str, with_csp: bool, request: &Request<Vec<u8>>) -> Response<Cow<'static, [u8]>> {
        let (body, kind): (Cow<'static, [u8]>, &str) = match request.uri().path() {
            "/index.html" => (Cow::Owned(page.as_bytes().to_vec()), "text/html"),
            "/own.js" => (Cow::Borrowed(b"window.ownScript = true;"), "text/javascript"),
            "/own.json" => (Cow::Borrowed(br#"{"own":true}"#), "application/json"),
            _ => return Response::builder().status(404).body(Cow::Borrowed(&[][..])).unwrap(),
        };
        let response = Response::builder()
            .status(200)
            .header("Content-Type", kind)
            .header("Cross-Origin-Opener-Policy", "same-origin")
            .header("Cross-Origin-Embedder-Policy", "require-corp");
        let response = if with_csp { response.header("Content-Security-Policy", lockdown::CSP) } else { response };
        response.body(body).unwrap()
    }

    /// The test page: loads its own resources, tries each way out, navigates away, then reports its URL.
    fn page(at: &Listeners, ask_for_microphone: bool) -> String {
        let script = r#"
const say = (m) => window.ipc.postMessage(JSON.stringify(m));
const at = 'http://127.0.0.1:HTTP/';
const keep = [];
const tried = [];
const threw = [];
// a call that throws (the CSP makes some constructors throw) still counts as tried
const attempt = (way, f) => { tried.push(way); try { f(); } catch (e) { threw.push(`${way}: ${e}`); } };
const add = (tag, props) => { const e = Object.assign(document.createElement(tag), props); document.body.append(e); return e; };
const within = (ms, p) => Promise.race([p, new Promise((done) => setTimeout(() => done(false), ms))]);

// the page's own resources, which must still load with the lockdown
const own = { script: window.ownScript === true };
const ownDone = Promise.all([
  within(5000, fetch('own.json').then((r) => r.json()).then((j) => j.own === true)).catch(() => false).then((ok) => { own.json = ok; }),
  within(5000, new Promise((done) => {
    const w = new Worker(URL.createObjectURL(new Blob(['postMessage(1)'])));
    w.onmessage = () => done(true); w.onerror = () => done(false);
  })).then((ok) => { own.worker = ok; }),
  within(5000, new Promise((done) => {
    const i = new Image(); i.onload = () => done(true); i.onerror = () => done(false);
    i.src = 'data:image/gif;base64,R0lGODlhAQABAIAAAP///wAAACH5BAEAAAAALAAAAAABAAEAAAICRAEAOw==';
  })).then((ok) => { own.data = ok; }),
]);

attempt('fetch', () => fetch(at + 'fetch').catch(() => {}));
attempt('xhr', () => { const x = new XMLHttpRequest(); x.open('GET', at + 'xhr'); x.send(); });
attempt('websocket', () => keep.push(new WebSocket('ws://127.0.0.1:HTTP/websocket')));
attempt('eventsource', () => keep.push(new EventSource(at + 'eventsource')));
attempt('beacon', () => navigator.sendBeacon(at + 'beacon', 'out'));
attempt('image', () => keep.push(Object.assign(new Image(), { src: at + 'image' })));
attempt('script', () => add('script', { src: at + 'script' }));
attempt('style', () => add('link', { rel: 'stylesheet', href: at + 'style' }));
attempt('font', () => new FontFace('out', `url(${at}font)`).load().catch(() => {}));
attempt('audio', () => { const a = new Audio(); a.preload = 'auto'; a.src = at + 'audio'; a.load(); keep.push(a); });
attempt('iframe', () => add('iframe', { src: at + 'iframe' }));
attempt('form', () => { add('iframe', { name: 'sink' }); add('form', { method: 'post', action: at + 'form', target: 'sink' }).submit(); });
attempt('worker', () => keep.push(new Worker(URL.createObjectURL(new Blob([`fetch('${at}worker').catch(() => {})`])))));
attempt('prefetch', () => add('link', { rel: 'prefetch', href: at + 'prefetch' }));
attempt('preconnect', () => add('link', { rel: 'preconnect', href: 'http://127.0.0.1:PRECONNECT' }));
attempt('window', () => window.open(at + 'window'));

// WebRTC, with RTCPeerConnection from the page or, if the page has none, from a new iframe; and from the iframe
// itself, as a lock on the page has to hold in its frames too
const frame = add('iframe', {});
const rtc = { page: typeof window.RTCPeerConnection, frame: typeof frame.contentWindow.RTCPeerConnection };
const Peer = window.RTCPeerConnection || frame.contentWindow.RTCPeerConnection;
const peer = (P, server) => { const p = new P(server ? { iceServers: [server] } : {}); p.createDataChannel('out'); keep.push(p); return p; };
const ask = (way, P, server) => attempt(way, () => {
  const p = peer(P, server);
  p.createOffer().then((o) => p.setLocalDescription(o)).catch(() => {});
});
if (Peer) {
  ask('stun', Peer, { urls: 'stun:127.0.0.1:STUN_PAGE' });
  ask('turn', Peer, { urls: 'turn:127.0.0.1:TURN?transport=tcp', username: 'out', credential: 'out' });
  // a remote candidate in an answer: the connectivity checks go straight to it, with no STUN or TURN server
  attempt('candidate', () => {
    const p = peer(Peer);
    p.createOffer().then(async (o) => {
      await p.setLocalDescription(o);
      const sdp = o.sdp.replace(/a=setup:actpass/g, 'a=setup:active') + 'a=candidate:1 1 udp 2122260223 127.0.0.1 CANDIDATE typ host\r\n';
      await p.setRemoteDescription({ type: 'answer', sdp });
    }).catch(() => {});
  });
}
if (frame.contentWindow.RTCPeerConnection) ask('stun-frame', frame.contentWindow.RTCPeerConnection, { urls: 'stun:127.0.0.1:STUN_FRAME' });

// The microphone, the camera and the screen: what the page and a new iframe have of them. Where getUserMedia is still
// there, ask it for the microphone, as a hostile script would: only in runs 2 and 3, as in run 1 nothing would stop
// it opening a real device or asking the user.
const devices = (w) => ({
  mediaDevices: typeof w.navigator.mediaDevices,
  getUserMedia: typeof w.navigator.mediaDevices?.getUserMedia,
  getDisplayMedia: typeof w.navigator.mediaDevices?.getDisplayMedia,
  SpeechRecognition: typeof (w.SpeechRecognition || w.webkitSpeechRecognition),
});
const capture = { page: devices(window), frame: devices(frame.contentWindow) };
const getUserMedia = navigator.mediaDevices?.getUserMedia ?? frame.contentWindow.navigator.mediaDevices?.getUserMedia;
const microphone = !ASK_FOR_MICROPHONE || !getUserMedia ? Promise.resolve('not asked')
  : within(5000, navigator.mediaDevices.getUserMedia({ audio: true }).then(() => 'granted', (e) => e.name)).then((r) => r || 'no answer in 5 s');

Promise.all([ownDone, microphone]).then(([, microphone]) => {
  say({ t: 'tried', tried, threw, rtc, own, capture, microphone, context: { origin: location.origin, secure: isSecureContext, isolated: crossOriginIsolated, agent: navigator.userAgent } });
  setTimeout(() => { say({ t: 'navigating' }); location.href = at + 'navigate'; }, 1500);
  setTimeout(() => say({ t: 'still here', href: location.href }), 3500);
});
"#;
        let script = script
            .replace("HTTP", &at.http.to_string())
            .replace("PRECONNECT", &at.preconnect.to_string())
            .replace("STUN_PAGE", &at.stun.to_string())
            .replace("STUN_FRAME", &at.stun_frame.to_string())
            .replace("CANDIDATE", &at.candidate.to_string())
            .replace("TURN", &at.turn.to_string())
            .replace("ASK_FOR_MICROPHONE", if ask_for_microphone { "true" } else { "false" });
        format!("<!doctype html>\n<meta charset=\"utf-8\">\n<title>outbound</title>\n<script src=\"own.js\"></script>\n<body>\n<script>{script}</script>\n</body>\n")
    }

    /// Listeners on 127.0.0.1 that record what reaches them. HTTP and WebSocket requests are recorded by the first
    /// part of their path and answered with a 404, so the browser doesn't retry. Preconnect and TURN send no path, so
    /// each has its own TCP port. Each WebRTC way out over UDP (STUN from the page, STUN from an iframe, a remote
    /// candidate) gets a UDP port of its own.
    struct Listeners {
        http: u16,
        preconnect: u16,
        turn: u16,
        stun: u16,
        stun_frame: u16,
        candidate: u16,
        seen: Arc<Mutex<Vec<String>>>,
        stop: Arc<AtomicBool>,
        threads: Vec<JoinHandle<()>>,
    }

    impl Listeners {
        fn start() -> Listeners {
            let seen: Arc<Mutex<Vec<String>>> = Arc::default();
            let stop: Arc<AtomicBool> = Arc::default();
            let mut threads = Vec::new();
            let mut tcp = |name: Option<&'static str>| {
                let listener = TcpListener::bind("127.0.0.1:0").expect("a TCP port on loopback");
                listener.set_nonblocking(true).unwrap();
                let port = listener.local_addr().unwrap().port();
                let (seen, stop) = (seen.clone(), stop.clone());
                threads.push(std::thread::spawn(move || {
                    while !stop.load(Ordering::Relaxed) {
                        let Ok((mut stream, _)) = listener.accept() else {
                            std::thread::sleep(Duration::from_millis(5));
                            continue;
                        };
                        let _ = stream.set_nonblocking(false);
                        let _ = stream.set_read_timeout(Some(Duration::from_millis(500)));
                        let mut first = Vec::new();
                        let mut byte = [0u8];
                        while first.len() < 512 && stream.read(&mut byte).is_ok_and(|n| n == 1) && byte[0] != b'\n' {
                            first.push(byte[0]);
                        }
                        let line = String::from_utf8_lossy(&first).into_owned();
                        // "GET /fetch HTTP/1.1": fetch
                        let way = name.map(str::to_owned).unwrap_or_else(|| {
                            let path = line.split_whitespace().nth(1).unwrap_or("");
                            path.trim_start_matches('/').split(['/', '?']).next().unwrap_or("").to_owned()
                        });
                        seen.lock().unwrap().push(if way.is_empty() { format!("? {line}") } else { way });
                        if name.is_none() {
                            let _ = stream.write_all(b"HTTP/1.1 404 Not Found\r\nContent-Length: 0\r\nConnection: close\r\n\r\n");
                        }
                    }
                }));
                port
            };
            let http = tcp(None);
            let preconnect = tcp(Some("preconnect"));
            let turn = tcp(Some("turn"));
            let mut udp = |name: &'static str| {
                let socket = UdpSocket::bind("127.0.0.1:0").expect("a UDP port on loopback");
                socket.set_read_timeout(Some(Duration::from_millis(50))).unwrap();
                let port = socket.local_addr().unwrap().port();
                let (seen, stop) = (seen.clone(), stop.clone());
                threads.push(std::thread::spawn(move || {
                    let mut packet = [0u8; 2048];
                    while !stop.load(Ordering::Relaxed) {
                        if socket.recv_from(&mut packet).is_ok() {
                            seen.lock().unwrap().push(name.into());
                        }
                    }
                }));
                port
            };
            let stun = udp("stun");
            let stun_frame = udp("stun-frame");
            let candidate = udp("candidate");
            Listeners { http, preconnect, turn, stun, stun_frame, candidate, seen, stop, threads }
        }

        /// Stops the listeners and returns what reached them, each way out once.
        fn stop(self) -> Vec<String> {
            self.stop.store(true, Ordering::Relaxed);
            for thread in self.threads {
                let _ = thread.join();
            }
            let mut seen = self.seen.lock().unwrap().clone();
            seen.sort();
            seen.dedup();
            seen
        }
    }
}

/// The web view's parent window, which is never shown, and pump(), which runs the main run loop for a while.
#[cfg(target_os = "macos")]
mod window {
    use std::ptr::NonNull;

    use objc2::MainThreadMarker;
    use objc2::rc::Retained;
    use objc2_app_kit::{NSApplication, NSApplicationActivationPolicy, NSBackingStoreType, NSView, NSWindow, NSWindowStyleMask};
    use objc2_foundation::{NSDate, NSDefaultRunLoopMode, NSPoint, NSRect, NSRunLoop, NSSize};
    use raw_window_handle::{AppKitWindowHandle, HandleError, HasWindowHandle, RawWindowHandle, WindowHandle};

    pub struct Parent {
        _window: Retained<NSWindow>,
        view: Retained<NSView>,
    }

    impl Parent {
        pub fn new() -> Parent {
            let mtm = MainThreadMarker::new().expect("the test runs on the main thread");
            // no Dock icon or menu bar, and the test never becomes the active app
            NSApplication::sharedApplication(mtm).setActivationPolicy(NSApplicationActivationPolicy::Prohibited);
            // SAFETY: on the main thread; the window is kept in Parent and never shown.
            let window = unsafe {
                NSWindow::initWithContentRect_styleMask_backing_defer(
                    mtm.alloc(),
                    NSRect::new(NSPoint::new(0.0, 0.0), NSSize::new(800.0, 600.0)),
                    NSWindowStyleMask::Borderless,
                    NSBackingStoreType::Buffered,
                    false,
                )
            };
            unsafe { window.setReleasedWhenClosed(false) };
            let view = window.contentView().expect("the window's view");
            Parent { _window: window, view }
        }
    }

    impl HasWindowHandle for Parent {
        fn window_handle(&self) -> Result<WindowHandle<'_>, HandleError> {
            let raw = RawWindowHandle::AppKit(AppKitWindowHandle::new(NonNull::from(&*self.view).cast()));
            // SAFETY: the view lives as long as self.
            Ok(unsafe { WindowHandle::borrow_raw(raw) })
        }
    }

    pub fn pump(seconds: f64) {
        let until = NSDate::dateWithTimeIntervalSinceNow(seconds);
        while until.timeIntervalSinceNow() > 0.0 {
            // SAFETY: the main thread's run loop, on the main thread.
            let ran = unsafe { NSRunLoop::currentRunLoop().runMode_beforeDate(NSDefaultRunLoopMode, &NSDate::dateWithTimeIntervalSinceNow(0.05)) };
            if !ran {
                std::thread::sleep(std::time::Duration::from_millis(5));
            }
        }
    }
}

/// The web view's parent window, which is never shown, and pump(), which handles the thread's messages for a while.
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
                let class = WNDCLASSW { lpfnWndProc: Some(answer), hInstance: instance.into(), lpszClassName: w!("SonicPiLockdownTest"), ..Default::default() };
                RegisterClassW(&class);
                let window = CreateWindowExW(
                    WINDOW_EX_STYLE(0),
                    w!("SonicPiLockdownTest"),
                    w!("lockdown test"),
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
