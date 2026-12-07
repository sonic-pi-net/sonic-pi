// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//! The web view's parent window, which is never shown, and pump(), which runs the thread's run loop (macOS) or handles
//! its messages (Windows) for a while. The tests in this folder share it: `#[path = "common/window.rs"] mod window;`.

#[cfg(target_os = "macos")]
mod platform {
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

#[cfg(windows)]
mod platform {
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

pub use platform::{Parent, pump};
