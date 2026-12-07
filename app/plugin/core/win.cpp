// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//
// The Win32 side of the editor, as mac.mm is the AppKit side: the main thread, for what the instance says, and the
// plugin's own path.
//
// Keys: WebView2 is a window of its own (its own process draws it), and while the page has the focus Windows sends
// keys to it, not to the host's window, so there is nothing to route as mac.mm must. The page has every key; the
// host's own shortcuts work when the host has the focus. A host's offer of a key through VST3 (onKeyDown) is
// declined, so the host keeps any it is offered. Ctrl-= / Ctrl-- / Ctrl-0 are WebView2's own zoom.
//
// Full screen: the page in a window of the plugin's own over the whole monitor, as mac.mm does it and for its
// reason (a web view's own full screen stays in the host's floating plugin window). The web view is wry's window
// (WRY_WEBVIEW) with WebView2's inside it; it is given the full screen window for its parent, and the host's
// again on leaving (lib.rs sp_editor_place, which sizes WebView2 too: wry's window does not on its own).
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#ifndef NOMINMAX
#define NOMINMAX
#endif
#include <windows.h>
#include <objbase.h>
#include <shellapi.h>
#include <shobjidl.h>

#include <algorithm>
#include <mutex>
#include <string>

extern "C" void sp_host_note(const char* text);
extern "C" void sp_editor_full_screen(void* editor, int on);
// lib.rs: the editor's web view under `parent`, filling `width` by `height` of its pixels, with the keyboard if `focus`
extern "C" int sp_editor_place(void* editor, void* parent, unsigned width, unsigned height, int focus);

namespace {

struct Monitor {
    HWND host = nullptr;
    void* editor = nullptr;   // lib.rs's
    HWND full = nullptr;      // the page's window while it is full screen
};

constexpr wchar_t kFullClass[] = L"SonicPiPluginFullScreen";
HINSTANCE ownModule();
void setFullScreen(Monitor* monitor, bool on, bool tell);

// The whole of the monitor a window is on, taskbar and all.
RECT monitorOf(HWND window)
{
    MONITORINFO info = {};
    info.cbSize = sizeof info;
    GetMonitorInfoW(MonitorFromWindow(window, MONITOR_DEFAULTTONEAREST), &info);
    return info.rcMonitor;
}

// wry's window for the web view, in whichever window holds it.
HWND webIn(HWND parent)
{
    return FindWindowExW(parent, nullptr, L"WRY_WEBVIEW", nullptr);
}

LRESULT CALLBACK fullProc(HWND window, UINT message, WPARAM w, LPARAM l)
{
    auto* monitor = reinterpret_cast<Monitor*>(GetWindowLongPtrW(window, GWLP_USERDATA));
    const bool ours = monitor && monitor->full == window;   // not yet, as it is made; no longer, as it is put away
    switch (message) {
    // The keyboard is the page's whenever it is this window's: as it is shown, and on coming back to it (Alt-Tab).
    case WM_SETFOCUS:
        if (HWND web = webIn(window)) SetFocus(web);
        return 0;
    case WM_SIZE:
        if (ours && w != SIZE_MINIMIZED) sp_editor_place(monitor->editor, window, LOWORD(l), HIWORD(l), 0);
        return 0;
    // The monitor changed its size under the window: it still covers it.
    case WM_DISPLAYCHANGE:
        if (ours) {
            const RECT r = monitorOf(window);
            SetWindowPos(window, nullptr, r.left, r.top, r.right - r.left, r.bottom - r.top, SWP_NOZORDER | SWP_NOACTIVATE);
        }
        return 0;
    // Alt-F4 here closes full screen, not the page.
    case WM_CLOSE:
        if (ours) setFullScreen(monitor, false, true);
        return 0;
    // Destroyed by another hand than setFullScreen's: with its owner, the host's window, when a host destroys
    // that before it says the editor is removed. The page goes back to the host's view while that still stands
    // (this window's children have not yet gone), so that it is the editor that ends it (lib.rs sp_view_detach),
    // and nothing here is used again.
    case WM_DESTROY:
        if (ours) {
            monitor->full = nullptr;
            if (IsWindow(monitor->host)) {
                RECT r = {};
                GetClientRect(monitor->host, &r);
                sp_editor_place(monitor->editor, monitor->host, (unsigned) r.right, (unsigned) r.bottom, 0);
                sp_editor_full_screen(monitor->editor, 0);
            }
            sp_host_note("full screen off: its window was destroyed with the host's");
        }
        return 0;
    }
    return DefWindowProcW(window, message, w, l);
}

// The page into a window over the whole monitor, or back into the host's view. The host's window is left as it is,
// empty while the page is away. `tell`: the editor is told, and given the keyboard (not as it is being closed).
void setFullScreen(Monitor* monitor, bool on, bool tell)
{
    HWND host = monitor->host;
    if (on == (monitor->full != nullptr)) return;
    if (on) {
        if (!IsWindow(host) || !webIn(host)) return;
        HWND top = GetAncestor(host, GA_ROOT);
        // Made as the host's window is for DPI: a window's parent has to be, and the monitor's rectangle is then
        // in the pixels that window is placed in. A host that follows each monitor's scale gets that monitor's.
        const DPI_AWARENESS_CONTEXT before = SetThreadDpiAwarenessContext(GetWindowDpiAwarenessContext(host));
        const RECT r = monitorOf(top);
        // Owned by the host's window that holds the editor, and not topmost: above that window and the host's
        // main one, as an owned window is, while a dialog of the host's (its Save) still comes up over it, and
        // another application brought forward covers it. Borderless over the whole monitor, which is what has
        // the taskbar step back while this is the window in use. An owned window has no button of its own there.
        HWND window = CreateWindowExW(0, kFullClass, L"Sonic Pi", WS_POPUP | WS_CLIPCHILDREN, r.left, r.top,
                                      r.right - r.left, r.bottom - r.top, top, nullptr, ownModule(), nullptr);
        if (before) SetThreadDpiAwarenessContext(before);
        if (!window) { sp_host_note("full screen: no window could be made for the page"); return; }
        SetWindowLongPtrW(window, GWLP_USERDATA, reinterpret_cast<LONG_PTR>(monitor));
        if (!sp_editor_place(monitor->editor, window, (unsigned) (r.right - r.left), (unsigned) (r.bottom - r.top), 0)) {
            DestroyWindow(window);   // not yet the monitor's, so the page is not looked for in it
            sp_host_note("full screen: the page could not be moved to its window");
            return;
        }
        monitor->full = window;
        ShowWindow(window, SW_SHOW);
        SetForegroundWindow(window);
        SetFocus(window);   // on to the page (fullProc), so typing works with no click
        sp_editor_place(monitor->editor, window, (unsigned) (r.right - r.left), (unsigned) (r.bottom - r.top), 1);
    } else {
        HWND window = monitor->full;
        monitor->full = nullptr;   // first: the window's own messages as it goes are then nothing to do with it
        const bool front = GetForegroundWindow() == window;
        if (IsWindow(host)) {
            RECT r = {};
            GetClientRect(host, &r);
            if (tell) {
                // The host's window has the keyboard again and the page in it, if this one had it: not taken
                // from another application that is in front.
                if (front) SetForegroundWindow(GetAncestor(host, GA_ROOT));
                sp_editor_place(monitor->editor, host, (unsigned) r.right, (unsigned) r.bottom, front ? 1 : 0);
            } else if (HWND web = webIn(window)) {
                SetParent(web, host);   // the editor is going: its web view is only kept from going with this window
            }
        }
        DestroyWindow(window);
    }
    sp_host_note(on ? "full screen: the page is in a window of the plugin's own" : "full screen off: the page is back in the host's view");
    if (tell) sp_editor_full_screen(monitor->editor, on);
}

// The main thread's mailbox: a message-only window, made on the main thread (a window's messages are its maker's
// thread's), while any editor is open. What the instance says is posted to it from the instance's threads.
constexpr UINT kWork = WM_APP + 1;
constexpr wchar_t kClass[] = L"SonicPiPluginMainThread";
std::mutex postLock;            // the window, against its going while a thread posts to it
HWND postWindow = nullptr;
int editorsOpen = 0;            // on the main thread

LRESULT CALLBACK postProc(HWND window, UINT message, WPARAM w, LPARAM l)
{
    if (message == kWork) {
        auto work = reinterpret_cast<void (*)(void*)>(w);
        work(reinterpret_cast<void*>(l));
        return 0;
    }
    return DefWindowProcW(window, message, w, l);
}

HINSTANCE ownModule()
{
    HMODULE module = nullptr;
    GetModuleHandleExW(GET_MODULE_HANDLE_EX_FLAG_FROM_ADDRESS | GET_MODULE_HANDLE_EX_FLAG_UNCHANGED_REFCOUNT,
                       reinterpret_cast<LPCWSTR>(&postProc), &module);
    return module;
}

void openPostWindow()
{
    if (editorsOpen++ > 0) return;
    WNDCLASSEXW wc = {};
    wc.cbSize = sizeof wc;
    wc.lpfnWndProc = postProc;
    wc.hInstance = ownModule();
    wc.lpszClassName = kClass;
    RegisterClassExW(&wc);   // fails harmlessly when it is registered already
    // ... and the class of an editor's full screen window, kept for as long
    WNDCLASSEXW full = {};
    full.cbSize = sizeof full;
    full.lpfnWndProc = fullProc;
    full.hInstance = wc.hInstance;
    full.hCursor = LoadCursorW(nullptr, MAKEINTRESOURCEW(32512));   // IDC_ARROW, which is a narrow string without UNICODE
    full.hbrBackground = static_cast<HBRUSH>(GetStockObject(BLACK_BRUSH));
    full.lpszClassName = kFullClass;
    RegisterClassExW(&full);
    HWND window = CreateWindowExW(0, kClass, L"", 0, 0, 0, 0, 0, HWND_MESSAGE, nullptr, wc.hInstance, nullptr);
    if (!window) sp_host_note("no main thread window: the editor will not hear its instance");
    std::lock_guard<std::mutex> lk(postLock);
    postWindow = window;
}

// The last editor closed: the window goes, and its class, so nothing of this module is left in the host's
// windowing once the host unloads it. Work still queued for it is dropped, which only an open editor would need.
void closePostWindow()
{
    if (editorsOpen == 0 || --editorsOpen > 0) return;
    HWND window;
    {
        std::lock_guard<std::mutex> lk(postLock);
        window = postWindow;
        postWindow = nullptr;
    }
    if (window) DestroyWindow(window);
    UnregisterClassW(kClass, ownModule());
    UnregisterClassW(kFullClass, ownModule());   // every editor's full screen window went with its monitor
}

std::wstring wide(const char* utf8)
{
    if (!utf8 || !*utf8) return {};
    const int n = MultiByteToWideChar(CP_UTF8, 0, utf8, -1, nullptr, 0);
    std::wstring out(n > 0 ? n - 1 : 0, L'\0');
    if (n > 1) MultiByteToWideChar(CP_UTF8, 0, utf8, -1, out.data(), n);
    return out;
}

// The notice in place of the page when the page can't be shown (lib.rs notice): why, and a button that shows the
// log in File Explorer. Its class is registered while a notice is open, as the full screen window's is while an
// editor is.
constexpr wchar_t kNoticeClass[] = L"SonicPiPluginNotice";
constexpr int kShowLog = 1;

struct Notice {
    HWND window = nullptr;
    HWND label = nullptr;
    HWND button = nullptr;   // none when there is no log to show
    HFONT font = nullptr;
    std::wstring file;
};

int scaled(int pixels, HWND window)
{
    return MulDiv(pixels, int(GetDpiForWindow(window)), 96);
}

// The label and the button, centred in the notice: the label at most 440 pixels wide (at 96 dpi), as tall as its
// words need.
void layOut(Notice* n)
{
    RECT area = {};
    GetClientRect(n->window, &area);
    const int width = std::max(0, std::min(int(area.right) - scaled(48, n->window), scaled(440, n->window)));
    const int gap = scaled(16, n->window);
    std::wstring text(GetWindowTextLengthW(n->label) + 1, L'\0');
    text.resize(GetWindowTextW(n->label, text.data(), int(text.size())));
    std::wstring caption;
    if (n->button) {
        caption.resize(GetWindowTextLengthW(n->button) + 1);
        caption.resize(GetWindowTextW(n->button, caption.data(), int(caption.size())));
    }
    HDC dc = GetDC(n->window);
    HGDIOBJ was = SelectObject(dc, n->font);
    RECT words = { 0, 0, width, 0 };
    DrawTextW(dc, text.c_str(), int(text.size()), &words, DT_CALCRECT | DT_WORDBREAK | DT_CENTER | DT_NOPREFIX);
    SIZE label = {};
    GetTextExtentPoint32W(dc, caption.c_str(), int(caption.size()), &label);
    SelectObject(dc, was);
    ReleaseDC(n->window, dc);
    const int buttonWidth = label.cx + scaled(32, n->window), buttonHeight = label.cy + scaled(14, n->window);
    const int height = words.bottom + (n->button ? gap + buttonHeight : 0);
    const int top = (area.bottom - height) / 2;
    MoveWindow(n->label, (area.right - width) / 2, top, width, words.bottom, TRUE);
    if (n->button) MoveWindow(n->button, (area.right - buttonWidth) / 2, top + words.bottom + gap, buttonWidth, buttonHeight, TRUE);
}

LRESULT CALLBACK noticeProc(HWND window, UINT message, WPARAM w, LPARAM l)
{
    auto* n = reinterpret_cast<Notice*>(GetWindowLongPtrW(window, GWLP_USERDATA));
    switch (message) {
    case WM_SIZE:
        if (n) layOut(n);
        return 0;
    case WM_COMMAND:
        if (n && LOWORD(w) == kShowLog && HIWORD(w) == BN_CLICKED) {
            const std::wstring select = L"/select,\"" + n->file + L"\"";
            ShellExecuteW(nullptr, L"open", L"explorer.exe", select.c_str(), nullptr, SW_SHOWNORMAL);
        }
        return 0;
    case WM_CTLCOLORSTATIC: {
        HDC dc = reinterpret_cast<HDC>(w);
        SetTextColor(dc, GetSysColor(COLOR_WINDOWTEXT));
        SetBkColor(dc, GetSysColor(COLOR_WINDOW));
        return reinterpret_cast<LRESULT>(GetSysColorBrush(COLOR_WINDOW));
    }
    }
    return DefWindowProcW(window, message, w, l);
}

std::string utf8(const std::wstring& wide)
{
    if (wide.empty()) return {};
    const int n = WideCharToMultiByte(CP_UTF8, 0, wide.data(), (int) wide.size(), nullptr, 0, nullptr, nullptr);
    std::string out(n, '\0');
    WideCharToMultiByte(CP_UTF8, 0, wide.data(), (int) wide.size(), out.data(), n, nullptr, nullptr);
    return out;
}

} // namespace

// The notice, in `parent` and filling `width` by `height` of its pixels: `text`, centred, and if `file` isn't null a
// button labelled `button` that shows `file` in File Explorer. In the system's message font at the parent's dpi. The
// caller holds it until sp_notice_close.
extern "C" void* sp_notice_show(void* parent, unsigned width, unsigned height, const char* text, const char* button, const char* file)
{
    WNDCLASSEXW wc = {};
    wc.cbSize = sizeof wc;
    wc.lpfnWndProc = noticeProc;
    wc.hInstance = ownModule();
    wc.hCursor = LoadCursorW(nullptr, MAKEINTRESOURCEW(32512));   // IDC_ARROW
    wc.hbrBackground = reinterpret_cast<HBRUSH>(COLOR_WINDOW + 1);
    wc.lpszClassName = kNoticeClass;
    RegisterClassExW(&wc);   // fails harmlessly when it is registered already
    auto* n = new Notice;
    n->window = CreateWindowExW(0, kNoticeClass, L"", WS_CHILD | WS_VISIBLE | WS_CLIPCHILDREN, 0, 0, int(width), int(height),
                                static_cast<HWND>(parent), nullptr, wc.hInstance, nullptr);
    if (!n->window) {
        delete n;
        return nullptr;
    }
    NONCLIENTMETRICSW metrics = {};
    metrics.cbSize = sizeof metrics;
    if (SystemParametersInfoForDpi(SPI_GETNONCLIENTMETRICS, sizeof metrics, &metrics, 0, GetDpiForWindow(n->window)))
        n->font = CreateFontIndirectW(&metrics.lfMessageFont);
    n->label = CreateWindowExW(0, L"STATIC", wide(text).c_str(), WS_CHILD | WS_VISIBLE | SS_CENTER | SS_NOPREFIX, 0, 0, 0, 0,
                               n->window, nullptr, wc.hInstance, nullptr);
    SendMessageW(n->label, WM_SETFONT, reinterpret_cast<WPARAM>(n->font), FALSE);
    if (file) {
        n->file = wide(file);
        n->button = CreateWindowExW(0, L"BUTTON", wide(button).c_str(), WS_CHILD | WS_VISIBLE | WS_TABSTOP | BS_PUSHBUTTON, 0, 0, 0, 0,
                                    n->window, reinterpret_cast<HMENU>(INT_PTR(kShowLog)), wc.hInstance, nullptr);
        SendMessageW(n->button, WM_SETFONT, reinterpret_cast<WPARAM>(n->font), FALSE);
    }
    SetWindowLongPtrW(n->window, GWLP_USERDATA, reinterpret_cast<LONG_PTR>(n));
    layOut(n);
    return n;
}

extern "C" void sp_notice_resize(void* opaque, unsigned width, unsigned height)
{
    auto* n = static_cast<Notice*>(opaque);
    SetWindowPos(n->window, nullptr, 0, 0, int(width), int(height), SWP_NOZORDER | SWP_NOMOVE | SWP_NOACTIVATE);
}

// The notice goes, and its class with the last one, as closePostWindow() does with the editor's classes. A host that
// destroyed its window first took the notice's with it, and DestroyWindow fails harmlessly.
extern "C" void sp_notice_close(void* opaque)
{
    auto* n = static_cast<Notice*>(opaque);
    if (IsWindow(n->window)) DestroyWindow(n->window);
    if (n->font) DeleteObject(n->font);
    delete n;
    UnregisterClassW(kNoticeClass, ownModule());   // fails harmlessly while another notice is open
}

// Shows `dialog`, the system's Save or Open dialog for the page (show_dialog in lib.rs), and calls `chosen` once when
// it closes, with `context`: with the path picked, in UTF-8, or with null when it was cancelled. The dialog belongs to
// the window in front, the host's or the plugin's full screen one, or else to the top window the page is in, and stays
// until it is closed. lockdown asks for it only once WebView2's event for the page's request has returned: WebView2
// doesn't support a dialog inside one of its events (lockdown/src/files.rs). Releases `dialog`.
static void showDialog(Monitor* monitor, IFileDialog* dialog, void (*chosen)(void*, const char*), void* context)
{
    FILEOPENDIALOGOPTIONS options = 0;
    dialog->GetOptions(&options);
    dialog->SetOptions(options | FOS_FORCEFILESYSTEM | FOS_NOCHANGEDIR);
    HWND owner = GetActiveWindow();
    if (!owner && monitor) owner = GetAncestor(monitor->full ? monitor->full : monitor->host, GA_ROOT);
    IShellItem* item = nullptr;
    PWSTR path = nullptr;
    const bool picked = SUCCEEDED(dialog->Show(owner)) && SUCCEEDED(dialog->GetResult(&item)) && SUCCEEDED(item->GetDisplayName(SIGDN_FILESYSPATH, &path));
    const std::string at = picked ? utf8(path) : std::string();
    CoTaskMemFree(path);
    if (item) item->Release();
    dialog->Release();
    chosen(context, picked ? at.c_str() : nullptr);
}

// The system's Save dialog, suggesting `name`, for a file the page saves. `opaque` is the editor's monitor.
extern "C" void sp_save_dialog(void* opaque, const char* name, void (*chosen)(void*, const char*), void* context)
{
    IFileSaveDialog* dialog = nullptr;
    if (FAILED(CoCreateInstance(__uuidof(FileSaveDialog), nullptr, CLSCTX_INPROC_SERVER, IID_PPV_ARGS(&dialog)))) {
        sp_host_note("the Save dialog could not be made");
        chosen(context, nullptr);
        return;
    }
    // asks before it writes over a file that is there
    FILEOPENDIALOGOPTIONS options = 0;
    dialog->GetOptions(&options);
    dialog->SetOptions(options | FOS_OVERWRITEPROMPT);
    const std::wstring suggested = wide(name);
    dialog->SetFileName(suggested.c_str());
    // the name's extension, added to a name typed without one
    const auto dot = suggested.find_last_of(L'.');
    if (dot != std::wstring::npos && dot + 1 < suggested.size()) dialog->SetDefaultExtension(suggested.c_str() + dot + 1);
    showDialog(static_cast<Monitor*>(opaque), dialog, chosen, context);
}

// The system's Open dialog, for one file the page opens. `kinds` are the extensions of the files that can be picked,
// one to a line; with none, any file can be. `opaque` is the editor's monitor.
extern "C" void sp_open_dialog(void* opaque, const char* kinds, void (*chosen)(void*, const char*), void* context)
{
    IFileOpenDialog* dialog = nullptr;
    if (FAILED(CoCreateInstance(__uuidof(FileOpenDialog), nullptr, CLSCTX_INPROC_SERVER, IID_PPV_ARGS(&dialog)))) {
        sp_host_note("the Open dialog could not be made");
        chosen(context, nullptr);
        return;
    }
    // "*.txt;*.rb;*.sonicpi": the files shown, and the name the dialog gives that choice
    std::wstring shown;
    const std::wstring lines = wide(kinds);
    for (size_t from = 0; from <= lines.size();) {
        const size_t to = std::min(lines.find(L'\n', from), lines.size());
        if (to > from) shown += (shown.empty() ? L"*." : L";*.") + lines.substr(from, to - from);
        from = to + 1;
    }
    if (!shown.empty()) {
        const COMDLG_FILTERSPEC filter = { shown.c_str(), shown.c_str() };
        dialog->SetFileTypes(1, &filter);
    }
    showDialog(static_cast<Monitor*>(opaque), dialog, chosen, context);
}

extern "C" int sp_parent_ready(void* parent)
{
    return IsWindow(static_cast<HWND>(parent)) ? 1 : 0;
}

extern "C" void* sp_monitor_install(void* hostView, void* editor)
{
    openPostWindow();
    auto* monitor = new Monitor();
    monitor->host = static_cast<HWND>(hostView);
    monitor->editor = editor;
    return monitor;
}

// The chords the host keeps (the page's list): the host has them whenever it has the focus, which on Windows is
// the only time it sees a key at all.
extern "C" void sp_monitor_host_keys(void*, const char*) {}
// Does nothing on Windows: key presses go directly to the web view and this Monitor does not see them, so only the
// page handles Stop keys.
extern "C" void sp_monitor_stop_keys(void*, const char*) {}

// A host that offers keys through IPlugView acts on any we decline: all of them, as the page has its own already.
extern "C" int sp_monitor_take_key(void*, int) { return 0; }

// Full screen on or off, as the page asks (its button; and Escape that it left, lib.rs). Non-zero: it is on.
extern "C" int sp_monitor_full_screen(void* opaque, int on)
{
    auto* monitor = static_cast<Monitor*>(opaque);
    if (!monitor) return 0;
    setFullScreen(monitor, on != 0, true);
    return monitor->full != nullptr;
}

extern "C" int sp_monitor_is_full_screen(void* opaque)
{
    auto* monitor = static_cast<Monitor*>(opaque);
    return monitor && monitor->full != nullptr;
}

extern "C" void sp_monitor_remove(void* opaque)
{
    auto* monitor = static_cast<Monitor*>(opaque);
    if (!monitor) return;
    // The editor is closing while full screen (its window closed, its track deleted, the project shut): the
    // window goes, and the editor, which is told nothing, ends its web view as it always does.
    setFullScreen(monitor, false, false);
    delete monitor;
    closePostWindow();
}

// `work(ctx)` on the main thread, soon: what the instance says reaches the page there. With no editor open there
// is no page to reach, and it runs where it is (lib.rs's deliver finds no editor, and gives back its count).
extern "C" void sp_main_async(void* ctx, void (*work)(void*))
{
    {
        std::lock_guard<std::mutex> lk(postLock);
        if (postWindow && PostMessageW(postWindow, kWork, reinterpret_cast<WPARAM>(work), reinterpret_cast<LPARAM>(ctx)))
            return;
    }
    work(ctx);
}

extern "C" const char* sp_own_path()
{
    static std::string path = [] {
        std::wstring buffer(MAX_PATH, L'\0');
        for (;;) {
            const DWORD n = GetModuleFileNameW(ownModule(), buffer.data(), (DWORD) buffer.size());
            if (n == 0) return std::string();
            if (n < buffer.size()) { buffer.resize(n); break; }
            buffer.resize(buffer.size() * 2);
        }
        return utf8(buffer);
    }();
    return path.c_str();
}

// The text a person has copied, as UTF-8 for the caller to free (sp_clipboard_free), or null. Windows asks nobody
// before a program reads the clipboard. `behaviour`, if given, is told -1: the system says nothing of it.
extern "C" char* sp_clipboard_text(int* behaviour)
{
    if (behaviour) *behaviour = -1;
    if (!IsClipboardFormatAvailable(CF_UNICODETEXT) || !OpenClipboard(nullptr)) return nullptr;
    char* out = nullptr;
    if (HANDLE data = GetClipboardData(CF_UNICODETEXT))
    {
        if (const wchar_t* wide = static_cast<const wchar_t*>(GlobalLock(data)))
        {
            const int bytes = WideCharToMultiByte(CP_UTF8, 0, wide, -1, nullptr, 0, nullptr, nullptr);
            if (bytes > 0 && (out = static_cast<char*>(malloc(static_cast<size_t>(bytes)))))
                WideCharToMultiByte(CP_UTF8, 0, wide, -1, out, bytes, nullptr, nullptr);
            GlobalUnlock(data);
        }
    }
    CloseClipboard();
    return out;
}

extern "C" void sp_clipboard_free(char* text) { free(text); }

