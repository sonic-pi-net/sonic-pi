// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//
// The AppKit side of the editor: the keys, and the main thread, for what the
// instance says.
//
// Keys, while the page has the focus, by one rule whichever way they come (a
// host's offer through VST3, or the application's own events, which a monitor
// sees first): the page has every key first, except the host's own commands
// (Cmd-S saves its project; the page's list, shortcuts.js), which go straight
// to the host. A key the page has no use for, WebKit sends back through the
// application: then it is what a browser's Edit and View menus make of it
// (Cmd-C a copy, Cmd-= a larger page), or else the host's, which a host takes
// as its own (Reaper's Space its transport, Escape closing the window). So the
// plugin claims only keys it uses, as VST3 asks.
#import <AppKit/AppKit.h>
#import <UniformTypeIdentifiers/UniformTypeIdentifiers.h>
#import <WebKit/WebKit.h>
#import <objc/runtime.h>
#include <dispatch/dispatch.h>
#include <dlfcn.h>
#include <cstdio>
#include <algorithm>

extern "C" void sp_host_note(const char* text);
extern "C" void sp_editor_zoom(void* editor, int step);
extern "C" void sp_editor_stop(void* editor);
extern "C" void sp_editor_full_screen(void* editor, int on);

namespace {

struct Monitor;
// The page, full screen: a window of the plugin's own over the whole display, above the host's floating windows
// and the menu bar. Borderless, so it says for itself that it takes the keys. Its class is made as the program
// runs, under a name of this copy of the binary's: a host may hold two (the VST3 and the Audio Unit), and a class
// the compiler makes would be in both by one name.
Class fullScreenWindowClass();
void setMonitorOf(NSWindow* window, Monitor* monitor);

struct Monitor {
    id token = nil;
    __weak NSView* host = nil;
    void* editor = nullptr;            // lib.rs's, which sets the page's zoom
    NSTimeInterval takenAt = 0;        // the last key down the page was given
    bool takenByOffer = false;         // given it through the host's offer, not the monitor
    NSTimeInterval passedAt = 0;       // the last key the page left, gone on to the host
    NSSet<NSString*>* hostKeys = [NSSet set];
    NSSet<NSString*>* stopKeys = [NSSet set];   // the chords bound to Stop (sp_monitor_stop_keys)
    NSWindow* full = nil;               // the page's window while it is full screen
    id activeToken = nil, inactiveToken = nil;            // the application coming forward and going back
    WKWebView* web = nil;              // ... and the page, away from the host's view
    __weak NSSavePanel* dialog = nil;  // the page's Save or Open dialog, while it is a sheet on the page's window (showDialog)
    bool saidOffered = false, saidMonitored = false;
};

enum class Route { Pass, Taken, Drop };

bool holdsFocus(NSResponder* first, NSView* host)
{
    return [first isKindOfClass:NSView.class] && [(NSView*) first isDescendantOf:host];
}

// The chord a key is, as the page names it (shortcuts.js chordId) for the keys a host keeps: letters and unshifted
// symbols, so the character a key types bare, lower-cased.
NSString* chordOf(NSEvent* event)
{
    const auto mods = event.modifierFlags;
    NSString* key = event.charactersIgnoringModifiers.lowercaseString;
    if (key.length != 1) return nil;
    return [NSString stringWithFormat:@"%@%@%@%@%@", (mods & NSEventModifierFlagShift) ? @"Shift-" : @"",
            (mods & NSEventModifierFlagCommand) ? @"Meta-" : @"", (mods & NSEventModifierFlagControl) ? @"Ctrl-" : @"",
            (mods & NSEventModifierFlagOption) ? @"Alt-" : @"", key];
}

// What a browser's Edit and View menus do with a key the page left: true when it was one of theirs.
bool menuCommand(Monitor* monitor, NSEvent* event, NSResponder* first)
{
    const auto all = NSEventModifierFlagCommand | NSEventModifierFlagShift | NSEventModifierFlagControl | NSEventModifierFlagOption;
    const auto mods = event.modifierFlags & all;
    const bool cmd = mods == NSEventModifierFlagCommand, shiftCmd = mods == (NSEventModifierFlagCommand | NSEventModifierFlagShift);
    NSString* key = event.charactersIgnoringModifiers.lowercaseString;
    SEL action = nullptr;
    if (cmd && [key isEqualToString:@"a"]) action = @selector(selectAll:);
    else if (cmd && [key isEqualToString:@"c"]) action = @selector(copy:);
    else if (cmd && [key isEqualToString:@"x"]) action = @selector(cut:);
    else if (cmd && [key isEqualToString:@"v"]) action = @selector(paste:);
    else if (cmd && [key isEqualToString:@"z"]) action = @selector(undo:);
    else if (shiftCmd && [key isEqualToString:@"z"]) action = @selector(redo:);
    if (action) {
        // undo and redo are the window's, whose undo manager WebKit's edits are in; the rest the web view's
        if (action == @selector(undo:) || action == @selector(redo:)) {
            NSUndoManager* undo = first.undoManager;
            if (action == @selector(undo:) && undo.canUndo) [undo undo];
            if (action == @selector(redo:) && undo.canRedo) [undo redo];
        } else {
            [NSApp sendAction:action to:first from:nil];
        }
        return true;
    }
    int zoom = 2;   // none
    if ((cmd || shiftCmd) && ([key isEqualToString:@"="] || [key isEqualToString:@"+"])) zoom = 1;
    else if ((cmd || shiftCmd) && ([key isEqualToString:@"-"] || [key isEqualToString:@"_"])) zoom = -1;
    else if (cmd && [key isEqualToString:@"0"]) zoom = 0;
    if (zoom == 2) return false;
    sp_editor_zoom(monitor->editor, zoom);
    return true;
}

// Where a shortcut went, in the plugin's log: a key with Cmd or Ctrl held, never one that only types.
void noteShortcut(NSEvent* event, bool offered, const char* went)
{
    if (!(event.modifierFlags & (NSEventModifierFlagCommand | NSEventModifierFlagControl))) return;
    NSString* chord = chordOf(event) ?: [NSString stringWithFormat:@"key %d", (int) event.keyCode];
    sp_host_note([NSString stringWithFormat:@"%@ (%s): %s", chord, offered ? "offered by the host" : "through the application", went].UTF8String);
}

// The one rule for a key down while the page has the focus. `offered`: the host's offer through VST3.
Route route(Monitor* monitor, NSEvent* event, bool offered)
{
    NSView* host = monitor->full ? monitor->full.contentView : monitor->host;   // where the page is
    if (!host || event.type != NSEventTypeKeyDown) return Route::Pass;
    NSWindow* window = host.window;
    NSResponder* first = window.firstResponder;
    if (event.window != window || !holdsFocus(first, host) || (offered && !window.isKeyWindow)) {
        noteShortcut(event, offered, event.window != window ? "left alone, it is another window's"
                                     : !holdsFocus(first, host) ? "left alone, the page does not have the focus"
                                     : "left alone, the editor's window is not the key window");
        return Route::Pass;
    }
    if (NSString* chord = chordOf(event); chord && [monitor->hostKeys containsObject:chord]) {
        noteShortcut(event, offered, "the host's own");
        return Route::Pass;
    }
    if (event.timestamp == monitor->takenAt) {
        // A host that dispatches a key it was given anyway: the page has it already.
        if (!offered && monitor->takenByOffer) {
            noteShortcut(event, offered, monitor->passedAt == event.timestamp ? "seen again, on to the host" : "seen again, dropped");
            return monitor->passedAt == event.timestamp ? Route::Pass : Route::Drop;
        }
        // WebKit sends back a key the page left.
        if (menuCommand(monitor, event, first)) {
            noteShortcut(event, offered, "the page left it: done as the Edit or View menu's");
            return Route::Taken;
        }
        monitor->passedAt = event.timestamp;
        noteShortcut(event, offered, "the page left it: on to the host");
        return Route::Pass;
    }
    if (offered && !monitor->saidOffered) { monitor->saidOffered = true; sp_host_note("the host offers keys first"); }
    if (!offered && !monitor->saidMonitored) { monitor->saidMonitored = true; sp_host_note("keys come through the application"); }
    monitor->takenAt = event.timestamp;
    monitor->takenByOffer = offered;
    // For a chord bound to Stop, call sp_editor_stop before the key goes to the page, so Stop works when the page is
    // not responding. The page still receives the key and sends a "stop" message, which lib.rs skips.
    if (NSString* chord = chordOf(event); chord && [monitor->stopKeys containsObject:chord]) sp_editor_stop(monitor->editor);
    noteShortcut(event, offered, "to the page");
    // Delivering a key can close the editor (a host's Escape), so nothing of the monitor is used afterwards.
    [first keyDown:event];
    return Route::Taken;
}

WKWebView* webIn(NSView* view)
{
    if ([view isKindOfClass:WKWebView.class]) return (WKWebView*) view;
    for (NSView* sub in view.subviews)
        if (WKWebView* web = webIn(sub)) return web;
    return nil;
}

// The host's menu bar and Dock are hidden while any page of this process is full screen, and put back as they were
// when the last has left: how many are, and how the host had them before the first. Each plugin once kept what it
// had itself found, so of two full screen at once (a display each) the first to leave showed them under the other,
// and the last hid them from the host for good. The main thread's.
int gFullScreens = 0;
NSApplicationPresentationOptions gPresentation = 0;
bool gPresentationChanged = false;   // whether the host's were changed for the first, and so are to be put back

// The host's menu bar and Dock out of the way, for the first page to go full screen. A host that is itself full
// screen (in a Space of its own) has them hiding themselves already, and is left as it is: macOS takes "hidden" and
// "hides itself" together for an error and raises NSInvalidArgumentException, which, uncaught, went up through the
// plugin and brought the host down when the page's full screen button was pressed there (Live, 0.2.0, 20 November
// 2026). Nothing AppKit raises here is let out: full screen without the menu bar hidden is still full screen.
void hideHostBars()
{
    gPresentation = NSApp.presentationOptions;
    gPresentationChanged = false;
    const NSApplicationPresentationOptions already = NSApplicationPresentationFullScreen
        | NSApplicationPresentationAutoHideDock | NSApplicationPresentationAutoHideMenuBar
        | NSApplicationPresentationHideDock | NSApplicationPresentationHideMenuBar;
    if (gPresentation & already) return;
    @try {
        NSApp.presentationOptions = gPresentation | NSApplicationPresentationHideDock | NSApplicationPresentationHideMenuBar;
        gPresentationChanged = true;
    } @catch (NSException* e) {
        sp_host_note([NSString stringWithFormat:@"full screen: the menu bar and the Dock could not be hidden (%@)", e.reason].UTF8String);
    }
}

void showHostBars()
{
    if (!gPresentationChanged) return;
    gPresentationChanged = false;
    @try {
        NSApp.presentationOptions = gPresentation;
    } @catch (NSException* e) {
        sp_host_note([NSString stringWithFormat:@"full screen off: the menu bar and the Dock could not be put back (%@)", e.reason].UTF8String);
    }
}

// The page into a window over the whole display, or back into the host's view. The host's window is left as it
// is, empty while the page is away. `tell`: the editor is told (not as it is being closed).
void setFullScreen(Monitor* monitor, bool on, bool tell)
{
    NSView* host = monitor->host;
    if (!host || on == (monitor->full != nil)) return;
    if (on) {
        WKWebView* web = webIn(host);
        NSScreen* screen = host.window.screen ?: NSScreen.mainScreen;
        if (!web || !screen) return;
        NSWindow* window = [[fullScreenWindowClass() alloc] initWithContentRect:screen.frame
                                                                      styleMask:NSWindowStyleMaskBorderless
                                                                        backing:NSBackingStoreBuffered defer:NO];
        window.releasedWhenClosed = NO;
        setMonitorOf(window, monitor);
        window.backgroundColor = NSColor.blackColor;
        // Just above the host's floating plugin windows, and no higher: a dialog of the host's (its Save, opened by
        // Cmd-S from here) is above that, and has to show. So the menu bar and the Dock, which are higher still,
        // are hidden for as long as the page is full screen, and put back as they were. While another application
        // is in front the window drops to an ordinary one's level, or it would cover that application too.
        const NSInteger level = std::max<NSInteger> (host.window.level, NSFloatingWindowLevel) + 1;
        window.level = NSApp.active ? level : NSNormalWindowLevel;
        if (gFullScreens++ == 0) hideHostBars();
        NSNotificationCenter* centre = NSNotificationCenter.defaultCenter;
        __weak NSWindow* weak = window;
        monitor->activeToken = [centre addObserverForName:NSApplicationDidBecomeActiveNotification object:NSApp queue:nil
                                               usingBlock:^(NSNotification*) { weak.level = level; }];
        monitor->inactiveToken = [centre addObserverForName:NSApplicationDidResignActiveNotification object:NSApp queue:nil
                                                 usingBlock:^(NSNotification*) { weak.level = NSNormalWindowLevel; }];
        window.collectionBehavior = NSWindowCollectionBehaviorCanJoinAllSpaces | NSWindowCollectionBehaviorFullScreenAuxiliary;
        [window setFrame:screen.frame display:NO];
        NSRect area = window.contentView.bounds;
        if (@available(macOS 12.0, *)) area.size.height -= screen.safeAreaInsets.top;   // below a display's notch
        [web removeFromSuperview];
        [window.contentView addSubview:web];
        web.frame = area;
        web.autoresizingMask = NSViewWidthSizable | NSViewHeightSizable;
        monitor->full = window;
        monitor->web = web;
        [window makeKeyAndOrderFront:nil];
        [window makeFirstResponder:web];
    } else {
        WKWebView* web = monitor->web;
        NSWindow* window = monitor->full;
        monitor->full = nil;
        monitor->web = nil;
        [NSNotificationCenter.defaultCenter removeObserver:monitor->activeToken];
        [NSNotificationCenter.defaultCenter removeObserver:monitor->inactiveToken];
        monitor->activeToken = monitor->inactiveToken = nil;
        if (--gFullScreens == 0) showHostBars();
        [web removeFromSuperview];
        [host addSubview:web];
        web.frame = host.bounds;
        [window orderOut:nil];
        if (tell) {
            [host.window makeKeyAndOrderFront:nil];
            [host.window makeFirstResponder:web];
        }
    }
    sp_host_note(on ? "full screen: the page is in a window of the plugin's own" : "full screen off: the page is back in the host's view");
    if (tell) sp_editor_full_screen(monitor->editor, on);
}

// The window's monitor, kept with it by this key's address.
const char kMonitorKey = 0;

void setMonitorOf(NSWindow* window, Monitor* monitor)
{
    objc_setAssociatedObject(window, &kMonitorKey, [NSValue valueWithPointer:monitor], OBJC_ASSOCIATION_RETAIN_NONATOMIC);
}

BOOL fullScreenCanBecomeKey(id, SEL) { return YES; }
BOOL fullScreenCanBecomeMain(id, SEL) { return NO; }

// A key the page left (WebKit sends it back through the application, and the rule above lets it by): Escape
// leaves full screen; any other is the host's, as it is from the host's own window.
void fullScreenKeyDown(id self, SEL, NSEvent* event)
{
    auto* monitor = static_cast<Monitor*>([objc_getAssociatedObject(self, &kMonitorKey) pointerValue]);
    if (!monitor) return;
    if (event.keyCode == 53) { setFullScreen(monitor, false, true); return; }
    NSView* host = monitor->host;
    [host.window keyDown:event];
}

Class fullScreenWindowClass()
{
    static Class made = [] {
        char name[64];
        std::snprintf(name, sizeof name, "SonicPiFullScreenWindow_%p", static_cast<const void*>(&kMonitorKey));
        Class c = objc_allocateClassPair([NSWindow class], name, 0);
        class_addMethod(c, @selector(canBecomeKeyWindow), reinterpret_cast<IMP>(fullScreenCanBecomeKey), "c@:");
        class_addMethod(c, @selector(canBecomeMainWindow), reinterpret_cast<IMP>(fullScreenCanBecomeMain), "c@:");
        class_addMethod(c, @selector(keyDown:), reinterpret_cast<IMP>(fullScreenKeyDown), "v@:@");
        objc_registerClassPair(c);
        return c;
    }();
    return made;
}

// The notice in place of the page when the page can't be shown (lib.rs notice): why, and a button that shows the
// log in the Finder. Its class is made as the program runs, as the full screen window's is, with the button's action.
const char kLogFileKey = 0;

void noticeShowLog(id self, SEL, id)
{
    NSString* file = objc_getAssociatedObject(self, &kLogFileKey);
    if (file) [NSWorkspace.sharedWorkspace activateFileViewerSelectingURLs:@[ [NSURL fileURLWithPath:file] ]];
}

Class noticeClass()
{
    static Class made = [] {
        char name[64];
        std::snprintf(name, sizeof name, "SonicPiNotice_%p", static_cast<const void*>(&kLogFileKey));
        Class c = objc_allocateClassPair([NSView class], name, 0);
        class_addMethod(c, @selector(showLog:), reinterpret_cast<IMP>(noticeShowLog), "v@:@");
        objc_registerClassPair(c);
        return c;
    }();
    return made;
}

NSString* stringOf(const char* utf8)
{
    return [NSString stringWithUTF8String:utf8 ? utf8 : ""] ?: @"";
}

} // namespace

// The notice, in `parent` and filling `width` by `height` of it: `text`, centred, and if `file` isn't null a button
// labelled `button` that shows `file` in the Finder. It has a background of its own, as the page has, for the host's
// view may be any colour. The caller holds it until sp_notice_close.
extern "C" void* sp_notice_show(void* parent, unsigned width, unsigned height, const char* text, const char* button, const char* file)
{
    @autoreleasepool {
        NSView* host = (__bridge NSView*) parent;
        NSView* notice = [[noticeClass() alloc] initWithFrame:NSMakeRect(0, 0, width, height)];
        notice.autoresizingMask = NSViewWidthSizable | NSViewHeightSizable;
        notice.wantsLayer = YES;
        notice.layer.backgroundColor = NSColor.windowBackgroundColor.CGColor;
        NSTextField* label = [NSTextField wrappingLabelWithString:stringOf(text)];
        label.alignment = NSTextAlignmentCenter;
        label.preferredMaxLayoutWidth = 440;
        NSMutableArray<NSView*>* views = [NSMutableArray arrayWithObject:label];
        if (file) {
            objc_setAssociatedObject(notice, &kLogFileKey, stringOf(file), OBJC_ASSOCIATION_COPY_NONATOMIC);
            [views addObject:[NSButton buttonWithTitle:stringOf(button) target:notice action:@selector(showLog:)]];
        }
        NSStackView* stack = [NSStackView stackViewWithViews:views];
        stack.orientation = NSUserInterfaceLayoutOrientationVertical;
        stack.alignment = NSLayoutAttributeCenterX;
        stack.spacing = 16;
        stack.translatesAutoresizingMaskIntoConstraints = NO;
        [notice addSubview:stack];
        [NSLayoutConstraint activateConstraints:@[
            [stack.centerXAnchor constraintEqualToAnchor:notice.centerXAnchor],
            [stack.centerYAnchor constraintEqualToAnchor:notice.centerYAnchor],
            [label.widthAnchor constraintLessThanOrEqualToConstant:440],
        ]];
        [host addSubview:notice];
        return (__bridge_retained void*) notice;
    }
}

extern "C" void sp_notice_resize(void* opaque, unsigned width, unsigned height)
{
    [(__bridge NSView*) opaque setFrameSize:NSMakeSize(width, height)];
}

extern "C" void sp_notice_close(void* opaque)
{
    NSView* notice = (__bridge_transfer NSView*) opaque;
    [notice removeFromSuperview];
}

// Shows `panel`, the system's Save or Open dialog for the page (show_dialog in lib.rs), and calls `chosen` once when it
// closes, with `context`: with the path picked, or with null when it was cancelled. The dialog is a sheet on the window
// the page is in, the host's or the plugin's full screen one, so it comes down from that window's top as a Mac
// app's does, and the host's other windows go on working. Where the page has no window, or its window has a sheet
// already, the dialog is a window of its own instead and stays until it is closed.
static void showDialog(Monitor* monitor, NSSavePanel* panel, void (*chosen)(void*, const char*), void* context)
{
    __block bool closed = false;
    void (^close)(NSModalResponse) = ^(NSModalResponse response) {
        if (closed) return;
        closed = true;
        NSURL* url = response == NSModalResponseOK ? panel.URL : nil;
        chosen(context, url.isFileURL ? url.fileSystemRepresentation : nullptr);
    };
    // Nothing AppKit raises is let out of the plugin: its caller is Rust, which an Objective-C exception aborts, and
    // the host with it.
    @try {
        NSView* host = !monitor ? nil : monitor->full ? monitor->full.contentView : monitor->host;   // where the page is
        NSWindow* window = host.window;
        if (!window || window.attachedSheet) {
            close([panel runModal]);
            return;
        }
        monitor->dialog = panel;
        [panel beginSheetModalForWindow:window completionHandler:close];
    } @catch (NSException* e) {
        sp_host_note([NSString stringWithFormat:@"the page's Save or Open dialog: %@", e.reason].UTF8String);
        close(NSModalResponseCancel);
    }
}

// The system's Save dialog, suggesting `name`, for a file the page saves. `opaque` is the editor's monitor.
extern "C" void sp_save_dialog(void* opaque, const char* name, void (*chosen)(void*, const char*), void* context)
{
    @autoreleasepool {
        NSSavePanel* panel = [NSSavePanel savePanel];
        panel.nameFieldStringValue = stringOf(name);
        panel.canCreateDirectories = YES;
        showDialog(static_cast<Monitor*>(opaque), panel, chosen, context);
    }
}

// The system's Open dialog, for one file the page opens. `kinds` are the extensions of the files that can be picked,
// one to a line; with none, any file can be. `opaque` is the editor's monitor.
extern "C" void sp_open_dialog(void* opaque, const char* kinds, void (*chosen)(void*, const char*), void* context)
{
    @autoreleasepool {
        NSOpenPanel* panel = [NSOpenPanel openPanel];
        panel.canChooseFiles = YES;
        panel.canChooseDirectories = NO;
        panel.allowsMultipleSelection = NO;
        NSMutableArray<UTType*>* types = [NSMutableArray array];
        for (NSString* kind in [stringOf(kinds) componentsSeparatedByString:@"\n"]) {
            UTType* type = kind.length ? [UTType typeWithFilenameExtension:kind] : nil;
            if (type) [types addObject:type];
        }
        if (types.count) panel.allowedContentTypes = types;
        showDialog(static_cast<Monitor*>(opaque), panel, chosen, context);
    }
}

// Full screen on or off, as the page asks. Non-zero: it is on.
extern "C" int sp_monitor_full_screen(void* opaque, int on)
{
    auto* monitor = static_cast<Monitor*>(opaque);
    if (!monitor) return 0;
    // Nothing AppKit raises on the way is let out of the plugin: its caller is Rust, which an Objective-C exception
    // aborts, and the host with it.
    @try {
        setFullScreen(monitor, on != 0, true);
    } @catch (NSException* e) {
        sp_host_note([NSString stringWithFormat:@"full screen: %@", e.reason].UTF8String);
    }
    return monitor->full != nil;
}

extern "C" int sp_monitor_is_full_screen(void* opaque)
{
    auto* monitor = static_cast<Monitor*>(opaque);
    return monitor && monitor->full != nil;
}

extern "C" int sp_parent_ready(void* parent)
{
    return ((__bridge NSView*) parent).window != nil;
}

extern "C" void* sp_monitor_install(void* hostView, void* editor)
{
    auto* monitor = new Monitor();
    monitor->host = (__bridge NSView*) hostView;
    monitor->editor = editor;
    monitor->token = [NSEvent addLocalMonitorForEventsMatchingMask:NSEventMaskKeyDown
                                                           handler:^NSEvent*(NSEvent* event) {
        return route(monitor, event, false) == Route::Pass ? event : nil;
    }];
    return monitor;
}

// The chords bound to Stop (the page's list), one to a line. route() calls sp_editor_stop for them.
extern "C" void sp_monitor_stop_keys(void* opaque, const char* chords)
{
    auto* monitor = static_cast<Monitor*>(opaque);
    if (!monitor || !chords) return;
    NSMutableSet* keys = [NSMutableSet set];
    for (NSString* chord in [@(chords) componentsSeparatedByString:@"\n"])
        if (chord.length) [keys addObject:chord];
    monitor->stopKeys = keys;
}

// The chords the host keeps (the page's list), one to a line.
extern "C" void sp_monitor_host_keys(void* opaque, const char* chords)
{
    auto* monitor = static_cast<Monitor*>(opaque);
    if (!monitor || !chords) return;
    NSMutableSet* keys = [NSMutableSet set];
    for (NSString* chord in [@(chords) componentsSeparatedByString:@"\n"])
        if (chord.length) [keys addObject:chord];
    monitor->hostKeys = keys;
}

// A host that offers keys through IPlugView acts on any we decline. Non-zero: ours.
extern "C" int sp_monitor_take_key(void* opaque, int down)
{
    auto* monitor = static_cast<Monitor*>(opaque);
    NSView* host = monitor ? monitor->host : nil;
    NSEvent* event = NSApp.currentEvent;
    if (!host || event.type != (down ? NSEventTypeKeyDown : NSEventTypeKeyUp)) return 0;
    if (down) return route(monitor, event, true) == Route::Taken;
    // A key's release goes where its press would, while the page has the focus.
    NSWindow* window = host.window;
    NSResponder* first = window.firstResponder;
    if (event.window != window || !window.isKeyWindow || !holdsFocus(first, host)) return 0;
    if (NSString* chord = chordOf(event); chord && [monitor->hostKeys containsObject:chord]) return 0;
    [first keyUp:event];
    return 1;
}

extern "C" void sp_monitor_remove(void* opaque)
{
    auto* monitor = static_cast<Monitor*>(opaque);
    if (!monitor) return;
    @try {
        // a Save or Open dialog still open is closed as one cancelled: its page is going, and is answered first
        NSSavePanel* dialog = monitor->dialog;
        if (dialog.sheetParent) [dialog.sheetParent endSheet:dialog returnCode:NSModalResponseCancel];
        setFullScreen(monitor, false, false);   // the page goes back to the host's view, which is where it is taken from
    } @catch (NSException* e) {
        sp_host_note([NSString stringWithFormat:@"as the editor closes: %@", e.reason].UTF8String);
    }
    [NSEvent removeMonitor:monitor->token];
    delete monitor;
}

// `work(ctx)` on the main thread, soon: what the instance says reaches the page there.
extern "C" void sp_main_async(void* ctx, void (*work)(void*))
{
    dispatch_async_f(dispatch_get_main_queue(), ctx, work);
}

extern "C" const char* sp_own_path()
{
    Dl_info info = {};
    return dladdr((const void*) sp_own_path, &info) && info.dli_fname ? info.dli_fname : "";
}

// The text a person has copied, as UTF-8 for the caller to free (sp_clipboard_free), or null: nothing copied, or the
// system would ask the person before letting a program read it. macOS can ask each time a program reads the
// pasteboard without the person having pasted (NSPasteboard accessBehavior, macOS 15.4): the question would come
// from the host, in the host's name, for something the plugin did unasked. So it is read only where the person has
// said this program always may; elsewhere they paste, which asks nothing. `behaviour`, if given, is told what the
// system said: 0 default, 1 ask, 2 always allow, 3 always deny, -1 a system from before it said.
extern "C" char* sp_clipboard_text(int* behaviour)
{
    @autoreleasepool {
        NSPasteboard* board = NSPasteboard.generalPasteboard;
        int said = -1;
        if (@available(macOS 15.4, *)) said = (int) board.accessBehavior;
        if (behaviour) *behaviour = said;
        if (said != -1 && said != (int) NSPasteboardAccessBehaviorAlwaysAllow) return nullptr;
        NSString* text = [board stringForType:NSPasteboardTypeString];
        const char* utf8 = text.UTF8String;
        return utf8 ? strdup(utf8) : nullptr;
    }
}

extern "C" void sp_clipboard_free(char* text) { free(text); }

