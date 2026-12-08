// SPDX-License-Identifier: AGPL-3.0-or-later
// The browser check's showcase reload loop in Ubuntu's WebKitGTK, for the reload probe's ubuntu job
// (.github/workflows/webkit-reload-probe.yml). Ubuntu's WebKitGTK has debug symbols on Ubuntu's debuginfod server, so a
// crash's core file gives stacks with WebKit's function names; Playwright's WebKit has none. Ubuntu ships no WebDriver
// for WebKitGTK, so this program drives a WebKitWebView itself.
//
// It loads <url>, then reloads it <loads> times, each reload 700 ms after the load before it finished, as the check
// does. When the web process ends it prints the load and the reason WebKit gives ("web-process-terminated"), and exits
// 1. After the last load it exits 0. A load that never finishes ends it after 10 s a load, with exit status 3.
//
//   cc webkitgtk-reload.c $(pkg-config --cflags --libs webkit2gtk-4.1) -o webkitgtk-reload
//   xvfb-run -a ./webkitgtk-reload <url> [loads, 45]
#include <gtk/gtk.h>
#include <stdio.h>
#include <stdlib.h>
#include <webkit2/webkit2.h>

static WebKitWebView* view;
static int loads = 45, load = 0, status = 0;

static gboolean reloadNext(gpointer unused)
{
    if (status) return G_SOURCE_REMOVE;
    if (load >= loads) {
        printf("no crash in %d loads\n", loads);
        gtk_main_quit();
        return G_SOURCE_REMOVE;
    }
    load++;
    webkit_web_view_reload(view);
    return G_SOURCE_REMOVE;
}

static void loadChanged(WebKitWebView* unused, WebKitLoadEvent event, gpointer data)
{
    if (event == WEBKIT_LOAD_FINISHED) g_timeout_add(700, reloadNext, NULL);
}

static void webProcessTerminated(WebKitWebView* unused, WebKitWebProcessTerminationReason reason, gpointer data)
{
    const char* why = reason == WEBKIT_WEB_PROCESS_CRASHED ? "crashed"
        : reason == WEBKIT_WEB_PROCESS_EXCEEDED_MEMORY_LIMIT ? "went over its memory limit"
        : "ended by the API";
    printf("CRASHED at load %d: the web process %s\n", load, why);
    status = 1;
    gtk_main_quit();
}

static gboolean tooLong(gpointer unused)
{
    printf("no load finished for too long: stopped at load %d\n", load);
    status = 3;
    gtk_main_quit();
    return G_SOURCE_REMOVE;
}

int main(int argc, char** argv)
{
    gtk_init(&argc, &argv);
    if (argc < 2) {
        fprintf(stderr, "usage: webkitgtk-reload <url> [loads]\n");
        return 2;
    }
    if (argc > 2) loads = atoi(argv[2]);
    setvbuf(stdout, NULL, _IOLBF, 0);

    GtkWidget* window = gtk_window_new(GTK_WINDOW_TOPLEVEL);
    gtk_window_set_default_size(GTK_WINDOW(window), 1280, 900);
    view = WEBKIT_WEB_VIEW(webkit_web_view_new());
    webkit_settings_set_enable_webaudio(webkit_web_view_get_settings(view), TRUE);
    gtk_container_add(GTK_CONTAINER(window), GTK_WIDGET(view));
    g_signal_connect(view, "load-changed", G_CALLBACK(loadChanged), NULL);
    g_signal_connect(view, "web-process-terminated", G_CALLBACK(webProcessTerminated), NULL);
    g_signal_connect(window, "destroy", G_CALLBACK(gtk_main_quit), NULL);
    gtk_widget_show_all(window);

    g_timeout_add_seconds(10 * (loads + 1), tooLong, NULL);
    webkit_web_view_load_uri(view, argv[1]);
    gtk_main();
    return status;
}
