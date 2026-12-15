#ifndef SETTINGS_H
#define SETTINGS_H

#include <QString>
#include <map>
#include "sonicpitheme.h"
class SonicPiSettings {
public:
    // What the toolbar rec button records. Audio goes via supersonic's
    // WAV recorder; AudioAndVideo goes via the session recorder
    // (.mov on macOS, .mp4 on Windows). Linux is pinned to Audio.
    enum RecordingType {
        Audio = 0,
        AudioAndVideo = 1
    };

    // Audio Settings
    //
    // Two controls on opposite sides of the main limiter, both percentages
    // of unity gain. main_volume is the fader after it, so it only ever
    // changes how loud the output is. main_drive is the gain before it, so
    // it changes how hard the limiter works and therefore how the mix
    // sounds.
    int main_volume;   // 0..100 %, unity at 100
    int main_drive;    // 0..400 %, unity at 100; below it makes headroom
    bool mixer_invert_stereo;
    bool mixer_force_mono;
    bool check_args;
    bool synth_trigger_timing_guarantees;
    bool enable_external_synths;
    bool enable_scsynth_inputs;

    QString audio_driver;
    QString audio_output_device;   // device name or "__system__"
    QString audio_input_device;    // device name, "__none__" or "__disabled__"
    int     audio_sample_rate = 0;
    int     audio_buffer_size = 0;

    // IOSettings
    bool osc_server_enabled;
    bool osc_public;
    bool midi_enabled;
    bool gamepad_enabled;
    int midi_default_channel;
    QString midi_default_channel_str;
    bool midi_stop_all_notes_off;   // All Notes Off to every MIDI output on Stop

    // EditorSettings
    QString language;
    bool auto_indent_on_run;
    bool show_line_numbers;
    bool show_log;
    bool show_cues;
    int code_zoom;     // the code's zoom, every buffer's (MainWindow::setCodeZoom)
    int log_smaller;   // points under the code's size the log and the cues are drawn at (SonicPiLog::followCode)
    int help_zoom;     // the help's text size, in TutorialPane::setUserZoom's steps (MainWindow::setHelpZoom)
    bool show_buttons;
    bool show_editor_toolbar;
    bool show_tabs;
    bool show_metro;
    bool syphon_show_cursor;
    bool record_show_cursor;
    bool record_flash_icon;
    bool record_runs_code;   // Record runs the code when nothing is playing
    RecordingType recording_type;
    bool spout_show_cursor;
    bool full_screen;
    bool goto_buffer_shortcuts;
    bool log_synths;
    bool clear_output_on_run;
    bool log_cues;
    bool log_auto_scroll;
    int gui_transparency;
    bool show_autocompletion;
    bool show_completion_help;
    bool show_context;
    bool flash_code;        // pulse a sound's source code text as it plays
    int flash_brightness;   // code-wash strength percent (100 = opaque)
    bool flash_gutter;      // pulse a dot in the gutter next to the source line
    bool show_loop_scopes;  // per-live_loop mini scope pinned to its header line
    bool loop_scope_scroll; // loop scopes scroll history (roll mode) instead of holding a triggered waveform
    bool speak_transport;   // screen reader speaks "Run started"/"Stopped"
    bool example_play_on_open; // Examples menu: run an example as it is opened
    bool reduce_motion;     // suppress UI animations (ORed with the OS setting)
    // The two independent theme axes.
    SonicPiTheme::ColourScheme colourScheme;
    bool proIcons;
    // Global filters layered over the scheme above. Reset returns all four to
    // their defaults; a saved preset would be the scheme plus this group.
    int hue_rotation;    // colour hue rotation dial value, 0-359 degrees (0 = none)
    int hue_spread;      // how far hues open out from the accent, 0-100 (0 = as authored)
    bool monochrome;     // global greyscale toggle
    bool invert_colours; // global photo-negative toggle

    // UpdateSettings;
    bool check_updates;

    // Visualizer
    bool show_scopes;
    bool show_scope_labels;
    bool show_titles;
    bool hide_menubar_in_fullscreen;
    std::vector<QString> scope_names;
    void setScopeState(QString name, bool s) { active_scopes[name] = s; }
    bool isScopeActive(QString name) { return active_scopes[name]; }

    int shortcut_mode; // 1 = emacs, 2 = win, 3 = mac, 4 = user
private:
    std::map<QString, bool> active_scopes;

};
#endif
