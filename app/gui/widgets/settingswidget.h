#ifndef SETTINGSWIDGET_H
#define SETTINGSWIDGET_H

#include "model/settings.h"
#include "utils/sonicpi_i18n.h"
#include <api/sonicpi_api.h>

#include <QWidget>
#include <QMap>
#include <QVector>
#include <QPointer>

class QDial;
class QSlider;
class SizeRow;
class QTabWidget;
class QTreeWidget;
class QTreeWidgetItem;
class QDialog;
class QListWidget;
class QColorDialog;
class ArcDial;
class QBoxLayout;
class QGroupBox;
class QComboBox;
class QCheckBox;
class QPushButton;
class QToolButton;
class QRadioButton;
class QLabel;
class QLineEdit;
class QSpinBox;
class QButtonGroup;
class QSignalMapper;
class DevicePulseOverlay;
class QPixmap;
class SonicPiTheme;
class QVBoxLayout;
class QSizePolicy;
class QTimer;
class DeviceListWidget;

class SettingsWidget : public QWidget
{
    Q_OBJECT

public:
    SettingsWidget(int tau_osc_cues_port, bool i18n, SonicPiSettings *piSettings, SonicPii18n *sonicPii18n, const QString& shortcutConfigPath, QWidget *parent = nullptr);
    ~SettingsWidget();

    void updateVersionInfo( QString info_string, QString visit, bool sonic_pi_net_visible, bool check_now_visible);
    void updateMidiInPorts( QString in );
    void updateMidiOutPorts( QString out );
    void updateGamepadDevices( QString devices );
    void updateScsynthInfo(QString scsynthInfo);
    void updateAudioDevices(const SonicPi::AudioDevicesInfo& devicesInfo);
    // Whether the selected output row follows the system default (the device
    // table's "follows-default" flag) — such a pick is saved as following.
    bool selectedOutputFollowsDefault() const;
    void updateAudioInputDevices(const SonicPi::AudioInputDevicesInfo& devicesInfo);
    // Per-driver device table push (/clockwork/device-table). Stores the
    // table and re-renders both device combos from it; absent on engines
    // that predate the message, in which case the combos keep filtering
    // the flat lists by deviceTypes.
    void updateAudioDeviceTable(const SonicPi::AudioDeviceTableInfo& table);
    void updateAudioDeviceConfig(const SonicPi::AudioDeviceConfigInfo& configInfo);
    // Apply (or remove) ASIO-specific input constraints based on the
    // currently-selected driver. Called whenever the driver dropdown
    // changes or the device config refreshes. ASIO drivers are full-
    // duplex single-device by spec — input cannot be disabled or named
    // separately from output. So when on ASIO we force-tick + grey out
    // the "Enable Audio Inputs" checkbox, mirror the input dropdown to
    // the output selection, and show an explanatory side note.
    void applyAsioInputConstraints();
    void updateScopeNames(std::vector<QString>);
    // Receives the Levels meter built by MainWindow and drops it into the
    // Level box above Drive.
    void setLevelScope(QWidget* scope);
    // Moves the Volume and Drive dials to server-reported values without
    // re-emitting change signals (the round trip ends here).
    void syncMixerControls(int volumePct, int drivePct);
    void updateSelectedUILanguage(QString lang);
    // The base (un-rotated) accent colour used to preview the hue dial live.
    void setHuePreviewBase(const QColor& baseAccent);
    // Spread leaves the primary fixed, so the dial previews a secondary.
    void setSpreadPreviewBase(const QColor& secondary, SonicPiTheme* theme);
    // Re-preview each theme card through the active global colour filters (hue
    // rotation / monochrome / invert), so a card shows how its scheme would look
    // under the current toggles rather than its raw palette.
    void refreshThemeCards(SonicPiTheme* theme);
    // Re-render the preference checkbox glyphs for the current palette.
    void retintCheckIcons();
#if defined(Q_OS_MAC) || defined(Q_OS_WIN)
    // Reflects the live window-publishing state (Syphon/Spout) into the
    // Visuals pill without re-emitting (MainWindow::setWindowPublishing
    // owns the state).
    void syncWindowPublishing(bool on);
#endif

protected:
    // Application-wide filter (installed on qApp) that shows the checkbox focus
    // ring only for keyboard (Tab) navigation, not clicks — covering every
    // checkbox in the app, including ones created after startup.
    bool eventFilter(QObject* obj, QEvent* event) override;
    void showEvent(QShowEvent* event) override;

public slots:
    void updateUILanguage(int index);

private slots:
    void audioDriverChanged(int index);
    void audioDeviceChanged(int index);
    void audioInputDeviceChanged(int index);
    void audioSampleRateChanged(int index);
    void audioBufferSizeChanged(int index);
    void updateMicPermissionStatus();
    void update_mixer_invert_stereo();
    void update_mixer_force_mono();
    void updateEnableScsynthInputs();
    void toggleOscServer();
    void toggleMidi();
    void toggleGamepad();
    void changeMainVolume(int);
    void changeMainDrive(int);
    void toggleLineNumbers();
    void showAutoCompletion();
    void showCompletionHelp();
    void toggleLog();
    void toggleCuesLog();
    void toggleMetro();
    void toggleButtons();
    void toggleEditorToolbar();
    void toggleFullScreen();
    void toggleTabs();
    void toggleLogAutoScroll();
    void updateColourTheme();
    void hueRotationChanged(int degrees);
    void hueSpreadChanged(int amount);
    void toggleScope();
    void toggleScopeLabels();
    void toggleScope( QObject* qo );
    void toggleTitles();
    void openSonicPiNet();
    void toggleCheckUpdates();
    void toggleHideMenuBarInFullscreen();
    void checkForUpdatesNow();
    void updateSettings();
    void updateTransparency(int t);
    void settingsChanged();
    void showContext();
    void flashOnPlay();
    void speakTransport();
    void reduceMotion();
    void checkArgs();
    void synthTriggerTimingGuarantees();
    void enableExternalSynths();
    void midiDefaultChannel();
    void midiStopAllNotesOff();
    void logCues();
    void logSynths();
    void clearOutputOnRun();
    void recordRunsCode();
    void autoIndentOnRun();
#if defined(Q_OS_MAC) || defined(Q_OS_WIN)
    void recordingTypeChanged(int index);
    void windowPublishingToggled(int id);
#endif
signals:
    void driverChanged(QString driver);
    void audioDeviceResetRequested();
    void audioOutputDeviceChanged(QString device);
    void audioInputDeviceChangedSignal(QString device);
    // Both sides in one switch, for an input picked on a driver the engine is
    // not on yet: sending the input alone would leave the engine pairing it
    // with an output from the old driver, which cannot resolve.
    void audioDeviceAndInputChanged(QString device, QString input);
    void sampleRateChanged(int rate);
    void bufferSizeChanged(int size);
    void restartApp();
    void uiLanguageChanged(QString lang); // TODO: Implement real-time language switching
    void mixerSettingsChanged();
    void enableScsynthInputsChanged();
    void oscSettingsChanged();
    void midiSettingsChanged();
    void gamepadSettingsChanged();
    // Per-device enable checkbox toggled (direction is "in" or "out")
    void midiPortEnabledChanged(QString direction, QString name, bool enabled);
    void gamepadDeviceEnabledChanged(QString name, bool enabled);
    // SuperSonic-wide network visibility: 0=Off, 1=Loopback, 2=Network.
    void supersonicNetworkVisibilityChanged(int mode);
    void volumeChanged(int vol);
    void driveChanged(int drive);
    void showLineNumbersChanged();
    void showAutoCompletionChanged();
    void showCompletionHelpChanged();
    void showLogChanged();
    void showCuesChanged();
    // a size chosen here (MainWindow::setCodeZoom, setLogSmaller, setHelpZoom)
    void codeSizeChosen(int zoom);
    void logSizeChosen(int smaller);
    void helpSizeChosen(int zoom);
    void showMetroChanged();
    void showButtonsChanged();
    void showEditorToolbarChanged();
    void showFullscreenChanged();
    void showTabsChanged();
    void logAutoScrollChanged();
    void themeChanged();
    // A step-repeatable input changed the theme (hue dial via keyboard
    // autorepeat / scroll wheel): unlike themeChanged, these can arrive in
    // bursts, so the receiver debounces instead of applying immediately.
    void themeStepChanged();
    void scopeChanged();
    void scopeLabelsChanged();
    void titlesChanged();
    void hideMenuBarInFullscreenChanged();
    void scopeChanged(QString name);
    void transparencyChanged(int t);
    void checkUpdatesChanged();
    void forceCheckUpdates();
    void showContextChanged();
    void flashSettingsChanged();
    void speakTransportChanged();
    void reduceMotionChanged();
    void checkArgsChanged();
    void synthTriggerTimingGuaranteesChanged();
    void enableExternalSynthsChanged();
    void midiDefaultChannelChanged();
    void midiStopAllNotesOffChanged();
    void logCuesChanged();
    void logSynthsChanged();
    void clearOutputOnRunChanged();
    void recordRunsCodeChanged();
    void autoIndentOnRunChanged();
#if defined(Q_OS_MAC) || defined(Q_OS_WIN)
    // Recording → Type radio toggled. MainWindow::setRecordingMode
    // owns persistence and cross-view sync.
    void recordingModeChangedFromPrefs(int mode);
    // Visuals → window-publishing pill toggled. MainWindow::
    // setWindowPublishing owns the publisher and cross-view sync.
    void windowPublishingChangedFromPrefs(bool on);
#endif

    // Keyboard Shortcuts tab. schemeChanged switches the active scheme
    // (1=Emacs, 2=Win, 3=Mac, 4=Custom). applyRequested carries the custom
    // base preset + only the diffs from it; MainWindow owns the write to
    // v5-keyboard-shortcuts.ini + reapply.
    void shortcutSchemeChanged(int mode);
    void shortcutsApplyRequested(QString base, QMap<QString, QString> diffs);

private:
    void updateSupersonicBannerForScreen();

    SonicPiSettings* piSettings;
    SonicPii18n* sonicPii18n;
    std::map<QString, QString> localeNames;
    QStringList available_languages;
    bool i18n;
    int tau_osc_cues_port;

    QTabWidget *prefTabs;

    QCheckBox *mixer_invert_stereo;
    QCheckBox *mixer_force_mono;
    QCheckBox *enable_scsynth_inputs;
    // Side-note shown next to enable_scsynth_inputs ONLY when an ASIO
    // driver is selected. Explains that ASIO is full-duplex by spec —
    // input cannot be disabled separately from output without a
    // driver-level reconfigure that crashes many ASIO drivers.
    QLabel    *asio_input_note;
    // Shown under the Audio Device grid when the GUI runs inside a
    // remote desktop session, where local audio hardware is typically
    // unavailable (WASAPI redirects to "Remote Audio") yet installed
    // ASIO drivers still enumerate from the registry and then fail to
    // start. Annotates rather than filters — some ASIO devices do work
    // over RDP.
    QLabel    *remote_session_note;
    // Original tooltip and Qt::Checked state of enable_scsynth_inputs
    // remembered before we override them for ASIO, so they restore
    // intact when leaving ASIO.
    QString    asio_saved_input_tooltip;
    bool       asio_saved_input_checked = false;
    bool       asio_constraint_applied  = false;
    // The driver the engine actually has open right now (last reported
    // by /clockwork/info → updateAudioDeviceConfig). Used by
    // updateAudioDevices to detect "user picked Driver=ASIO but engine
    // hasn't actually moved there yet" — in which case the Output
    // dropdown shows -- None -- instead of the current device name
    // (which would be on a non-ASIO driver and thus misleading).
    QString    m_engineActualDriver;
    // Engine's last-reported sample rate / buffer size. Used by the
    // sample-rate / buffer-size dropdown handlers to suppress no-op
    // switchDevice calls when the user re-picks the already-active
    // value — Qt's `activated(int)` fires on every click whether the
    // selection changed or not, and the engine's setAudioDeviceSetup
    // close-and-reopens the device even on identical params (audible
    // glitch).
    int        m_engineCurrentSampleRate = 0;
    int        m_engineCurrentBufferSize = 0;
    QCheckBox *log_synths;
    QCheckBox *check_args;
    QCheckBox *clear_output_on_run;
    QCheckBox *record_runs_code;
    QCheckBox *log_cues;
    QCheckBox *log_auto_scroll;
    SizeRow *code_size_row = nullptr;
    SizeRow *log_size_row = nullptr;
    SizeRow *help_size_row = nullptr;
    QCheckBox *enable_external_synths_cb;
    QCheckBox *synth_trigger_timing_guarantees_cb;
    QCheckBox *show_line_numbers;
    QCheckBox *auto_indent_on_run;
    QCheckBox *full_screen;
    QCheckBox* goto_buffer_shortcuts;
    QCheckBox *show_log;
    QCheckBox *show_cues;
    QCheckBox *show_metro;
    QCheckBox *show_buttons;
    QCheckBox *show_editor_toolbar;
    QCheckBox *show_tabs;
    QCheckBox *check_updates;
    QCheckBox *studio_mode;
    QCheckBox *show_autocompletion;
    QCheckBox *show_completion_help;
    QCheckBox *show_context;
    QCheckBox *flash_code;
    QCheckBox *flash_gutter;
    QCheckBox *show_loop_scopes;
    QCheckBox *loop_scope_scroll;
    ArcDial *flash_brightness_slider;
    QCheckBox *speak_transport;
    QCheckBox *reduce_motion;

    QComboBox *midi_default_channel_combo;
    QCheckBox *midi_enable_check;
    QCheckBox *midi_stop_all_notes_off_check;
    QCheckBox *gamepad_enable_check;
    QCheckBox *osc_public_check;
    QCheckBox *osc_server_enabled_check;


    QButtonGroup *colourModeButtonGroup;
    // Colour-scheme picker cards (checkable, exclusive via the group): a preview
    // icon above the scheme name, painted in that scheme's colours. The icon set
    // (Classic/Pro) is a separate, orthogonal choice — proIconsCheck below.
    QPushButton *lightModeCheck;
    QPushButton *darkModeCheck;
    QPushButton *highContrastModeCheck;
    QPushButton *mildModeCheck;
    QPushButton *phosphorModeCheck;
    QPushButton *signalModeCheck;
    QCheckBox *proIconsCheck;
    QCheckBox *monochromeCheck = nullptr;   // global greyscale toggle
    QCheckBox *invertCheck = nullptr;       // global photo-negative toggle

    // Global colour hue-rotation dial + monochrome toggle.
    ArcDial* m_hueDial = nullptr;
    QTimer* m_hueTimer = nullptr;
    QColor m_huePreviewBase;   // base accent the dial tints from
    void updateHueDialTint(int degrees);

    // Hue spread: how far the interface's hues sit from the theme's accent.
    ArcDial* m_spreadDial = nullptr;
    QColor m_spreadPreviewBase;               // secondary the spread dial tints from
    SonicPiTheme* m_spreadPreviewTheme = nullptr;   // supplies the spread anchors
    void updateSpreadDialTint(int amount);
    // Captions under each dial; they swap to a release prompt mid-drag, since the
    // interface only re-themes on release.
    QLabel* m_hueCaption = nullptr;
    QLabel* m_spreadCaption = nullptr;
    QPushButton* m_resetModsButton = nullptr;
    void setDialCaptionDragging(QLabel* caption, const QString& resting, bool dragging);
    // Returns hue rotation, spread, monochrome and invert to their defaults.
    void resetThemeMods();

    // Theme picker cards, re-previewed through the active global colour filters.
    struct ThemeCardInfo { QPushButton* card; QLabel* icon; QLabel* name; QColor bg, fg, accent, border; };
    QVector<ThemeCardInfo> m_themeCards;
    SonicPiTheme* m_cardTheme = nullptr;   // theme the card previews are filtered through
    QPixmap makeThemeCardGlyphs(const QColor& tint) const;

    QSignalMapper *scopeSignalMap;
    QCheckBox *show_scope_labels;
    QCheckBox *show_scopes;
    QCheckBox *show_titles;
    QCheckBox *hide_menubar_in_fullscreen;
    QVBoxLayout *scope_box_kinds_layout;

    QPushButton *check_updates_now;
    QPushButton *visit_sonic_pi_net;
    QPushButton *check_studio_hash;
    QLineEdit   *user_token;
    QLabel *update_info;
    DeviceListWidget *midi_in_ports_list;
    DeviceListWidget *midi_out_ports_list;
    DeviceListWidget *gamepad_devices_list;
    QLabel *supersonic_ascii_label;
    QLabel *supersonic_version_label;
    QLabel *powered_by_label;
    QGroupBox *supersonicBox;
    bool m_bannerCompact = false;

    ArcDial *system_vol_slider;
    QSlider *system_drive_slider = nullptr;
    // Preference checkbox glyphs, kept so a theme change can re-tint them.
    // QPointer, not a raw pointer: the per-scope checkboxes are created
    // dynamically, so an entry can outlive the widget it refers to.
    struct CheckIcon { QPointer<QCheckBox> box; const char* svg; };
    QVector<CheckIcon> m_checkIcons;
    void setCheckIcon(QCheckBox* box, const char* svg);
    QColor checkIconColour() const;
    QColor checkIconOnColour() const;
    void applyCheckIcon(QCheckBox* box, const char* svg);

    QLabel *level_scope_caption = nullptr;
    // Holds the Levels meter MainWindow hands over; empty until it does.
    QVBoxLayout *m_levelScopeSlot = nullptr;
    ArcDial *gui_transparency_slider;

    // In-flight device/driver change feedback: pulsing Audio Device box
    // border + fixed-footprint status line beneath the combos.
    DevicePulseOverlay *m_devicePulse = nullptr;
    QLabel *audio_status_label = nullptr;
    QPushButton *reset_device_button = nullptr;
    // A reopen we asked for is awaiting its accept/reject. The reply carries
    // no request id, so without this a rejection would cancel the feedback
    // (and safety timer) of whatever switch happened to be in flight.
    bool m_reopenPending = false;
    void beginDeviceSwitchFeedback();
    // Status text is elided to the label's width — the untruncated string
    // would widen the Audio Device column and shift the layout.
    QString m_audioStatusText;
    // Set for messages that must not be wiped by the routine clear which
    // follows every device-config broadcast (see setAudioStatus).
    bool m_audioStatusSticky = false;

public:
    // Device-switch outcomes report here rather than through a modal: the
    // line sits directly under the selectors the user just used, needs no
    // dismissing, and does not sound the system warning beep. Pass
    // sticky=true for anything the user must actually get a chance to read.
    void setAudioStatus(const QString& text, bool sticky = false);

    // The engine refused a /clockwork/devices/reopen (in-flight or
    // cooldown) — cancel the in-progress feedback and say why.
    void deviceReopenRejected(const QString& reason);

private:

    QComboBox *audio_driver_combo;
    QComboBox *audio_output_combo;
    QComboBox *audio_input_combo;
    // Held so the ASIO constraint can hide the Input row outright and
    // relabel Output as "Input/Output": an ASIO driver is one device in
    // both directions, so a separate Input selector has nothing to choose.
    QLabel    *audio_output_label;
    QLabel    *audio_input_label;
    QComboBox *audio_sample_rate_combo;
    QComboBox *audio_buffer_size_combo;
#if defined(Q_OS_MAC) || defined(Q_OS_WIN)
    // Segmented control buttons (checkable, exclusive via the group).
    QToolButton *recording_type_audio_radio;
    QToolButton *recording_type_av_radio;
    QButtonGroup *recording_type_group;
    // Window-publishing pill (Syphon on macOS, Spout on Windows).
    QToolButton *publish_off_radio = nullptr;
    QToolButton *publish_send_radio = nullptr;
    QButtonGroup *window_publish_group = nullptr;
    // Pins both pill segments to the wider one's polished size hint.
    void equalizePublishSegments();
#endif
    SonicPi::AudioDevicesInfo m_lastAudioDevicesInfo;
    // Cached input-devices payload, used by audioDriverChanged to
    // re-render the input combo with the new driver's filter without
    // waiting for another /clockwork/input-devices push.
    SonicPi::AudioInputDevicesInfo m_lastAudioInputDevicesInfo;
    // Per-driver device table; m_hasAudioDeviceTable stays false on engines
    // that never broadcast it, keeping the combos on the flat-list path.
    SonicPi::AudioDeviceTableInfo m_audioDeviceTable;
    bool m_hasAudioDeviceTable = false;
    QLabel *mic_permission_label;
    QPushButton *mic_permission_settings_button;
    QTimer *m_micPermissionTimer = nullptr;
    std::string m_lastMicPermissionStatus;
    QTimer *m_switchTimeoutTimer;

    QComboBox *language_combo;
    QLabel *language_option_label;
    QLabel *language_details_label;
    QLabel *language_info_label;

    QTreeWidget *shortcutTree = nullptr;
    QComboBox *shortcutBaseCombo = nullptr;
    QButtonGroup *shortcutSchemeGroup = nullptr;
    QWidget *shortcutCustomControls = nullptr;
    QPushButton *shortcutEditRowButton = nullptr;
    QLabel *shortcutModifiedLabel = nullptr;
    QString shortcutConfigPath;
    QString shortcutEditBase; // base preset the edit tree is currently built on
    bool m_inShortcutChange = false; // reentrancy guard for the conflict prompt

    // TODO
    QGroupBox* createAudioPrefsTab();
    QGroupBox* createIoPrefsTab();
    QGroupBox* createEditorPrefsTab();
    QGroupBox* createVisualizationPrefsTab();
    QGroupBox* createUpdatePrefsTab();
    QGroupBox* createLanguagePrefsTab();
    QGroupBox* createKeyboardShortcutsTab();
    void reloadShortcutTree();
    void fillShortcutTree(QTreeWidget* tree, const QString& base, const QMap<QString, QString>& overrides, bool editable);
    void currentBaseAndOverrides(QString& base, QMap<QString, QString>& overrides) const;
    void onShortcutItemChanged(QTreeWidgetItem* item, int column);
    void restyleShortcutTree(QTreeWidget* tree, const QString& base);
    void onShortcutSchemeToggled();
    void applyShortcuts();
    void resetShortcutsToBase();
    void importShortcuts();
    void exportShortcuts();
    QMap<QString, QString> collectShortcutDiffs(QString* outBase) const;
    QMap<QString, QString> collectDiffsAgainst(const QString& base) const;

    void add_language_combo_box_entries(QComboBox* combo);

    QString shortcutStrShiftMeta(char key);

    void connectAll();
    void updateScopeKindVisibility();

};

#endif
