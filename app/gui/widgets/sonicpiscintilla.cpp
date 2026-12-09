//--
// This file is part of Sonic Pi: http://sonic-pi.net
// Full project source: https://github.com/samaaron/sonic-pi
// License: https://github.com/samaaron/sonic-pi/blob/main/LICENSE.md
//
// Copyright 2013, 2014, 2015, 2016 by Sam Aaron (http://sam.aaron.name).
// All rights reserved.
//
// Permission is granted for use, copying, modification, and
// distribution of modified versions of this work as long as this
// notice is included.
//++

#include "sonicpiscintilla.h"
#include "api/sonicpi_api.h"
#include "completionpopup.h"
#include "editortoolbar.h"
#include "findpopup.h"
#include "sonicpilexer.h"
#include <QVariantAnimation>
#include "utils/scintilla_api.h"
#include "utils/completion_context.h"
#include "utils/flash_style.h"
#include "utils/setbundle.h"
#include "dpi.h"
#include "kiss_fftr.h"
#include <algorithm>
#include <cmath>
#include <iostream>
#include <optional>
#include <QAccessible>
#include <QCheckBox>
#include <QLabel>
#include <QKeyEvent>
#include <QTimer>
#include "utils/framepacer.h"
#include "utils/lineflashes.h"
#include "utils/reducedmotion.h"
#include "utils/opaque.h"
#include <QElapsedTimer>
#include <QFocusEvent>
#include <QMouseEvent>
#include <QWheelEvent>

#include <QDrag>
#include <QDragEnterEvent>
#include <QDropEvent>
#include <QFile>
#include <QRegularExpression>
#include <QSet>
#include <QMenu>
#include <QContextMenuEvent>
#include <QPainter>
#include <QImage>
#include <QColor>
#include <QFont>
#include <QFontMetrics>
#include <QPainterPath>
#include <QPolygonF>
#include <QSettings>
#include <QShortcut>
#include <Qsci/qscicommandset.h>
#include <Qsci/qscilexer.h>
#include <Qsci/qscilexerruby.h>
#include <QPainter>
#if (QT_VERSION >= QT_VERSION_CHECK(5, 14, 0))
#include <QRecursiveMutex>
#endif

// Container indicator (>= INDICATOR_CONTAINER) for the error underline.
static const int kErrorIndicator = 20;

// Transient trigger flash (distinct from the error markers/indicator so the
// two can coexist): indicator 21 washes the line's code text, marker 12 is a
// small dot in the gutter gap between the line numbers and the code.
static const int kFlashGutterMarker = 12;

// Find-bar match highlights: every match gets a quiet accent tint (23); the
// current match is a near-solid accent block (24) with its text recoloured to
// the accent's contrast colour (25) — the selection/cue-log look, two
// intensities of one hue. Indicator 22 is the drag-drop preview.
static const int kFindMatchIndicator = 23;
static const int kFindCurrentIndicator = 24;
static const int kFindCurrentTextIndicator = 25;
// Matches: quiet tint fill ringed by a crisp square outline; current match:
// near-solid block (the landing pulse ignites it from translucent).
static const int kFindMatchAlpha = 28;
static const int kFindMatchOutlineAlpha = 170;
static const int kFindCurrentAlpha = 235;
// Runaway guard for degenerate queries (e.g. a single space in a big buffer).
static const int kMaxFindMatches = 10000;

// Inline oscilloscope + spectrum pinned to a live_loop's header line, fed
// by the loop's scope-stream tap (with_fx :scope_out). The display window
// ends at the audible sample (sample_clock_view::audible_end), so the trace
// tracks what's heard, not what's rendered. Waveform envelope + FFT bars;
// box colour follows signal level (grey when silent). Mouse-transparent,
// no focus. SonicPiScintilla owns positioning and polling via its shared
// timer.
class LiveLoopScopeWidget : public SonicPi::KeptOpaque<QWidget>
{
public:
    // Analysis sizes: last 512 samples of the tap, 20 log-spaced bars.
    static const int kFftSize = 512;
    static const int kBars = 20;

    // Sweep mode (default) draws a short zero-crossing-triggered window (a
    // tiny stationary oscilloscope, like the main scope panel); scroll mode
    // is the ~250ms rolling strip. User preference: loop_scope_scroll.
    static constexpr int kSweepWindow = 1200; // ~25ms at 48k
    static constexpr int kSweepSearch = 1200; // trigger search: periods down to ~40Hz

    void setScroll(bool scroll)
    {
        if (m_scroll == scroll)
            return;
        m_scroll = scroll;
        m_settled = false; // repaint in the new style even if currently quiet
        update();
    }

    // Opaque (KeptOpaque): every pixel of the rectangle is painted here,
    // over what the editor would have drawn (setBase), so Qt never repaints
    // the editor beneath the scope — a repaint that walked the whole widget
    // tree on every frame of every live loop.
    explicit LiveLoopScopeWidget(QWidget* parent)
        : SonicPi::KeptOpaque<QWidget>(parent)
    {
        setAttribute(Qt::WA_TransparentForMouseEvents, true);
        setFocusPolicy(Qt::NoFocus);
    }
    // What the editor draws under this rectangle: its paper, or the caret
    // line's colour while the header is the current line. The editor says,
    // as it positions the scope.
    void setBase(const QColor& base)
    {
        if (m_base == base)
            return;
        m_base = base;
        update();
    }

    ~LiveLoopScopeWidget() override
    {
        if (m_fftCfg)
            kiss_fftr_free(m_fftCfg);
    }

    void setReader(const shm_tap_stream_reader& r)
    {
        m_reader = r;
        m_lastEnd = 0;
        // A slot already live counts; and its count, noted now, says later
        // whether it went live between two polls, or while this buffer was
        // hidden and polling nothing.
        m_wasLive = r.valid();
        m_activations = r.activations();
        m_released.invalidate();
    }

    void setColours(const QColor& wave, const QColor& quiet, const QColor& panel)
    {
        m_wave = wave;
        m_quiet = quiet;
        m_panel = panel;
        update();
    }

    // Sample-clock access for audible-time alignment (see poll()).
    void setApi(SonicPi::SonicPiAPI* api) { m_api = api; }

    // True once the loop has gone: its slot was live and has been released
    // for longer than a re-run takes to release and re-take it.
    // /live_loop/scope-ended normally removes the scope first; this is for
    // when that word never comes, so a gone loop's scope cannot stay for the
    // rest of the session. A slot not yet live (a loop waiting on its sync)
    // is not gone.
    bool poll()
    {
        if (!m_reader.valid())
        {
            if (m_wasLive || m_reader.activations() != m_activations)
            {
                m_wasLive = true;
                if (!m_released.isValid())
                    m_released.start();
                else if (m_released.elapsed() >= kReleasedGraceMs)
                    return true;
            }
            decayTick(); // slot released (loop ended mid-life): cool down
            return false;
        }
        m_wasLive = true;
        m_released.invalidate();

        // End the display window at the sample the listener is hearing,
        // via the engine's sample clock.
        const uint64_t end = (m_api ? m_api->AudioProcessor_GetSampleClock()
                                    : sample_clock_view())
                                 .audible_end(m_reader);
        if (end == m_lastEnd)
        {
            decayTick(); // stream stalled (loop silent/stopped): cool down
            return false;
        }
        m_lastEnd = end;

        // Scrolling display: the last ~250ms of the stream ending at `end`,
        // scrolling right-to-left. The window depends only on the stream,
        // so the same audio always draws the same trace.
        // Scratch is sized for the max stride; copy_window reports the one
        // it used (sizing from a separate channels() read would race a slot
        // re-activation).
        const int window = m_scroll ? kScrollWindow : kSweepWindow;
        m_scratch.resize((size_t)window * TAP_STREAM_CHANNELS);
        uint32_t ch = 1;
        if (m_scroll)
        {
            m_reader.copy_window(end, kScrollWindow, m_scratch.data(), &ch);
        }
        else
        {
            m_reader.copy_triggered_window(end, kSweepWindow, kSweepSearch,
                                           m_scratch.data(), &ch);
        }
        m_samples.resize(window);
        for (int i = 0; i < window; i++)
        {
            const float l = m_scratch[(size_t)i * ch];
            const float r = m_scratch[(size_t)i * ch + (ch - 1)];
            m_samples[i] = 0.5f * (l + r);
        }

        // The colour level follows only the newest 1024 frames, so it
        // tracks fresh hits rather than window history.
        float peak = 0.0f;
        for (int i = qMax(0, window - 1024); i < window; i++)
            peak = qMax(peak, qAbs(m_samples[i]));
        // Fast attack, ~0.5s decay: the colour snaps on with a hit and fades out.
        m_level = qMax(peak, m_level * 0.86f);
        if (peak >= kQuietFloor)
            m_settled = false;
        if (m_settled)
            return false; // silent scroll of a flatline — nothing to repaint
        updateSpectrum();
        if (m_level < 0.001f && barsSettled() && peak < kQuietFloor)
        {
            m_level = 0.0f;
            std::fill(m_bars.begin(), m_bars.end(), 0.0f);
            m_settled = true; // final flatline paint, then stop repainting
        }
        update();
        return false;
    }

protected:
    void paintEvent(QPaintEvent*) override
    {
        QPainter p(this);
        p.fillRect(rect(), m_base.isValid() ? m_base : palette().base().color());
        p.setRenderHint(QPainter::Antialiasing, true);
        const qreal w = width();
        const qreal h = height();
        const qreal mid = h / 2.0;
        const qreal radius = ScaleWidthForDPI(3);

        // 0 = dormant grey, 1 = full accent. Mapped in dB so colour means
        // "playing", not "loud": silence (< -60dB) stays grey and anything
        // above -40dB is fully lit, however quiet the mix level.
        const qreal db = 20.0 * std::log10((double)qMax(m_level, 1e-6f));
        const qreal heat = qBound(0.0, (db + 60.0) / 20.0, 1.0);
        QColor wave = lerp(m_quiet, m_wave.isValid() ? m_wave : palette().highlight().color(), heat);

        QRectF panelRect(0.5, 0.5, w - 1.0, h - 1.0);
        if (m_panel.isValid())
        {
            p.setPen(Qt::NoPen);
            p.setBrush(m_panel);
            p.drawRoundedRect(panelRect, radius, radius);
        }
        QPainterPath clip;
        clip.addRoundedRect(panelRect, radius, radius);
        p.setClipPath(clip);

        // Spectrum: bottom-anchored log-spaced bars behind the trace.
        if (!m_bars.empty())
        {
            QColor barCol = wave;
            barCol.setAlpha(55);
            p.setPen(Qt::NoPen);
            p.setBrush(barCol);
            const qreal barW = w / m_bars.size();
            for (size_t i = 0; i < m_bars.size(); i++)
            {
                qreal bh = qBound(0.0, (double)m_bars[i], 1.0) * (h - 2.0);
                if (bh < 0.5)
                    continue;
                p.drawRect(QRectF(i * barW + 0.5, h - 1.0 - bh, barW - 1.0, bh));
            }
        }

        QColor base = wave;
        base.setAlpha(60);
        p.setPen(QPen(base, 1.0));
        p.drawLine(QPointF(0, mid), QPointF(w, mid));

        if (m_samples.size() >= 2 && w >= 2)
        {
            const qreal amp = mid * 0.9;
            const size_t n = m_samples.size();
            const int cols = qMax(2, (int)w);
            if ((int)n > cols * 2)
            {
                // Scroll window: ~52 samples per pixel column, so draw a
                // min/max envelope per column — index-sampling would
                // spatially alias short transients out of the trace.
                QPainterPath band;
                std::vector<qreal> mins(cols);
                for (int x = 0; x < cols; x++)
                {
                    size_t i0 = (size_t)((double)x / cols * n);
                    size_t i1 = qMax((size_t)((double)(x + 1) / cols * n), i0 + 1);
                    float mn = 1.0f, mx = -1.0f;
                    for (size_t i = i0; i < i1 && i < n; i++)
                    {
                        mn = qMin(mn, m_samples[i]);
                        mx = qMax(mx, m_samples[i]);
                    }
                    qreal px = (qreal)x / (cols - 1) * w;
                    qreal yTop = mid - qBound(-1.0, (double)mx, 1.0) * amp;
                    mins[x] = mid - qBound(-1.0, (double)mn, 1.0) * amp;
                    if (x == 0)
                        band.moveTo(px, yTop);
                    else
                        band.lineTo(px, yTop);
                }
                for (int x = cols - 1; x >= 0; x--)
                    band.lineTo((qreal)x / (cols - 1) * w, mins[x]);
                band.closeSubpath();
                QColor fill = wave;
                fill.setAlpha(150);
                p.fillPath(band, fill);
                QPen edgePen(wave);
                edgePen.setWidthF(1.0);
                edgePen.setJoinStyle(Qt::BevelJoin);
                edgePen.setCapStyle(Qt::FlatCap);
                p.setPen(edgePen);
                p.drawPath(band);
            }
            else
            {
                QPainterPath line;
                for (int x = 0; x < cols; x++)
                {
                    size_t idx = (size_t)((qreal)x / (cols - 1) * (n - 1));
                    qreal v = qBound(-1.0, (double)m_samples[idx], 1.0);
                    qreal y = mid - v * amp;
                    qreal px = (qreal)x / (cols - 1) * w;
                    if (x == 0)
                        line.moveTo(px, y);
                    else
                        line.lineTo(px, y);
                }
                QPainterPath body = line;
                body.lineTo(w, mid);
                body.lineTo(0, mid);
                body.closeSubpath();
                QColor fill = wave;
                fill.setAlpha(60);
                p.fillPath(body, fill);

                // Bevel joins and flat caps: on a 1.6px line a round join is
                // invisible, and the stroker has no arc to build at each of
                // the hundreds of points.
                QPen wavePen(wave);
                wavePen.setWidthF(1.6);
                wavePen.setJoinStyle(Qt::BevelJoin);
                wavePen.setCapStyle(Qt::FlatCap);
                p.setPen(wavePen);
                p.drawPath(line);
            }
        }

    }

private:
    static QColor lerp(const QColor& a, const QColor& b, qreal t)
    {
        return QColor(a.red() + (int)((b.red() - a.red()) * t),
                      a.green() + (int)((b.green() - a.green()) * t),
                      a.blue() + (int)((b.blue() - a.blue()) * t),
                      a.alpha() + (int)((b.alpha() - a.alpha()) * t));
    }

    void decayBars()
    {
        for (float& b : m_bars)
            b *= 0.8f;
    }

    bool barsSettled() const
    {
        for (float b : m_bars)
            if (b >= 0.005f)
                return false;
        return true;
    }

    // No new audible audio this tick: decay the level so the box cools back
    // to grey, then stop repainting entirely once fully settled.
    void decayTick()
    {
        if (m_settled)
            return;
        m_level *= 0.86f;
        decayBars();
        if (m_level < 0.001f && barsSettled())
        {
            m_level = 0.0f;
            std::fill(m_bars.begin(), m_bars.end(), 0.0f);
            // No audio is arriving, so the last wave drawn is not what the
            // loop is doing now: the trace settles flat with the colour.
            std::fill(m_samples.begin(), m_samples.end(), 0.0f);
            m_settled = true;
        }
        update();
    }

    void updateSpectrum()
    {
        if (!m_fftCfg)
        {
            m_fftCfg = kiss_fftr_alloc(kFftSize, 0, 0, 0);
            m_fftIn.resize(kFftSize);
            m_fftOut.resize(kFftSize / 2 + 1);
            m_bars.assign(kBars, 0.0f);
        }
        // Last kFftSize samples, Hann-windowed (zero-padded when short).
        const int n = (int)m_samples.size();
        for (int i = 0; i < kFftSize; i++)
        {
            int src = n - kFftSize + i;
            float v = (src >= 0 && src < n) ? m_samples[src] : 0.0f;
            const float kTau = 6.283185307f;
            float win = 0.5f * (1.0f - std::cos(kTau * i / (kFftSize - 1)));
            m_fftIn[i] = v * win;
        }
        kiss_fftr(m_fftCfg, m_fftIn.data(), m_fftOut.data());

        // Log-spaced buckets over bins 1..N/2; sqrt of peak magnitude per
        // bucket for a musical-feeling scale. Bars decay so hits linger.
        const int maxBin = kFftSize / 2;
        for (int b = 0; b < kBars; b++)
        {
            int lo = (int)std::pow((double)maxBin, (double)b / kBars);
            int hi = (int)std::pow((double)maxBin, (double)(b + 1) / kBars);
            lo = qMax(1, lo);
            hi = qMax(lo + 1, hi);
            hi = qMin(hi, maxBin + 1);
            float mag = 0.0f;
            for (int k = lo; k < hi; k++)
            {
                float m = std::sqrt(m_fftOut[k].r * m_fftOut[k].r + m_fftOut[k].i * m_fftOut[k].i);
                mag = qMax(mag, m);
            }
            float v = std::sqrt(mag / (kFftSize / 8.0f));
            m_bars[b] = qMax(v, m_bars[b] * 0.8f);
        }
    }

    QColor m_base;   // the editor's colour beneath (setBase)
    QColor m_wave;
    QColor m_quiet;
    QColor m_panel;
    std::vector<float> m_samples;
    std::vector<float> m_bars;
    float m_level = 0.0f;
    bool m_settled = false;
    // Linear amplitude below which the trace counts as silent; window size
    // assumes ~48k — close enough for a decorative scope.
    static constexpr float kQuietFloor = 0.008f;
    static constexpr int kScrollWindow = 12000; // ~250ms of scroll history
    static constexpr int kReleasedGraceMs = 2000;
    bool m_scroll = false;
    bool m_wasLive = false;          // the slot has been live since this reader was set
    uint32_t m_activations = 0;      // the slot's count of live spells when it was set
    QElapsedTimer m_released;        // how long it has been released, once it was live
    SonicPi::SonicPiAPI* m_api = nullptr;
    uint64_t m_lastEnd = 0;
    std::vector<float> m_scratch;
    shm_tap_stream_reader m_reader;
    kiss_fftr_cfg m_fftCfg = nullptr;
    std::vector<kiss_fft_scalar> m_fftIn;
    std::vector<kiss_fft_cpx> m_fftOut;
};

SonicPiScintilla::SonicPiScintilla(SonicPiLexer* lexer, SonicPiTheme* theme, QString fileName, bool autoIndent,
                                   QSettings* keyBindings)
    : QsciScintilla()
{
    setAcceptDrops(true);

    this->theme = theme;
    this->fileName = fileName;
    this->autoIndent = autoIndent;
    this->selectionMode = false;
    standardCommands()->clearKeys();
    standardCommands()->clearAlternateKeys();
    QString skey;
    std::optional<QSettings> ownSettings;
    if (!keyBindings)
        ownSettings.emplace(QSettings::IniFormat, QSettings::UserScope, "sonic-pi.net",
                            "v5-scintilla-key-bindings");
    QSettings& settings = keyBindings ? *keyBindings : *ownSettings;
#if (QT_VERSION >= QT_VERSION_CHECK(5, 14, 0))
    mutex = new QRecursiveMutex();
#else
    mutex = new QMutex(QMutex::Recursive);
#endif

#if defined(Q_OS_MAC)
    int SPi_CTRL = Qt::META;
    int SPi_META = Qt::CTRL;
#else
    int SPi_CTRL = Qt::CTRL;
    int SPi_META = Qt::ALT;
#endif

    // basic navigation
    addKeyBinding(settings, QsciCommand::PageDown, Qt::Key_PageDown);
    addKeyBinding(settings, QsciCommand::PageUp, Qt::Key_PageUp);
    addOtherKeyBinding(settings, QsciCommand::LineDown, Qt::Key_Down);
    addKeyBinding(settings, QsciCommand::LineDownExtend, Qt::Key_Down | Qt::SHIFT);
    addOtherKeyBinding(settings, QsciCommand::LineUp, Qt::Key_Up);
    addKeyBinding(settings, QsciCommand::LineUpExtend, Qt::Key_Up | Qt::SHIFT);
    addOtherKeyBinding(settings, QsciCommand::CharRight, Qt::Key_Right);
    addKeyBinding(settings, QsciCommand::CharRightExtend, Qt::Key_Right | Qt::SHIFT);
    addOtherKeyBinding(settings, QsciCommand::CharLeft, Qt::Key_Left);
    addKeyBinding(settings, QsciCommand::CharLeftExtend, Qt::Key_Left | Qt::SHIFT);
    addOtherKeyBinding(settings, QsciCommand::Delete, Qt::Key_Delete);
    addOtherKeyBinding(settings, QsciCommand::DeleteBack, Qt::Key_Backspace);
    addKeyBinding(settings, QsciCommand::VCHome, Qt::Key_Home);
    addKeyBinding(settings, QsciCommand::VCHomeExtend, Qt::Key_Home | Qt::SHIFT);
    addOtherKeyBinding(settings, QsciCommand::LineEnd, Qt::Key_End);
    addKeyBinding(settings, QsciCommand::LineEndExtend, Qt::Key_End | Qt::SHIFT);
    addKeyBinding(settings, QsciCommand::Backtab, Qt::Key_Tab | Qt::SHIFT);

    standardCommands()->readSettings(settings);

    this->setMatchedBraceBackgroundColor(theme->color("MatchedBraceBackground"));
    this->setMatchedBraceForegroundColor(theme->color("MatchedBraceForeground"));

    // Character counts, not pixels: the beautifier's 2-space house style.
    // Governs the plain-Tab indent step (auto-align off) and the guides.
    setIndentationWidth(2);
    setTabWidth(2);
    setIndentationsUseTabs(false);
    setTabIndents(true);
    setIndentationGuides(true);
    setIndentationGuidesForegroundColor(theme->color("IndentationGuidesForeground"));
    setBraceMatching(SonicPiScintilla::SloppyBraceMatch);

    // Drop the default sunken frame so the editor's scrollbars sit flush to the
    // edge, matching every other pane's shared 2dx scrollbar offset.
    setFrameShape(QFrame::NoFrame);

    // TODO: add preference toggle for this:
    // this->setFolding(SonicPiScintilla::CircledTreeFoldStyle, 2);
    setCaretLineVisible(true);
    setCaretLineBackgroundColor(theme->color("CaretLineBackground"));
    setFoldMarginColors(theme->color("FoldMarginForeground"), theme->color("FoldMarginForeground"));
    setMarginLineNumbers(0, true);

    setMarginsBackgroundColor(theme->color("MarginBackground"));
    setMarginsForegroundColor(theme->color("MarginForeground"));
    setMarginsFont(QFont("Hack", 15, -1, true));
    // Scintilla's horizontal scroll range defaults to a fixed 2000px, which
    // keeps the horizontal scrollbar visible in any narrower window. Track
    // the widest actual line instead, so the bar only appears when a line
    // genuinely overflows. Tracking only ever grows; re-arm it on every text
    // or zoom change (the next paint re-measures what's displayed) or the
    // ctor's loading placeholder, a deleted long line or a reduced zoom
    // leaves a stale oversized range behind.
    SendScintilla(SCI_SETSCROLLWIDTH, 1);
    SendScintilla(SCI_SETSCROLLWIDTHTRACKING, 1);
    connect(this, &QsciScintilla::textChanged, this,
            [this] { SendScintilla(SCI_SETSCROLLWIDTH, 1); });
    connect(this, &SonicPiScintilla::zoomLevelChanged, this,
            [this] { SendScintilla(SCI_SETSCROLLWIDTH, 1); });
    setUtf8(true);
    setText("# Loading previous buffer contents. Please wait...");
    setLexer((QsciLexer*)lexer);

    // marker 9: translucent full-line wash over the code area.
    markerDefine(QsciScintilla::Background, 9);
    setMarkerBackgroundColor(theme->color("MarkerBackground"), 9);
    SendScintilla(SCI_MARKERSETALPHA, 9, 40);

    // Trigger pulse used by flashLine: a box behind just the code text (drawn
    // under it), or the gutter dot (image marker built in
    // applyFlashMarkerColours, sized by updateErrorMarginWidth). STRAIGHTBOX
    // not FULLBOX: it hugs the glyphs, so the extra descent added below each
    // line (squiggle room) stays unwashed and the pulse sits centred on the text.
    SendScintilla(SCI_INDICSETSTYLE, (unsigned long)kFlashIndicator, (long)INDIC_STRAIGHTBOX);
    SendScintilla(SCI_INDICSETUNDER, (unsigned long)kFlashIndicator, (long)1);
    applyFlashMarkerColours();
    m_flashes = new SonicPi::LineFlashes(this);
    connect(m_flashes, &SonicPi::LineFlashes::changed, this, [this](int line, bool lit) {
        if (lit)
            showFlash(line);
        else
            hideFlash(line);
    });

    // Follow insert/delete edits so run-time flash anchors track live edits.
    SendScintilla(SCI_SETMODEVENTMASK,
                  SendScintilla(SCI_GETMODEVENTMASK) | SC_MOD_INSERTTEXT | SC_MOD_DELETETEXT);
    connect(this, &QsciScintillaBase::SCN_MODIFIED, this,
            [this](int position, int modificationType, const char*, int length, int, int, int,
                   int, int, int) { trackEditForFlash(position, modificationType, length); });

    // Small blank inset before the text: room for the find-match chips'
    // left padding + border at column 0. Line washes (error wash, caret
    // line) span the inset seamlessly — the vendored QScintilla extends
    // them across it (widened leftTextOverlap, see SONIC-PI-CHANGES.md).
    SendScintilla(SCI_SETMARGINLEFT, (unsigned long)0, (long)ScaleWidthForDPI(7));

    // marker 8 (gutter dot) and marker 10 (number-margin tint) are RGBA images
    // sized to the live line height / margin width, so setLineErrorMarker builds
    // them. Route marker 10 to the number margin only, not the symbol margin.
    // The flash dot (12) lives in the symbol margin only.
    SendScintilla(SCI_SETMARGINMASKN, (unsigned long)0, (long)(1 << 10));
    long errSymMask = SendScintilla(SCI_GETMARGINMASKN, (unsigned long)1);
    SendScintilla(SCI_SETMARGINMASKN, (unsigned long)1,
                  (long)((errSymMask & ~(1 << 10)) | (1 << kFlashGutterMarker)));

    // Zig-zag (squiggle) underline beneath the offending code on the error line.
    // An indicator is vector-drawn by Scintilla, so it tracks zoom and edits for
    // free; its colour is set per error (pink runtime / blue syntax) in
    // applyErrorMarkers. The squiggle itself is Sonic Pi's enlarged smooth
    // zig-zag (patched in QScintilla_src .../Indicator.cpp) matching the error
    // card's; the extra descent below grants it room to sit clear of the text.
    SendScintilla(SCI_INDICSETSTYLE, (unsigned long)kErrorIndicator, (long)INDIC_SQUIGGLE);
    SendScintilla(SCI_SETEXTRADESCENT, (long)ScaleHeightForDPI(8));

    // Drive completion through our own popup (CompletionPopup) rather than
    // Scintilla's built-in list, so each row can show a kind badge + summary.
    setAutoCompletionSource(SonicPiScintilla::AcsNone);
    setAutoCompletionThreshold(-1);
    setAutoCompletionCaseSensitivity(false);
    m_completion = new CompletionPopup(this);
    m_completion->applyTheme(theme->color("Background"), theme->color("Foreground"),
                             theme->color("HighlightedBackground"),
                             theme->contrastingText(theme->color("HighlightedBackground")));
    m_completion->setColourFilter([t = theme](QColor c) { return t->applyGlobalTransforms(c); });
    // Clicking the mini piano accepts that note like Tab/Return.
    connect(m_completion, &CompletionPopup::accepted, this, [this]() { acceptCompletion(); });
    // The popup's close button cancels completion exactly like Escape.
    connect(m_completion, &CompletionPopup::dismissRequested, this, [this]() {
        if (m_pvSlider) restoreOriginal(); else clearPreview();
        endPreview();
        m_completion->hidePopup();
    });
    // Live-preview the selected entry (list navigation, note, slider drag) in the
    // buffer in place of the typed word.
    connect(m_completion, &CompletionPopup::previewChanged, this,
            [this](const QString& text) { applyPreview(text); });
    // Backstop refresh for buffer changes that don't arrive via the keypress path
    // (e.g. programmatic edits). The keypress path is the authoritative trigger
    // (it runs after the caret settles); this only re-filters an already-open
    // popup, guarded by isShowing(). Skip our own preview edits (m_pvGuard).
    connect(this, &QsciScintilla::textChanged, this, [this]() {
        if (m_pvGuard || m_keyEditGuard) return;
        if (m_completion && m_completion->isShowing()) updateCompletion();
    });
    // The popup's "Docs" button opens the help pane (handled by MainWindow).
    connect(m_completion, &CompletionPopup::docsRequested, this,
            [this](const QString& name) { m_completion->hidePopup(); emit docsRequested(name); });
    // Relay popup navigation announcements up to MainWindow's screen-reader helper.
    connect(m_completion, &CompletionPopup::announceRequested, this,
            &SonicPiScintilla::announceRequested);
    // Relay synth/fx audition requests up to MainWindow, which runs the snippet.
    connect(m_completion, &CompletionPopup::auditionRequested, this,
            &SonicPiScintilla::auditionRequested);

    // Find bar: every match washed via kFindMatchIndicator, the current match
    // lifted via kFindCurrentIndicator; drawn under the text so the code stays
    // legible. The editor owns the searching (refreshFind); FindPopup is the
    // floating chrome in the top-right corner.
    // ROUNDBOX chips hugging the glyph band: matches get the tint + crisp
    // 2px border, the current match a solid rounded block (outline == fill →
    // borderless). Rendering patched in QScintilla_src PlatQt.cpp /
    // Indicator.cpp (antialiased, inset stroke, absolute radius).
    SendScintilla(SCI_INDICSETSTYLE, (unsigned long)kFindMatchIndicator, (long)INDIC_ROUNDBOX);
    SendScintilla(SCI_INDICSETUNDER, (unsigned long)kFindMatchIndicator, (long)1);
    SendScintilla(SCI_INDICSETSTYLE, (unsigned long)kFindCurrentIndicator, (long)INDIC_ROUNDBOX);
    SendScintilla(SCI_INDICSETUNDER, (unsigned long)kFindCurrentIndicator, (long)1);
    SendScintilla(SCI_INDICSETSTYLE, (unsigned long)kFindCurrentTextIndicator, (long)INDIC_TEXTFORE);
    applyFindIndicatorColours();
    m_find = new FindPopup(this);
    {
        QColor accent = theme->color("HighlightedBackground");
        m_find->applyTheme(theme->color("Background"), theme->color("Foreground"),
                           theme->color("Foreground"), accent,
                           theme->contrastingText(accent));
    }
    connect(m_find, &FindPopup::queryChanged, this, [this](const QString& q) {
        s_lastFindQuery = q;
        refreshFind(true);
    });
    connect(m_find, &FindPopup::nextRequested, this, &SonicPiScintilla::findNextMatch);
    connect(m_find, &FindPopup::prevRequested, this, &SonicPiScintilla::findPrevMatch);
    connect(m_find, &FindPopup::closeRequested, this,
            [this](bool abort) { closeFind(abort); });
    // The bar tracks the editor zoom (projector legibility). showFind also
    // refreshes it, covering zoomTo paths that bypass this signal.
    connect(this, &SonicPiScintilla::zoomLevelChanged, this, [this] {
        m_find->setZoom(currentZoom() - kDefaultZoom);
        if (m_editorToolbar)
            m_editorToolbar->setZoom(currentZoom() - kDefaultZoom);
    });

    // Optional edit toolbar sharing the find bar's corner (MainWindow toggles
    // it via setEditorToolbarEnabled; hidden while the find bar is open).
    m_editorToolbar = new EditorToolbar(this);
    m_editorToolbar->applyTheme(theme->color("Background"),
                                theme->contrastingText(theme->color("Background")),
                                SonicPiTheme::blend(theme->color("Foreground"),
                                                    theme->color("Background"), 0.55),
                                theme->color("ScrollBarHover"),
                                theme->contrastingText(theme->color("ScrollBarHover")));
    connect(m_editorToolbar, &EditorToolbar::undoRequested, this, &SonicPiScintilla::undo);
    connect(m_editorToolbar, &EditorToolbar::redoRequested, this, &SonicPiScintilla::redo);
    connect(m_editorToolbar, &EditorToolbar::cutRequested, this, &SonicPiScintilla::sp_cut);
    connect(m_editorToolbar, &EditorToolbar::copyRequested, this, &SonicPiScintilla::copyClear);
    connect(m_editorToolbar, &EditorToolbar::pasteRequested, this, &SonicPiScintilla::sp_paste);
    connect(m_editorToolbar, &EditorToolbar::findRequested, this, &SonicPiScintilla::showFind);
    // Re-test toolbar occlusion whenever the picture under the pill can have
    // changed: SCN_UPDATEUI covers edits and both scroll axes in one hook, and
    // the pill reports its own moves/resizes (zoom, viewport reshapes).
    connect(this, &QsciScintillaBase::SCN_UPDATEUI, this,
            [this](int) { updateEditorToolbarOcclusion(); placeLiveLoopScopesSoon(); });
    connect(m_editorToolbar, &EditorToolbar::geometryChanged, this,
            &SonicPiScintilla::updateEditorToolbarOcclusion);
    // Keep the highlights and counter live while the buffer is edited — but
    // never move the caret from under the user (interact = false).
    connect(this, &QsciScintilla::textChanged, this, [this] {
        if (m_find && m_find->isOpen())
            refreshFind(false);
    });
    // Landing pulse: the current match flares then settles, so a jump reads
    // in the same visual language as the run-flash.
    m_findPulse = new QVariantAnimation(this);
    m_findPulse->setDuration(280);
    m_findPulse->setStartValue(140);
    m_findPulse->setEndValue(kFindCurrentAlpha);
    m_findPulse->setEasingCurve(QEasingCurve::OutCubic);
    connect(m_findPulse, &QVariantAnimation::valueChanged, this, [this](const QVariant& v) {
        SendScintilla(SCI_INDICSETALPHA, kFindCurrentIndicator, v.toInt());
        SendScintilla(SCI_INDICSETOUTLINEALPHA, kFindCurrentIndicator, v.toInt());
    });

    setSelectionBackgroundColor(theme->color("SelectionBackground"));
    setSelectionForegroundColor(theme->contrastingText(theme->color("SelectionBackground")));
    setCaretWidth(ScaleHeightForDPI(5));
    setCaretForegroundColor(theme->color("CaretForeground"));
    setEolMode(EolUnix);

    SendScintilla(SCI_SETWORDCHARS, "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789:_?!");
}

void SonicPiScintilla::redraw()
{
    mutex->lock();
    setMarginsBackgroundColor(theme->color("MarginBackground"));
    setMarginsForegroundColor(theme->color("MarginForeground"));
    setSelectionBackgroundColor(theme->color("SelectionBackground"));
    setSelectionForegroundColor(theme->contrastingText(theme->color("SelectionBackground")));
    setCaretForegroundColor(theme->color("CaretForeground"));
    setCaretLineBackgroundColor(theme->color("CaretLineBackground"));
    setFoldMarginColors(theme->color("FoldMarginForeground"), theme->color("FoldMarginForeground"));
    setIndentationGuidesForegroundColor(theme->color("IndentationGuidesForeground"));
    setMatchedBraceBackgroundColor(theme->color("MatchedBraceBackground"));
    setMatchedBraceForegroundColor(theme->color("MatchedBraceForeground"));
    if (m_completion)
    {
        m_completion->applyTheme(theme->color("Background"), theme->color("Foreground"),
                                 theme->color("HighlightedBackground"),
                                 theme->contrastingText(theme->color("HighlightedBackground")));
        m_completion->setColourFilter([t = theme](QColor c) { return t->applyGlobalTransforms(c); });
    }
    // Re-tint the error-line markers (gutter dot/washes + squiggle) so a visible
    // error tracks the new theme (applyErrorMarkers runs under the held mutex).
    if (m_errorLine >= 0)
        applyErrorMarkers(m_errorLine);
    applyFlashMarkerColours();
    applyLoopScopeColours();
    applyFindIndicatorColours();
    if (m_find)
    {
        QColor accent = theme->color("HighlightedBackground");
        m_find->applyTheme(theme->color("Background"), theme->color("Foreground"),
                           theme->color("Foreground"), accent,
                           theme->contrastingText(accent));
    }
    if (m_editorToolbar)
        m_editorToolbar->applyTheme(theme->color("Background"),
                                    theme->contrastingText(theme->color("Background")),
                                    SonicPiTheme::blend(theme->color("Foreground"),
                                                        theme->color("Background"), 0.55),
                                    theme->color("ScrollBarHover"),
                                    theme->contrastingText(theme->color("ScrollBarHover")));
    mutex->unlock();
}

void SonicPiScintilla::setEditorToolbarEnabled(bool on)
{
    m_editorToolbarEnabled = on;
    updateEditorToolbarVisibility();
}

void SonicPiScintilla::setEditorToolbarShortcuts(const QStringList& native)
{
    if (m_editorToolbar)
        m_editorToolbar->setShortcuts(native);
}

void SonicPiScintilla::updateEditorToolbarVisibility()
{
    if (!m_editorToolbar)
        return;
    const bool show = m_editorToolbarEnabled && !(m_find && m_find->isOpen());
    m_editorToolbar->setVisible(show);
    if (show)
    {
        m_editorToolbar->setZoom(currentZoom() - kDefaultZoom);
        m_editorToolbar->reposition();
    }
}

void SonicPiScintilla::updateEditorToolbarOcclusion()
{
    if (!m_editorToolbar || !m_editorToolbar->isVisible())
        return;
    // The pill's rect in viewport coordinates, padded on the left so a line
    // that merely kisses the corner already counts as beneath it.
    const QRect vp = viewport()->geometry();
    QRect r = m_editorToolbar->geometry().translated(-vp.topLeft());
    r.adjust(-ScaleWidthForDPI(8), 0, 0, 0);

    // No wrap mode is set (SC_WRAP_NONE), so each visible row is one document
    // line; DOCLINEFROMVISIBLE keeps the mapping honest across folds. A line
    // reaches the pill when its end-of-line pixel x (already adjusted for
    // horizontal scroll) crosses the padded left edge.
    const int lineH = qMax(1, (int)SendScintilla(SCI_TEXTHEIGHT, (unsigned long)0));
    const int firstVis = (int)SendScintilla(SCI_GETFIRSTVISIBLELINE);
    const int lineCount = lines();
    bool occluded = false;
    for (int row = qMax(0, r.top() / lineH); row * lineH <= r.bottom(); ++row)
    {
        const int docLine = (int)SendScintilla(SCI_DOCLINEFROMVISIBLE,
                                               (unsigned long)(firstVis + row));
        if (docLine < 0 || docLine >= lineCount)
            break;
        const long endPos = (long)SendScintilla(SCI_GETLINEENDPOSITION,
                                                (unsigned long)docLine);
        if ((int)SendScintilla(SCI_POINTXFROMPOSITION, (unsigned long)0, endPos) >= r.left())
        {
            occluded = true;
            break;
        }
    }
    m_editorToolbar->setOccluded(occluded);
}

QString SonicPiScintilla::s_lastFindQuery;

void SonicPiScintilla::applyFindIndicatorColours()
{
    SendScintilla(SCI_INDICSETFORE, (unsigned long)kFindMatchIndicator,
                  theme->color("FindMatchBackground"));
    SendScintilla(SCI_INDICSETALPHA, kFindMatchIndicator, kFindMatchAlpha);
    SendScintilla(SCI_INDICSETOUTLINEALPHA, kFindMatchIndicator, kFindMatchOutlineAlpha);
    SendScintilla(SCI_INDICSETFORE, (unsigned long)kFindCurrentIndicator,
                  theme->color("FindCurrentMatchBackground"));
    SendScintilla(SCI_INDICSETALPHA, kFindCurrentIndicator, kFindCurrentAlpha);
    SendScintilla(SCI_INDICSETOUTLINEALPHA, kFindCurrentIndicator, kFindCurrentAlpha);
    SendScintilla(SCI_INDICSETFORE, (unsigned long)kFindCurrentTextIndicator,
                  theme->contrastingText(theme->color("FindCurrentMatchBackground")));
}

void SonicPiScintilla::showFind()
{
    if (!m_find)
        return;
    // Pressing the Find shortcut with the bar already focused advances —
    // emacs isearch's open/repeat on one key.
    if (m_find->isOpen() && m_find->editHasFocus() && !m_find->query().isEmpty())
    {
        findNextMatch();
        return;
    }
    m_find->setZoom(currentZoom() - kDefaultZoom);
    m_findOrigin = (int)SendScintilla(SCI_GETCURRENTPOS);
    QString seed;   // null → keep the query shared across buffers/openings
    if (hasSelectedText())
    {
        QString sel = selectedText();
        if (!sel.isEmpty() && !sel.contains('\n'))
            seed = sel;
    }
    if (seed.isNull() && !s_lastFindQuery.isEmpty())
        seed = s_lastFindQuery;
    m_find->open(seed);
    updateEditorToolbarVisibility();   // the find bar takes the corner over
}

void SonicPiScintilla::findNextMatch()
{
    if (!m_find)
        return;
    if (!m_find->isOpen())
    {
        showFind();
        return;
    }
    if (m_findStarts.isEmpty())
        return;
    setCurrentFindMatch((m_findCurrent + 1) % m_findStarts.size(), true);
    emit announceRequested(tr("%1 of %2").arg(m_findCurrent + 1).arg(m_findStarts.size()));
}

void SonicPiScintilla::findPrevMatch()
{
    if (!m_find)
        return;
    if (!m_find->isOpen())
    {
        showFind();
        return;
    }
    if (m_findStarts.isEmpty())
        return;
    setCurrentFindMatch((m_findCurrent - 1 + m_findStarts.size()) % m_findStarts.size(), true);
    emit announceRequested(tr("%1 of %2").arg(m_findCurrent + 1).arg(m_findStarts.size()));
}

void SonicPiScintilla::closeFindPopup()
{
    closeFind(false);
}

void SonicPiScintilla::closeFind(bool abortToOrigin)
{
    if (!m_find || !m_find->isOpen())
        return;
    // Land with the current match selected (ready to type over / copy), or
    // back at the origin on an isearch abort. Captured before the refresh
    // below clears the match list.
    const bool hadMatch = (m_findCurrent >= 0 && m_findCurrent < m_findStarts.size());
    const int selStart = hadMatch ? m_findStarts[m_findCurrent] : -1;
    const int selEnd = hadMatch ? m_findEnds[m_findCurrent] : -1;
    m_find->closePopup();
    refreshFind(false);   // closed bar → clears every highlight
    if (abortToOrigin && m_findOrigin >= 0)
        SendScintilla(SCI_GOTOPOS, m_findOrigin);
    else if (hadMatch)
        SendScintilla(SCI_SETSEL, (unsigned long)selStart, (long)selEnd);
    setFocus();
    updateEditorToolbarVisibility();   // hand the corner back to the toolbar
}

void SonicPiScintilla::refreshFind(bool interact)
{
    if (!m_find)
        return;
    // Anchor: keep the current match stable across re-searches (typing extends
    // the query, edits move text). Captured before the spans are rebuilt.
    const int anchor = (m_findCurrent >= 0 && m_findCurrent < m_findStarts.size())
        ? m_findStarts[m_findCurrent]
        : m_findOrigin;

    const int docLen = (int)SendScintilla(SCI_GETLENGTH);
    SendScintilla(SCI_SETINDICATORCURRENT, kFindMatchIndicator);
    SendScintilla(SCI_INDICATORCLEARRANGE, (unsigned long)0, (long)docLen);
    SendScintilla(SCI_SETINDICATORCURRENT, kFindCurrentIndicator);
    SendScintilla(SCI_INDICATORCLEARRANGE, (unsigned long)0, (long)docLen);
    SendScintilla(SCI_SETINDICATORCURRENT, kFindCurrentTextIndicator);
    SendScintilla(SCI_INDICATORCLEARRANGE, (unsigned long)0, (long)docLen);
    m_findStarts.clear();
    m_findEnds.clear();
    m_findCurrent = -1;

    const QString q = m_find->query();
    if (!m_find->isOpen() || q.isEmpty())
    {
        m_find->setMatchStatus(0, -1);
        return;
    }

    // Smart-case (the emacs/Zed default): an all-lowercase query matches any
    // case; a capital anywhere — or the Aa toggle — makes the search exact.
    const bool caseSensitive = m_find->forceCase() || q.toLower() != q;
    SendScintilla(SCI_SETSEARCHFLAGS, (long)(caseSensitive ? SCFIND_MATCHCASE : 0));
    const QByteArray needle = q.toUtf8();
    int from = 0;
    while (m_findStarts.size() < kMaxFindMatches)
    {
        SendScintilla(SCI_SETTARGETRANGE, (unsigned long)from, (long)docLen);
        long found = SendScintilla(SCI_SEARCHINTARGET, (uintptr_t)needle.size(),
                                   needle.constData());
        if (found < 0)
            break;
        const int end = (int)SendScintilla(SCI_GETTARGETEND);
        if (end <= (int)found)
            break;
        m_findStarts.append((int)found);
        m_findEnds.append(end);
        from = end;
    }

    if (m_findStarts.isEmpty())
    {
        m_find->setMatchStatus(0, 0);
        return;
    }

    // Coalesce back-to-back matches into a single chip — their ±4px padded
    // borders would otherwise draw crossing each other (e.g. "a" in "aa").
    SendScintilla(SCI_SETINDICATORCURRENT, kFindMatchIndicator);
    int runStart = m_findStarts[0];
    int runEnd = m_findEnds[0];
    for (int i = 1; i <= m_findStarts.size(); i++)
    {
        if (i < m_findStarts.size() && m_findStarts[i] == runEnd)
        {
            runEnd = m_findEnds[i];
            continue;
        }
        SendScintilla(SCI_INDICATORFILLRANGE, (unsigned long)runStart, (long)(runEnd - runStart));
        if (i < m_findStarts.size())
        {
            runStart = m_findStarts[i];
            runEnd = m_findEnds[i];
        }
    }

    // Current match: the first at/after the anchor, wrapping to the top.
    int idx = 0;
    for (int i = 0; i < m_findStarts.size(); i++)
    {
        if (m_findStarts[i] >= anchor)
        {
            idx = i;
            break;
        }
    }
    setCurrentFindMatch(idx, interact);
}

void SonicPiScintilla::setCurrentFindMatch(int idx, bool interact)
{
    if (idx < 0 || idx >= m_findStarts.size())
        return;
    const int docLen = (int)SendScintilla(SCI_GETLENGTH);
    m_findCurrent = idx;
    const int start = m_findStarts[idx];
    const int end = m_findEnds[idx];
    SendScintilla(SCI_SETINDICATORCURRENT, kFindCurrentIndicator);
    SendScintilla(SCI_INDICATORCLEARRANGE, (unsigned long)0, (long)docLen);
    SendScintilla(SCI_INDICATORFILLRANGE, (unsigned long)start, (long)(end - start));
    SendScintilla(SCI_SETINDICATORCURRENT, kFindCurrentTextIndicator);
    SendScintilla(SCI_INDICATORCLEARRANGE, (unsigned long)0, (long)docLen);
    SendScintilla(SCI_INDICATORFILLRANGE, (unsigned long)start, (long)(end - start));
    if (interact)
    {
        // Move the caret (no selection — the opaque selection block fought
        // the wash styling) and bring the match into view; the match becomes
        // a real selection only when the bar closes on it (closeFind).
        SendScintilla(SCI_SETEMPTYSELECTION, (unsigned long)start);
        SendScintilla(SCI_SCROLLCARET);
        m_findPulse->stop();
        m_findPulse->start();
    }
    m_find->setMatchStatus(idx + 1, (int)m_findStarts.size());
}

void SonicPiScintilla::applyFlashMarkerColours()
{
    // Code wash: translucent accent behind the text.
    QColor accent = theme->color("HighlightedBackground");
    SendScintilla(SCI_INDICSETFORE, (unsigned long)kFlashIndicator, accent);
    SendScintilla(SCI_INDICSETALPHA, kFlashIndicator, m_flashAlpha);
    SendScintilla(SCI_INDICSETOUTLINEALPHA, kFlashIndicator, m_flashAlpha);

    // Gutter dot: a small accent disc centred in the symbol-margin gap. An
    // image marker (like the error dot) so it can be smaller than Scintilla's
    // own circle; rebuilt per theme/zoom since images don't scale themselves.
    int h = SendScintilla(SCI_TEXTHEIGHT, (unsigned long)0);
    int gapW = SendScintilla(SCI_GETMARGINWIDTHN, (unsigned long)1);
    if (h <= 0 || gapW <= 0)
        return;
    qreal dpr = devicePixelRatioF();
    if (dpr < 1.0) dpr = 1.0;
    QImage dot(qRound(gapW * dpr), qRound(h * dpr), QImage::Format_ARGB32);
    dot.fill(Qt::transparent);
    {
        QPainter dp(&dot);
        dp.setRenderHint(QPainter::Antialiasing, true);
        dp.setPen(Qt::NoPen);
        dp.setBrush(accent);
        // Centre on the text, not the cell: the cell's extra descent (squiggle
        // room) sits below the glyphs.
        int extraDescent = SendScintilla(SCI_GETEXTRADESCENT);
        qreal cy = ((h - extraDescent) / 2.0) * dpr;
        qreal d = qMin(gapW, h - extraDescent) * 0.55 * dpr;
        dp.drawEllipse(QRectF((dot.width() - d) / 2.0, cy - d / 2.0, d, d));
    }
    dot.setDevicePixelRatio(dpr);
    SendScintilla(SCI_RGBAIMAGESETSCALE, (unsigned long)qRound(dpr * 100));
    markerDefine(dot, kFlashGutterMarker);
}

void SonicPiScintilla::highlightCurrentLine()
{
    mutex->lock();
    setCaretLineBackgroundColor(theme->color("SelectionBackground"));
    mutex->unlock();
}

void SonicPiScintilla::unhighlightCurrentLine()
{
    mutex->lock();
    setCaretLineBackgroundColor(theme->color("CaretLineBackground"));
    mutex->unlock();
}

void SonicPiScintilla::flashRun()
{
    // Reduce animations keeps the code still, as its line flashes do.
    if (SonicPi::userPrefersReducedMotion())
        return;
    highlightCurrentLine();
    if (auto* code = qobject_cast<SonicPiLexer*>(lexer()))
    {
        code->highlightAll();
        QTimer::singleShot(500, code, &SonicPiLexer::unhighlightAll);
    }
    QTimer::singleShot(500, this, &SonicPiScintilla::unhighlightCurrentLine);
}

void SonicPiScintilla::snapshotRunLines()
{
    // Anchor each run-time line to its start position; trackEditForFlash nudges
    // these as the buffer is edited so flashRunLine can resolve the current line.
    int n = lines();
    m_runLinePos.resize(n);
    for (int i = 0; i < n; i++)
        m_runLinePos[i] = (int)SendScintilla(SCI_POSITIONFROMLINE, (unsigned long)i);
}

void SonicPiScintilla::remapFlashAnchorsAcrossReplace(const QVector<int>& oldAnchorLines,
                                                      const QStringList& oldStripped,
                                                      const QStringList& newStripped)
{
    const int oldN = oldStripped.size();
    const int newN = newStripped.size();
    // Longest matching run of lines from the top and from the bottom (indent is
    // ignored). Everything between is the changed region.
    int pre = 0;
    while (pre < oldN && pre < newN && oldStripped[pre] == newStripped[pre])
        pre++;
    int suf = 0;
    while (suf < oldN - pre && suf < newN - pre && oldStripped[oldN - 1 - suf] == newStripped[newN - 1 - suf])
        suf++;
    const int delta = newN - oldN;

    m_runLinePos.resize(oldAnchorLines.size());
    for (int i = 0; i < oldAnchorLines.size(); i++)
    {
        int L = oldAnchorLines[i];
        int nl;
        if (L < pre)
            nl = L; // unchanged prefix
        else if (L >= oldN - suf)
            nl = L + delta; // unchanged suffix, shifted by the size change
        else
            nl = qBound(pre, L, newN - 1); // inside the edited region, best effort
        nl = qBound(0, nl, newN > 0 ? newN - 1 : 0);
        m_runLinePos[i] = (int)SendScintilla(SCI_POSITIONFROMLINE, (unsigned long)nl);
    }
}

void SonicPiScintilla::trackEditForFlash(int position, int modificationType, int length)
{
    // Full-buffer replaces are handled by remapFlashAnchorsAcrossReplace, which
    // has the before/after line context; ignore their piecemeal notifications.
    if (m_runLinePos.isEmpty() || m_inReplaceBuffer)
        return;
    // Shift anchors at or after an insertion forward; pull anchors after a
    // deletion back (clamped into the deleted range's start).
    if (modificationType & SC_MOD_INSERTTEXT)
    {
        for (int& p : m_runLinePos)
            if (p >= position)
                p += length;
    }
    else if (modificationType & SC_MOD_DELETETEXT)
    {
        for (int& p : m_runLinePos)
            if (p > position)
                p = qMax(position, p - length);
    }
}

// Map a run-time line to its current line via the edit-tracking anchors
// (identity when the line predates the anchors).
int SonicPiScintilla::runLineToCurrent(int runLine)
{
    if (runLine >= 0 && runLine < m_runLinePos.size())
        return (int)SendScintilla(SCI_LINEFROMPOSITION, (unsigned long)m_runLinePos[runLine]);
    return runLine;
}

void SonicPiScintilla::flashRunLine(int runLine, bool codeWash, bool gutterDot)
{
    if (runLine < 0)
        return;
    flashLine(runLineToCurrent(runLine), codeWash, gutterDot);
}

void SonicPiScintilla::setLiveLoopScopeScroll(bool scroll)
{
    m_loopScopeScroll = scroll;
    for (LiveLoopScopeWidget* w : m_loopScopes)
    {
        w->setScroll(scroll);
    }
}

// Off, the loops' scopes stay, hidden and unpolled as in a hidden buffer, so
// on again they show at once for the loops still running, as the web's do
// (#3585), and one whose loop went meanwhile finds out on its first poll.
void SonicPiScintilla::setLiveLoopScopesShown(bool shown)
{
    m_loopScopesShown = shown;
    if (!shown)
    {
        for (LiveLoopScopeWidget* w : m_loopScopes)
            w->hide();
        unpaceLiveLoopScopes();
        return;
    }
    if (!m_loopScopes.isEmpty())
        paceLiveLoopScopes();
    positionLiveLoopScopes();
}

void SonicPiScintilla::setLiveLoopScope(const QString& name, int runLine, int scopeNum,
                                        const shm_tap_stream_reader& reader)
{
    // A slot belongs to one loop: a scope left on it by a loop that has gone
    // without saying so would otherwise draw this one's audio.
    QStringList others;
    for (auto it = m_loopScopeSlots.constBegin(); it != m_loopScopeSlots.constEnd(); ++it)
        if (it.value() == scopeNum && it.key() != name)
            others << it.key();
    for (const QString& other : others)
        endLiveLoopScope(other);

    LiveLoopScopeWidget* w = m_loopScopes.value(name);
    if (!w)
    {
        w = new LiveLoopScopeWidget(viewport());
        w->setObjectName(QStringLiteral("liveLoopScope:") + name);
        w->setScroll(m_loopScopeScroll);
        w->raise();   // above the editor's other children, once
        m_loopScopes[name] = w;
    }
    w->setReader(reader);
    w->setApi(m_audioApi);
    m_loopScopeLines[name] = runLine;
    m_loopScopeSlots[name] = scopeNum;
    applyLoopScopeColours();
    if (!m_loopScopesShown)
    {
        w->hide();
        return;
    }
    paceLiveLoopScopes();
    positionLiveLoopScopes();
}

// The scopes tick off the one frame pacer every animated thing shares, held
// while any scope is shown. The stream is lossless at any poll rate, so the
// rate is the display's; a tick reads the streams only, and the scopes are
// placed when something moves a line (SCN_UPDATEUI), not on every tick.
void SonicPiScintilla::paceLiveLoopScopes()
{
    if (m_loopScopesPaced)
        return;
    m_loopScopesPaced = true;
    SonicPi::FramePacer::instance()->retain();
    m_loopScopeTick = connect(SonicPi::FramePacer::instance(), &SonicPi::FramePacer::tick, this, [this]() {
        // Hidden tab / minimized window: skip the stream reads. The ring
        // overwrites itself, so nothing backs up while polling is skipped.
        if (!isVisible())
            return;
        QStringList gone;
        for (auto it = m_loopScopes.constBegin(); it != m_loopScopes.constEnd(); ++it)
            if (it.value()->poll())
                gone << it.key();
        for (const QString& name : gone)
            endLiveLoopScope(name);
    });
}

void SonicPiScintilla::setAudioApi(SonicPi::SonicPiAPI* api)
{
    m_audioApi = api;
    for (LiveLoopScopeWidget* s : m_loopScopes)
        s->setApi(api);
}

void SonicPiScintilla::dropLiveLoopScopesFor(int scopeNum, const QString& name)
{
    QStringList gone;
    for (auto it = m_loopScopeSlots.constBegin(); it != m_loopScopeSlots.constEnd(); ++it)
        if (it.value() == scopeNum || it.key() == name)
            gone << it.key();
    for (const QString& n : gone)
        endLiveLoopScope(n);
}

void SonicPiScintilla::releaseLiveLoopScopeElsewhere(const QList<SonicPiScintilla*>& buffers, const SonicPiScintilla* home,
                                                     int scopeNum, const QString& name)
{
    for (SonicPiScintilla* other : buffers)
        if (other != home)
            other->dropLiveLoopScopesFor(scopeNum, name);
}

void SonicPiScintilla::endLiveLoopScope(const QString& name)
{
    if (LiveLoopScopeWidget* w = m_loopScopes.take(name))
        w->deleteLater();
    m_loopScopeLines.remove(name);
    m_loopScopeSlots.remove(name);
    if (m_loopScopes.isEmpty())
        unpaceLiveLoopScopes();
}

// The last scope gone: the pacer is let go, so it stops when nothing else is
// animating.
void SonicPiScintilla::unpaceLiveLoopScopes()
{
    if (!m_loopScopesPaced)
        return;
    m_loopScopesPaced = false;
    disconnect(m_loopScopeTick);
    SonicPi::FramePacer::instance()->release();
}

SonicPiScintilla::~SonicPiScintilla()
{
    unpaceLiveLoopScopes();
}

// Whether `line` is the header of the live_loop called `name`: live_loop, then
// that name as a symbol or a string (:foo, "foo", 'foo'). A name worked out at
// run time (live_loop n, in an each) cannot be read off the line, so the Run's
// word for it stands.
static bool isLiveLoopHeader(const QString& line, const QString& name)
{
    const int at = line.indexOf(QLatin1String("live_loop"));
    if (at < 0)
        return false;
    int i = at + 9;
    while (i < line.size() && (line.at(i).isSpace() || line.at(i) == '('))
        ++i;
    if (i >= line.size())
        return true;
    const QChar quote = line.at(i);
    if (quote != ':' && quote != '"' && quote != '\'')
        return true;
    if (line.mid(i + 1, name.size()) != name)
        return false;
    const int end = i + 1 + name.size();
    const QChar next = end < line.size() ? line.at(end) : QChar(' ');
    return !(next.isLetterOrNumber() || next == '_' || next == '?' || next == '!');
}

// Scintilla reports a moved line from inside its paint. A scope is opaque, and
// moving one there asks Qt to blit its pixels through a backing store that is
// mid-paint, with no device: a null dereference that took the GUI down. So the
// placing waits for the paint to finish, and a burst of reports places once.
void SonicPiScintilla::placeLiveLoopScopesSoon()
{
    if (m_loopScopes.isEmpty() || m_loopScopePlacePending)
        return;
    m_loopScopePlacePending = true;
    QMetaObject::invokeMethod(this, [this] {
        m_loopScopePlacePending = false;
        positionLiveLoopScopes();
    }, Qt::QueuedConnection);
}

void SonicPiScintilla::positionLiveLoopScopes()
{
    if (m_loopScopes.isEmpty() || !m_loopScopesShown)
        return;
    int lineH = SendScintilla(SCI_TEXTHEIGHT, (unsigned long)0);
    int extraDescent = SendScintilla(SCI_GETEXTRADESCENT);
    int h = lineH - extraDescent;
    int w = ScaleWidthForDPI(230);
    int viewW = viewport()->width();
    int viewH = viewport()->height();
    // What the editor draws beneath a scope, for it to paint over (it is
    // opaque): the paper, or on the current line the caret line's colour,
    // blended over the paper as Scintilla blends it. The paper is the default
    // style's background, which the lexer set from the theme; QsciScintilla's
    // paper() is the no-lexer one, white in every theme.
    const long paperBgr = SendScintilla(SCI_STYLEGETBACK, (unsigned long)STYLE_DEFAULT);
    const QColor paperColour(paperBgr & 0xff, (paperBgr >> 8) & 0xff, (paperBgr >> 16) & 0xff);
    const int caretLine = (int)SendScintilla(SCI_LINEFROMPOSITION, SendScintilla(SCI_GETCURRENTPOS));
    QColor caretLineColour = paperColour;
    if (SendScintilla(SCI_GETCARETLINEVISIBLE))
    {
        const long bgr = SendScintilla(SCI_GETCARETLINEBACK);
        const QColor back(bgr & 0xff, (bgr >> 8) & 0xff, (bgr >> 16) & 0xff);
        const long alpha = SendScintilla(SCI_GETCARETLINEBACKALPHA);   // SC_ALPHA_NOALPHA: opaque
        if (alpha >= 256)
            caretLineColour = back;
        else
        {
            const qreal t = alpha / 255.0;
            caretLineColour = QColor::fromRgbF(paperColour.redF() + (back.redF() - paperColour.redF()) * t,
                                               paperColour.greenF() + (back.greenF() - paperColour.greenF()) * t,
                                               paperColour.blueF() + (back.blueF() - paperColour.blueF()) * t);
        }
    }
    for (auto it = m_loopScopes.begin(); it != m_loopScopes.end(); ++it)
    {
        int cur = runLineToCurrent(m_loopScopeLines.value(it.key(), -1));
        if (cur < 0 || cur >= lines())
        {
            it.value()->hide();
            continue;
        }
        // Only beside its loop's header. The line is followed through edits by
        // position, which a paste over the buffer carries to the end of what
        // was pasted, and an edit can take the header away: until a Run says
        // where the loop is now, a line that is not its header gets no scope.
        if (!isLiveLoopHeader(text(cur), it.key()))
        {
            it.value()->hide();
            continue;
        }
        long pos = SendScintilla(SCI_POSITIONFROMLINE, (unsigned long)cur);
        int y = (int)SendScintilla(SCI_POINTYFROMPOSITION, (unsigned long)0, pos);
        if (y + h < 0 || y > viewH)
        {
            it.value()->hide();
            continue;
        }
        // Sit just after the line's text (the live_loop header's `do`),
        // clamped on-screen for long lines / narrow viewports.
        long endPos = SendScintilla(SCI_GETLINEENDPOSITION, (unsigned long)cur);
        int x = (int)SendScintilla(SCI_POINTXFROMPOSITION, (unsigned long)0, endPos)
              + ScaleWidthForDPI(12);
        x = qBound(0, x, qMax(0, viewW - w - ScaleWidthForDPI(6)));
        it.value()->setBase(cur == caretLine ? caretLineColour : paperColour);
        it.value()->setGeometry(x, y, w, h);
        it.value()->show();
    }
}

void SonicPiScintilla::applyLoopScopeColours()
{
    QColor wave = theme->color("Scope");
    // Dormant grey: the theme foreground faded right down, so a silent loop's
    // box sits quietly in any theme until signal warms it to the accent.
    QColor quiet = theme->color("Foreground");
    quiet.setAlpha(120);
    QColor panel = theme->color("Background");
    panel.setAlpha(215);
    for (LiveLoopScopeWidget* s : m_loopScopes)
        s->setColours(wave, quiet, panel);
}

void SonicPiScintilla::flashLine(int line, bool codeWash, bool gutterDot)
{
    if (line < 0 || !(codeWash || gutterDot))
        return;
    m_flashWash = codeWash;
    m_flashDot = gutterDot;
    m_flashes->flash(line);
}

bool SonicPiScintilla::isFlashing(int line) const { return m_flashes->isLit(line); }

void SonicPiScintilla::showFlash(int line)
{
    if (line >= lines())
        return;
    if (m_flashDot)
    {
        markerDelete(line, kFlashGutterMarker);
        markerAdd(line, kFlashGutterMarker);
    }
    if (m_flashWash)
    {
        // Wash just the code: its first non-blank character to its last, as
        // every renderer does (LineFlashes::codeSpan).
        long start = SendScintilla(SCI_GETLINEINDENTPOSITION, (unsigned long)line);
        long end = SendScintilla(SCI_GETLINEENDPOSITION, (unsigned long)line);
        while (end > start && (SendScintilla(SCI_GETCHARAT, (unsigned long)(end - 1)) == ' '
                               || SendScintilla(SCI_GETCHARAT, (unsigned long)(end - 1)) == '\t'))
            --end;
        if (end > start)
        {
            SendScintilla(SCI_SETINDICATORCURRENT, (unsigned long)kFlashIndicator);
            SendScintilla(SCI_INDICATORFILLRANGE, (unsigned long)start, end - start);
        }
    }
}

void SonicPiScintilla::hideFlash(int line)
{
    markerDelete(line, kFlashGutterMarker);
    clearFlashWash(line);
}

void SonicPiScintilla::setFlashBrightness(int percent)
{
    m_flashAlpha = SonicPi::flashAlpha(percent);
    applyFlashMarkerColours();
}

void SonicPiScintilla::clearFlashWash(int line)
{
    SendScintilla(SCI_SETINDICATORCURRENT, (unsigned long)kFlashIndicator);
    if (m_flashes->isEmpty())
    {
        // No pulse pending anywhere: sweep the whole document, so a wash whose
        // text was moved to another line mid-pulse can't linger.
        long len = SendScintilla(SCI_GETLENGTH);
        if (len > 0)
            SendScintilla(SCI_INDICATORCLEARRANGE, (unsigned long)0, len);
        return;
    }
    if (line < 0 || line >= lines())
        return;
    long start = SendScintilla(SCI_POSITIONFROMLINE, (unsigned long)line);
    long end = SendScintilla(SCI_GETLINEENDPOSITION, (unsigned long)line);
    if (end > start)
        SendScintilla(SCI_INDICATORCLEARRANGE, (unsigned long)start, end - start);
}

void SonicPiScintilla::hideLineNumbers()
{
    mutex->lock();
    setMarginLineNumbers(0, false);
    setMarginWidth(0, "0");
    updateErrorMarginWidth();
    SendScintilla(SCI_HIDELINES);
    mutex->unlock();
}

void SonicPiScintilla::showLineNumbers()
{
    mutex->lock();
    setMarginLineNumbers(0, true);
    setMarginWidth(0, "1000");
    updateErrorMarginWidth();
    SendScintilla(SCI_SHOWLINES);
    mutex->unlock();
}

void SonicPiScintilla::addOtherKeyBinding(QSettings& qs, int cmd, int key)
{
    mutex->lock();
    QString skey;
    QTextStream(&skey) << "/Scintilla/keymap/c" << cmd << "/alt";
    qs.setValue(skey, key);
    mutex->unlock();
}

void SonicPiScintilla::addKeyBinding(QSettings& qs, int cmd, int key)
{
    mutex->lock();
    QString skey;
    QTextStream(&skey) << "/Scintilla/keymap/c" << cmd << "/key";
    qs.setValue(skey, key);
    mutex->unlock();
}

void SonicPiScintilla::cutLineFromPoint()
{
    mutex->lock();
    int linenum, index;
    getCursorPosition(&linenum, &index);

    if (text(linenum).mid(index).contains(QRegularExpression("^\\s*\\n")))
    {
        setSelection(linenum, index, linenum + 1, 0);
        SendScintilla(SCI_CUT);
    }
    else
    {
        //  SendScintilla(SCI_CLEARSELECTIONS);
        int pos = SendScintilla(SCI_GETCURRENTPOS);

        SendScintilla(SCI_LINEEND);
        SendScintilla(SCI_SETANCHOR, pos);
        SendScintilla(SCI_CUT);
    }
    mutex->unlock();
}

void SonicPiScintilla::tabCompleteifList()
{
    mutex->lock();
    if (isListActive())
    {
        SendScintilla(QsciCommand::Tab);
    }
    mutex->unlock();
}

void SonicPiScintilla::transposeChars()
{
    mutex->lock();
    int linenum, index;
    getCursorPosition(&linenum, &index);
    setSelection(linenum, 0, linenum + 1, 0);
    int lineLength = selectedText().size();

    // transpose chars
    if (index > 0)
    {
        if (index < (lineLength - 1))
        {
            index = index + 1;
        }
        setSelection(linenum, index - 2, linenum, index);
        QString text = selectedText();
        QChar a, b;
        a = text.at(0);
        b = text.at(1);
        QString replacement = "";
        replacement.append(b);
        replacement.append(a);
        replaceSelectedText(replacement);
    }

    setCursorPosition(linenum, index);
    mutex->unlock();
}

void SonicPiScintilla::setMark()
{
    mutex->lock();
    int pos = SendScintilla(SCI_GETCURRENTPOS);
    SendScintilla(SCI_SETEMPTYSELECTION, pos);
    SendScintilla(SCI_SETSELECTIONMODE, 0);
    this->selectionMode = true;
    mutex->unlock();
}

void SonicPiScintilla::escapeAndCancelSelection()
{
    // Escape (a QShortcut, so it never reaches event()) first dismisses the
    // completion popup if it's open, reverting the preview: a slider goes back to
    // its original value, a list back to the text typed before the popup opened.
    if (m_completion && m_completion->isShowing())
    {
        if (m_pvSlider) restoreOriginal();
        else clearPreview();
        endPreview();
        m_completion->hidePopup();
        return;
    }
    mutex->lock();
    int pos = SendScintilla(SCI_GETCURRENTPOS);
    SendScintilla(SCI_SETEMPTYSELECTION, pos);
    SendScintilla(SCI_CANCEL);
    this->selectionMode = false;
    mutex->unlock();
}

void SonicPiScintilla::deselect()
{
    mutex->lock();
    int pos = SendScintilla(SCI_GETCURRENTPOS);
    SendScintilla(SCI_SETEMPTYSELECTION, pos);
    this->selectionMode = false;
    mutex->unlock();
}

void SonicPiScintilla::copyClear()
{
    mutex->lock();
    QsciScintilla::copy();
    deselect();
    mutex->unlock();
}

void SonicPiScintilla::replaceLine(int lineNumber, QString newLine)
{
    mutex->lock();
    setSelection(lineNumber, 0, lineNumber + 1, 0);
    replaceSelectedText(newLine);
    mutex->unlock();
}

void SonicPiScintilla::replaceLines(int lineStart, int lineFinish, QString newLines)
{
    mutex->lock();
    setSelection(lineStart, 0, lineFinish + 1, 0);
    replaceSelectedText(newLines);
    mutex->unlock();
}

void SonicPiScintilla::forwardLines(int numLines)
{
    mutex->lock();
    int idx;
    if (numLines > 0)
    {
        for (idx = 0; idx < numLines; idx++)
        {
            if (selectionMode)
            {
                SendScintilla(SCI_LINEDOWNEXTEND);
            }
            else
            {
                SendScintilla(SCI_LINEDOWN);
            }
        }
    }
    else
    {
        for (idx = 0; idx > numLines; idx--)
        {
            if (selectionMode)
            {
                SendScintilla(SCI_LINEUPEXTEND);
            }
            else
            {
                SendScintilla(SCI_LINEUP);
            }
        }
    }
    mutex->unlock();
}

void SonicPiScintilla::forwardOneLine()
{
    // While the completion popup is open, the "move down" shortcut (whatever it
    // is bound to) moves the highlight instead of the caret.
    if (m_completion && m_completion->isShowing()) { m_completion->moveSelection(+1); return; }
    forwardLines(1);
}

void SonicPiScintilla::backOneLine()
{
    if (m_completion && m_completion->isShowing()) { m_completion->moveSelection(-1); return; }
    forwardLines(-1);
}

void SonicPiScintilla::forwardTenLines()
{
    if (m_completion && m_completion->isShowing()) { m_completion->moveSelection(+10); return; }
    mutex->lock();
    forwardLines(10);
    mutex->unlock();
}

void SonicPiScintilla::backTenLines()
{
    if (m_completion && m_completion->isShowing()) { m_completion->moveSelection(-10); return; }
    mutex->lock();
    forwardLines(-10);
    mutex->unlock();
}

void SonicPiScintilla::moveLineOrSelectionUp()
{
    mutex->lock();
    moveLineOrSelection(-1);
    mutex->unlock();
}

void SonicPiScintilla::moveLineOrSelectionDown()
{
    mutex->lock();
    moveLineOrSelection(1);
    mutex->unlock();
}

void SonicPiScintilla::moveLineOrSelection(int numLines)
{
    mutex->lock();
    beginUndoAction();

    int linenum, cursor, origLinenum, origCursor;
    getCursorPosition(&linenum, &cursor);
    origLinenum = linenum;
    origCursor = cursor;

    bool hadSelectedText = hasSelectedText();

    if (!hadSelectedText)
    {
        setSelection(linenum, 0, linenum + 1, 0);
    }

    int lineFrom, indexFrom, lineTo, indexTo, lineOffset;
    getSelection(&lineFrom, &indexFrom, &lineTo, &indexTo);
    lineOffset = lineTo - origLinenum;
    linenum = lineFrom;

    QString selection = selectedText();

    if (selection[selection.length() - 1] != '\n')
    {
        selection = selection + "\n";
        lineTo += 1;
        lineOffset += 1;
        indexTo = 0;
        replaceSelectedText("");
        setCursorPosition(linenum, 0);
        SendScintilla(SCI_DELETEBACK);
    }
    else
    {
        replaceSelectedText("");
    }
    setCursorPosition(linenum, 0);

    moveLines(numLines);

    getCursorPosition(&linenum, &cursor);
    setCursorPosition(linenum, 0);
    insert(selection);

    setCursorPosition(linenum + lineOffset, origCursor);

    int diffLine = lineTo - lineFrom;
    int diffIndex = indexTo - indexFrom;

    setSelection(linenum + diffLine, diffIndex, linenum, 0);

    endUndoAction();
    mutex->unlock();
}

QStringList SonicPiScintilla::apiContext(int pos, int& context_start,
    int& last_word_start)
{
    // sampl|  /  sample |  /  chord :E3,|
    int linenum, cursor;
    getCursorPosition(&linenum, &cursor);

    context_start = 0;
    last_word_start = pos;

    // The token reduction is a pure function (utils/completion_context) so the
    // completion detection it drives can be tested from hardcoded text + cursor.
    return SonicPi::lineToContext(text(linenum), cursor);
}

int SonicPiScintilla::tokenEndForCaret(int pos)
{
    const int len = SendScintilla(SCI_GETLENGTH);
    int end = pos;
    while (end < len)
    {
        const char c = (char)SendScintilla(SCI_GETCHARAT, end);
        if (c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == ',' ||
            c == '(' || c == ')' || c == '{' || c == '}' ||
            c == '[' || c == ']' || c == '"' || c == '\'' || c == '#')
            break;
        ++end;
    }
    return end;
}

int SonicPiScintilla::incLineNumWithinBounds(int linenum, int inc)
{
    mutex->lock();
    linenum += inc;
    int maxBufferIndex = lines() - 1;

    if (linenum < 0)
    {
        linenum = 0;
    }

    if (linenum > maxBufferIndex)
    {
        linenum = maxBufferIndex;
    }

    return linenum;
    mutex->unlock();
}

void SonicPiScintilla::moveLines(int numLines)
{
    mutex->lock();
    if (numLines > 0)
    {
        for (int i = 0; i < numLines; i++)
        {
            SendScintilla(SCI_LINEDOWN);
        }
    }
    else
    {
        for (int i = 0; i > numLines; i--)
        {
            SendScintilla(SCI_LINEUP);
        }
    }
    mutex->unlock();
}

void SonicPiScintilla::upcaseWordOrSelection()
{
    mutex->lock();
    if (hasSelectedText())
    {
        SendScintilla(SCI_UPPERCASE);
    }
    else
    {
        setMark();
        SendScintilla(SCI_WORDRIGHT);
        SendScintilla(SCI_UPPERCASE);
        deselect();
    }
    mutex->unlock();
}

void SonicPiScintilla::downcaseWordOrSelection()
{
    mutex->lock();
    if (hasSelectedText())
    {
        SendScintilla(SCI_LOWERCASE);
    }
    else
    {
        setMark();
        SendScintilla(SCI_WORDRIGHT);
        SendScintilla(SCI_LOWERCASE);
        deselect();
    }
    mutex->unlock();
}

void SonicPiScintilla::setLineErrorMarker(int lineNumber, bool isSyntaxError, const QString& errorToken, int colStart, int colEnd)
{
    mutex->lock();
    m_errorLine = lineNumber;
    m_errorIsSyntax = isSyntaxError;
    m_errorToken = errorToken;
    m_errorColStart = colStart;
    m_errorColEnd = colEnd;
    applyErrorMarkers(lineNumber);

    // Perhaps consider a more manual way of returning this functionality:
    // int currlinenum, index;
    // getCursorPosition(&currlinenum, &index);
    // if (lineNumber != currlinenum) {
    //   setCursorPosition(lineNumber, 0);
    // }

    mutex->unlock();
}

// Rebuild the error line's markers at the current zoom, so the image-based
// margin washes and dot track the line height like the dynamic code wash does.
void SonicPiScintilla::refreshErrorMarkers()
{
    mutex->lock();
    if (m_errorLine >= 0)
        applyErrorMarkers(m_errorLine);
    mutex->unlock();
}

void SonicPiScintilla::applyErrorMarkers(int lineNumber)
{
    markerDeleteAll(-1);

    // Runtime errors are pink, syntax errors blue; the dot, washes and underline
    // all take this colour. Marker 9 is the translucent line wash — its alpha
    // comes from the colour (setMarkerBackgroundColor also sets the marker alpha),
    // so pass a 40-alpha colour, not the opaque one.
    QColor errCol = theme->color(m_errorIsSyntax ? "MarkerBackgroundSyntax" : "MarkerBackground");
    QColor errWash = errCol;
    errWash.setAlpha(40);
    setMarkerBackgroundColor(errWash, 9);

    int errH = SendScintilla(SCI_TEXTHEIGHT, (unsigned long)0);
    // The arrowhead fills the symbol-margin gap between the number and the code.
    // The gap is kept at this same char-proportional width in every state, so
    // showing or dismissing an error never shifts the code horizontally.
    int gapW = updateErrorMarginWidth();

    qreal errDpr = devicePixelRatioF();
    if (errDpr < 1.0) errDpr = 1.0;

    // symbol margin: left at its default background; only the coloured dot sits
    // there (no solid fill).

    // number margin (10): solid fill + black right-justified line number, drawn
    // ourselves since the opaque fill covers Scintilla's own (grey) number.
    int numW = SendScintilla(SCI_GETMARGINWIDTHN, (unsigned long)0);
    if (numW > 0 && errH > 0) {
        QImage img(qRound(numW * errDpr), qRound(errH * errDpr), QImage::Format_ARGB32);
        img.setDevicePixelRatio(errDpr);
        img.fill(errCol);
        {
            QPainter p(&img);
            p.setRenderHint(QPainter::TextAntialiasing, true);
            int zoom = SendScintilla(SCI_GETZOOM);
            QFont f("Hack", qMax(1, 15 + zoom), -1, true);
            p.setFont(f);
            p.setPen(Qt::black);
            p.drawText(QRect(0, 0, numW - 3, errH), Qt::AlignRight | Qt::AlignVCenter,
                       QString::number(lineNumber + 1));
        }
        SendScintilla(SCI_RGBAIMAGESETSCALE, (unsigned long)qRound(errDpr * 100));
        markerDefine(img, 10);
    }

    // gutter marker: full-line-height arrowhead pointing right toward the code
    // (error colour), sized to the one-character gap so it scales with the font.
    if (errH >= 8) {
        int hPx = qRound(errH * errDpr);
        int wPx = qRound(gapW * errDpr);
        QImage dot(wPx, hPx, QImage::Format_ARGB32);
        dot.fill(Qt::transparent);
        {
            QPainter dp(&dot);
            dp.setRenderHint(QPainter::Antialiasing, true);
            dp.setPen(Qt::NoPen);
            dp.setBrush(errCol);
            // Inset the base a little so there's a small gap between the triangle
            // and the highlighted number margin to its left.
            int leftPx = qRound((gapW / 6.0) * errDpr);
            QPolygonF tri;
            tri << QPointF(leftPx, 0) << QPointF(wPx, hPx / 2.0) << QPointF(leftPx, hPx);
            dp.drawPolygon(tri);
        }
        dot.setDevicePixelRatio(errDpr);
        SendScintilla(SCI_RGBAIMAGESETSCALE, (unsigned long)qRound(errDpr * 100));
        markerDefine(dot, 8);
    }

    // Dashed underline in the error colour. Underline just the offending
    // identifier when the exception named one (found whole-word in the line's
    // byte range so multi-byte characters don't shift it); otherwise underline
    // the whole line's code, skipping the leading indentation.
    int lineStart = SendScintilla(SCI_POSITIONFROMLINE, (unsigned long)lineNumber);
    int lineEnd = SendScintilla(SCI_GETLINEENDPOSITION, (unsigned long)lineNumber);
    int errFrom = -1;
    int errLen = 0;
    // 1. Exact byte-column span from error_highlight (clamped to the line).
    if (m_errorColStart >= 0 && m_errorColEnd > m_errorColStart) {
        int from = lineStart + m_errorColStart;
        int to = lineStart + m_errorColEnd;
        if (to > lineEnd) to = lineEnd;
        if (from < lineEnd) {
            errFrom = from;
            errLen = to - from;
        }
    }
    // 2. Fall back to the identifier named in the message (whole-word search).
    if (errFrom < 0 && !m_errorToken.isEmpty()) {
        QByteArray tok = m_errorToken.toUtf8();
        SendScintilla(SCI_SETSEARCHFLAGS, (unsigned long)SCFIND_WHOLEWORD);
        SendScintilla(SCI_SETTARGETSTART, (unsigned long)lineStart);
        SendScintilla(SCI_SETTARGETEND, (unsigned long)lineEnd);
        int found = SendScintilla(SCI_SEARCHINTARGET, static_cast<uintptr_t>(tok.length()), tok.constData());
        if (found >= 0) {
            errFrom = found;
            errLen = tok.length();
        }
    }
    // 3. Otherwise underline the whole line's code.
    if (errFrom < 0) {
        errFrom = SendScintilla(SCI_GETLINEINDENTPOSITION, (unsigned long)lineNumber);
        errLen = lineEnd - errFrom;
    }
    SendScintilla(SCI_INDICSETFORE, (unsigned long)kErrorIndicator,
                  (long)((errCol.blue() << 16) | (errCol.green() << 8) | errCol.red()));
    SendScintilla(SCI_SETINDICATORCURRENT, (unsigned long)kErrorIndicator);
    SendScintilla(SCI_INDICATORCLEARRANGE, (unsigned long)0, (long)SendScintilla(SCI_GETLENGTH));
    if (errLen > 0)
        SendScintilla(SCI_INDICATORFILLRANGE, (unsigned long)errFrom, (long)errLen);

    markerAdd(lineNumber, 8);
    markerAdd(lineNumber, 9);
    markerAdd(lineNumber, 10);
}

void SonicPiScintilla::clearLineMarkers()
{
    mutex->lock();
    m_errorLine = -1;
    markerDeleteAll(-1);
    SendScintilla(SCI_SETINDICATORCURRENT, (unsigned long)kErrorIndicator);
    SendScintilla(SCI_INDICATORCLEARRANGE, (unsigned long)0, (long)SendScintilla(SCI_GETLENGTH));
    mutex->unlock();
}

int SonicPiScintilla::updateErrorMarginWidth()
{
    int gapW = (SendScintilla(SCI_TEXTWIDTH, static_cast<uintptr_t>(STYLE_DEFAULT), "0") * 13) / 10;
    if (gapW < 4)
        gapW = (SendScintilla(SCI_TEXTHEIGHT, (unsigned long)0) * 4) / 5;
    setMarginWidth(1, gapW);
    // The flash gutter dot is an image sized to this gap, so rebuild it here
    // (covers zoom changes and the initial sizing).
    applyFlashMarkerColours();
    return gapW;
}

void SonicPiScintilla::setZoomLevel(int zoom)
{
    mutex->lock();
    zoomTo(std::clamp(zoom, kMinZoom, kMaxZoom));
    updateErrorMarginWidth();
    mutex->unlock();
    refreshErrorMarkers();
    emit zoomLevelChanged();
}

int SonicPiScintilla::currentZoom()
{
    return (int)SendScintilla(SCI_GETZOOM);
}

int SonicPiScintilla::codePointSize()
{
    return qRound(SendScintilla(SCI_STYLEGETSIZEFRACTIONAL, 0UL) / 100.0) + currentZoom();
}

void SonicPiScintilla::wheelEvent(QWheelEvent* event)
{
    QsciScintilla::wheelEvent(event);
    // Ctrl+wheel zooms the code; keep the gap and error markers at the new line height.
    if (event->modifiers() & Qt::ControlModifier)
    {
        mutex->lock();
        updateErrorMarginWidth();
        mutex->unlock();
        refreshErrorMarkers();
        emit zoomLevelChanged();
    }
}

void SonicPiScintilla::newLine()
{
    mutex->lock();
    SendScintilla(QsciCommand::Newline);
    mutex->unlock();
}

void SonicPiScintilla::replaceBuffer(QString content, int line, int index, int first_line)
{
    mutex->lock();
    // A Return with auto-indent, and beautify-on-run, both arrive here as a
    // whole-buffer replace. Capture where the flash anchors sit (line +
    // de-indented text) so we can remap them across the replace afterwards.
    const bool remap = !m_runLinePos.isEmpty();
    QVector<int> anchorLines;
    QStringList oldStripped;
    if (remap)
    {
        for (int p : m_runLinePos)
            anchorLines.append((int)SendScintilla(SCI_LINEFROMPOSITION, (unsigned long)p));
        for (int i = 0, n = lines(); i < n; i++)
            oldStripped.append(text(i).trimmed());
    }

    m_inReplaceBuffer = true;
    beginUndoAction();
    insert(" ");
    SendScintilla(QsciCommand::Delete);
    selectAll();
    replaceSelectedText(content);
    setCursorPosition(line, index);
    setFirstVisibleLine(first_line);
    endUndoAction();
    m_inReplaceBuffer = false;

    if (remap)
    {
        QStringList newStripped;
        for (int i = 0, n = lines(); i < n; i++)
            newStripped.append(text(i).trimmed());
        remapFlashAnchorsAcrossReplace(anchorLines, oldStripped, newStripped);
    }
    mutex->unlock();
}

void SonicPiScintilla::completeListOrNewlineAndIndent()
{
    // Return accepts the popup's highlight. A slider's value is already typed
    // into the buffer, so there Return closes the popup and newlines in one
    // press.
    if (m_completion && m_completion->isShowing())
    {
        // A note list under its untouched default highlight: the typed text
        // (":c4") is already a complete value, so Return must not rewrite it
        // as a MIDI number. Tab / navigation still commit the number.
        const bool noteUntouched =
            m_completion->isNoteMode() && !m_completion->hasUserSelection();
        if (!m_completion->isSliderMode() && !noteUntouched)
        {
            acceptCompletion();
            return;
        }
        endPreview();
        m_completion->hidePopup();
        // fall through to newline + indent
    }
    mutex->lock();
    if (isListActive())
    {
        tabCompleteifList();
    }
    else
    {
        if (autoIndent)
        {
            newlineAndIndent();
        }
        else
        {
            newLine();
        }
    }
    mutex->unlock();
}

void SonicPiScintilla::newlineAndIndent()
{
    mutex->lock();
    int point_line, point_index, first_line;
    getCursorPosition(&point_line, &point_index);
    first_line = firstVisibleLine();

    std::string code = text().toStdString();

    emit bufferNewlineAndIndent(point_line, point_index, first_line, code, fileName.toStdString());
    mutex->unlock();
}

// Indicator recolouring the drop preview grey, so it reads as provisional
// until the drop commits (indicators can't italicise, only recolour).
static const int kDropPreviewIndicator = 22;

namespace
{
// One rounded accent border around the whole previewed block: a card-shaped
// outline Scintilla's per-line-run indicators can't draw.
class DropPreviewBox : public QWidget
{
public:
    QColor colour;
    QColor titleBg;  // editor background, to break the border behind the title
    QString title;   // card title, drawn straddling the top border
    QFont titleFont;

    explicit DropPreviewBox(QWidget* parent)
        : QWidget(parent)
    {
        setAttribute(Qt::WA_TransparentForMouseEvents, true);
        setAttribute(Qt::WA_NoSystemBackground, true);
        setAttribute(Qt::WA_TranslucentBackground, true);
        hide();
    }

    // Reserve a full title height above the code so the legend straddles the
    // top border clear of the first code line.
    int titleReserve() const
    {
        return title.isEmpty() ? 0 : QFontMetrics(titleFont).height();
    }

    // Minimum box width so the whole title fits (drawn at kTitleX with a small
    // background pad each side and a right margin).
    int minWidthForTitle() const
    {
        if (title.isEmpty())
            return 0;
        return 12 + QFontMetrics(titleFont).horizontalAdvance(title) + 6 + 8;
    }

protected:
    void paintEvent(QPaintEvent*) override
    {
        QPainter p(this);
        p.setRenderHint(QPainter::Antialiasing);
        const int titleH = title.isEmpty() ? 0 : QFontMetrics(titleFont).height();
        const qreal borderTop = titleH / 2.0;
        QColor fill = colour;
        fill.setAlpha(14);
        p.setPen(QPen(colour, 2.0));
        p.setBrush(fill);
        p.drawRoundedRect(QRectF(rect()).adjusted(1, borderTop + 1, -1, -1), 6, 6);
        if (title.isEmpty())
            return;
        // Title straddling the top border, legend style: clear the border
        // behind the text, then draw it in the accent colour.
        p.setFont(titleFont);
        const int tw = QFontMetrics(titleFont).horizontalAdvance(title);
        const int tx = 12;
        const int pad = 6;
        p.setPen(Qt::NoPen);
        p.setBrush(titleBg);
        p.drawRect(QRectF(tx - pad, 0, tw + 2 * pad, titleH));
        p.setPen(colour);
        p.drawText(QRectF(tx, 0, tw, titleH), Qt::AlignVCenter | Qt::AlignLeft, title);
    }
};
} // namespace

void SonicPiScintilla::setPlaceholderText(const QString& text)
{
    m_placeholderText = text;
    if (!m_placeholder)
    {
        m_placeholder = new QLabel(viewport());
        m_placeholder->setAttribute(Qt::WA_TransparentForMouseEvents, true);
        m_placeholder->setTextFormat(Qt::PlainText);
    }
    m_placeholder->setText(text);
    // Re-evaluate whenever the buffer changes or the editor is zoomed.
    connect(this, &QsciScintilla::textChanged, this, &SonicPiScintilla::updatePlaceholder,
            Qt::UniqueConnection);
    connect(this, &SonicPiScintilla::zoomLevelChanged, this, &SonicPiScintilla::updatePlaceholder,
            Qt::UniqueConnection);
    updatePlaceholder();
}

void SonicPiScintilla::updatePlaceholder()
{
    if (!m_placeholder)
        return;
    // SCI_GETLENGTH, not text().isEmpty(): the latter copies the whole document
    // out of Scintilla on every textChanged just to test emptiness.
    const bool show = SendScintilla(SCI_GETLENGTH) == 0 && !m_placeholderText.isEmpty();
    m_placeholder->setVisible(show);
    if (!show)
        return;
    // Same font as the line-number margin (Hack, 15 + the live zoom, italic).
    // The size has to go in the stylesheet: the app-wide QLabel font-size rule
    // overrides setFont on styled labels. setFont still runs so adjustSize
    // measures the right font.
    const unsigned long commentStyle = QsciLexerRuby::Comment;
    const int ptSize = qMax(6, 15 + (int)SendScintilla(SCI_GETZOOM));
    m_placeholder->setFont(QFont("Hack", ptSize, -1, true));
    // 38% opacity so it reads as a placeholder hint rather than real code.
    const long fore = SendScintilla(SCI_STYLEGETFORE, commentStyle);
    const QColor c((int)(fore & 0xFF), (int)((fore >> 8) & 0xFF), (int)((fore >> 16) & 0xFF));
    m_placeholder->setStyleSheet(
        QString("color: rgba(%1,%2,%3,0.38); background: transparent;"
                " font-family: 'Hack'; font-size: %4pt; font-style: italic;")
            .arg(c.red())
            .arg(c.green())
            .arg(c.blue())
            .arg(ptSize));
    m_placeholder->adjustSize();
    const int x = (int)SendScintilla(SCI_POINTXFROMPOSITION, (unsigned long)0, (long)0);
    const int y = (int)SendScintilla(SCI_POINTYFROMPOSITION, (unsigned long)0, (long)0);
    m_placeholder->move(x, y);
}

void SonicPiScintilla::placeDropPreview(int bytePos, const QString& text, const QString& title)
{
    // Appending at the document end after a non-terminated last line: the
    // payload's leading newline would only terminate that line, so add one
    // more to keep the blank separator above the code.
    QString insertText = text;
    if (bytePos > 0 && bytePos >= (long)SendScintilla(SCI_GETLENGTH)
        && SendScintilla(SCI_GETCHARAT, (unsigned long)(bytePos - 1)) != '\n')
        insertText.prepend(QLatin1Char('\n'));
    // Pointer sitting over the preview itself: already in place. Same payload
    // only (with or without the appended-newline variant); a different card's
    // code replaces it.
    if (m_dropPreviewPos >= 0
        && (m_dropPreviewText == text || m_dropPreviewText == QLatin1Char('\n') + text)
        && bytePos >= m_dropPreviewPos && bytePos <= m_dropPreviewPos + m_dropPreviewLen)
        return;
    SendScintilla(SCI_SETUNDOCOLLECTION, (long)0);
    if (m_dropPreviewPos >= 0)
    {
        if (bytePos > m_dropPreviewPos)
            bytePos = qMax(m_dropPreviewPos, bytePos - m_dropPreviewLen);
        SendScintilla(SCI_DELETERANGE, (unsigned long)m_dropPreviewPos, (long)m_dropPreviewLen);
    }
    const QByteArray utf8 = insertText.toUtf8();
    // uintptr_t selects the (uintptr_t, const char*) overload unambiguously
    // (unsigned long is 32-bit on MSVC, leaving the call ambiguous there).
    SendScintilla(SCI_INSERTTEXT, (uintptr_t)bytePos, utf8.constData());
    SendScintilla(SCI_SETUNDOCOLLECTION, (long)1);
    m_dropPreviewPos = bytePos;
    m_dropPreviewLen = utf8.length();
    m_dropPreviewText = text;

    SendScintilla(SCI_INDICSETSTYLE, (unsigned long)kDropPreviewIndicator, (long)INDIC_TEXTFORE);
    SendScintilla(SCI_INDICSETFORE, (unsigned long)kDropPreviewIndicator, (long)0x909090);
    SendScintilla(SCI_SETINDICATORCURRENT, (unsigned long)kDropPreviewIndicator);
    SendScintilla(SCI_INDICATORFILLRANGE, (unsigned long)m_dropPreviewPos, (long)m_dropPreviewLen);

    // Card-shaped border around the block's content lines (the payload's
    // leading/trailing blank lines stay outside the box).
    if (!m_dropPreviewBox)
        m_dropPreviewBox = new DropPreviewBox(viewport());
    DropPreviewBox* box = static_cast<DropPreviewBox*>(m_dropPreviewBox);
    box->colour = theme->color("HighlightedBackground");
    box->title = title;
    box->titleBg = theme->color("Background");
    QFont titleFont = font();
    titleFont.setBold(true);
    box->titleFont = titleFont;
    const long firstLine = SendScintilla(SCI_LINEFROMPOSITION, (unsigned long)m_dropPreviewPos) + 1;
    const long endLine = SendScintilla(SCI_LINEFROMPOSITION,
                                       (unsigned long)(m_dropPreviewPos + m_dropPreviewLen - 1));
    const long lastLine = qMax(firstLine, endLine - 1);
    const long topPos = SendScintilla(SCI_POSITIONFROMLINE, (unsigned long)firstLine);
    const int top = (int)SendScintilla(SCI_POINTYFROMPOSITION, (unsigned long)0, topPos);
    const int bottom = (int)SendScintilla(SCI_POINTYFROMPOSITION, (unsigned long)0,
                                          SendScintilla(SCI_POSITIONFROMLINE, (unsigned long)lastLine))
                       + (int)SendScintilla(SCI_TEXTHEIGHT, (unsigned long)lastLine);
    const int left = (int)SendScintilla(SCI_POINTXFROMPOSITION, (unsigned long)0, topPos);
    int right = left;
    for (long ln = firstLine; ln <= lastLine; ++ln)
        right = qMax(right, (int)SendScintilla(SCI_POINTXFROMPOSITION, (unsigned long)0,
                                               SendScintilla(SCI_GETLINEENDPOSITION,
                                                             (unsigned long)ln)));
    const int padX = 8;
    const int padY = 4;
    const int titleTop = box->titleReserve(); // room above the border for the title
    // Stretch the box so the full card name is visible even when it is wider
    // than the code lines it wraps.
    const int boxW = qMax((right - left) + 2 * padX, box->minWidthForTitle());
    box->setGeometry(left - padX, top - padY - titleTop, boxW,
                     (bottom - top) + 2 * padY + titleTop);
    box->show();
    box->raise();
    box->update();
}

void SonicPiScintilla::clearDropPreview()
{
    if (m_dropPreviewPos < 0)
        return;
    SendScintilla(SCI_SETUNDOCOLLECTION, (long)0);
    SendScintilla(SCI_DELETERANGE, (unsigned long)m_dropPreviewPos, (long)m_dropPreviewLen);
    SendScintilla(SCI_SETUNDOCOLLECTION, (long)1);
    m_dropPreviewPos = -1;
    m_dropPreviewLen = 0;
    if (m_dropPreviewBox)
        m_dropPreviewBox->hide();
}

// Byte position of the start of the line under the pointer: card code is
// line-based, so previews and drops always land on line boundaries.
static long dropLineStart(QsciScintillaBase* sci, const QPoint& pos)
{
    const long sciPos = sci->SendScintilla(QsciScintillaBase::SCI_POSITIONFROMPOINT,
                                           (unsigned long)pos.x(), (long)pos.y());
    const long line = sci->SendScintilla(QsciScintillaBase::SCI_LINEFROMPOSITION, sciPos);
    // Below the last line's text the drop appends at the document end (the
    // payload's leading newline starts the fresh line); mapping it to the
    // last line's start would make dropping after the code impossible.
    const long lastLine = sci->SendScintilla(QsciScintillaBase::SCI_GETLINECOUNT) - 1;
    if (line == lastLine)
    {
        const long lastTop = sci->SendScintilla(
            QsciScintillaBase::SCI_POINTYFROMPOSITION, (unsigned long)0,
            sci->SendScintilla(QsciScintillaBase::SCI_POSITIONFROMLINE,
                               (unsigned long)lastLine));
        const long lastBottom = lastTop
            + sci->SendScintilla(QsciScintillaBase::SCI_TEXTHEIGHT, (unsigned long)lastLine);
        if (pos.y() > lastBottom)
            return sci->SendScintilla(QsciScintillaBase::SCI_GETLENGTH);
    }
    return sci->SendScintilla(QsciScintillaBase::SCI_POSITIONFROMLINE, line);
}

// Card drags carry this mime tag, and their lifecycle (dragEnded /
// insertPreviewCleared) cleans the preview up. Other text drags (other apps,
// the editor's own selection) never get preview text written into the buffer;
// nothing would clean it up.
static const char* kCardMime = "application/x-sonic-pi-card-title";

void SonicPiScintilla::dragEnterEvent(QDragEnterEvent* event)
{
    mutex->lock();
    if (event->mimeData()->hasFormat("text/uri-list"))
    {
        event->acceptProposedAction();
    }
    else if (event->mimeData()->hasFormat(kCardMime))
    {
        event->acceptProposedAction();
        placeDropPreview((int)dropLineStart(this, event->position().toPoint()),
                         event->mimeData()->text(),
                         QString::fromUtf8(event->mimeData()->data(kCardMime)));
    }
    mutex->unlock();
}

void SonicPiScintilla::dragMoveEvent(QDragMoveEvent* event)
{
    mutex->lock();
    if (event->mimeData()->hasFormat("text/uri-list"))
    {
        event->acceptProposedAction();
    }
    else if (event->mimeData()->hasFormat(kCardMime))
    {
        event->acceptProposedAction();
        placeDropPreview((int)dropLineStart(this, event->position().toPoint()),
                         event->mimeData()->text(),
                         QString::fromUtf8(event->mimeData()->data(kCardMime)));
    }
    mutex->unlock();
}

void SonicPiScintilla::dragLeaveEvent(QDragLeaveEvent* event)
{
    // Keep the preview while the pointer is off the editor so dragging back on
    // restores it in place. If the card is released out here, dragEnded cancels
    // it (cancelInsertPreview) rather than committing a fumbled drag.
    QsciScintilla::dragLeaveEvent(event);
}

void SonicPiScintilla::finaliseDropPreview()
{
    mutex->lock();
    if (m_dropPreviewPos < 0)
    {
        mutex->unlock();
        return;
    }
    const int pos = m_dropPreviewPos;
    const QString text = m_dropPreviewText;
    clearDropPreview();
    int line = 0, index = 0;
    lineIndexFromPosition(pos, &line, &index);
    insertAt(text, line, index);
    setCursorPosition(line, index);
    mutex->unlock();
}

void SonicPiScintilla::previewInsertAtCursor(const QString& text, const QString& title)
{
    mutex->lock();
    int line = 0, index = 0;
    getCursorPosition(&line, &index);
    const long bytePos = SendScintilla(SCI_POSITIONFROMLINE, (unsigned long)line);
    placeDropPreview((int)bytePos, text, title);
    mutex->unlock();
}

void SonicPiScintilla::cancelInsertPreview()
{
    mutex->lock();
    clearDropPreview();
    mutex->unlock();
}

void SonicPiScintilla::focusOutEvent(QFocusEvent* e)
{
    // Dismiss the completion popup when the editor loses focus (clicking away,
    // switching apps) — but not when the cursor is over the popup itself (e.g.
    // clicking a piano key), which would cancel the click.
    if (m_completion && m_completion->isShowing() && !m_completion->underMouse())
    {
        clearPreview();   // drop a list preview (keeps a committed slider value)
        endPreview();
        m_completion->hidePopup();
    }
    QsciScintilla::focusOutEvent(e);
}

void SonicPiScintilla::contextMenuEvent(QContextMenuEvent* event)
{
    // Move the caret under the click (unless there's a selection) so word/line
    // actions like "Show Docs for Current Word" act on what was right-clicked.
    if (!hasSelectedText())
    {
        const int pos = (int)SendScintilla(SCI_POSITIONFROMPOINT,
                                           (unsigned long)event->pos().x(),
                                           (long)event->pos().y());
        if (pos >= 0) SendScintilla(SCI_SETEMPTYSELECTION, pos);
    }
    // Standard edit menu (cut/copy/paste/…); MainWindow appends the idiomatic
    // code actions (Show Docs for word, Comment/Uncomment, Align) via the signal.
    QMenu* menu = createStandardContextMenu();
    if (!menu) menu = new QMenu(this);
    emit extendContextMenu(menu);
    menu->exec(event->globalPos());
    delete menu;
}

bool SonicPiScintilla::event(QEvent* evt)
{
    if (evt->type() == QEvent::KeyPress)
    {
        QKeyEvent* key = static_cast<QKeyEvent*>(evt);
        const int k = key->key();

        // Any keystroke dismisses a live hover projection first: its text is
        // undo-invisible, so an edit or a Scintilla-keymap undo landing while
        // it sits in the buffer would apply at shifted positions.
        if (m_dropPreviewPos >= 0)
            clearDropPreview();

        // Raw arrow / page / escape keys (from Scintilla's keymap) drive the
        // popup directly. The configured nav/accept shortcuts (Ctrl+n, Tab,
        // Return, …) are handled by their existing slots, which are popup-aware,
        // so the popup automatically honours whatever the user has bound.
        if (m_completion && m_completion->isShowing())
        {
            switch (k)
            {
            case Qt::Key_Up:       m_completion->moveSelection(-1);  return true;
            case Qt::Key_Down:     m_completion->moveSelection(+1);  return true;
            case Qt::Key_PageUp:   m_completion->moveSelection(-10); return true;
            case Qt::Key_PageDown: m_completion->moveSelection(+10); return true;
            // Left/Right move the caret (a slider still steps via Up/Down or
            // the mouse); the post-key block below re-derives the popup
            // context after the move.
            case Qt::Key_Space:
                // Space commits a previewed entry, then types the space; a plain
                // space otherwise (no preview shown yet) — and always inside a
                // string, where a space is part of the name being typed
                // (`"Filter 1 …`).
                if (m_pvLive && !m_pvInString)
                {
                    SendScintilla(SCI_BEGINUNDOACTION);
                    acceptCompletion();
                    replaceSelectedText(" ");
                    SendScintilla(SCI_ENDUNDOACTION);
                    return true;
                }
                break;
            case Qt::Key_Escape:
                if (m_pvSlider) restoreOriginal(); else clearPreview();
                endPreview(); m_completion->hidePopup();             return true;
            default: break;
            }
        }

        // Default Return: accept the popup (handled inside) or newline+indent.
        if (k == Qt::Key_Return || k == Qt::Key_Enter)
        {
            completeListOrNewlineAndIndent();
            return true;
        }

        // A key over a live preview is one undo step with the preview it drops, so
        // a single Cmd-Z takes the whole keystroke back. Any other key is left to
        // Scintilla, which runs typing (or deleting) into one step until the caret
        // moves: a step per key would split it. Decided once, before clearPreview()
        // takes the preview down, so the step that opens here also closes.
        const bool overPreview = m_pvLive;
        // The backstop below would otherwise run the full completion pipeline a
        // second time off this edit's textChanged, before the caret settles.
        m_keyEditGuard = true;
        if (overPreview)
        {
            SendScintilla(SCI_BEGINUNDOACTION);
            // Drop the preview first so the keystroke edits the user's typed text
            // (or, for a slider, leaves its committed value), then let the editor
            // process it.
            clearPreview();
        }

        // Let the editor insert/delete the character, then refresh the popup. This
        // path runs after the edit fully settles (cursor advanced), so the context
        // is correct — unlike textChanged, which fires mid-edit before the caret
        // moves (so e.g. `play ` would still read as `play`).
        bool res = QsciScintilla::event(evt);
        const QString t = key->text();
        const bool printable = !t.isEmpty() && t[0].isPrint();
        if (printable || k == Qt::Key_Backspace)
        {
            updateCompletion();
        }
        else if (m_completion && m_completion->isShowing())
        {
            // A bare modifier press (Ctrl/Shift/Alt/Meta) is the start of a chord
            // such as C-n — keep the popup open so the chord's shortcut can drive
            // it. Only genuinely dismiss on other non-text keys.
            switch (k)
            {
            case Qt::Key_Control:
            case Qt::Key_Shift:
            case Qt::Key_Alt:
            case Qt::Key_Meta:
            case Qt::Key_AltGr:
            case Qt::Key_CapsLock:
                break;
            case Qt::Key_Left:
            case Qt::Key_Right:
                // The caret moved: re-derive the context at its new position.
                // The popup follows while the caret stays within the completable
                // area and dismisses once it walks out of it.
                updateCompletion();
                break;
            default:
                endPreview();
                m_completion->hidePopup();
                break;
            }
        }
        if (overPreview)
            SendScintilla(SCI_ENDUNDOACTION);
        m_keyEditGuard = false;
        return res;
    }

    return QsciScintilla::event(evt);
}

// Append names the user has defined in this buffer (define/live_loop/cue/set) to
// the completion list — the static API can't know about them. `symbol` prefixes a
// ':' (for sync/cue value positions). Dedups against the existing items.
static void addBufferDefs(QList<CompletionItem>& items, const QString& buffer,
                          const QRegularExpression& re, bool symbol)
{
    if (items.isEmpty()) return;
    const QString kind = items.first().kind;
    QSet<QString> have;
    for (const CompletionItem& it : items) have.insert(it.text);
    QRegularExpressionMatchIterator mi = re.globalMatch(buffer);
    while (mi.hasNext())
    {
        const QString name = mi.next().captured(1);
        if (name.isEmpty()) continue;
        const QString t = symbol ? (QStringLiteral(":") + name) : name;
        if (have.contains(t)) continue;
        have.insert(t);
        CompletionItem it;
        it.text = t;
        it.kind = kind;
        it.summary = QObject::tr("defined in this buffer");
        items.append(it);
    }
}

void SonicPiScintilla::triggerCompletion()
{
    // Explicit invocation (menu/shortcut): show suggestions at the caret even when
    // automatic completion is turned off, so it can be used purely on demand.
    updateCompletion(true);
}

void SonicPiScintilla::showCompletionDocs()
{
    // Surface the autocomplete docs for the current context: always (re)build the
    // popup for the CURRENT cursor position — like the trigger shortcut — so it
    // swaps when the cursor has moved to a different context, not just when hidden.
    // Then read the highlighted item's docstring for a screen reader.
    triggerCompletion();
    announceCompletionDetails();
}

void SonicPiScintilla::announceCompletionDetails()
{
    // Speak the highlighted item's full docstring on demand — the docs pane is
    // pruned from the accessibility tree, so this is how a screen reader hears it.
    if (!m_completion || !m_completion->isShowing()) return;
    const QString doc = m_completion->currentDoc();
    if (!doc.isEmpty()) emit announceRequested(doc);
}

void SonicPiScintilla::updateCompletion(bool force)
{
    if (!m_completion) return;
    if (!m_completionEnabled && !force)
    {
        clearPreview(); endPreview();
        m_completion->hidePopup();
        return;
    }

    // Work against the user's typed text / current value, not a stale preview.
    clearPreview();

    // Nothing pops up in a comment. A string is closed to completion too —
    // except where the language takes a name as a string (track_control's
    // parameter, spaces and all); whether this string is such a slot is only
    // known once the API has looked at the context, below.
    bool inString = false;
    QChar stringQuote;   // the quote that opened it, while inString
    {
        int gl, gc;
        getCursorPosition(&gl, &gc);
        const QString upto = text(gl).left(gc);
        const SonicPi::LineScan scan = SonicPi::scanLineToCaret(upto, upto.length());
        inString = scan.inString;
        stringQuote = scan.quote;
        if (scan.inComment)
        {
            endPreview();
            m_completion->hidePopup();
            return;
        }

        // Directly after a closing bracket or quote the value expression is
        // complete — e.g. `phase_offset: rand(1)`. Nothing is completable until
        // a separator introduces the next argument, and accepting an entry here
        // would glue it onto the value (`rand(1)note:`), turning Return into a
        // garbage insert instead of a newline. An opening quote is not a
        // closing one.
        if (!inString && SonicPi::caretAfterClosedValue(upto, upto.length()))
        {
            endPreview();
            m_completion->hidePopup();
            return;
        }
    }

    int pos = SendScintilla(SCI_GETCURRENTPOS);
    int context_start, last_word_start;
    QStringList context = apiContext(pos, context_start, last_word_start);
    QString partial = context.isEmpty() ? QString() : context.last();
    // The partial is the whole word around the caret, which a value taken replaces; a list is matched on what is typed
    // of it, before the caret (`sam|foo` offers sample, which then keeps foo: keepsRestOfWord), as the web editor's is
    const int restLen = tokenEndForCaret(pos) - pos;
    const QString typed = restLen > 0 && restLen <= partial.length() ? partial.left(partial.length() - restLen) : partial;

    // Ruby structural keywords are complete words, not identifiers to complete:
    // typing `end` (or `do`, `if`, ...) must not fuzz-match every name that
    // merely contains those letters (osc_send, midi_pitch_bend, ...).
    static const QSet<QString> kRubyKeywords = {
        QStringLiteral("end"),    QStringLiteral("do"),     QStringLiteral("then"),
        QStringLiteral("begin"),  QStringLiteral("rescue"), QStringLiteral("ensure"),
        QStringLiteral("else"),   QStringLiteral("elsif"),  QStringLiteral("when"),
        QStringLiteral("while"),  QStringLiteral("until"),  QStringLiteral("for"),
        QStringLiteral("if"),     QStringLiteral("unless"), QStringLiteral("case"),
        QStringLiteral("def"),    QStringLiteral("class"),  QStringLiteral("module"),
        QStringLiteral("return"), QStringLiteral("next"),   QStringLiteral("break"),
        QStringLiteral("yield"),  QStringLiteral("and"),    QStringLiteral("or"),
        QStringLiteral("not"),    QStringLiteral("in")
    };
    if (kRubyKeywords.contains(partial))
    {
        endPreview();
        m_completion->hidePopup();
        return;
    }

    auto* api = dynamic_cast<ScintillaAPI*>(lexer() ? lexer()->apis() : nullptr);
    if (!api)
    {
        endPreview();
        m_completion->hidePopup();
        return;
    }

    // Remaining text on the line after the caret, so a chord/scale root
    // completion can look ahead to the name argument that follows it.
    int curLine, curCol;
    getCursorPosition(&curLine, &curCol);
    const QString afterCursor = text(curLine).mid(curCol);

    QList<CompletionItem> items = api->completionsFor(context, afterCursor);
    m_pvInString = inString;

    // Offer names defined in this buffer: user functions at a call position, and
    // live_loop/cue/set names where a cue symbol is expected (sync/cue/get/set).
    if (!items.isEmpty())
    {
        const QString k = items.first().kind;
        if (k == "fn")
        {
            static const QRegularExpression reDef(
                QStringLiteral("\\b(?:define|defonce)\\s+:([A-Za-z_][A-Za-z0-9_]*[?!]?)"));
            addBufferDefs(items, text(), reDef, false);
        }
        else if (k == "cue")
        {
            static const QRegularExpression reCue(
                QStringLiteral("\\b(?:live_loop|cue|set)\\s+:([A-Za-z_][A-Za-z0-9_]*)"));
            addBufferDefs(items, text(), reCue, true);
        }
    }

    // Inside a string, only names offered as the strings they are go on: track_control's parameter (spaces and all),
    // a cue path, a MIDI port, a Link Audio peer or channel. The quote already typed begins each of them, so it is
    // where the match, and the replacement, start. Anything else — a symbol, a function — would land inside the
    // quotes. (Typing the quote after `sync ` used to close the cue paths, the one list a string is written for.)
    if (inString)
    {
        QList<CompletionItem> strings;
        for (const CompletionItem& it : items)
            if (it.text.length() > 1 && it.text.startsWith(stringQuote))
                strings << it;
        items = strings;
        if (items.isEmpty())
        {
            endPreview();
            m_completion->hidePopup();
            return;
        }
    }

    // With no partial typed yet (e.g. just after a space), only pop up in a
    // "value" position — args/opts, synth/fx/sample/cue names — so `play :e3, `
    // shows the opts immediately. A bare space at the top level (the huge
    // function list, kind "fn") stays quiet.
    if (typed.isEmpty() && (items.isEmpty() || items.first().kind == "fn"))
    {
        endPreview();
        m_completion->hidePopup();
        return;
    }

    // Notes are an ordered instrument, never fuzzy-matched. Digits pick a number
    // directly; a note-name partial (c, cs, e3 …) resolves to the matching pitch
    // nearest middle C. Either way we show the full numeric list, ordered low→high,
    // and navigate it a semitone at a time — never a spray of name matches.
    const bool noteMode = !items.isEmpty() && items.first().kind == "note";
    bool useNumbers = noteMode;   // the numeric instrument, unless a name partial resolves nothing
    int preferNote = -1;
    if (noteMode && !partial.isEmpty())
    {
        // Note symbols carry a leading ':' (":c4"); match on the bare token so a
        // typed ":c" resolves the same as "c".
        const QString pat = partial.startsWith(':') ? partial.mid(1) : partial;
        const bool allDigits = !pat.isEmpty() &&
            std::all_of(pat.begin(), pat.end(), [](QChar c) { return c.isDigit(); });
        if (allDigits)
            preferNote = pat.toInt();
        else if (!pat.isEmpty())
        {
            // Resolve the typed note name to the matching pitch nearest middle C.
            int bestDist = 1000;
            for (const CompletionItem& it : items)
            {
                if (it.note < 0) continue;
                QString name = it.text.startsWith(':') ? it.text.mid(1) : it.text;
                if (name.startsWith(pat, Qt::CaseInsensitive))
                {
                    const int d = qAbs(it.note - 60);
                    if (d < bestDist) { bestDist = d; preferNote = it.note; }
                }
            }
            useNumbers = (preferNote >= 0);   // unresolved name → fall back to fuzzy
        }
    }
    if (useNumbers)
    {
        QList<CompletionItem> nums;
        for (const CompletionItem& it : items)
            if (!it.text.isEmpty() && it.text[0].isDigit()) nums.append(it);
        std::stable_sort(nums.begin(), nums.end(),
                         [](const CompletionItem& a, const CompletionItem& b) {
                             return a.note < b.note;
                         });
        items = nums;
    }

    QList<CompletionItem> filtered;
    if (items.size() == 1 && items.first().slider)
    {
        // A bounded opt offers a single slider value-picker — show it directly;
        // the partial (if any) is the value being typed and is replaced on accept.
        filtered = items;
    }
    else if (useNumbers)
    {
        // No fuzzy filtering — the full instrument stays, Up/Down walk it.
        filtered = items;
    }
    else
    {
        // Fuzzy match + rank: the typed chars must appear in order, best first.
        QList<QPair<int, int>> ranked; // (score, index into items)
        for (int i = 0; i < items.size(); ++i)
        {
            int sc;
            if (SonicPi::fuzzyMatch(typed, items[i].text, sc))
                ranked.append(qMakePair(sc, i));
        }
        std::stable_sort(ranked.begin(), ranked.end(),
                         [](const QPair<int, int>& a, const QPair<int, int>& b) {
                             return a.first > b.first;
                         });
        for (const QPair<int, int>& r : ranked)
            filtered.append(items[r.second]);
    }

    if (filtered.isEmpty())
    {
        endPreview();
        m_completion->hidePopup();
        return;
    }

    // Track the editor's code font + live zoom 1:1 — the popup is part of the
    // editing surface, so its text must never fall behind the editor's size.
    // Read the size in whatever unit the font carries: the lexer font is
    // point-sized, but the widget-font fallback inherits the application
    // font, which is pixel-sized (see FontRolePx) — pointSize() on that
    // returns -1 and would collapse this to the 8pt floor.
    // The size Scintilla actually renders: the default style's fractional point
    // size plus the live zoom. The lexer's no-arg defaultFont() is only its
    // stored base and can disagree with the applied per-style fonts. The popup
    // sits one zoom notch below the editor text.
    QFont codeFont = lexer() ? lexer()->defaultFont() : font();
    const double zoomed =
        SendScintilla(SCI_STYLEGETSIZEFRACTIONAL, (unsigned long)STYLE_DEFAULT) / 100.0
        + SendScintilla(SCI_GETZOOM) - 1.0;
    SetFontSizeValue(codeFont, qMax(8.0, zoomed), 8.0);
    m_completion->setItemFont(codeFont, zoomed);

    const int tokenEnd = tokenEndForCaret(pos);
    int wordStart = tokenEnd - partial.length();
    int x = SendScintilla(SCI_POINTXFROMPOSITION, 0, wordStart);
    int y = SendScintilla(SCI_POINTYFROMPOSITION, 0, pos);
    int line = SendScintilla(SCI_LINEFROMPOSITION, pos);
    int lh = SendScintilla(SCI_TEXTHEIGHT, line);
    // SCI coords are viewport-relative → map to global for the top-level popup.
    QPoint globalTop = viewport() ? viewport()->mapToGlobal(QPoint(x, y))
                                  : mapToGlobal(QPoint(x, y));
    m_completion->showItems(filtered, globalTop, lh, preferNote);

    // Arm the live preview but don't write anything yet: the buffer keeps the
    // user's typed text until they choose an entry (nav/click/drag), at which
    // point previewChanged → applyPreview() swaps it in. The managed span starts
    // at sepStart (eating whitespace a separating comma replaces) so the preview
    // shows the comma in place. m_pvOriginal is the Escape-restore text.
    const bool nowSlider = m_completion->isSliderMode();
    int sepStart;
    m_pvPrefix = nowSlider ? QString() : argSeparatorBefore(context, wordStart, sepStart);
    if (m_pvPrefix.isEmpty()) sepStart = wordStart;
    // In a string already closed (`sync "/mi|"`), its closing quote is the chosen string's own: the span takes it in
    const int spanEnd = closedStringEnd(tokenEnd, inString ? stringQuote : QChar());
    const QString original = text(sepStart, spanEnd);   // whitespace + typed partial (+ the quote that closes it)
    if (m_pvStart < 0 || nowSlider != m_pvSlider) m_pvOriginal = original;
    m_pvStart = sepStart;
    m_pvLen = original.length();
    m_pvSlider = nowSlider;
    m_pvRestore = original;
    m_pvTyped = nowSlider ? QString() : text(wordStart, pos);
    m_pvRest = nowSlider ? QString() : text(pos, tokenEnd);
    m_pvCaret = pos - sepStart;
}

// A new argument (positional value or opt) typed after a preceding argument
// needs a separating comma: `scale 60 :a` → `scale 60, :aeolian`,
// `play 43 amp:` → `play 43, amp:`. Add it only when there's an argument before
// this one (not just the function name) and they aren't already comma/bracket
// separated — and not when the value belongs to a preceding opt (`note: 60`).
QString SonicPiScintilla::argSeparatorBefore(const QStringList& context,
                                             int wordStart, int& replaceStart)
{
    replaceStart = wordStart;

    // Locate the current call's argument run: skip a leading `lvalue =` (or any
    // operator token), then the function name. Tokens after that are existing
    // arguments — only then does a freshly-chosen one need a ", " to join them
    // (so `a = scale` completes the function, not `a =, scale`).
    QStringList words;
    for (int i = 0; i < context.size() - 1; ++i)
        if (!context[i].isEmpty()) words << context[i];
    int fnIdx = 0;
    for (int i = 0; i < words.size(); ++i) {
        const QChar c0 = words[i][0];
        const bool valueLike = c0.isLetterOrNumber() || c0 == ':' || c0 == '_'
                               || c0 == '\'' || c0 == '"';
        if (!valueLike) fnIdx = i + 1;   // an operator/assignment resets the call
    }
    if (words.size() - (fnIdx + 1) < 1)   // completing the function or its first arg
        return QString();

    int j = wordStart - 1;
    while (j >= 0) {
        const char c = (char)SendScintilla(SCI_GETCHARAT, j);
        if (c == ' ' || c == '\t') { --j; continue; }
        break;
    }
    if (j >= 0) {
        const char c = (char)SendScintilla(SCI_GETCHARAT, j);
        // ':' = the value belongs to a preceding opt (`note: 60`), not a new arg.
        if (c != ',' && c != '(' && c != '[' && c != '{' && c != ':') {
            replaceStart = j + 1;      // eat the whitespace after the value
            return QStringLiteral(", ");
        }
    }
    return QString();
}

void SonicPiScintilla::acceptCompletion()
{
    if (!m_completion) return;
    QString chosen = m_completion->currentText();
    clearPreview();   // restore the typed text, then do the real insert below
    endPreview();
    m_completion->hidePopup();
    if (chosen.isEmpty()) return;

    int pos = SendScintilla(SCI_GETCURRENTPOS);
    int context_start, last_word_start;
    QStringList context = apiContext(pos, context_start, last_word_start);
    QString partial = context.isEmpty() ? QString() : context.last();
    const int tokenEnd = tokenEndForCaret(pos);
    int wordStart = tokenEnd - partial.length();

    int selStart;
    QString insert = argSeparatorBefore(context, wordStart, selStart) + chosen;
    // a string chosen inside one already closed: the quote that closed it is the chosen string's own
    const bool chosenString = m_pvInString && chosen.length() > 1 && chosen.endsWith(chosen[0]);
    // the rest of the word after the caret stays, after the word taken (`sam|foo` and sample give samplefoo); a value
    // is replaced whole (completion_context.cpp keepsRestOfWord)
    const int selEnd = SonicPi::keepsRestOfWord(text(wordStart, pos), text(pos, tokenEnd), chosen) ? pos
                                                              : closedStringEnd(tokenEnd, chosenString ? chosen[0] : QChar());
    SendScintilla(SCI_SETSEL, selStart, selEnd);
    replaceSelectedText(insert);
}

// Where a string being completed ends: past the quote that closes it when that is what follows the token under the
// caret (`sync "/mi|"`), else the token's end. No quote given: the token's end.
int SonicPiScintilla::closedStringEnd(int tokenEnd, QChar quote)
{
    if (quote.isNull() || tokenEnd >= SendScintilla(SCI_GETLENGTH)) return tokenEnd;
    return (char)SendScintilla(SCI_GETCHARAT, tokenEnd) == quote.toLatin1() ? tokenEnd + 1 : tokenEnd;
}

bool SonicPiScintilla::completionActive() const
{
    return m_completion && m_completion->isShowing();
}

void SonicPiScintilla::acceptCompletionPopup()
{
    acceptCompletion();
}

// Replace the previewed span [m_pvStart, m_pvStart+m_pvLen) with `text`.
void SonicPiScintilla::replacePreviewSpan(const QString& text)
{
    m_pvGuard = true;
    SendScintilla(SCI_SETSEL, m_pvStart, m_pvStart + m_pvLen);
    replaceSelectedText(text);
    const int end = m_pvStart + (int)text.length();
    SendScintilla(SCI_SETSEL, end, end);
    m_pvLen = text.length();
    m_pvGuard = false;
}

void SonicPiScintilla::applyPreview(const QString& sel)
{
    if (m_pvStart < 0) return;
    // With a screen reader active, a list preview's buffer edit gets spoken on top
    // of the popup's own announcement (doubled/garbled speech). Skip the visual
    // preview for lists; the announcement conveys the selection and Enter still
    // commits. Slider values are committed live, so keep those.
    if (!m_pvSlider && QAccessible::isActive()) return;
    // Prepend any separating comma, and keep the rest of the word a word taken keeps, so the preview reads exactly as
    // the commit will, the caret where the commit puts it.
    const QString kept = !m_pvSlider && SonicPi::keepsRestOfWord(m_pvTyped, m_pvRest, sel) ? m_pvRest : QString();
    replacePreviewSpan(m_pvPrefix + sel + kept);
    if (!kept.isEmpty())
    {
        const int caret = m_pvStart + m_pvLen - (int)kept.length();
        SendScintilla(SCI_SETSEL, caret, caret);
    }
    m_pvLive = true;   // a selection is now shown in the buffer (Space can commit it)
    // A slider value is committed live, so the restore target tracks it (typing a
    // comma keeps the value); a list preview restores to the typed filter instead.
    if (m_pvSlider) m_pvRestore = sel;
}

void SonicPiScintilla::clearPreview()
{
    if (m_pvStart < 0 || !m_pvLive) return;   // nothing written to restore
    m_pvLive = false;
    replacePreviewSpan(m_pvRestore);
    // The typed text is back, and the caret goes back where it was in it: a key typed over the preview goes in there,
    // not at the word's end (`sam|foo`, Down, p gave samfoop). A slider's value is its own, the caret after it.
    if (!m_pvSlider && m_pvCaret >= 0 && m_pvCaret <= m_pvLen)
    {
        const int caret = m_pvStart + m_pvCaret;
        SendScintilla(SCI_SETSEL, caret, caret);
    }
}

void SonicPiScintilla::restoreOriginal()
{
    m_pvLive = false;
    if (m_pvStart < 0) return;
    replacePreviewSpan(m_pvOriginal);
}

void SonicPiScintilla::endPreview()
{
    m_pvStart = -1;
    m_pvLen = 0;
    m_pvSlider = false;
    m_pvLive = false;
    m_pvRestore.clear();
    m_pvOriginal.clear();
    m_pvTyped.clear();
    m_pvRest.clear();
    m_pvCaret = 0;
}

void SonicPiScintilla::popCompletionOnClick()
{
    if (!m_completion || !m_completionEnabled || m_completion->isShowing()) return;
    auto* api = dynamic_cast<ScintillaAPI*>(lexer() ? lexer()->apis() : nullptr);
    if (!api) return;
    int pos = SendScintilla(SCI_GETCURRENTPOS);
    int cs, lws;
    QStringList context = apiContext(pos, cs, lws);
    if (context.isEmpty()) return;

    QList<CompletionItem> items = api->completionsFor(context);
    if (items.isEmpty()) return;

    // Only pop where the click lands in a tangible value slot — a note/chord/scale
    // (keyboard preview) or a bounded opt (`pan: 0.5` slider). Never the plain
    // function list, which would be intrusive on every click.
    const QString k = items.first().kind;
    const bool slider = (items.size() == 1 && items.first().slider);
    if (slider || k == "note" || k == "chord" || k == "scale" || k == "tuning")
        updateCompletion();
}

void SonicPiScintilla::mouseReleaseEvent(QMouseEvent* e)
{
    // A click in the editor dismisses an open popup (clicks on the popup never
    // reach the editor). clearPreview() keeps typed text: it drops only an
    // un-committed list preview and leaves a committed slider value in place.
    const bool dismissed = m_completion && m_completion->isShowing();
    if (dismissed)
        dismissCompletionKeepTyped();
    QsciScintilla::mouseReleaseEvent(e);
    // Don't reopen on the very click that dismissed it; a fresh click onto a
    // note/chord/scale or `pan: 0.5` value still opens its preview.
    if (!dismissed)
        popCompletionOnClick();
}

// Files dropped on the code, as the web's editor takes them (app/web/app/src/editor.js): a set among them opens as a
// set (SetBundle::isSet: by its header or its name), nothing put in; so does a Sonic Pi link (#code=) from a browser or
// a chat, as Open Link opens it; else each file of code (.rb, .txt) goes in as its text and anything else (a sample)
// as its path in quotes, ready for sample, where they are dropped, as one undoable change, selected.
void SonicPiScintilla::dropEvent(QDropEvent* dropEvent)
{
    mutex->lock();
    if (dropEvent->mimeData()->hasFormat("text/uri-list"))
    {
        dropEvent->acceptProposedAction();
        static const QRegularExpression codeFile(QStringLiteral("\\.(rb|txt|sonicpi)$"), QRegularExpression::CaseInsensitiveOption);
        QString text;
        for (const QUrl& url : dropEvent->mimeData()->urls())
        {
            const QString path = url.isLocalFile() ? url.toLocalFile() : url.toString();
            if (!url.isLocalFile() && path.contains(QStringLiteral("#code=")))
            {
                mutex->unlock();
                emit linkDropped(path);
                return;
            }
            QString code;
            const bool isCode = url.isLocalFile() && codeFile.match(path).hasMatch();
            if (isCode)
            {
                QFile f(path);
                if (f.open(QFile::ReadOnly))
                    code = QString::fromUtf8(f.readAll());
            }
            if (SonicPi::SetBundle::isSet(code, isCode ? path : QString()))
            {
                mutex->unlock();
                emit setDropped(path);
                return;
            }
            if (!text.isEmpty() && !text.endsWith(QLatin1Char('\n')))
                text += QLatin1Char('\n');
            text += isCode ? code : "\"" + path + "\"\n";
        }
        const QPoint at = dropEvent->position().toPoint();
        const long pos = SendScintilla(SCI_POSITIONFROMPOINT, (unsigned long)at.x(), (long)at.y());
        const QByteArray bytes = text.toUtf8();
        SendScintilla(SCI_INSERTTEXT, pos, bytes.constData());
        SendScintilla(SCI_SETSEL, pos, pos + (long)bytes.size());
        setFocus();
    }
    else if (dropEvent->mimeData()->hasFormat(kCardMime))
    {
        // Commit at the preview box's position (m_dropPreviewPos), not the
        // pointer's line: within a multi-line block the pointer can sit lines
        // below the box. finaliseDropPreview re-inserts as one undoable step.
        dropEvent->acceptProposedAction();
        if (m_dropPreviewPos < 0) // drop with no live preview: place it first
            placeDropPreview((int)dropLineStart(this, dropEvent->position().toPoint()),
                             dropEvent->mimeData()->text(),
                             QString::fromUtf8(dropEvent->mimeData()->data(kCardMime)));
        mutex->unlock();
        finaliseDropPreview();
        return;
    }
    mutex->unlock();
}

void SonicPiScintilla::sp_paste()
{
    mutex->lock();
    SendScintilla(QsciCommand::Paste);
    deselect();
    mutex->unlock();
}

void SonicPiScintilla::sp_cut()
{
    mutex->lock();
    SendScintilla(QsciCommand::SelectionCut);
    deselect();
    mutex->unlock();
}

void SonicPiScintilla::showAutoCompletion(bool val)
{
    // Toggles our custom popup; the native Scintilla list stays disabled.
    m_completionEnabled = val;
    if (!val && m_completion)
    {
        m_completion->hidePopup();
    }
}

void SonicPiScintilla::setCompletionHelp(bool val)
{
    // When off, the popup is a plain word list (no docstring/piano/slider panes).
    if (m_completion) m_completion->setShowHelp(val);
}

void SonicPiScintilla::setText(const QString& text)
{
    SendScintilla(SCI_CLEARALL);
    QByteArray bytes = textAsBytes(text);
    SendScintilla(SCI_ADDTEXT, bytes.size(), bytes.constData());
}

void SonicPiScintilla::setAutoIndentEnabled(bool enabled)
{
    this->autoIndent = enabled;
}

// Single-char moves and deletes arrive via the shortcut path (Ctrl+b/f/h/d
// etc.), bypassing event(); re-derive the popup context after each, as the
// raw keys do.
void SonicPiScintilla::charRight()
{
    mutex->lock();
    SendScintilla(QsciCommand::CharRight);
    mutex->unlock();
    if (m_completion && m_completion->isShowing())
        updateCompletion();
}

void SonicPiScintilla::charLeft()
{
    mutex->lock();
    SendScintilla(QsciCommand::CharLeft);
    mutex->unlock();
    if (m_completion && m_completion->isShowing())
        updateCompletion();
}

void SonicPiScintilla::deleteForward()
{
    mutex->lock();
    SendScintilla(QsciCommand::Delete);
    mutex->unlock();
    if (m_completion && m_completion->isShowing())
        updateCompletion();
}

void SonicPiScintilla::deleteBack()
{
    mutex->lock();
    SendScintilla(QsciCommand::DeleteBack);
    mutex->unlock();
    if (m_completion && m_completion->isShowing())
        updateCompletion();
}

void SonicPiScintilla::dismissCompletionKeepTyped()
{
    if (!m_completion || !m_completion->isShowing())
        return;
    clearPreview();
    endPreview();
    m_completion->hidePopup();
}

void SonicPiScintilla::lineStart()
{
    dismissCompletionKeepTyped();
    mutex->lock();
    SendScintilla(QsciCommand::Home);
    mutex->unlock();
}

void SonicPiScintilla::lineEnd()
{
    dismissCompletionKeepTyped();
    mutex->lock();
    SendScintilla(QsciCommand::LineEnd);
    mutex->unlock();
}

void SonicPiScintilla::documentStart()
{
    dismissCompletionKeepTyped();
    mutex->lock();
    SendScintilla(QsciCommand::DocumentStart);
    mutex->unlock();
}

void SonicPiScintilla::documentEnd()
{
    dismissCompletionKeepTyped();
    mutex->lock();
    SendScintilla(QsciCommand::DocumentEnd);
    mutex->unlock();
}

void SonicPiScintilla::wordRight()
{
    dismissCompletionKeepTyped();
    mutex->lock();
    SendScintilla(QsciCommand::WordRight);
    mutex->unlock();
}

void SonicPiScintilla::wordLeft()
{
    dismissCompletionKeepTyped();
    mutex->lock();
    SendScintilla(QsciCommand::WordLeft);
    mutex->unlock();
}

void SonicPiScintilla::selectLineStart()
{
    dismissCompletionKeepTyped();
    mutex->lock();
    SendScintilla(QsciCommand::HomeExtend);
    mutex->unlock();
}

void SonicPiScintilla::selectLineEnd()
{
    dismissCompletionKeepTyped();
    mutex->lock();
    SendScintilla(QsciCommand::LineEndExtend);
    mutex->unlock();
}

void SonicPiScintilla::selectWordRight()
{
    dismissCompletionKeepTyped();
    mutex->lock();
    SendScintilla(QsciCommand::WordRightExtend);
    mutex->unlock();
}

void SonicPiScintilla::selectWordLeft()
{
    dismissCompletionKeepTyped();
    mutex->lock();
    SendScintilla(QsciCommand::WordLeftExtend);
    mutex->unlock();
}

void SonicPiScintilla::selectDocStart()
{
    mutex->lock();
    SendScintilla(QsciCommand::DocumentStartExtend);
    mutex->unlock();
}

void SonicPiScintilla::selectDocEnd()
{
    mutex->lock();
    SendScintilla(QsciCommand::DocumentEndExtend);
    mutex->unlock();
}

void SonicPiScintilla::centerCaret()
{
    mutex->lock();
    SendScintilla(QsciCommand::VerticalCentreCaret);
    mutex->unlock();
}

// Undo positions are recorded without any live preview text (previews stay
// out of undo collection), so drop the preview before replaying.
void SonicPiScintilla::undo()
{
    mutex->lock();
    clearDropPreview();
    SendScintilla(QsciCommand::Undo);
    mutex->unlock();
}

void SonicPiScintilla::redo()
{
    mutex->lock();
    clearDropPreview();
    SendScintilla(QsciCommand::Redo);
    mutex->unlock();
}

void SonicPiScintilla::selectAll()
{
    mutex->lock();
    SendScintilla(QsciCommand::SelectAll);
    mutex->unlock();
}

void SonicPiScintilla::deleteWordRight()
{
    mutex->lock();
    SendScintilla(QsciCommand::DeleteWordRight);
    mutex->unlock();
}

void SonicPiScintilla::deleteWordLeft()
{
    mutex->lock();
    SendScintilla(QsciCommand::DeleteWordLeft);
    mutex->unlock();
}
