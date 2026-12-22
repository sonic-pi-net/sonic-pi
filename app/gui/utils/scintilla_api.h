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

#pragma once

#include <Qsci/qsciabstractapis.h>
#include <QHash>
#include <QList>
#include "utils/trackparam.h"
#include <functional>

// A single completion candidate for the custom popup: the text inserted/shown,
// a kind tag ("synth", "fx", "fn", "opt", "sample", "cue", …) used for the icon,
// and an optional one-line summary shown dimmed beside the name.
struct CompletionItem
{
    QString text;
    QString kind;
    QString summary;          // one-line summary (header)
    QString usage;            // canonical calling form (the detail pane's code card)
    QString doc;              // full docstring (markdown), for the detail pane
    int note = -1;            // MIDI note for kind=="note", or the tonic for chord/scale
    QList<int> intervals;     // chord/scale semitone offsets from `note` (the tonic)
    // For kind=="range": a slider value-picker over [rmin, rmax] (e.g. pan: -1..1).
    bool slider = false;
    double rmin = 0, rmax = 0, rdefault = 0;
    QString illo;             // enum-value shape tag ("wave"/"curve"), else empty
    QString tag;              // inline label beside the name: which plugin a track opt is on
};

class ScintillaAPI : public QsciAbstractAPIs
{
 public:
  enum { Func, FX, Synth, Sample, Chord, Scale, MCBlock, PlayParam, SampleParam, Tuning, Examples, MidiParam, MidiOuts, CuePath, RandomSource, LinkAudioPeer, LinkAudioChannel, Track, NContext};

  ScintillaAPI(QsciLexer *lexer);

  void addSymbol(int context, QString sym);
  void addKeyword(int context, QString keyword);
  void addFXArgs(QString fx, QStringList args);
  void addSynthArgs(QString fx, QStringList args);
  void addCuePath(QString path);
  void loadSamples(QString sample_path);
  void updateMidiOuts(QString port_info);
  void updateLinkAudioStreams(const QStringList& peers, const QStringList& channels);
  // The plugin host's tracks by name, as the engine last listed them: what
  // use_track, live_track, with_send and a `track:` opt complete to.
  void updateTracks(const QStringList& names);
  // The parameters of the plugins running on one track, in chain order.
  // Offered two ways, as the language takes them: as opt keys on the track
  // verbs (`track_midi :e3, filter_1_cutoff: 0.5`, with a slider
  // over the plugin's range), and as the quoted name in track_control's
  // parameter slot.
  void updateTrackParams(const QString& track, const QList<SonicPi::TrackParam>& params);
  void setPlayArgs(const QStringList& args);
  void setSampleArgs(const QStringList& args);
  // Resolver returning the synth in effect at the cursor (e.g. "dsaw" set by
  // use_synth), so `play` completes only that synth's opts. Empty = unknown.
  void setSynthResolver(std::function<QString()> resolver);
  // Resolver returning the track in effect at the cursor ("surge" set by
  // use_track / with_track), so a track verb with no `track:` completes
  // that track's plugin parameters. Empty = none.
  void setTrackResolver(std::function<QString()> resolver);

  // Register a one-line summary for a completion entry (name as it appears in
  // the list, e.g. ":reverb" / "play"). Used by the custom completion popup.
  void setSummary(const QString& name, const QString& summary);
  // Register the full docstring (markdown) for a completion entry.
  void setDoc(const QString& name, const QString& doc);
  // Register the canonical calling form (shown as the detail pane's code card).
  void setUsage(const QString& name, const QString& usage);
  // Register a numeric range for a bounded opt (e.g. "pan:", -1, 1, 0) so its
  // value position offers a slider instead of a list. An exclusive bound
  // (e.g. res: must be < 1) is pulled one display-grid step inside at
  // registration, so the slider can never offer a value the engine's
  // validations reject.
  void setOptRange(const QString& name, double lo, double hi, double def,
                   bool loExcl = false, bool hiExcl = false);
  // Register the valid values of an enum opt (e.g. "wave:", {"0","1","2"}) so its
  // value position offers a choice list.
  void setOptOptions(const QString& name, const QStringList& opts);
  // Register a chord/scale's semitone offsets from the tonic (keyed by the bare
  // name, e.g. "minor7"), so the popup can light up its notes on the keyboard.
  void setChordIntervals(const QString& name, const QList<int>& semis);
  void setScaleIntervals(const QString& name, const QList<int>& semis);

  // Richer query for the custom popup: same context logic as
  // updateAutoCompletionList, but each candidate carries its kind + summary.
  // `afterCursor` is the remaining line text after the caret; used so a chord/
  // scale root completion can look ahead to the name argument that follows.
  QList<CompletionItem> completionsFor(const QStringList& context,
                                       const QString& afterCursor = QString());


  //! \reimp
  virtual void updateAutoCompletionList(const QStringList &context,
					QStringList &list);

  virtual QStringList callTips(const QStringList &context, int commas,
			       QsciScintilla::CallTipsStyle style,
			       QList<int> &shifts);


 private:
  // Maps the final completion context (after the switch in
  // updateAutoCompletionList) to a kind tag for the popup.
  static QString kindForContext(int ctx);

  QStringList keywords[NContext];
  QHash<QString, QStringList> fxArgs;
  QHash<QString, QStringList> synthArgs;
  // A parameter as an opt: its key, the plugin's name for it, the popup's
  // summary line, and the plugin's range with the value it has now.
  struct TrackOpt { QString key, name, detail, plugin; double lo, hi, def; };
  QHash<QString, QList<SonicPi::TrackParam>> trackParams;   // by ":track"
  QHash<QString, QStringList> trackParamStrings;            // by ":track", quoted names
  QHash<QString, QStringList> trackOptKeys;                 // by ":track", "key:" in chain order
  QHash<QString, QHash<QString, TrackOpt>> trackOpts;       // by ":track", then "key:"
  // ":track" when the context is a track verb on a track that has
  // parameters - the `track:` opt, the name in front of live_track and
  // with_send, or the current track from use_track; empty otherwise.
  QString trackForContext(const QStringList& context) const;
  QHash<QString, QString> summaries;
  QHash<QString, QString> docs;
  QHash<QString, QString> usages;
  struct OptRange { double lo, hi, def; };
  // Exclusive edges retreat one display-grid step so the slider can never
  // offer a value the engine's validations reject.
  static OptRange makeRange(double lo, double hi, double def, bool loExcl, bool hiExcl);
  // The synth/FX the completion context is inside (":gverb" for
  // `with_fx :gverb, ...`, the live use_synth for play/control/play_chord/
  // play_pattern_timed), else the function itself; empty with no context.
  QString ownerForContext(const QStringList& context) const;
  // Whose `opt` is, given the context's owner: play_chord and
  // play_pattern_timed take opts their synth doesn't have (on:, pitch:).
  QString ownerForOpt(const QStringList& context, const QString& owner, const QString& opt) const;
  QHash<QString, OptRange> optRanges;
  QHash<QString, QString> sampleInfo;   // ":name" -> "0.87s · stereo · 44.1 kHz"
  QHash<QString, QStringList> optOptions;   // enum opt -> valid values
  QHash<QString, QList<int>> chordIntervals;   // bare name -> semitone offsets
  QHash<QString, QList<int>> scaleIntervals;
  std::function<QString()> synthResolver;
  std::function<QString()> trackResolver;
  QString lastKind; // kind resolved by the most recent updateAutoCompletionList
};
