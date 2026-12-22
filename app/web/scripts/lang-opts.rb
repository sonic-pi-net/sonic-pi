# SPDX-License-Identifier: AGPL-3.0-or-later
# Each function's opts for the docs pane: the default of each, and the opts the runtime takes that native's docs do not
# list. Native documents an opt in words alone, so the defaults are written here, read from the runtime
# (runtime/lib/sonic_pi). gen-editor-data.rb stops if a documented opt has no line here.
#
#   opt: "default"            as it is written in code; nil when it has none
#   opt: ["default", "doc"]   an opt native's docs leave out, or whose words differ here
#   opt: :fx                  it depends on which FX (or :synth) it is
#   opt: :omit                documented by native, not taken here

module LangOpts
  ON = { on: "1" }.freeze
  PORT = { port: '"*"' }.freeze
  TO = { channel: "1", **PORT, **ON }.freeze
  ALL = { channel: '"*"', **PORT, **ON }.freeze   # midi_all_notes_off and its like go to every channel unless told
  VEL = { velocity: "127", vel_f: nil }.freeze
  VAL = { value: "127", val_f: nil }.freeze
  TRACK = { channel: "1", track: nil, **ON }.freeze
  CHANNEL_DOC = "MIDI channel(s) to send event on"
  PORT_DOC = "MIDI port(s) to send to"
  AMP_DOC = "Amplitude of the input."
  PAN_DOC = "Stereo position of the input. -1 is left, 0 is in the middle and 1 is on the right."

  ALL_FNS = {
    note: { octave: "4" }, note_info: { octave: "4" }, note_range: { pitches: nil },
    scale: { num_octaves: "1" }, chord: { invert: "0", num_octaves: "1" }, chord_degree: { invert: "0" },
    tick: { step: "1", offset: "0" }, look: { offset: "0" },
    spread: { rotate: "0" }, range: { step: "1", inclusive: "false" }, line: { steps: "4", inclusive: "false" },
    pick: { skip: "0" }, rrand: { step: nil }, rdist: { step: nil },
    with_swing: { shift: "0.1", pulse: "4", tick: ":swing", offset: "0" },
    tuplets: { duration: "1", swing: "0", swing_pulse: "2", swing_offset: "0" },
    defonce: { override: "false" }, sync: { bpm_sync: "false" },
    in_thread: { name: nil, delay: "0", sync: nil, sync_bpm: nil },
    live_loop: {
      init: "0", auto_cue: "true", delay: "0", sync: nil, sync_bpm: nil, seed: nil,
      out: [nil, "The stereo output to send the loop's sound to identified by the left channel: 1, 3, 5 etc. With this opt, the loop plays nothing into its outer context and only into the specified stereo bus."],
    },
    use_bpm: { quantum: :omit }, with_bpm: { quantum: :omit },   # for use_bpm :midi, which the runtime does not have
    use_sample_bpm: { num_beats: "1" }, with_sample_bpm: { num_beats: "1" },
    with_fx: { reps: "1", kill_delay: :fx },
    live_audio: {
      input: "1", stereo: "false", amp: ["1", AMP_DOC], pan: ["0", PAN_DOC],
      amp_slide: ["0", "The duration in beats for amplitude changes to take place"],
      pan_slide: ["0", "The duration in beats for the pan value to change"],
    },
    sample_duration: { rate: "1", start: "0", finish: "1", attack: "0", decay: "0", sustain: "-1", release: "0", beat_stretch: nil, pitch_stretch: nil, rpitch: nil },
    midi: { channel: ["1", CHANNEL_DOC], port: ['"*"', PORT_DOC], sustain: "1", vel: "127",
            vel_f: [nil, "Velocity as a value between 0 and 1 (will be converted to a MIDI velocity between 0 and 127)"],
            release_velocity: ["127", "Release velocity as a MIDI number."], **ON },
    midi_note_on: { **TO, **VEL }, midi_note_off: { **TO, **VEL },
    use_midi_defaults: { **TO, **VEL }, with_midi_defaults: { **TO, **VEL },
    use_merged_midi_defaults: { **TO, **VEL }, with_merged_midi_defaults: { **TO, **VEL },
    midi_poly_pressure: { **TO, **VAL }, midi_cc: { **TO, **VAL }, midi_channel_pressure: { **TO, **VAL },
    midi_pitch_bend: { **TO, delta: "0.5", delta_midi: nil }, midi_pc: TO,
    midi_raw: { **PORT, **ON }, midi_sysex: { **PORT, **ON },
    midi_sound_off: ALL, midi_all_notes_off: ALL, midi_reset: { **ALL, value: "0" },
    midi_local_control_off: TO, midi_local_control_on: TO,
    midi_mode: { **TO, mode: ":omni_off", num_chans: "16" },
    midi_clock_tick: { **PORT, **ON }, midi_start: PORT, midi_stop: PORT, midi_continue: PORT,
    midi_clock_beat: { **PORT, **ON },
    # not on the web (runtime-support.json); their defaults are native's
    midi_sync: { port: nil }, link_audio: { amp: "1", pan: "0", cutoff: nil }, live_track: { amp: "1", pan: "0", track: nil },
    with_send: { amp: "1", mix: "1", track: nil },
    track_midi: { sustain: "1", vel: "127", vel_f: nil, **TRACK },
    track_midi_note_on: { vel: "127", vel_f: nil, **TRACK }, track_midi_note_off: { vel: "127", vel_f: nil, **TRACK },
    track_midi_cc: { val: "127", val_f: nil, **TRACK }, track_midi_pitch_bend: { delta: "0.5", delta_midi: nil, **TRACK },
    track_midi_all_notes_off: { track: nil, **ON }, track_control: { track: nil, **ON },
  }.freeze

  # sample's opts that are not its synth's, but the runtime's own. And the two curves: the synthdef's value, which is
  # what plays, where synthinfo.rb says 2
  SAMPLE = { beat_stretch: nil, pitch_stretch: nil, duration: nil, onset: nil, slice: nil, num_slices: "16", rpitch: nil, slide: nil, path: nil, on: "1", lpf_env_curve: "1", hpf_env_curve: "1" }.freeze
  PLAYS = %i[synth play play_chord play_pattern_timed].freeze
  MIXER = :set_mixer_control!

  # A long list of opts is said in groups, by what they are for, in this order (docs.js). A name ending in * is every
  # opt that starts so. Every opt of a grouped function is in one, or the generator stops.
  PLAY_GROUPS = {
    "Level" => %i[amp amp_slide pan pan_slide],
    "Envelope" => %i[attack decay sustain release attack_level decay_level sustain_level env_curve],
    "Other" => %i[pitch slide on],
  }.freeze
  GROUPS = {
    sample: {
      "Speed & pitch" => %i[rate beat_stretch pitch_stretch rpitch pitch window_size pitch_dis time_dis],
      "Slicing" => %i[start finish onset slice num_slices],
      "Level" => %i[amp pre_amp pan norm],
      "Envelope" => %i[attack sustain release duration],
      "Low pass filter" => %i[lpf*],
      "High pass filter" => %i[hpf*],
      "Compressor" => %i[compress threshold slope_below slope_above clamp_time relax_time],
      "Other" => %i[on slide path],
    },
    **PLAYS.to_h { |fn| [fn, PLAY_GROUPS] },
  }.freeze

  # An opt's tip is the first sentence of its docs (docs.js). Where that doesn't say what the opt is, the start of the
  # sentence that does.
  TIPS = {
    sample: { rpitch: "Multiplies the rate", window_size: "The window_size is", pitch_dis: "Pitch dispersion -", time_dis: "Time dispersion -" },
  }.freeze

  module_function

  # What native's docs leave out, put into them, and what is not taken here, taken out: the completion popup and the
  # docs pane are both written from them.
  def amend(docs)
    ALL_FNS.each do |fn, table|
      next unless docs[fn]
      opts = (docs[fn][:opts] || {}).dup
      table.each { |k, v| v == :omit ? opts.delete(k) : v.is_a?(Array) ? opts[k] = v[1] : nil }
      docs[fn] = docs[fn].merge(opts: opts)
    end
  end

  # [{ "name", "default", "doc" }] for a function's docs. varies: the default depends on which synth or FX it is
  def for(fn, docs, synths, mixer)
    return [] if !docs.is_a?(Hash) || docs.key?(:your_key)
    table = table_for(fn, docs, synths, mixer)
    opts = docs.map do |k, doc|
      raise "scripts/lang-opts.rb has no default for #{fn}'s #{k}:" unless table.key?(k)
      default = Array(table[k])[0]
      o = { "name" => k.to_s, "doc" => doc.to_s }
      if (start = TIPS.dig(fn, k))
        o["tip"] = doc[/#{Regexp.escape(start)}.*?\.(?=\s|\z)/m] or raise "scripts/lang-opts.rb: #{fn}'s #{k}: has no sentence that starts \"#{start}\""
      end
      default.is_a?(Symbol) ? o["varies"] = default.to_s : o["default"] = default
      o
    end
    GROUPS[fn] ? grouped(fn, opts) : opts
  end

  def grouped(fn, opts)
    left = opts.dup
    out = GROUPS[fn].flat_map do |title, names|
      names.flat_map do |n|
        mine = left.select { |o| n.end_with?("*") ? o["name"].start_with?(n.to_s.chomp("*")) : o["name"] == n.to_s }
        left -= mine
        mine.map { |o| o.merge("group" => title) }
      end
    end
    raise "scripts/lang-opts.rb puts #{fn}'s #{left.map { |o| "#{o["name"]}:" }.join(", ")} in no group" unless left.empty?
    out
  end

  def table_for(fn, docs, synths, mixer)
    if fn == :sample
      d = synths[:stereo_player].arg_defaults
      docs.keys.to_h { |k| [k, SAMPLE.key?(k) ? SAMPLE[k] : written(d.fetch(k))] }
    elsif PLAYS.include?(fn)
      # a synth has its own defaults: one is given where every synth that takes the opt agrees
      all = synths.reject { |k, _| k.to_s.start_with?("fx_") || k.to_s.end_with?("_player") }.values.map(&:arg_defaults)
      docs.keys.to_h do |k|
        have = all.filter_map { |a| a[k] && written(a[k]) }.uniq
        [k, k == :on ? "1" : have.size == 1 ? have[0] : have.empty? ? nil : :synth]
      end
    elsif fn == MIXER
      docs.keys.to_h { |k| [k, written(mixer.fetch(k))] }
    else
      ALL_FNS[fn] || {}
    end
  end

  def written(v) = v.is_a?(Float) && v == v.to_i ? v.to_i.to_s : v.is_a?(Symbol) ? v.inspect : v.to_s
end
