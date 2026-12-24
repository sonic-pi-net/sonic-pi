# Sonic Pi Plugin History

- [v6.2.3](#v6.2.3), 24th Dec, 2026
- [v6.2.2](#v6.2.2), 23rd Dec, 2026
- [v6.2.1](#v6.2.1), 22nd Dec, 2026
- [v6.2.0](#v6.2.0), 21st Dec, 2026
- [v6.1.2](#v6.1.2), 18th Dec, 2026
- [v6.1.1](#v6.1.1), 17th Dec, 2026
- [v6.1.0](#v6.1.0), 16th Dec, 2026
- [v6.0.0](#v6.0.0), 14th Dec, 2026

The full detail is in the git history.

<a name="v6.2.3"></a>

## Version 6.2.3

24th Dec, 2026

Small fixes.

<a name="v6.2.2"></a>

## Version 6.2.2

23rd Dec, 2026

### Improvements

- Improved formatting of documentation.
- Improved metrics layout.

<a name="v6.2.1"></a>

## Version 6.2.1

22nd Dec, 2026

### Bugfixes

- Re-running live audio now honours opt changes.

<a name="v6.2.0"></a>

## Version 6.2.0

21st Dec, 2026

### New

- 16 stereo outputs
- 8 stereo inputs for `live_audio` (VST3).
- `live_loop` now supports a new `out:` opt that lets you redirect its output to a different channel.

### Improvements

- Room for 2 GB of samples, up from 512 MB. A sample that doesn't fit gives an error.
- Code that names large sample folders starts sooner. Samples in a folder are loaded as they are played.
- Preferences have clearer tabs, and show when there are more settings below.
- New fonts: IBM Plex Sans and Space Grotesk.
- Synth and FX cards have improved layouts.

### Bugfixes

- A sample given by a Windows path with backslashes is loaded before the code runs, so its first play is no longer late.

<a name="v6.1.2"></a>

## Version 6.1.2

18th Dec, 2026

### Improvements

- Overhaul icons and visual feel to match the new "slantified" direction.

### Bugfixes

- The Logs and Debug panes no longer slow the page down as they fill.

<a name="v6.1.1"></a>

## Version 6.1.1

17th Dec, 2026

Small fixes.

<a name="v6.1.0"></a>

## Version 6.1.0

16th Dec, 2026

### Changes

- `sound_out` and `sound_out_stereo` send to the first output by default.
- `tremolo` uses a triangle wave by default.
- `rodeo`'s chorus is on by default.
- Code that syncs on a MIDI, OSC or game controller cue keeps the session's tempo instead of dropping to 60 bpm.

### New

- Synth cards draw their envelope, and `env_curve` is a knob.
- Logging preferences, as in the desktop app. Samples are shown by name in the log.
- A new starter example: Code Trap.
- Version 3 synthdef files can be loaded.

### Improvements

- A live loop's repeated log lines are shown once, with a count.
- Share links and QR codes open on sonic-pi.net.
- The documented synth option defaults now match the synths.

### Bugfixes

- The editor no longer slows down after many hours open.

<a name="v6.0.0"></a>

## Version 6.0.0

14th Dec, 2026

### In your DAW

- Follows the DAW's tempo and bars. `link` and `use_bpm :link` use them in place of Ableton Link.
- Starts and stops with the DAW's transport: arm a buffer with its sync button, and the DAW's Play runs it and Stop fades it out over one second. Armed buffers run even with the plugin window closed.
- Run waits for the next beat, so code you run by hand comes in in time with the DAW. (Disable in the preferences)
- Every instance in a project shares one clock, so they play in time with each other whether the DAW is playing or stopped.
- MIDI from the DAW arrives as cues, for example `sync "/midi:daw:1/note_on"`.
- Sonic Pi Tap is available as a helper plugin. This is a separate plugin that can hear all the MIDI on from all the running instances and lets you forward them to the current track. This is useful as a workaround for DAWs such as Ableton Live that don't support multichannel MIDI out from plugins.
- Drag samples from the DAW's browser into your code (macOS).
- Your code and settings are saved in the DAW project.
- If the sound engine crashes, the plugin starts a new one instead of taking the DAW down with it.

### New

- The Clockwork flash style: the borders animate like cogs - spinning at the rate they were 'called' in the program.
- Drive, Volume and a level meter in the tempo strip.
- Revamped autocomplete
- Block guides show the block a lit line is in. A preference turns them off.
- Synths and FX have cards, with a dial for each opt, play and stop, and the computer keyboard to play the synth. Every card has a Maximise button.
- Examples reworked for the DAW: Patterns, One-shots, Starters and Tracks. They're designed to follow the DAW's tempo and start on the bar.
- Lists, rings and strings light up element by element as they are read, with a separate highlight for each thread.
- Settings for the flashes (style, brightness, fade, glow and what lights up on Run) and for the scopes (line width, glow and trail).
