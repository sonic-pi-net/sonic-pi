# Style guide

The few sizes, type steps, corners and colours the interface is made of. The app, the site and the plugin share
them. Each is a named value in `../shared.css` (colours in `../theme.js`): use the name, never the number. If
nothing here fits, change the guide first, then the code.

## Sizes

| Name | Size | For |
| --- | --- | --- |
| `--bar-h` | 40px | a bar across a page or a column: the toolbar, a page's bar, the buffers, the metronome |
| `--pane-head-h` | 28px | the heading over a pane: Scope, Log, Cues |
| `--ctl-h` | 26px | a control: a buffer, SET, JAM, Tap, the tempo, the drive, the volume, an edit button |
| `--ctl-main-h` | 36px | a main action's button: the toolbar's |
| `--icon-main` | 26px | a main action's icon |
| `--icon-small` | 16px | every other icon |

- **A border is part of the size**, never added to it (`box-sizing: border-box`), and what is seen is what counts:
  a border too faint to see makes a control look smaller than its neighbours, so it has a clear one or none.
  In High Contrast every control has a clear one.
- **A lit or hovered control covers what is behind it** to its edge: nothing of the row's own colour shows past it.
- **What lights up is a control's size**, `--ctl-h` with its cuts, wherever it is: the help panel's lit icon as much as
  a lit buffer. The room around it that can be hit may be bigger.
- **A cut corner is 45 degrees**, `--ctl-cut` (7px) on a control, and so is every other slanted line.
- **A height is a minimum** (`min-height`), so a control grows round bigger text and never cuts it off.
- **The words and numbers on a bar's controls** are one font, `--ctl-font`: 13px, semibold, in capitals
  (`--ctl-track` between the letters). SET, the buffers, JAM, Tap, the tempo and the drive all take it.
- **A bar is `.second-bar`** (`second-bar.css`): its height, frost and line. A new bar takes the class.
  The status line under the buffers is on the same sheet of frost; over anything but the code it is the same surface,
  plain (`--bar-solid`).
- **A divider, its buttons and the help panel's tabs** are that same plain surface: one grey for everything that
  frames the code. `--WindowBorder` is for 1px lines.
- **On a phone** things look the same, with more room round them to press. The toolbar's buttons share the width.
- **Browser zoom** scales all of it together. Under 760px wide, zoomed or not, the phone layout is used.

## Type, corners, colours

- **Type:** `--t-display`, `--t-title`, `--t-heading`, `--t-lead`, `--t-ui`, `--t-small`, `--t-label`.
- **Corners:** `--r-s` small and dense things, `--r-m` everything else, `--r-pill` round ends.
- **Colours:** the theme's, by role. A component never names a colour.

## What follows it

The Code page's bars, pane headings and controls, but for the metronome's on a phone, which are 32px to press. Still to move over: the Help panel (its icons are `--glyph`),
Preferences, then the site's pages.

`test/sizes.test.mjs` fails when one of the parts it lists is given a height in pixels. Moving a part over means
adding it to that list.
