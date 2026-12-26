# Style guide

The few sizes, type steps, corners and colours the interface is made of. The app, the site and the plugin share
them. Each is a named value in `../shared.css` (colours in `../theme.js`): use the name, never the number. If
nothing here fits, change the guide first, then the code.

## Sizes

| Name | Size | For |
| --- | --- | --- |
| `--bar-h` | 40px | a bar across a page or a column: the toolbar, a page's bar, the buffers, the metronome |
| `--bar-thin-h` | 24px | the site's bar at the top, folded away |
| `--bar-tall-h` | 48px | the buffers' and the metronome's bar in the plugin while the sync lights under the numbers have no status line to be over: help is open, or the page is narrow |
| `--pane-head-h` | 28px | the heading over a pane: Scope, Log, Cues |
| `--ctl-h` | 26px | a control: a buffer, SET, JAM, Tap, the tempo, the drive, the volume, an edit button |
| `--ctl-word-w` | 64px | the width of a button with a word: SET, JAM, a buffer's SYNC |
| `--ctl-value-w` | 104px | the width of a box with a value in a bar: the tempo, the time warp. Room for 127.53 BPM |
| `--ctl-main-h` | 36px | a main action's button: the toolbar's |
| `--icon-press` | 32px | the room to press round an icon that stands alone |
| `--icon-main` | 26px | a main action's icon |
| `--icon-small` | 16px | every other icon |

**Where a thing stands decides its size.** Find the place, and the size and words come with it:

| Where | Size | Words |
| --- | --- | --- |
| the toolbar | `--ctl-main-h` | none |
| a bar across a page | `--ctl-h` | `--ctl-font` |
| a panel's tabs (`.seg`) | their words' and the tray round them | `--tab-font` |
| an icon alone, with no shape round it until it is pointed at | `--icon-press`, on a phone's card `--ctl-main-h` | none |

A panel's words are smaller than its bar's: what is inside a thing is quieter than what is over it.

- **A border is part of the size**, never added to it (`box-sizing: border-box`), and what is seen is what counts:
  a border too faint to see makes a control look smaller than its neighbours, so it has a clear one or none.
  In High Contrast every control has a clear one, but for the meter beside JAM, which is a picture and stands alone as
  an icon does.
- **A lit or hovered control covers what is behind it** to its edge: nothing of the row's own colour shows past it.
- **What lights up is a control's size**, `--ctl-h` with its cuts, wherever it is: the help panel's lit icon as much as
  a lit buffer. The room around it that can be hit may be bigger.
- **What stands in a bar is at most `--ctl-main-h` tall**, a toolbar button. In the plugin a buffer has its sync light
  under it, over the status line where there is one. The controls in a bar are in line with each other.
- **A cut corner is 45 degrees**, `--ctl-cut` (7px) on a control, and so is every other slanted line.
- **A height is a minimum** (`min-height`), so a control grows round bigger text and never cuts it off.
- **The words and numbers on a bar's controls** are one font, `--ctl-font`: 13px, semibold, in capitals
  (`--ctl-track` between the letters). SET, the buffers, JAM, Tap, the tempo and the drive all take it.
- **A bar is `.second-bar`**: its height, frost and line. A new bar takes the class.
- **How a bar looks is said once**, in `second-bar.css`, for every width: its colour, frost and line, and how one joins
  the next. Change it there and every bar changes. A phone's rules may move a bar or give it more room, never a look
  of its own (`test/bars.test.mjs`).
  The site's bar is solid at the top of the screen, where a phone's clock is over the same grey, and clears to the
  frost of the bar under it. The two are one sheet, over the code and the site alike: what is under them scrolls up behind both.
  The status line under the buffers is on the same sheet of frost; over anything but the code it is the same surface,
  plain (`--bar-solid`).
  Less shows through it in a dark theme (`--bar-show`), so that dark and light are seen to change by the same amount.
- **A divider, its buttons and the help panel's tabs** are that same plain surface: one grey for everything that
  frames the code. `--WindowBorder` is for 1px lines.
- **On a phone** things look the same, with more room round them to press. A phone may move a thing, size it or leave
  it out, and never draw it another way. What does the same job is the same thing in the same place: Home is the icon,
  the line at the foot of the window has the help panel's chevron at its left and the version at its right, and the
  tempo, volume, time warp and Drive are two rows on three columns. The toolbar's buttons share the width. A
  rule for a width (`@media`) is for size and place, not for colour, frost or lines.
- **Browser zoom** scales all of it together. Under 760px wide, zoomed or not, the phone layout is used.

## Type, corners, colours

- **Type:** `--t-display`, `--t-title`, `--t-heading`, `--t-lead`, `--t-ui`, `--t-small`, `--t-label`.
- **Corners:** `--r-s` small and dense things, `--r-m` everything else, `--r-pill` round ends.
  Those are for a card that is played (its code, or a synth's dials), the boxes in it, and plain fields and rows.
  Everything else is cut: controls, tabs, the chosen thing in a list, popups, tooltips, boxes of figures.
- **Colours:** the theme's, by role. A component never names a colour.

## What follows it

The Code page's bars, pane headings and controls, but for the metronome's on a phone, which are 32px to press. The rest keeps the
sizes it has. A difference that has a reason is written down here; a part is changed when it looks wrong, not to match
a number.

`test/sizes.test.mjs` fails when one of the parts it lists is given a height in pixels. Moving a part over means
adding it to that list.
