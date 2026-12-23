// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
// Following a scroll that comes in jumps, a mouse's wheel's (live-wall.js).

/** A notch of a mouse's wheel, by what it says of itself: counted in lines (Firefox), or whole notches of 120. Not every
    mouse's does (on a Mac they are like a trackpad's), so a scroll that jumps is taken for one too (jumped). */
export const notched = (e) => e.deltaMode !== 0 || (!!e.wheelDeltaY && e.wheelDeltaY % 120 === 0);
/** A frame's scroll that is no carrying on from the frame's before it, in px: a trackpad gathers speed and loses it. */
export const jumped = (step, last) => Math.abs(step - last) > 40;
/** One frame of the glide, dt seconds of it: from standing it gathers speed and slows into its place, never past it (a
    spring, critically damped), and another notch on the way only moves the place. There in about half a second. */
export function glide({ at, speed }, to, dt) {
  const pull = 9, off = at - to, t = (speed + pull * off) * dt, fade = Math.exp(-pull * dt);
  return { at: to + (off + t) * fade, speed: (speed - pull * t) * fade };
}
