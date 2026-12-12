// The border Run draws round the code it ran (src/kick-shape.js): one shape round each run of lines with code, its
// corners that lean one way cut off at 45 degrees, the others square, and its steps where the lines' ends differ.
import { test } from "node:test";
import assert from "node:assert/strict";
import { shapeOutlines } from "../src/kick-shape.js";

const box = (left, top, width, height = 20) => ({ left, top, width, height });
// The corners a path turns at (cut or square), as the shape gives them.
const corners = (s) => s.corners;

test("one line: a box round its code, padded, its top right and bottom left corners cut and the other two square", () => {
  const [s] = shapeOutlines([box(10, 0, 100)], { r: 6, padX: 4, padY: 1 });
  assert.deepEqual(corners(s), [[114, -1], [114, 21], [6, 21], [6, -1]]);
  assert.deepEqual([s.left, s.top, s.right, s.bottom], [6, -1, 114, 21]);
  assert.equal(s.d, "M6 -1L108 -1L114 5L114 21L12 21L6 15L6 -1Z");
});

test("lines one under another: one shape, stepping where their ends differ, the step half way between them", () => {
  const shapes = shapeOutlines([box(10, 0, 100), box(30, 24, 40)], { r: 6, padX: 0, padY: 0 });
  assert.equal(shapes.length, 1);
  assert.deepEqual(corners(shapes[0]), [[110, 0], [110, 22], [70, 22], [70, 44], [30, 44], [30, 22], [10, 22], [10, 0]]);
});

test("lines that end alike: no step, so no corner in the middle of an edge", () => {
  const [s] = shapeOutlines([box(10, 0, 100), box(10, 20, 100)], { r: 6, padX: 0, padY: 0 });
  assert.deepEqual(corners(s), [[110, 0], [110, 40], [10, 40], [10, 0]]);
});

test("a line with no code ends a shape, and one that is clear of the line above starts another", () => {
  assert.equal(shapeOutlines([box(10, 0, 100), null, box(10, 40, 100)]).length, 2);
  assert.equal(shapeOutlines([box(10, 0, 20), box(200, 20, 20)]).length, 2);
  assert.deepEqual(shapeOutlines([null, null]), []);
});

test("a corner is cut by less where a step is short, so the step is one slant and not a notch", () => {
  const [s] = shapeOutlines([box(10, 0, 100), box(10, 20, 104)], { r: 6, padX: 0, padY: 0 });
  // the step out is 4 px, so the corners either side of it are cut by 2 px, not 6: one slant from 110,18 to 114,22
  assert.match(s.d, /L110 18L112 20L112 20L114 22/);
  assert.doesNotMatch(s.d, /[QCA]/);   // no curve anywhere
});
