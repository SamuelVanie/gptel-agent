import assert from "node:assert/strict";
import {test} from "node:test";
import {sandbox} from "./canvas-sandbox.mjs";

const pathsOf = geometry => structuredClone([...geometry.paths()]);

function checkDrawing(geometry) {
  const drawn = [], stack = [];
  let path, dot;
  const ctx = {
    strokeStyle:"purple", fillStyle:"orange", lineWidth:42,
    save() { stack.push({...this}); },
    restore() { assert.ok(stack.length); Object.assign(this, stack.pop()); },
    beginPath() { path = []; },
    moveTo(x,y) { path.push([[x,y]]); },
    lineTo(x,y) { path.at(-1).push([x,y]); },
    stroke() {
      assert.equal(this.strokeStyle, "purple");
      assert.equal(this.lineWidth, geometry.width);
      drawn.push(...path);
    },
    arc(x,y,r) { assert.equal(r, geometry.width/2); dot = [x,y]; },
    fill() { assert.equal(this.fillStyle, "purple"); drawn.push([dot]); }
  };
  geometry.draw(ctx);
  assert.deepEqual(drawn, pathsOf(geometry));
  assert.equal(stack.length, 0);
  assert.equal(ctx.lineWidth, 42);
  assert.equal(ctx.fillStyle, "orange");
}

test("accented handwriting gives repeatable pen paths and bounds including the pen radius", () => {
  const {ink} = sandbox();
  const text = "Été, ça va ?";
  const writing = ink.handwrite({text});
  const paths = pathsOf(writing);
  assert.ok(paths.length > text.length);
  assert.deepEqual(pathsOf(writing), paths);
  assert.deepEqual(pathsOf(ink.handwrite({text:text.normalize("NFD"), x:0, y:0, size:48})), paths);
  const radius = writing.width/2;
  assert.ok(radius > 0);
  for (const axis of [0,1]) {
    const values = paths.flat().map(point => point[axis]);
    assert.equal(writing.bounds[axis], 0);
    assert.ok(Math.abs(Math.min(...values) - radius) < 1e-9);
    assert.ok(Math.abs(Math.max(...values) + radius - writing.bounds[axis+2]) < 1e-9);
  }
  checkDrawing(writing);
});

test("ink draws locally with no board limits, implicit actions or state edits", async () => {
  const {window, ink, messages} = sandbox({state:{page:1},revision:7});
  const writing = ink.handwrite({text:"Hi!", x:-30, y:900, size:240});
  assert.deepEqual([...writing.bounds].slice(0,2), [-30,900]);
  checkDrawing(writing);
  const paths = [[[-10,1],[2,4]], [[5,6],[1300,800]], [[7,-3]]];
  const strokes = ink.strokes({paths, width:4});
  assert.equal(strokes.width, 4);
  assert.deepEqual([...strokes.bounds], [-12,-5,1302,802]);
  // Editing a path for a different renderer must leave the geometry intact.
  const [first] = strokes.paths();
  first[0][0] = 100;
  assert.equal(paths[0][0][0], -10);
  assert.deepEqual(pathsOf(strokes), paths);
  checkDrawing(strokes);
  await Promise.resolve(); // A state patch would send its RPC on a microtask.
  assert.deepEqual(messages, []);
  assert.deepEqual(Object.keys(window), ["gptel"]);
  assert.deepEqual(window.gptel.state.value, {page:1});
  assert.equal(window.gptel.state.revision, 7);
});

test("handwriting validates text, coordinates and size", () => {
  const {ink} = sandbox();
  ink.handwrite({text:"a".repeat(80), size:0.5});
  for (const text of ["", " ", "a".repeat(81), "🐈", 12])
    assert.throws(() => ink.handwrite({text}));
  for (const options of [{x:NaN}, {y:Infinity}, {size:0}, {size:-1}, {size:Infinity}])
    assert.throws(() => ink.handwrite({text:"A", ...options}));
});

test("strokes validate path count, total points, coordinate pairs and width", () => {
  const {ink} = sandbox();
  const point = [1,2], dots = Array(128).fill([point]), line = Array(1000).fill(point);
  assert.equal(ink.strokes({paths:dots}).width, 3);
  ink.strokes({paths:[line,line]});
  for (const paths of [[], [[]], [...dots,[point]], [line,line,[point]], [[[1]]],
                       [[[1,2,3]]], [[[0,NaN]]], [[[-Infinity,2]]], [[["1",2]]]])
    assert.throws(() => ink.strokes({paths}));
  for (const width of [0, -1, Infinity, NaN])
    assert.throws(() => ink.strokes({paths:[[point]], width}));
});
