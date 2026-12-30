// Run the shipped client with deterministic geometry and a manual frame clock.
import assert from "node:assert/strict";
import {readFileSync} from "node:fs";
import {runInNewContext} from "node:vm";

const script = readFileSync(new URL("../client/sticky.js", import.meta.url), "utf8");
const events = {};
const frames = [];
const observed = new Set();
let measure;
let reads = 0;
let origin = 125;

function box(id, top, height) {
  return {
    dataset: {win: id}, style: {}, top, height,
    get offsetTop() { reads++; return this.top; },
    get offsetHeight() { reads++; return this.height; },
  };
}

const title = box("title", 25, 40);
const text = box("text", 80, 460);
const image = box("image", 80, 200);
Object.assign(title.dataset, {sticky: "1", stickyOffset: "10", stickyRefs: "text image"});
const stage = {
  dataset: {stickyGap: "80"},
  querySelectorAll: selector => selector === "[data-win]" ? [title, text, image] : [title],
  getBoundingClientRect() {
    reads++;
    return {top: origin - window.scrollY};
  },
};

class ResizeObserver {
  constructor(callback) { measure = callback; }
  observe(el) { observed.add(el); }
}

const window = {
  ResizeObserver, scrollY: 30,
  addEventListener(event, listener) { events[event] = listener; },
};
runInNewContext(script, {
  window, ResizeObserver,
  document: {querySelector: selector => selector === ".sww-stage[data-responsive]" ? stage : null},
  requestAnimationFrame: callback => frames.push(callback),
});
assert.deepEqual(observed, new Set([stage, title, text, image]));

function scroll(y) {
  const before = reads;
  window.scrollY = y;
  events.scroll();
  events.scroll();
  assert.equal(frames.length, 1, "one callback per frame");
  frames.shift()();
  assert.equal(reads, before, "scroll must use cached anchors");
}

function position(shift, pinned) {
  assert.equal(title.style.transform || "", shift ? `translateY(${shift}px)` : "");
  assert.equal(title.dataset.pinned, pinned ? "1" : undefined);
}

// Pin at 125 + 25 - 10 = 140. Release at 125 + 540 - 40 - 10 = 615.
scroll(139); position(0, false);
scroll(180); position(40, true);
scroll(700); position(475, false);
scroll(570); position(475, false); // still in release hysteresis
scroll(535); position(395, true);
scroll(0); position(0, false);
scroll(900); position(475, false); // jump across both boundaries
scroll(0); position(0, false);

// Reflow can change the origin and which reference ends last, without scrolling.
scroll(470);
origin = 155;
text.height = 40;
measure();
position(215, false);
image.height = 600;
measure();
position(300, true);

// No available travel after the referenced group shrinks.
image.top = text.top = 0;
image.height = text.height = 20;
measure();
position(0, false);
console.log("Sticky client tests passed");
