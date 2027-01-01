'use strict';

// The page is a terminal. Racket renders a grid of cells and sends runs; this
// file paints those runs and forwards keys. It keeps no editing state: no
// text, no cursor, no decisions — if it disagrees with the core, the core wins
// and the next frame corrects the screen.

const canvas = document.getElementById('grid');
const input = document.getElementById('input');
const modeLine = document.getElementById('mode');
const ctx = canvas.getContext('2d', { alpha: false });

const FONT_STACK = '"Cascadia Mono", Consolas, "DejaVu Sans Mono", "Courier New", monospace';
const FONT_SIZE = 15;

const dark = matchMedia('(prefers-color-scheme: dark)');
let palette = {};

function loadPalette() {
  palette = dark.matches
    ? { surface: '#1e1f22', ink: '#e8eaed', dim: '#9aa0a6', accent: '#8ab4f8', modeBg: '#2c2e33', modeInk: '#e8eaed',
        string: '#a5d6a7', keyword: '#c792ea', number: '#f0b37e' }
    : { surface: '#ffffff', ink: '#202124', dim: '#6b7280', accent: '#1a73e8', modeBg: '#e8eaed', modeInk: '#202124',
        string: '#1e8e3e', keyword: '#7b1fa2', number: '#b45309' };
  document.body.style.background = palette.surface;
}

dark.addEventListener('change', () => { loadPalette(); repaintAll(); });

let cellW = 8;
let cellH = 21;
let cols = 80;
let rows = 24;
let frame = null;        // last full frame, so a repaint needs no round trip
let runs = [];           // every run received so far

function measure() {
  ctx.font = `${FONT_SIZE}px ${FONT_STACK}`;
  // Ten cells averaged: one glyph's advance is rounded by the shaper, and a
  // per-cell error multiplied by eighty columns walks the text off the row.
  cellW = ctx.measureText('MMMMMMMMMM').width / 10;
  cellH = Math.ceil(FONT_SIZE * 1.45);
}

// The core's width table, mirrored: the page has to advance the pen by the
// same number of cells the core used, or the row drifts after the first CJK
// character. Keep these ranges in step with core/width.rkt.
const WIDE = /[\u1100-\u115F\u2E80-\u303E\u3041-\u33FF\u3400-\u4DBF\u4E00-\u9FFF\uA000-\uA4CF\uAC00-\uD7A3\uF900-\uFAFF\uFE30-\uFE4F\uFF00-\uFF60\uFFE0-\uFFE6]|[\u{1F300}-\u{1FAFF}]/u;
const ZERO = /[\u0300-\u036F\u200B-\u200F\uFE00-\uFE0F]/u;

function cellWidth(ch) {
  if (ZERO.test(ch)) return 0;
  return WIDE.test(ch) ? 2 : 1;
}

function styleOf(attr) {
  switch (attr) {
    case 'cursor': return { bg: palette.accent, fg: palette.surface };
    case 'mode-line': return { bg: palette.modeBg, fg: palette.modeInk };
    case 'gutter': return { bg: null, fg: palette.dim };
    case 'comment': return { bg: null, fg: palette.dim };
    case 'string': return { bg: null, fg: palette.string };
    case 'keyword': return { bg: null, fg: palette.keyword };
    case 'number': return { bg: null, fg: palette.number };
    case 'paren': return { bg: null, fg: palette.dim };
    default: return { bg: null, fg: palette.ink };
  }
}

function clear() {
  ctx.fillStyle = palette.surface;
  ctx.fillRect(0, 0, canvas.clientWidth, canvas.clientHeight);
}

function paintRun(run) {
  const { bg, fg } = styleOf(run.attr);
  const chars = [...run.text];
  const widths = chars.map(cellWidth);
  const cells = widths.reduce((a, b) => a + b, 0);
  const x = run.x * cellW;
  const y = run.y * cellH;
  if (bg) {
    ctx.fillStyle = bg;
    // A blank run (the mode line is mostly spaces) still needs its cells painted.
    ctx.fillRect(x, y, Math.max(cells, 1) * cellW, cellH);
  }
  ctx.fillStyle = fg;
  ctx.textBaseline = 'top';
  let pen = run.x;
  chars.forEach((ch, i) => {
    if (widths[i] > 0) ctx.fillText(ch, pen * cellW, y);
    pen += widths[i];
  });
}

function paint(list) {
  for (const run of list) paintRun(run);
}

function repaintAll() {
  clear();
  paint(runs);
}

function applyFrame(next) {
  if (next.full) {
    runs = next.runs;
    clear();
  } else {
    runs = burinRuns.mergeRuns(runs, next.runs);
  }
  frame = next;
  paint(next.runs);
  modeLine.textContent = `${next.cursor.mode} mode, line ${next.cursor.line + 1}, column ${next.cursor.col + 1}`;
  // A terminal prints while nobody types, so the page has to look on its own.
  // The flag comes from the core: polling stops the moment no terminal is live.
  setLive(!!next.live);
}

let liveTimer = 0;
function setLive(on) {
  if (on && !liveTimer) {
    liveTimer = setInterval(() => {
      send(async () => applyFrame(await glaze.api.frame()));
    }, 200);
  } else if (!on && liveTimer) {
    clearInterval(liveTimer);
    liveTimer = 0;
  }
}

function fit() {
  const dpr = window.devicePixelRatio || 1;
  const w = canvas.clientWidth || window.innerWidth;
  const h = canvas.clientHeight || window.innerHeight;
  canvas.width = Math.round(w * dpr);
  canvas.height = Math.round(h * dpr);
  ctx.setTransform(dpr, 0, 0, dpr, 0, 0);
  cols = Math.max(20, Math.floor(w / cellW));
  rows = Math.max(4, Math.floor(h / cellH));
}

// ---- keys ----
//
// The bridge carries the core's own key notation, so the page never invents
// one: keys.js owns that mapping. One promise chain keeps the diffs in order,
// because a diff only makes sense on the frame that came before it.

let queue = Promise.resolve();
function send(fn) {
  queue = queue.then(fn).catch(err => {
    modeLine.textContent = `bridge error: ${err.message}`;
  });
  return queue;
}

function key(event) {
  const spec = burinKeys.keySpec(event);
  if (spec === null) return;
  event.preventDefault();
  send(async () => applyFrame(await glaze.api.key({ spec })));
}

// Keys are taken on the document, not on the textarea: the textarea exists for
// IME composition and focus, but a keystroke must arrive even if focus drifted
// to the body (which is what a click on the canvas used to cause).
document.addEventListener('keydown', event => {
  if (event.isComposing) return;   // the IME owns these keys
  key(event);
});

// The canvas swallows clicks and the window can lose focus on the input, so
// the caret is put back before every key: without focus the browser sends
// nothing to the page at all.
function refocus() {
  input.focus({ preventScroll: true });
}
window.addEventListener('focus', refocus);
input.addEventListener('blur', () => setTimeout(refocus, 0));
document.addEventListener('mousedown', refocus);

// Composition commits text, not keys: the IME decided the characters, so they
// go straight into the buffer as text.
input.addEventListener('compositionend', event => {
  const s = event.data;
  if (s) send(async () => applyFrame(await glaze.api.text({ s })));
  input.value = '';
});

input.addEventListener('input', () => { input.value = ''; });
input.focus();
canvas.addEventListener('click', () => input.focus());

// ---- boot ----

async function start() {
  loadPalette();
  measure();
  fit();
  const config = await glaze.api.config();
  // The window size decides the grid: cells are the unit, not pixels.
  applyFrame(await glaze.api.resize({ width: cols, height: rows }));
  modeLine.textContent = `${config.mode} mode, ${config.transport} transport`;
}

let resizeTimer = 0;
window.addEventListener('resize', () => {
  clearTimeout(resizeTimer);
  resizeTimer = setTimeout(() => {
    measure();
    fit();
    send(async () => applyFrame(await glaze.api.resize({ width: cols, height: rows })));
  }, 120);
});

start();
