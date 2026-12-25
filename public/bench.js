'use strict';

// Latency spike page. It renders whatever Racket sends back and records two
// timings per key: `rt` is the bridge round trip, `paint` is the time until
// the next animation frame after the text was updated. The local-mode
// numbers are the floor with no bridge at all. Analysis happens in Racket;
// this file only collects and displays.

const line = document.getElementById('line');
const input = document.getElementById('input');
const status = document.getElementById('status');
const rows = document.getElementById('rows');
const imeBox = document.getElementById('ime');
const transport = window.__glz1 ? 'native' : 'http';

document.getElementById('transport').textContent = `transport: ${transport}`;

const samples = { ping: [], key: [], keyToPaint: [], localKey: [], localKeyToPaint: [] };
const imeLog = [];
let localMode = false;
let composing = false;
let compositionStart = 0;
let summary = null;

function pct(sorted, q) {
  if (!sorted.length) return NaN;
  return sorted[Math.min(sorted.length - 1, Math.floor(q * sorted.length))];
}

function live(label, values) {
  const s = [...values].sort((a, b) => a - b);
  return [label, s.length, pct(s, 0.5), pct(s, 0.95), pct(s, 0.99), s[s.length - 1]];
}

function renderStats() {
  const table = summary
    ? [
        ['ping', summary.ping], ['key', summary.key], ['key-to-paint', summary.keyToPaint],
        ['local-key', summary.localKey], ['local-key-to-paint', summary.localKeyToPaint]
      ].map(([label, s]) => [label, s.count, s.p50, s.p95, s.p99, s.max])
    : [
        live('ping', samples.ping), live('key', samples.key), live('key-to-paint', samples.keyToPaint),
        live('local-key', samples.localKey), live('local-key-to-paint', samples.localKeyToPaint)
      ];
  rows.replaceChildren();
  for (const [label, n, p50, p95, p99, max] of table) {
    const tr = document.createElement('tr');
    for (const value of [label, n, p50, p95, p99, max]) {
      const td = document.createElement('td');
      td.textContent = typeof value === 'number' && !Number.isInteger(value) ? value.toFixed(2) : value;
      tr.append(td);
    }
    rows.append(tr);
  }
}

// WebKit stops calling requestAnimationFrame while the window is not on
// screen in front, so a run started unattended would wait forever on its
// first frame. Wait once, with a limit; after a frame fails to arrive the
// run carries on without paint samples and says so in the report.
let framesSeen = true;

function nextFrame() {
  if (!framesSeen) return Promise.resolve(false);
  return new Promise(resolve => {
    let settled = false;
    const timer = setTimeout(() => {
      if (settled) return;
      settled = true;
      framesSeen = false;
      resolve(false);
    }, 250);
    requestAnimationFrame(() => {
      if (settled) return;
      settled = true;
      clearTimeout(timer);
      resolve(true);
    });
  });
}

function record(bucket, paintBucket, t0) {
  const rt = performance.now() - t0;
  samples[bucket].push(rt);
  return nextFrame().then(painted => {
    if (painted) samples[paintBucket].push(performance.now() - t0);
    renderStats();
  });
}

// The bridge path: Racket owns the text, the page shows what comes back.
async function bridgeEdit(action) {
  const t0 = performance.now();
  const result = await action();
  line.textContent = result.text;
  return record('key', 'keyToPaint', t0);
}

function localEdit(text) {
  const t0 = performance.now();
  line.textContent += text;
  return record('localKey', 'localKeyToPaint', t0);
}

async function type(ch) {
  return localMode ? localEdit(ch) : bridgeEdit(() => glaze.api.editInsert({ ch }));
}

async function backspace() {
  return localMode ? localEdit('\b') : bridgeEdit(() => glaze.api.editBackspace());
}

async function burst(n) {
  await glaze.api.ping();
  for (let i = 0; i < n; i++) {
    const t0 = performance.now();
    await glaze.api.ping();
    samples.ping.push(performance.now() - t0);
    if (i % 10 === 0) renderStats();
  }
}

async function script(n) {
  status.textContent = 'Running benchmark…';
  await burst(n);
  line.textContent = '';
  await glaze.api.editClear();
  const text = 'the quick brown fox jumps over the lazy dog ';
  for (let i = 0; i < n; i++) await bridgeEdit(() => glaze.api.editInsert({ ch: text[i % text.length] }));
  line.textContent = '';
  const wasLocal = localMode;
  localMode = true;
  for (let i = 0; i < n; i++) await localEdit(text[i % text.length]);
  localMode = wasLocal;
  return sendReport('auto');
}

async function sendReport(kind) {
  const report = {
    kind, transport, auto: kind === 'auto', frames: framesSeen,
    platform: navigator.platform, userAgent: navigator.userAgent, dpr: devicePixelRatio,
    ping: samples.ping, key: samples.key, keyToPaint: samples.keyToPaint,
    localKey: samples.localKey, localKeyToPaint: samples.localKeyToPaint,
    ime: imeLog
  };
  summary = await glaze.api.benchReport({ report });
  renderStats();
  status.textContent = `Reported (${transport}). ${summary.ime.length} IME events.` +
    (framesSeen ? '' : ' Window not visible: no frames arrived, paint numbers left out.');
}

// ---- input capture ----

input.addEventListener('keydown', async event => {
  document.getElementById('last').textContent =
    `last key: ${event.key} code=${event.code} ctrl=${event.ctrlKey} meta=${event.metaKey} alt=${event.altKey}`;
  if (composing) return;
  if (event.ctrlKey || event.metaKey || event.altKey) return;
  if (event.key === 'Enter') {
    event.preventDefault();
    await type('\n');
  } else if (event.key === 'Backspace') {
    event.preventDefault();
    await backspace();
  } else if (event.key.length === 1) {
    event.preventDefault();
    await type(event.key);
  }
  input.value = '';
  input.focus();
});

input.addEventListener('input', () => {
  // Plain keys are handled on keydown; anything reaching here without a
  // composition would otherwise be lost, so route it through the core too.
  if (composing || input.value === '') return;
  const text = input.value;
  input.value = '';
  type(text);
});

input.addEventListener('compositionstart', () => {
  composing = true;
  compositionStart = performance.now();
});

input.addEventListener('compositionend', event => {
  composing = false;
  imeLog.push({ data: event.data, composingMs: performance.now() - compositionStart });
  imeBox.textContent = `IME: ${imeLog.map(e => `${e.data} (${e.composingMs.toFixed(0)} ms composing)`).join(' · ')}`;
  input.value = '';
  if (event.data) type(event.data);
});

document.getElementById('workspace').addEventListener('pointerup', () => input.focus());
document.getElementById('run').addEventListener('click', () => script(200));
document.getElementById('toggle-local').addEventListener('click', event => {
  localMode = !localMode;
  event.target.textContent = `Local mode: ${localMode ? 'on' : 'off'}`;
});
document.getElementById('clear').addEventListener('click', async () => {
  line.textContent = '';
  await glaze.api.editClear();
  input.focus();
});

input.focus();
renderStats();
window.onerror = (m, s, l) => { document.getElementById('last').textContent = 'ERROR ' + m + ' @' + l; };
glaze.api.config().then(c => { document.getElementById('last').textContent = 'config ok'; if (c.auto) script(200).catch(e => { document.getElementById('last').textContent = 'BENCH FAILED ' + e; }); }).catch(e => { document.getElementById('last').textContent = 'config FAILED ' + e; });
