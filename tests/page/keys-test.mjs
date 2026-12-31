// The page's half of the key contract: what a KeyboardEvent becomes on the
// wire. Plain node, no DOM: `node tests/page/keys-test.mjs`.

import { readFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { dirname, join } from 'node:path';
import assert from 'node:assert';

const here = dirname(fileURLToPath(import.meta.url));
const src = readFileSync(join(here, '..', '..', 'public', 'keys.js'), 'utf8');
const { keySpec } = new Function(`${src}; return globalThis.burinKeys;`)();

const key = (k, mods = {}) => ({ key: k, ctrlKey: false, metaKey: false, altKey: false, ...mods });

const cases = [
  ['a', {}, 'a'],
  ['中', {}, '中'],
  ['A', { shiftKey: true }, 'A'],
  ['Escape', {}, 'escape'],
  ['Enter', {}, 'return'],
  [' ', {}, 'space'],
  ['ArrowLeft', {}, 'left'],
  ['x', { ctrlKey: true }, 'C-x'],
  ['x', { ctrlKey: true, altKey: true }, 'C-M-x'],
  ['X', { ctrlKey: true, shiftKey: true }, 'C-x'],
  ['Escape', { altKey: true }, 'M-escape'],
  ['Tab', { ctrlKey: true }, 'C-tab'],
  ['s', { metaKey: true }, 'C-s'],
  ['Unidentified', {}, null]
];

let failed = 0;
for (const [k, mods, want] of cases) {
  const got = keySpec(key(k, mods));
  if (got !== want) {
    failed += 1;
    console.error(`keySpec(${JSON.stringify(k)} ${JSON.stringify(mods)}) = ${JSON.stringify(got)}, want ${JSON.stringify(want)}`);
  }
}

// Meta and Control are the same prefix, and never doubled.
assert.strictEqual(keySpec(key('x', { ctrlKey: true, metaKey: true })), 'C-x');

if (failed > 0) {
  console.error(`${failed}/${cases.length} key cases failed`);
  process.exit(1);
}
console.log(`${cases.length} key cases passed`);
