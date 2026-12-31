// The page's screen bookkeeping: a diff must land exactly on the cells it
// names and leave every other cell alone. `node tests/page/runs-test.mjs`.

import { readFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { dirname, join } from 'node:path';
import assert from 'node:assert';

const here = dirname(fileURLToPath(import.meta.url));
const src = readFileSync(join(here, '..', '..', 'public', 'runs.js'), 'utf8');
const { mergeRuns } = new Function(`${src}; return globalThis.burinRuns;`)();

const run = (y, x, text, attr = 'default') => ({ y, x, text, attr });

// A full frame, then the diff a keypress would send.
const full = [run(0, 0, 'abc'), run(1, 0, 'def')];
const diff = [run(1, 1, 'E', 'cursor')];

const merged = mergeRuns(full, diff);
assert.deepStrictEqual(merged.map(r => [r.y, r.x, r.text, r.attr]),
  [[0, 0, 'abc', 'default'], [1, 0, 'def', 'default'], [1, 1, 'E', 'cursor']],
  'a diff must not replace a run at a different column');

// The same cell twice: the newer one wins, and does not duplicate.
const replaced = mergeRuns([run(0, 0, 'old'), run(0, 4, 'tail')], [run(0, 0, 'new')]);
assert.strictEqual(replaced.length, 2);
assert.strictEqual(replaced[0].text, 'new');

// Order is by row then column, whatever order the diff arrived in.
const ordered = mergeRuns([], [run(2, 0, 'c'), run(0, 5, 'b'), run(0, 0, 'a')]);
assert.deepStrictEqual(ordered.map(r => `${r.y}:${r.x}`), ['0:0', '0:5', '2:0']);

// An empty diff changes nothing.
assert.deepStrictEqual(mergeRuns(full, []), full);

console.log('5 run cases passed');
