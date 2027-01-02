// The page's copy of the screen, as runs of cells. A full frame replaces it; a
// diff names the cells it replaces and leaves the rest alone. Kept free of the
// canvas so it can be tested in node (tests/page/runs-test.mjs).

function placeOf(run) {
  return `${run.y}:${run.x}`;
}

function mergeRuns(runs, diff) {
  const byPlace = new Map(runs.map(run => [placeOf(run), run]));
  for (const run of diff) byPlace.set(placeOf(run), run);
  return [...byPlace.values()].sort((a, b) => a.y - b.y || a.x - b.x);
}

globalThis.burinRuns = { mergeRuns };
