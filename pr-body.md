A region was only ever killed or copied. There was no key that moved by a word,
no key that took one, and no way to say "sort these lines" or "lowercase this
paragraph" without leaving for a shell. In an editor that writes its own source
that gap is the one you feel first, because the daily work is exactly moving over
and rewriting bits of text.

So this adds the word keys and the region rewrites, and it fixes the undo bug
that the rewrites walked straight into.

**Words.** `M-f`, `M-b`, `M-d`, `M-backspace`, with a count. The rules live in
`core/text.rkt`, on a string: letters, digits, `_`, `-`, `'`, and `?`/`!` because
they end a Racket name. That last choice has a cost — in prose "hello!" is one
word — and it is the choice a code editor makes, the same one Emacs makes in a
Lisp buffer. The editor only translates between an index into the buffer's text
and a point, which is why a word may end on the line below.

**Regions.** `C-x C-u` upcase, `C-x C-l` downcase, `M-x capitalize-region`,
`M-x sort-lines`, `reverse-lines`, `delete-duplicate-lines`, and `flush-lines` /
`keep-lines`, which ask for a regexp. All five shapes are one shape: take the
region's text, hand it to a function from text to text, put the answer back. The
newline that ended a region is part of its text and not an empty last line, so
sorting a region that ended in a newline does not glue it to the line below. An
unchanged rewrite says "No change to the region" rather than leaving an undo step
that looks like work, and a pattern that will not compile is a message, not a
crash.

**The bug.** A grouped change that deletes and then inserts — a replacement, any
region rewrite — undid to a fragment instead of to what it replaced. `record!`
took a fresh snapshot on every edit whose key differed from the group's, so the
group's first snapshot, the only one that mattered, was replaced by the
half-deleted state. `buffer-group` now keeps the first snapshot and ignores later
keys; the state before the unit is what an undo unit means.

Tests: 200 core cases, 11 of them new — 5 for the rules of a word and of a
region's lines in `tests/core/text-test.rkt`, 5 command cases in `editor-test`
(the word keys through the same key entry point the page uses, the region
rewrites, the flush/keep minibuffer flow and its bad-pattern message), and one
in `buffer-test` for the undo bug, which is the case that would have caught it.
`raco glaze schema check` compatible, 5 run cases and 14 key cases in the page
harness.
