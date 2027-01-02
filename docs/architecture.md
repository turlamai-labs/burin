# Architecture

Status: the core is implemented (`core/`, tests in `tests/core`) and the window
runs on it: the page paints the frame the core renders and forwards keys
(`main.rkt`, `public/`). See `docs/plugins.md` for the extension contract.

## Model

Emacs is a Lisp machine with its own screen. Burin keeps that model and
replaces the screen:

| Layer | Owner | Runs |
| --- | --- | --- |
| Editing core: buffers, cursor, marks, registers, undo tree, keymaps, modal grammar, modes, hooks, minibuffer, command dispatch | Racket | synchronously, on the keystroke path |
| Background work: LSP, indexing, search, git, processes | Racket | in places, off the keystroke path |
| Rendering: a grid of line, column, character and attribute | system WebView through Glaze | dumb; no editing logic |
| Input: key events and IME composition | page | forwarded uninterpreted to the core |

The page renders a frame diff computed by the core. It is a terminal
model, the same one Neovim uses; xterm.js shows a DOM grid renders
thousands of changed cells per frame.

## Why not the alternatives

- **`racket/gui` `text%`**: cannot hold large files or CJK widths, and a
  native renderer is the path that made Emacs's three ports diverge.
- **A JavaScript editing engine in the page** (CodeMirror): less work,
  but the core would not be Racket and synchronous user code on the
  keystroke path would be lost.
- **A first-party native renderer**: the best feel and the largest cost;
  it is the Emacs redisplay problem again.

## Decisions

- **Vim grammar is the default editing language**, an Emacs-style keymap
  is a second grammar over the same commands. Commands are a grammar
  (operator, motion, text object, count, register), not a key table.
- **Self-insert and motions stay on the Racket side of the bridge.**
  Whether simple edits must be short-circuited in the page is decided by
  the spike: budget p99 below 10 ms.
- **Two extension tiers.** Racket for everything. Typing-time reactions
  (completion, electric behavior) run only if they fit the keystroke
  budget; otherwise they are asynchronous.

## DrRacket heritage

Taken as libraries: `drracket/check-syntax` for binding arrows and
rename, `racket/sandbox` for the REPL model, the `#lang` `get-info`
hooks for coloring and indentation. Taken as an idea only: rich values,
which render as SVG or HTML instead of `racket/gui` snips.

## Open questions

- IME composition in the grid model: the page commits composed text through
  `api/text` after `compositionend`, and the core inserts it as text; selecting
  candidates and the preedit underline are still the browser's rendering, not
  the grid's.
- Windows host loop latency: the Glaze pump fixes (glaze #288 Windows, #295
  macOS) are still open upstream, so the p99 budget is measured, not met.

## Frame encoding

Decided: the core renders a grid of cells and sends runs, not cells. A run is
`{y, x, text, attr}` in JSON, and each keystroke sends only the runs that
changed plus the cursor. A plain line is one run, so the bridge cost tracks the
number of changed stretches, not the screen size. The cursor, the mode line and
the echo area are part of the same grid.

`attr` is one of `default`, `cursor`, `mode-line`, `gutter`, `echo`. A run is
painted whole, so a run whose attribute changed repaints its text too.

## Window and the bridge

`main.rkt` owns the routes; the page owns nothing but pixels and the keyboard:

| Route | Called on | Answers |
| --- | --- | --- |
| `GET api/config` | load | grid size, mode, transport |
| `POST api/resize {width,height}` | load and window resize | the whole frame |
| `POST api/key {spec}` | every keystroke | the diff |
| `POST api/text {s}` | IME commit | the diff |
| `POST api/open {path}` | open a file | the whole frame |
| `GET api/frame` | forced repaint | the whole frame |
| `GET api/ping` | latency probe | a timestamp |

The size the page asks for is in cells, worked out from the cell width it
measures; the window size in pixels never reaches the core. Anything that can
make every previously sent run wrong — a resize, an open — answers with
`full: true` instead of a diff.

Key notation travels as the core's own (`C-x`, `M-x`, `escape`, `space`, `中`),
never as a browser key code, so the page cannot disagree with the core about
what a chord is. The page's three modules carry the parts that can be tested
without a browser: `keys.js` (event to notation), `runs.js` (how a diff merges
into the screen), `grid.js` (measuring cells, painting, focus, IME).

Cell width is the core's table (`core/width.rkt`), mirrored in `grid.js`: a CJK
character occupies two cells and a zero-width mark none. If the two tables
disagree, the row drifts after the first wide character, so a change to one is
a change to the other.

## Session and recent files

The files that were open, and the ones opened lately, live in one data file under
`BURIN_STATE` (default: `pref-dir/burin`, next to `init.rkt`). The file is read,
never loaded: a truncated or hand-broken file is an empty session, not a crash.
The session is written on a quit the user asked for, so a crash leaves the
previous session intact; `restore-session?` in an init file turns the restore
off, and `M-x recent-files` lists what has been opened.

## Highlighting

Colour is an attribute per run, so it costs the page nothing: `core/highlight.rkt`
returns the spans of a line that are not plain text — comments, strings,
numbers, parens and a keyword list — and the renderer paints them over the plain
line at the columns the tabs actually put them in. A language is chosen from the
file name and only decides comment syntax, whether `'` starts a string, and which
keywords are in play; one keyword table serves every dialect, because a lisp word
that is also a C word costs nothing to colour twice.

There is deliberately no parser here: a half-typed string must not paint the rest
of the file, and a full grammar per language belongs in a plugin, not in the
renderer.

## Project tree

`M-x project-tree` puts the project's files in a pane beside the code. The tree
is a buffer of indented names, and the row it came from is kept in the editor's
options, so `M-x open-at-point` on a line opens the file that line names instead
of guessing from a basename. `core/tree.rkt` is a pure function from a directory
to rows: skipped directories (`.git`, `node_modules`, compiled output) are named
once, separators are normalized so Windows and POSIX produce the same text, and
the result is capped so a huge repository cannot flood a buffer.

The tree is also where files are made, renamed and deleted (`M-x tree-new-file`,
`tree-new-directory`, `tree-rename`, `tree-delete`), because that is the view a
person already has of the project. `core/tree.rkt` keeps the operations beside
the listing and returns either the new path or a reason: a name that is already
taken is refused rather than overwritten, the project root can never be deleted
however it is spelled, and deleting a directory says that it takes its contents
with it before the minibuffer accepts the word `yes`. Path equality there is
compared as flattened text, since Windows will call `core/one.rkt` and
`core\one.rkt` different paths and that difference is exactly the kind that
deletes the wrong thing. `tree-rename` rewrites the path and name of every buffer
visiting the old name, so saving afterwards writes to the file that exists.

A tree lists empty directories too. Otherwise a directory would vanish the moment
it was made, and `tree-new-directory` would look like it had failed.

## Outline

`M-x outline` puts the current file's definitions in a pane beside it: one line
per top-level form that names something, as `path:line: kind name`. The list is
the shape `open-at-point` already follows, so getting from the list to the
definition is the same command as getting from a search hit or a git status line,
and there is one way to jump instead of three.

`core/outline.rkt` is the reader's view, not the expander's: it blanks the
`#lang` line (which would otherwise make `read-syntax` read the whole file as one
module) and then reads one datum at a time, taking the line from the syntax
object rather than from the port. A file that stops being Racket keeps the
definitions it had already read and stops there, because an outline is a
convenience and a half-written form is a person mid-sentence, not an error.

The jump is a line number, not a position: `open-at-point` resolves the path
against the project root, or uses it as given when it is absolute, which is what
lets a panel name a file from anywhere.

## Windows and layout

Windows are a tree in the editor state, not a part of the page: a leaf is
`(window buffer top)` and a split is `('h kid ...)` or `('v kid ...)`, where a kid
is a weight and a node. Splits divide their rectangle in proportion to those
weights, and `core/state.rkt` turns the tree into rectangles (`pane-rects`); a
fresh split gets equal weights, so it divides evenly, and the extra cell of an odd
rectangle goes to the first pane. Each pane paints its own text rows and its own
mode line, and only the active window paints a cursor, so two panes on the same
file stay distinguishable.

`C-x 2` and `C-x 3` split below and right, `C-x o` moves between windows, and
`C-x 0` / `C-x 1` close one or all others. Point stays in the buffer, so two
windows on one buffer share it; the split is useful because the second pane can
be pointed at another file. The frame reports a `panes` array for tests, but the
page needs nothing new: it already paints runs at absolute coordinates.

`C-x ^` makes the current pane a row taller, `C-x }` and `C-x {` make it wider or
narrower; `M-x shrink-window` is the shorter direction, and a prefix count is how
many cells. A resize is one kid's weight solved so that kid occupies exactly the
cells asked for while its neighbours keep theirs — the layout is still proportional,
so the same pane keeps its share when the window itself is resized. Refusing is a
real answer: a pane cannot grow out of a neighbour with nothing to give, and the
frame is not allowed to shrink a pane to nothing.

## Running commands

`core/run.rkt` is the whole of it: a command line splits on whitespace with
double quotes grouping (no shell, no `cmd.exe`, no surprises), the program runs
with the editor's ports bound to string ports so both streams are captured, and
the result is a hash of exit code and output. Builds and one-off commands are
the same call — `M-x compile` and `M-x shell-command` differ only in the buffer
they write and in whether they offer the project's own command (`make`,
`npm test`, `raco make main.rkt`, in that order of preference).

Diagnostics are the interesting half. `parse-diagnostics` accepts
`path:line:column: message` and `path:line: message`, and refuses everything
else: a line only counts when the file it names exists. That keeps `note: 3
warnings` from becoming a place to go, which is what makes `M-g n` usable after
a failed build. The places go into the same `search-matches` list the project
search fills, so the editor has one error list and one key to walk it, whoever
produced it — and the jump message names the file and line it moved to.

## Modes, and the switches beside them

A major mode names a language: its label, its keymap, the extensions it claims,
its comment syntax. A minor mode is the other half — a switch, off until someone
turns it on, that can be on beside any major mode. `core/modes.rkt` holds both
registries; the editor holds only which minor modes are on, as an option, so a
buffer's modes are part of its state and a switch survives a buffer switch.

The two contribute keymaps by the same rule: `editor-keymaps` appends the
transient layers (query-replace), then the active minor modes' keymaps, then the
major mode's, and the first keymap with something to say wins. A minor mode can
therefore add a key without taking one away. The mode line shows each active
minor mode's lighter, because a key that suddenly means something else has to be
visible on screen.

## What a plugin registers, it can lose

The registry records an owner with every entry, and forgetting is by owner:
`plugin-forget!` drops a package's commands from the command table, its major and
minor modes from the mode registries, its functions from every hook they were on,
and its slots from the panel list. That single operation is what reload, disable
and enable are made of, and it is why a second activate cannot stack a second
copy of anything.

Forgetting cannot reach into state it does not own, so two callers meet it
halfway. A buffer's minor-mode switch list may name a mode the registry no longer
has, and `editor-keymaps` skips it, so a forgotten plugin leaves no key behind. A
keymap may name a command that is gone, and `editor-run!` says `~a is not a
command any more` instead of raising: a key outlives the plugin that gave it to
you, and that is a message, not a crash.

## Panels from plugins
A plugin does not draw; it registers a renderer with `(hash-ref ctx 'slot)` and
the editor decides where text goes. `M-x show-panel <name>` renders into
`*Panel: <name>*` in the other window — the same placement the project tree
uses, so there is one rule for "show me something beside this file" — and
`M-x refresh-panel` redraws from inside the panel. A renderer returns a string
or a list of lines. It runs inside a handler: a plugin that throws loses its own
panel and nothing else. Slots are registry entries, not a side table, so
`reset-plugins!` forgets them with commands, modes and hooks, and `M-x panels`
can name each slot's owner.

Reading is a permission, so the context hands out `read-buffer` and
`buffer-names` only to plugins that declared `buffer-read`; a plugin without it
gets an error, not text. The value of the slot point is that a plugin's UI is
data — text — so the page, the renderer and the tests need no plugin-specific
path.

## A language server, asked questions

`core/lsp.rkt` is a JSON-RPC client, not a language implementation. A message is
a `Content-Length` header, a blank line and that many bytes; `lsp-decode` returns
the frames it can read and leaves a partial one for the next read, so a read that
split a message is not an error. Requests carry an id and are answered or not;
notifications carry none and are collected.

The editor asks two things it can show without a UI of its own: `M-x
lsp-definition` opens the file the server names and puts point on the line, and
`M-x lsp-hover` puts what the name means into `*Hover*` — leaving point in the
file, since an answer is worth keeping but not worth leaving your code for.
`M-x lsp-diagnostics` lists what the server published. Those diagnostics join the
same error list a build fills, so `M-g n` walks them without learning anything
new. The server is started on demand from `BURIN_LSP` (`M-x language-server`),
one per editor, told the whole buffer each time rather than a diff, and stopped
with `M-x lsp-stop`.

Two details are worth naming. URIs are percent-encoded byte by byte, so a file
name in Chinese survives the trip in both directions. And a server's error
stream is read to the end by a thread of its own: a full pipe would stop the
server, and a server that dies without a word is the hardest kind to explain —
its last words are used in the error message instead.

Positions are buffer columns, not UTF-16 code units, so a line holding an emoji
or wide characters can land a column or two off. Full incremental sync and UTF-16
offsets are the price of a protocol layer; the editor pays the small part of it
and says so here rather than pretending otherwise.

## A terminal, without an event loop

The editor has no loop: it renders when a request arrives. A terminal therefore
cannot block for output. `core/terminal.rkt` starts the program with pipes
(`subprocess` with three `#f` streams), and `terminal-poll!` is a read that
returns whatever is ready — an empty string means nothing yet. Only whole lines
are decoded, so a multi-byte character split across two reads is never mangled,
and the program's stderr is shown in the same stream as its stdout, because a
terminal shows one thing.

Output is collected in `frame-payload`, the one moment the editor is looking
anyway, and appended to `*Terminal*`; if point was at the end it stays there.
`C-c C-c` sends the line under point. The frame carries `live`, so the page only
starts its 200 ms poll while a terminal is running and stops when the program
exits — an idle editor still makes no requests at all.

## Completion

`core/completion.rkt` holds the part of TAB that has no state: prefix matching,
the common prefix, how much of a word to accept, and path listing. The editor
supplies candidates by minibuffer *kind* — `command` for `M-x`, `buffer` for
`C-x b`, `file` for `C-x C-f`, `ex` for `:` — so one key completes every prompt
and a new prompt only has to name its kind.

## Searching

`/` and `?` are incremental: point moves on every keystroke and ESC puts it
back where the search began, which needs two hooks below the command layer
(`minibuffer-change-hook`, `minibuffer-cancel-hook`) because the minibuffer
changes and cancels in `modal.rkt`. Accepting a search that already sits on a
match step past it, so `/` keeps Vim's meaning of "the next one".

`M-x project-search` shells out to ripgrep and turns its output into a
`*Search*` buffer plus a list of positions; `M-g n` and `M-g p` walk that list.
`core/search.rkt` holds the parsing and the position arithmetic, so the jump
logic has tests that need no filesystem. ripgrep is a dependency of that one
command, not of the editor: without `rg` on PATH the command says so.

## Narrowing: a smaller buffer, not a copy

`C-x n n` narrows to the region, `C-x n w` widens again, and the text is never
copied: the buffer holds a `(first . last)` line range and `buffer-bounds` is the
one place that answers "which lines are in play". Everything follows from it, and
three things had to:

- Point. `buffer-point-set!` clamps into the range, so a motion that would leave
  it — `M->`, a line number above the range, `gg` — lands on the first or last
  visible line instead of escaping. Edits set point through the internal setter,
  so writing the text still happens where the text really is.
- The pane. `render-pane!` draws rows inside the range and shows the end-of-buffer
  `~` after the last one, because that is where this buffer now ends.
- Scrolling. `editor-ensure-visible!` clamps the first visible row into the range,
  so narrowing cannot leave a pane showing lines it must not show, and widening
  cannot leave the cursor off screen.

The mode line says `Narrow`, since a reader who cannot see the rest of the file
needs to know why. Narrowing is deliberately not session state: a window that
comes back narrowed, with no memory of why, is worse than one that comes back
whole.

## Asking about each match

`M-%` asks about every match in turn: `y` replaces this one and finds the next,
`n` keeps it and moves on, `!` takes this one and all the rest, `q` or ESC stops.
The interesting part is not the walk but the answer: `y` must not need a return,
so while the question is open the four keys are bound by a minor keymap and
everything else falls through to the modal grammar — a stray `dd` is not swallowed
by a prompt, and `C-g` is bound too, because a reader will press it.

The walk is state, not a loop: `editor-options` holds the from/to pair, the count
and whether it stopped, so a command that answers the question can pick the walk
up wherever it is. Each replacement is its own undo step, which is what makes
undo a way to back out of a `!` one match at a time. The previous
`minor-keymaps` value is saved before the first question and put back at the end,
even when the answer is "nothing to do".

`M-x replace`, on `M-x` and in ex as `%s/…/…/g`, stays the command that never
asks: it is the right tool for a careful script, and the wrong one for a reader
who wants to look at each hit.

## Words, and rewriting what a region says

`M-f`, `M-b`, `M-d` and `M-backspace` are the four keys that make a reader feel
at home, and the only interesting thing about them is the answer to "what is a
word". That answer lives in `core/text.rkt`, on a string, with no buffer and no
point: letters, digits, `_`, `-`, `'`, and `?`/`!` because they end a Racket name.
Counting `?` and `!` is a choice with a cost — in prose, "hello!" is one word —
and it is the choice a code editor makes; Emacs makes it too, in a Lisp buffer.
The editor only translates between an index into the buffer's text and a point,
which is why a word may end on the line below.

Case, order and line filters are one shape: take the region's text, hand it to a
function from text to text, put the answer back. Three details are deliberate:

- It is one undo unit covering both the delete and the insert, so `C-_` puts the
  whole region back. That is a promise the buffer has to keep, and it did not:
  a group whose second edit carried a different key replaced its own first
  snapshot with the half-deleted state, so undoing a rewrite restored a fragment.
  `record!` now keeps the first snapshot and ignores later keys.
- `split-lines`/`join-lines` treat the newline that ended a region as part of the
  text, not as an empty last line, so sorting a region that ended in a newline
  does not glue it to the line below.
- The region's text is compared before and after, and an unchanged rewrite says
  "No change to the region" instead of leaving an undo step that looks like work.

## Balanced forms, read the way the reader reads them

`C-M-f`, `C-M-b`, `C-M-k` and `C-M-u` need to know what a bracket is worth, and
a bracket is worth nothing on its own: a `(` after `#\` is a character, a `)`
inside a string is a parenthesis in a string, and `;` ends the line it is on.
Emacs answers this with a syntax table per mode. This editor has no syntax
tables yet, so the answer lives in `core/sexp.rkt`: one scanner over a string,
knowing strings with `\` escapes, `;` line comments, nested `#| |#`, `#;` datum
comments, character literals, and reader prefixes (`'`, `` ` ``, `,`, `,@`, `#'`).

Only two questions are asked of it, and they are not symmetric:

- Forwards is a straight read: at each construct, jump to its end. `sexp-forward`
  returns the index just past the next form. A `#;` in front of a form hides it,
  so `#;#| (a) |# (b)` has no form at all: the block comment is skipped, the
  `#;` hides `(b)`, and the answer is the end of the text.
- Backwards cannot be done by scanning left, because a closing `)` gives no clue
  whether it closes a list or sits inside a string, and an escaped quote looks
  like the start of one. So `sexp-backward` first reads the text forwards once
  and remembers two things: which bracket closes which, and where each string
  starts. Then going back is a lookup plus a walk over one atom. The pass is
  linear over buffer text, which is small; being wrong near a string is what
  would be expensive.

Two smaller decisions follow from what Emacs does, and are pinned by tests:

- At the end of a list, `C-M-b` goes to the list's opening bracket, not to the
  last atom inside it. Standing on the opening bracket, the next `C-M-b` goes to
  the atom before it, and then to its bracket.
- `C-M-u` (`backward-up-list`) uses the same index to find the innermost opening
  bracket that still contains point. At top level it says `Not inside a list`
  rather than jumping somewhere arbitrary.

`kill-sexp` skips blank space and comments first, so `C-M-k` on a line of its own
takes the form below it, and the whole kill is one undo step.

## Indentation: the depth the text is at

TAB in a Racket buffer reindents the line instead of typing spaces, and the
answer comes from `core/indent.rkt`, which looks at the text and nothing else.
The depth is the number of brackets open at the line's first character, two
spaces each — and two smaller rules that keep it from being annoying: a line
that begins with a closing bracket counts one level out, because that bracket
belongs to the form the line is leaving; and a line that begins inside a string
or a block comment is not touched at all, because its indentation was a choice
the author made inside a literal.

Nothing about the neighbouring line's indentation is consulted, which is what
makes the answer stable after a paste and cheap to test: the whole function is
text in, number out. `C-j` (`newline-and-indent`) breaks the line and asks the
same question for the new one, `M-x indent-region` and `M-x indent-buffer` walk
lines as one undo step, and a buffer with no rules — a `.txt` file, a scratch
buffer — keeps TAB's old meaning of four spaces.

The language comes from the buffer's path through `language-for-path`, the same
function the colouring uses, so a `.rkt` file indents and a `.c` file does not
pretend to.

## Comments: the marker, and the column

`M-;` is one key doing two things: it comments the region (or the line point is
on) and, when everything in it is already commented, it takes the comments back.
Both halves rest on one rule about columns: the marker goes where the line's code
begins, not at column zero and not wherever the previous line's marker was. A
block of nested code keeps its shape while it is commented out, which is the
whole point of commenting code out temporarily.

The marker itself comes from the colouring table — `;` for Racket and Lisp, `#`
for Python and YAML, `//` for C and its relatives — through
`line-comment-prefix-for-path`. A second table would only be a chance for the
two to disagree, and a file whose language has no line comments (plain text) says
`No comment syntax for this language` rather than inventing one.

Uncommenting is the same walk backwards and tolerates what people actually type:
a marker with no space after it comes off too, and a line that does not start
with the marker is left alone rather than mangled.

One Racket detail worth writing down: `M-;` cannot be spelled as a symbol literal
because `;` starts a comment anywhere outside a string, so the key is built with
`string->symbol`. The reader eats the rest of the line otherwise, which is a
confusing way to learn that lesson.

## Case, transposition, and a bracket that does not add up

`M-u`, `M-l` and `M-c` are one command with three functions. With a region they
rewrite it, which is what people expect after selecting; without one they take
the word after point and leave point after that word, so pressing `M-c` twice
capitalises two names in a row. "The word after point" starts at the first
non-blank character, so the spaces between words are never case-changed and a
count that spans two words (`M-u` twice, or a prefix argument) covers the blank
between them without touching it.

`C-t`, `M-t` and `C-M-t` are the smallest edits that are not replacements: two
things swap places and point ends up after the pair, which is what makes repeated
presses walk along a line. All three compute both ranges as indices first and
write once, so a failure in the middle cannot leave the text half-swapped, and
the whole swap is one undo step. The boundary rule matters more than it looks:
"M-t at the end of a word" means the word that just ended, not the one before
it, and "C-M-t after a form" means the form that just ended. Both are the answer
to "where does the thing before point end", so both start from the first
non-blank index at or before point.

`M-x check-parens` reuses the same scanner as the motion commands and reports the
first bracket that does not add up: an unmatched closer, a closer of the wrong
kind (naming the opener it tried to close), or an opener still open at the end of
the buffer — each with its line number. Strings, comments, `#;`-hidden forms and
`#\(` are not brackets, since the scanner already decided that question.

## Git and external tools

`M-x git-status` and `M-x git-diff-buffer` shell out to `git` and show the
answer in `*Git*` and `*Diff*`. Like ripgrep, git is a tool the editor drives,
not something it reimplements: `core/git.rkt` finds the repository, reads
`--porcelain` status and one file's diff, and the editor only renders text. A
missing `git` or a directory that is not a repository is a message, never an
error.

## Occur, and the same list without a file

`M-x occur` asks one buffer a question: which of your lines match this regexp.
The answer goes into `*Occur*` with line numbers, but the list behind it is the
same `search-matches` list a build and ripgrep fill, so `M-g n` and `M-g p` walk
it without learning a second set of keys.

The difference is where a match lives. Build and ripgrep matches are files to
open; occur matches are lines of the buffer you are in, which may be `*scratch*`
and have no file at all. The list therefore carries an optional `search-buffer`:
when it is set, a jump switches to that buffer instead of opening a path, and
every command that fills the list from files clears it.

## Keyboard macros: record the typing, not the commands

`C-x (` records, `C-x )` stops, `C-x e` replays; a count replays it that many
times. What is recorded is the key events themselves, in `editor-key!`, so a
macro that opens the minibuffer opens it again on replay — the commands are never
replayed, the typing is. The two keys that stopped the recording are trimmed
from the end, since they were the request to stop rather than part of the work.

Recording is off during replay, so a macro that ends with `C-x e` does not record
itself into itself. Keys typed into an active minibuffer are not recorded either:
what a macro should contain is the key that opened the minibuffer, not the text
you happened to type into it.

## Testing

| Layer | Test | Runs in |
| --- | --- | --- |
| Core behavior | `raco test tests/core` | CI |
| Frame protocol, in Racket | `raco test tests/window-test.rkt` | CI |
| The same routes over HTTP and JSON | `raco test tests/protocol-test.rkt` | CI |
| Key mapping, diff merging | `node tests/page/*.mjs` | CI |
| The real window, photographed | `racket scripts/smoke-window.rkt` | a desktop, by hand |

The smoke script drives a real window and needs an interactive desktop session,
so it never runs in CI; it reports whether its synthetic keystrokes reached the
buffer rather than failing on a machine it cannot type into.
