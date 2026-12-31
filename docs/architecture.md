# Architecture

Status: the core is implemented (`core/`, tests in `tests/core`). The frame
grid and the plugin registry are as described here; see `docs/plugins.md` for
the extension contract.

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

- IME composition in the grid model.
- Windows host loop latency: see the Glaze issue linked in the README.

## Frame encoding

Decided: the core renders a grid of cells and sends runs, not cells. A run is
`{y, x, text, attr}` in JSON, and each keystroke sends only the runs that
changed plus the cursor. A plain line is one run, so the bridge cost tracks the
number of changed stretches, not the screen size. The cursor, the mode line and
the echo area are part of the same grid.
