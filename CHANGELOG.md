# Changelog

All notable changes to probe are documented in this file.
The format follows [Keep a Changelog](https://keepachangelog.com/) and
[Semantic Versioning](https://semver.org/).

## [Unreleased]

### Added

- Plugins can be reloaded and turned off. Every extension is recorded with its
  owner, so `plugin-forget!` takes a package's commands, modes, hooks and slots
  back without touching anyone else's, and `M-x reload-plugin`,
  `M-x disable-plugin` and `M-x enable-plugin` are built on it. A key bound to a
  command whose plugin was just disabled says so instead of raising.
- Minor modes, which is the shape most plugin features take: a switch you turn on
  in a buffer, with its own keymap and its own word on the mode line. A plugin
  offers one with `(minor-mode name label keymap)` and builds the keymap with
  `(keymap name bindings)`; `M-x toggle-minor-mode` and `M-x minor-modes` are how
  the user works them. `plugins/word-count` is the worked example.
- Hooks fire. `after-open`, `before-save` and `after-save` are fired at the
  points that matter, plugins hang work on them with `(hook 'name proc)`, and
  hooks stack in registration order instead of replacing each other. Firing one
  wakes a plugin that declared it but has not run yet, and a hook that raises
  disables its own plugin only. `plugins/save-cleanup` is the worked example: it
  tidies a file on the way to disk.
- Plugins can write: `insert-text` and `replace-buffer-text` are context keys
  behind `buffer-write`, checked in the context so there is no way around them,
  and both land on the editor's own write path so a plugin's edit undoes like a
  typed one. `goto` and `point` let a plugin move and read the cursor without
  touching a buffer. `plugins/trailing-space` is the worked example: it strips
  trailing spaces and tabs from every line and says how many lines changed.
- Case on words: `M-u`, `M-l` and `M-c` capitalise, lowercase or capitalise the
  first letter of the word after point, and act on the region when there is one.
  The spaces between words are never case-changed, and point ends after the word
  so the next press takes the next one.
- Transposition: `C-t` swaps the two characters before point, `M-t` swaps the
  word before point with the one after, and `C-M-t` swaps the two balanced forms
  around point. Each is one undo step and leaves point after the pair.
- `M-x check-parens` reports the first bracket that does not add up — an unmatched
  closer, a closer of the wrong kind, or an opener still open — with its line
  number. Strings, comments, `#;`-hidden forms and `#\(` are not brackets.
- Comments: `M-;` comments the region or the line point is on, and takes it back
  when everything in it is already commented. The marker goes where the code
  starts, so a commented block keeps its shape; blank lines get nothing. The
  marker is the language's own (`;`, `#`, `//`) from the colouring table, and a
  language with no line comments says so instead of inventing one. `M-x
  comment-region` and `M-x uncomment-region` are the same thing without the
  toggle.
- Indentation for Racket and Lisp buffers: TAB reindents the line instead of
  typing spaces, `C-j` breaks the line and indents the new one, and
  `M-x indent-region` / `M-x indent-buffer` do a range. The answer is the depth
  of open brackets at the line, two spaces each; a line starting with a closing
  bracket is one level out, a line starting inside a string or a block comment
  is left alone, and a `#;`-hidden form does not add a level. Buffers with no
  rule (`.txt`, scratch) keep TAB's four spaces.
- Balanced forms: `C-M-f` and `C-M-b` walk form by form, `C-M-k` kills one, and
  `C-M-u` goes to the bracket that opens the list point is in. A bracket counts
  only when the reader would count it — never inside a string, a `;` or `#| |#`
  comment, a `#;`-hidden form, or as the second character of `#\(` — and a reader
  prefix (`'`, `` ` ``, `,`, `,@`, `#'`) travels with the form it prefixes. Going
  back reads the text forwards once and remembers which bracket closes which,
  because a `)` alone cannot tell you whether it is in a string. `C-M-k` skips
  blank space first and the whole kill is one undo step.
- Narrowing: `C-x n n` shows only the region, `C-x n w` widens again. The text
  is not copied and not touched — point may not leave the range, the pane draws
  only the range and ends at its own `~`, scrolling stays inside it, and the mode
  line says `Narrow`. Editing inside a narrowed buffer writes to the real lines.
- `M-%` query-replace: `y` replaces this match and finds the next, `n` keeps it
  and moves on, `!` takes this one and all the rest, `q` or ESC stops. The four
  answers are keys, not prompts followed by a return — a minor keymap answers
  while the question is open and every other key still reaches the modal grammar.
  Each replacement is one undo step, so a mistaken `!` backs out one match at a
  time, and `M-x replace` is still the command that never asks.
- Words have keys: `M-f` and `M-b` move by word, `M-d` and `M-backspace` kill
  one, and a count does it that many times. A word is what a Racket name is —
  letters, digits, `_`, `-`, `'`, and `?`/`!` — so `M-d` on `even?` takes the
  whole name rather than the half before the question mark, and a word may end on
  the next line.
- The region can be rewritten: `M-x upcase-region` (`C-x C-u`),
  `downcase-region` (`C-x C-l`), `capitalize-region`, `sort-lines`,
  `reverse-lines`, `delete-duplicate-lines`, and `flush-lines`/`keep-lines`,
  which ask for a regexp. Each is one undo unit, and the newline that ended the
  region survives the rewrite instead of gluing the region to the line below.
- Plugins can now reach the editor instead of guessing: the context carries
  `buffer-path` (where this text came from), `project-root` and `show-panel`,
  the last two asked of the editor through its services. `plugin-services` is the
  one place the editor says what it offers, and a plugin that asks for something
  this build does not offer is told by name (`… asked for the project-root
  service, which this editor does not offer`) and disabled on its own. A panel
  now sets the search root to the project, so `path:line:` lines a plugin writes
  are followed by `open-at-point`. `plugins/task-list` is the worked example:
  a TODO/FIXME list built entirely from the public API.
- `M-x outline` lists the definitions in the current buffer in `*Outline*`, one
  line per top-level `define`, `define-values`, `define-syntax(-rule)`,
  `struct`, `module` or `class`, as `path:line: kind name`. The list follows the
  same shape `open-at-point` reads, so a definition is one command away, and an
  absolute path in a panel now resolves instead of being joined onto the root.
  A file that stops reading keeps the definitions it had.
- The project tree edits the project: `M-x tree-new-file`, `tree-new-directory`,
  `tree-rename` and `tree-delete` act on the row under point, with the row's own
  directory filled in as the prompt's starting point. A name that is taken is
  refused instead of overwritten, the root cannot be deleted, a directory delete
  asks for `yes` in words that include what goes with it, and a rename updates the
  path and name of any buffer visiting the file. Empty directories now appear in
  the tree, so a directory you just made does not look missing.
- Window resizing: `C-x ^` makes the current pane a row taller, `C-x }` and
  `C-x {` wider and narrower, and `M-x shrink-window` shorter; a prefix count is
  how many cells. Splits now carry a weight per child instead of dividing evenly,
  so a pane keeps the share you gave it when the window itself changes size, and
  a pane is never shrunk to nothing.
- `M-x occur` lists the lines of the current buffer that match a regexp, in
  `*Occur*` with line numbers. The list is the same one `M-g n` / `M-g p` walk,
  and a jump stays inside the buffer it came from, so occur works in a buffer
  that has no file at all.
- Keyboard macros: `C-x (` starts recording, `C-x )` stops, `C-x e` replays, and
  a count replays it that many times. The keys themselves are recorded and
  replayed through the same dispatch, so a macro that opens the minibuffer opens
  it again; recording is off during replay, so a macro cannot record itself.
- Language servers: `M-x language-server` (or `BURIN_LSP`) starts one,
  `M-x lsp-definition` goes to the file and line it names, `M-x lsp-hover` puts
  what a name means into `*Hover*` without leaving the file, and `M-x
  lsp-diagnostics` lists what it complains about. Diagnostics join the same error
  list `M-g n` walks. `core/lsp.rkt` is a JSON-RPC client over pipes: framing
  keeps a partial read for next time, URIs are percent-encoded byte by byte, and
  the server's error stream is drained in a thread and quoted when it dies.
- `M-x racket-repl` starts a Racket REPL in the same terminal buffer, so the
  editor's own language is one command away.
- `M-x terminal` starts your shell in `*Terminal*` — a real program on pipes, not
  a reimplementation. `C-c C-c` sends the line under point; output appears as it
  arrives. Reading is a poll taken when the frame is built (`core/terminal.rkt`),
  so a program that is slow to print cannot stall the editor, and the page only
  polls while a terminal is live (`live` in the frame).
- `M-x compile` runs the project's build (make, npm test or `raco make`, offered
  as the default) into `*Compile*`, and `M-x shell-command` runs anything else
  into `*Shell*`. Both show the command, its output and its exit code.
- Diagnostics are places you can go: `file:line:column: message` lines in a
  command's output join the same list `M-g n` / `M-g p` walk, so a failed build
  is one key away from the code. `core/run.rkt` splits a command line the way a
  person reads it, runs the program directly, and only accepts a diagnostic when
  the file it names is actually there.
- Plugin panels: the `ui-slot` extension point is live. A plugin registers a
  renderer through `(hash-ref ctx 'slot)`, `M-x show-panel <name>` paints it into
  `*Panel: <name>*` beside the code, `M-x refresh-panel` redraws it, and
  `M-x panels` lists the slots with their owners. `plugins/sample-stats` shows
  one; slots live in the same registry as every other extension.
- Plugins can read what they declared: the context now carries `read-buffer` and
  `buffer-names`, both refused without the `buffer-read` permission.
- The editor comes back to the files that were open: the session and the recent
  list live in one data file under `BURIN_STATE`, are written on a quit and read
  as data, so a broken file is an empty session rather than a crash.
  `M-x recent-files` lists what was opened lately.
- Syntax highlighting: comments, strings, numbers, parens and keywords are
  coloured runs, with the dialect chosen from the file name. `core/highlight.rkt`
  is a pure function from a line to spans and needs no parser.
- `M-x project-tree` opens the project's files in a pane beside the code;
  `M-x open-at-point` on a line opens that file. Skipped directories, path
  separators and the entry cap live in `core/tree.rkt`.
- Splits: `C-x 2` splits below, `C-x 3` splits right, `C-x o` moves to the next
  window, `C-x 0` and `C-x 1` close one or all others. Each pane has its own mode
  line and only the active pane draws the cursor.
- `M-x open-at-point` follows the file named on the current line, so a line in
  `*Search*` (`path:line: text`) or `*Git*` (` M path`) is a place you can go.
- `M-x revert-buffer` reloads the current file from disk, and `M-x list-buffers`
  lists every open buffer with its name, state and file.
- Git without reimplementing git: `M-x git-status` lists the working tree in
  `*Git*`, `M-x git-diff-buffer` shows the current file's diff in `*Diff*`.
- `M-y` rotates the kill ring: the last yank is replaced by the kill before it,
  wrapping around.
- Incremental search: `/` and `?` move point while the pattern is typed, ESC
  returns to where the search started, and accepting a match under the caret
  steps to the next one.
- Project search with ripgrep (`M-x project-search`): matches go into a
  `*Search*` buffer and `M-g n` / `M-g p` walk them.
- `M-g g` goes to a line; `M-<` and `M->` go to the ends of the buffer.
- TAB completes in every minibuffer: `M-x` and `C-h f` complete command names,
  `C-x b` completes buffer names, `C-x C-f` and `C-x C-w` complete paths, `:`
  completes ex commands. An ambiguous prefix completes what the candidates
  share and the echo area says how many are on offer.
- `M-x plugin-list` opens a `*Plugins*` buffer with each plugin's version,
  state, extensions, permissions and errors; `M-x describe-plugin` answers for
  one plugin.
- An init file (`BURIN_INIT`, else `pref-dir/burin/init.rkt`) runs once at
  startup with options, key bindings and plugin directories in reach; a broken
  one is reported in the echo area and skipped.
- Plugins load from a directory (`BURIN_PLUGINS`, else `pref-dir/burin/plugins`):
  discovery reads each `info.rkt` manifest as a literal, so no plugin code runs
  until one of its commands is used, and activation is lazy through
  `command-activate-hook`.
- `plugins/sample-hello/` is a working plugin, and a test runs it.
- The window renders the core's frame: a canvas grid painted from runs, with
  the cursor, the mode line and the echo area part of the same grid.
- Seven bridge routes: `api/config`, `api/frame`, `api/key`, `api/text`,
  `api/resize`, `api/open`, `api/ping`. A keystroke answers with a diff of the
  runs that changed; a resize or an open answers with the whole frame.
- IME commits arrive as text through `api/text`.
- Page tests in node (`tests/page`) for key notation and diff merging, and a
  route-level test over HTTP (`tests/protocol-test.rkt`).

### Changed

- `M-%` is query-replace, as it is in Emacs; `M-x replace` (and `%s/…/…/g` in
  ex) keeps the replace-everything command it used to be bound to.
- A numeric key spec (`C-x 2`) is normalized when a keymap is built or
  consulted, so a binding written with a digit matches the key the page reports.
- A plugin builds its extensions from the context hash (`command`, `mode`,
  `echo`) instead of requiring `core/` modules, so the API is one versioned
  surface rather than an import list.
- The page no longer holds any editing state: it measures cells, paints runs,
  forwards keys and keeps focus.
- The gutter is the line number right-aligned, then one blank column; the
  end-of-buffer `~` marker no longer depends on line numbers being on.

### Removed

- The spike's editing routes (`api/edit/*`, `api/bench/report`) and its page
  benchmark script; the core replaced both.

### Fixed

- Undo after a grouped change — a replacement, a region rewrite, anything that
  deletes and then inserts inside one group — restored a fragment instead of the
  text it replaced: the group threw away its first snapshot when the second edit
  carried a different key. It keeps the first one now, so `C-_` puts back what
  was there and `C-x u` puts the change back again.
- Argument errors raised by the editor said only "contract violation": on this
  Racket `raise-arguments-error` wants the field names as strings, so
  `M-x run-command` with a missing command, a plugin that declared no permission,
  a slot with a non-symbol name and an unknown extension point now print the
  reason and the value that caused it.

## [0.1.0] - 2026-01-01

- Initial release.