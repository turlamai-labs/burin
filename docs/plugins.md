# Plugins

Status: the contract below is implemented by `core/plugin.rkt` and
`core/plugin-loader.rkt`, with `plugins/sample-hello/` as the worked example.
The plugin manager UI and signature checking arrive with the Extensions stage.

A plugin is a Racket package. There is no bespoke manifest format, no second
language and no JavaScript bridge: a plugin ships `info.rkt` and an entry
module, and the editor loads it from a plugin directory. Everything the core
does is reachable through the same registry, so a plugin cannot do less than a
built-in feature, and a built-in feature cannot cheat.

## Manifest

The manifest is the `burin-plugin` hash in the package's `info.rkt`. It is read
as a **literal** — the loader parses the datum and never instantiates the file,
so no plugin code runs during discovery:

```racket
#lang info
(define burin-plugin
  (hash 'name "sample-hello"
        'version "0.1.0"
        'api 1
        'permissions '(editor-state)
        'extensions (list (cons 'command 'hello))
        'entry "main.rkt"))
```

Only literals are allowed in the manifest: `hash`/`hasheq`, `list`, `list*`,
`cons`, `append`, `quote`, and the usual atoms. Anything else is a manifest
error, reported like any other load failure.

| Key | Meaning |
| --- | --- |
| `name` | Unique. A second registration of the same name is an error. |
| `version` | The package's own version, shown in the plugin list. |
| `api` | The extension API the plugin was written against. |
| `permissions` | What the plugin may do; the editor refuses anything else. |
| `extensions` | What the plugin intends to register, for the plugin list. |
| `entry` | Module that provides `activate`, relative to the package. |

## What `activate` gets

`activate` receives one hash. It is the versioned API: a plugin needs nothing
from the editor's internals, and does not `require` any `core/` module.

| Key | Value |
| --- | --- |
| `api` | The API version, so a plugin can assert what it was written for. |
| `name` | The plugin's own name, for owners and messages. |
| `register` | `(point id value)` — the only way in. |
| `command` | `(name proc documentation)` → a `command` struct owned by this plugin. |
| `mode` | `(name label extensions)` → a `major-mode`. |
| `minor-mode` | `(name label [keymap])` → a `minor-mode`, off until the user turns it on. |
| `keymap` | `(name bindings)` → a keymap; a spec may be `"C-c w"` or a list of specs. |
| `echo` | `(ed text)` — the echo area, the only output a plugin gets today. |
| `slot` | `(name renderer)` — paint a panel; see `ui-slot` below. |
| `hook` | `(name proc)` — run `proc` when the editor fires that hook; see `Hooks` below. |
| `read-buffer` | `(ed)` → the current buffer's text; needs `buffer-read`. |
| `buffer-names` | `(ed)` → names of the open buffers; needs `buffer-read`. |
| `buffer-path` | `(ed)` → the current buffer's file as a path, or `#f`; needs `buffer-read`. |
| `project-root` | `(ed)` → the project root, asked of the editor through the `project-root` service. |
| `show-panel` | `(ed name)` — show the slot named `name`, through the `show-panel` service. |
| `insert-text` | `(ed text)` — insert at point; needs `buffer-write`. |
| `replace-buffer-text` | `(ed text)` — replace the whole buffer; needs `buffer-write`. |
| `goto` | `(ed line col)` — move point. |
| `point` | `(ed)` → `(values line col)`. |
| `permitted?` | `(permission)` → boolean. |
| `require-permission!` | `(permission)` — raises unless the manifest declared it. |

```racket
(define (activate ctx)
  ((hash-ref ctx 'require-permission!) 'editor-state)
  ((hash-ref ctx 'register) 'command 'hello
   ((hash-ref ctx 'command) 'hello
    (lambda (ed arg) ((hash-ref ctx 'echo) ed "Hello."))
    "Say hello.")))
```

## Extension points

The point list is a whitelist and every point carries a schema version. A
breaking change bumps the version; a manifest written for another version is
refused rather than half-loaded.

| Point | Schema | Value |
| --- | --- | --- |
| `command` | 1 | a `command` struct; goes live in the command table at once |
| `keymap` | 1 | a named `keymap`, bindable from settings |
| `mode` | 1 | a `major-mode`, registered for its file extensions |
| `minor-mode` | 1 | a `minor-mode`: a switch the user turns on, with its keymap and lighter |
| `hook` | 1 | `(register 'hook 'hook-name procedure)` — the function run when the editor fires that name |
| `ui-slot` | 1 | `(cons slot-symbol renderer)`, text for a panel |
| `service` | 1 | `(cons service-symbol handler)`, long-running work |

Registering the same id twice replaces the first value. That is what REPL
re-evaluation and plugin reload need, and it keeps `where-is` honest. Hooks are
the exception and the reason they keep their own table: a hook stacks, so two
plugins on one name both run instead of the second replacing the first.

### Panels: the `ui-slot` point

A plugin does not draw. It hands the editor a function from the editor to text,
and the editor decides where the text goes: `M-x show-panel <name>` renders it
into `*Panel: <name>*` in the other window, the same way the project tree
opens, and `M-x refresh-panel` redraws from inside the panel. The renderer
returns a string or a list of lines; an error is caught and shown as
`Panel error: ...` in that panel only.

```racket
(define (activate ctx)
  ((hash-ref ctx 'require-permission!) 'buffer-read)
  ((hash-ref ctx 'slot) 'stats
   (lambda (ed)
     (list (format "bytes  ~a" (string-length ((hash-ref ctx 'read-buffer) ed)))))))
```

`M-x panels` lists what is on offer, with the owning plugin, and TAB in
`show-panel` completes slot names. `plugins/sample-stats` is the smallest working
example; `plugins/task-list` is a whole one — it reads the buffer, asks for the
file and the project root, paints a slot, registers a command that shows that
panel, and writes `path:line: text` lines so `open-at-point` follows them. It
requires no `core/` module and knows nothing about windows.
Two properties are deliberate: a plugin that never draws costs nothing until its
slot is asked for, and a slot lives in the same registry as every other
extension, so `reset-plugins!` forgets it with the rest.

### Minor modes: the switch a feature usually is

Most of what a plugin adds is not a language but a switch: something you turn on
in a buffer, which brings a key and says so on the mode line. That is a minor
mode. It is off until someone turns it on, it can be on beside any major mode,
and the editor only remembers which ones are on — the keymap comes from the mode
itself, consulted before the major mode's.

```racket
(define (activate ctx)
  ((hash-ref ctx 'register) 'command 'word-count
   ((hash-ref ctx 'command) 'word-count (lambda (ed arg) ...) "Count the words."))
  ((hash-ref ctx 'minor-mode) 'word-count-mode "Word count"
   ((hash-ref ctx 'keymap) "word-count-mode" (list (cons "C-c w" 'word-count)))))
```

`M-x toggle-minor-mode` completes against the mode names and turns one on or off;
`M-x minor-modes` lists them, marking the ones that are on. `plugins/word-count`
is the worked example: a command, a mode, and the key that comes with it — three
extensions, no `core/` module required.

A minor mode's keymap is consulted before the major mode's, so a plugin can add a
key without taking one away; the mode's label is what the mode line shows while it
is on.

### Hooks: the editor fires, the plugin answers

A hook is a name the editor fires at a point that matters, and a list of
functions that run there. Three names are fired today:

| Hook | Fired | With |
| --- | --- | --- |
| `after-open` | a file is opened, or visited while already open | the buffer |
| `before-save` | before the buffer is written, so the hook can still change what lands on disk | the buffer |
| `after-save` | after the file is written | the buffer |

```racket
(define (activate ctx)
  ((hash-ref ctx 'require-permission!) 'buffer-read)
  ((hash-ref ctx 'hook) 'after-open
   (lambda (ed b) ((hash-ref ctx 'echo) ed (format "~a opened" (buffer-name b))))))
```

Hooks stack in registration order, and firing one wakes a plugin that declared
it in its manifest but has not run yet — the same lazy path commands use, so a
plugin whose only work is a hook costs nothing until the first save. A hook that
raises disables its own plugin, with the reason kept in `plugin-load-errors`, and
the hooks behind it still run: a plugin that cannot save must not cost the save.
`M-x plugin-list` shows what each package asked for; the hook names themselves
are listed by `plugin-hooks` for anyone writing a test.

`plugins/save-cleanup` is the worked example: it declares `(hook . before-save)`
and nothing else, strips trailing blanks and makes the file end in one newline on
the way to disk, and says how many lines it changed.

### Services: what the editor offers, and what it says when it does not

A capability that only the editor can provide — where the project root is, how a
panel is drawn — is reached through a service, not by importing the window. The
editor installs its services at startup into the `plugin-services` parameter,
which maps a service symbol to a handler; a plugin asks the context for
`project-root` or `show-panel` and gets a function, never the parameter itself.
Asking for a service this build does not offer raises
`<plugin> asked for the <name> service, which this editor does not offer`, which
lands in `plugin-load-errors` and disables that plugin only.

## Permissions

Declared in the manifest, checked at use, default deny:

`buffer-read`, `buffer-write`, `filesystem`, `process`, `network`,
`editor-state`.

`check-permission!` raises when the permission was not declared, so a plugin
that grows a new capability has to say so in its `info.rkt` before it can run.
The declaration is visible in the plugin list, which is the point: the user can
see what a package asked for before trusting it.

Writing is checked in the context, on the only two doors there are:
`insert-text` and `replace-buffer-text` both call `check-permission!` before
they reach the editor, so a plugin that forgot to declare `buffer-write` gets an
error with its own name in it rather than a silent no-op. There is no buffer
function in a plugin's reach to go around the check.

Both of those doors are the editor's own write path — `insert-text!` and one
buffer group over a whole-buffer replace — which is what makes a plugin's edit
undo with `C-_` exactly like a typed one. That is a property the tests pin: a
plugin replaces a buffer, one undo puts the old text back.

`plugins/trailing-space` is the worked example that writes: it declares
`buffer-read` and `buffer-write`, reads the text, strips trailing spaces and tabs
from every line, hands the whole answer back through `replace-buffer-text`, and
says how many lines changed through `echo`.

## Where plugins are found

`BURIN_PLUGINS` if set, otherwise `(find-system-path 'pref-dir)/burin/plugins`.
Every subdirectory with an `info.rkt` whose first line is `#lang info` is a
package; anything else is ignored. A package that fails to read is recorded in
`plugin-load-errors` and the rest still load.

`BURIN_PLUGINS=<checkout>/plugins raco run main.rkt` runs the editor with the
sample plugin, and `M-x hello` proves the whole path end to end.

## Loading, failure and trust

- `M-x plugin-list` opens `*Plugins*`: each plugin's version, state, declared
  extensions and whether it has errors; `M-x describe-plugin` answers for one.
- Discovery reads manifests only. Nothing runs.
- Activation is lazy: the first `M-x`, keystroke or hook that resolves to a
  command a manifest declares wakes that plugin, which registers its
  extensions, and then the command runs. `plugin-install-hooks!` installs that
  path into `command-activate-hook`.
- A plugin that raises during activation is disabled, its message is kept in
  `plugin-load-errors`, and the editor keeps running. A broken plugin must not
  cost the buffer.
- Trust tiers, by the same order as the family: built-in (ships with the
  editor), signed (published by the maintainer), community (anything else).
  The Extensions stage adds signature checking and the sandbox; until then a
  plugin is ordinary Racket code and is trusted like a package install.

## Forgetting, reloading, turning off

A registry that can only add cannot reload: the second activate would stack a
second hook, a second slot, a second command. So every extension is recorded with
its owner, and `plugin-forget!` takes them all back by that owner — its commands
out of the command table, its modes out of the mode registries, its hooks out of
every hook they were on, its slots out of the panel list. Nothing else moves.

Three commands are built on it:

| Command | Does |
| --- | --- |
| `M-x reload-plugin` | forget, then run the package again — a plugin author's loop |
| `M-x disable-plugin` | forget, then mark it disabled with `disabled by request` |
| `M-x enable-plugin` | mark it enabled and run it again |

All three complete against the plugin names. Two consequences are worth stating
because they are what makes this safe rather than clever: a key bound to a
command whose plugin was just disabled says `~a is not a command any more`
instead of raising, and a minor mode the registry no longer has contributes no
keymap to a buffer — a forgotten plugin cannot leave a key behind.

## Settings

One init file, `BURIN_INIT` or `(find-system-path 'pref-dir)/burin/init.rkt`,
run once at startup. It is Racket, not a configuration language, because every
choice the editor offers is already an option, a command or a key binding:

```racket
#lang racket/base
(provide init)
(define (init ctx)
  ((hash-ref ctx 'set-option!) 'line-numbers? #t)
  ((hash-ref ctx 'bind-key!) "C-c t" "toggle-line-numbers")
  ((hash-ref ctx 'discover-plugins!) (list "/home/me/burin-plugins")))
```

The context keys are `editor`, `set-option!`, `bind-key!`, `register-plugin!`,
`discover-plugins!`, `plugin-dirs` and `command`. A missing init file is
normal; a broken one is reported in the echo area as `init: …` and skipped.

## What is deliberately not here

- No plugin interplay with the keystroke path: typing-time work must fit the
  p99 budget from the spike, otherwise it is a `service` and runs off the
  keystroke path.
- No configuration language: settings are Racket, because the editor is a
  Racket program.
- No per-plugin UI toolkit: plugins render through `ui-slot` on the same grid
  the core renders, so three platforms keep one layout engine.
