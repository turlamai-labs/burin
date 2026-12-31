# Plugins

Status: the contract below is implemented by `core/plugin.rkt`; the plugin
manager UI and the sandbox arrive with the Extensions stage.

A plugin is a Racket package. There is no bespoke manifest format, no second
language and no JavaScript bridge: a plugin ships `info.rkt`, `raco pkg
install` puts it on the path, and the editor loads it. Everything the core
does is reachable through the same registry, so a plugin cannot do less than a
built-in feature, and a built-in feature cannot cheat.

## Manifest

The manifest is a hash in the package's `info.rkt`, read without running any
plugin code:

```racket
#lang info
(define burin-plugin
  (hasheq 'name "burin-drracket"
          'version "0.1.0"
          'api 1
          'permissions '(buffer-read buffer-write filesystem)
          'extensions '((command . drracket-check-syntax)
                        (mode . racket-mode)
                        (hook . on-save-check))
          'entry "burin-drracket/main.rkt"))
```

| Key | Meaning |
| --- | --- |
| `name` | Unique. A second registration of the same name is an error. |
| `version` | The package's own version, shown in the plugin list. |
| `api` | The extension API the plugin was written against. |
| `permissions` | What the plugin may do; the editor refuses anything else. |
| `extensions` | What the plugin intends to register, for the plugin list. |
| `entry` | Module that provides `activate`. |

`activate` receives one hash and registers what it advertised:

```racket
(define (activate ctx)
  (define register (hash-ref ctx 'register))
  ((hash-ref ctx 'require-permission!) 'buffer-write)
  (register 'command 'hello
            (command 'hello (lambda (ed arg) (void)) "Say hello." (hash-ref ctx 'name))))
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
| `hook` | 1 | `(cons hook-symbol procedure)` |
| `ui-slot` | 1 | `(cons slot-symbol renderer)` for the frame |
| `service` | 1 | `(cons service-symbol handler)`, long-running work |

Registering the same id twice replaces the first value. That is what REPL
re-evaluation and plugin reload need, and it keeps `where-is` honest.

## Permissions

Declared in the manifest, checked at use, default deny:

`buffer-read`, `buffer-write`, `filesystem`, `process`, `network`,
`editor-state`.

`check-permission!` raises when the permission was not declared, so a plugin
that grows a new capability has to say so in its `info.rkt` before it can run.
The declaration is visible in the plugin list, which is the point: the user can
see what a package asked for before trusting it.

## Loading, failure and trust

- Loading is lazy: registering a manifest does not run code. The entry module
  is required on first activation.
- A plugin that raises during activation is disabled, its message is kept in
  `plugin-load-errors`, and the editor keeps running. A broken plugin must not
  cost the buffer.
- Trust tiers, by the same order as the family: built-in (ships with the
  editor), signed (published by the maintainer), community (anything else).
  The Extensions stage adds signature checking and the sandbox; until then a
  plugin is ordinary Racket code and is trusted like a package install.

## What is deliberately not here

- No plugin interplay with the keystroke path: typing-time work must fit the
  p99 budget from the spike, otherwise it is a `service` and runs off the
  keystroke path.
- No configuration language: settings are Racket, because the editor is a
  Racket program.
- No per-plugin UI toolkit: plugins render through `ui-slot` on the same grid
  the core renders, so three platforms keep one layout engine.
