# Burin — product statement

## Who it is for

People who write Racket, C and prose, on Windows, macOS and Linux, and
who want one editor that behaves the same on all three. The first user is
the author.

## What it is

A general-purpose, extensible text editor in the Emacs sense: everything
is a command, the user rebinds anything, and the extension language is
Racket. Modal editing is the default editing grammar; an Emacs-style
keymap is an alternative grammar over the same commands. The editing
core lives in Racket and the WebView is a renderer.

## What it is not

- Not a teaching IDE. DrRacket's language integration (Check Syntax,
  REPL, macro expansion) arrives as plugins, not as the default surface.
- Not a drop-in replacement for any existing editor's ecosystem.
  Integration with the outside world goes through LSP and command-line
  tools.
- Not commercial today. It follows the same product pipeline as the rest
  of the family so that it can become a product later without a rewrite.

## Stages

1. **Spike** (done): prove the keystroke round trip on all three
   platforms. The budget is p99 below 10 ms.
2. **Core** (done): buffer, commands, keymaps, modal grammar, undo, modes,
   the frame grid, the plugin registry, in Racket with behavior tests and a
   CLI entry (`bin/burin.rkt`).
3. **Window** (current): the WebView paints the frame the core renders and
   forwards keys; files, search and settings are driven from the core's
   commands.
4. **Editor**: project, search, LSP, git, terminal, settings.
5. **Extensions**: plugin loading, Racket REPL in the editor, the
   DrRacket-derived plugins.
