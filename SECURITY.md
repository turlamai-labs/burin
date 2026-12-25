# Security

## What Burin defends

- **Editor files.** Buffers are only written where the user asks. No
  network access is needed to edit a file.
- **The user's machine.** Extensions are Racket code with the user's own
  privileges, like any script the user runs; they are never installed or
  executed without an explicit user action.
- **The local bridge.** The WebView reaches Racket only through Glaze's
  capability-gated routes. The page never receives a filesystem path or
  a token it did not ask for.

## What is explicitly accepted

- An extension the user chooses to install runs with the user's
  privileges. Burin does not sandbox Racket code.
- Files opened from untrusted sources are displayed, never executed.

## Reporting a problem

Open a private security advisory on the repository. Do not open a public
issue for a vulnerability.
