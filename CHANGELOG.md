# Changelog

All notable changes to probe are documented in this file.
The format follows [Keep a Changelog](https://keepachangelog.com/) and
[Semantic Versioning](https://semver.org/).

## [Unreleased]

### Added

- The window renders the core's frame: a canvas grid painted from runs, with
  the cursor, the mode line and the echo area part of the same grid.
- Seven bridge routes: `api/config`, `api/frame`, `api/key`, `api/text`,
  `api/resize`, `api/open`, `api/ping`. A keystroke answers with a diff of the
  runs that changed; a resize or an open answers with the whole frame.
- IME commits arrive as text through `api/text`.
- Page tests in node (`tests/page`) for key notation and diff merging, and a
  route-level test over HTTP (`tests/protocol-test.rkt`).

### Changed

- The page no longer holds any editing state: it measures cells, paints runs,
  forwards keys and keeps focus.
- The gutter is the line number right-aligned, then one blank column; the
  end-of-buffer `~` marker no longer depends on line numbers being on.

### Removed

- The spike's editing routes (`api/edit/*`, `api/bench/report`) and its page
  benchmark script; the core replaced both.

## [0.1.0] - 2026-01-01

- Initial release.