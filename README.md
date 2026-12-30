# Burin

[English](README.md) · [中文](README.zh-CN.md)

A cross-platform, extensible text editor with a Racket core. Burin learns
from Emacs and Vim without carrying their baggage: the editing core lives
in Racket and runs on every platform unchanged, the page only renders what
Racket returns, and extensions are written in Racket.

**Status: spike.** The first question is whether a keystroke can travel
WebView → Racket → WebView fast enough for typing to feel immediate. The
repository currently contains that measurement and nothing else.

## Install

Burin is in the spike stage and publishes no installer. Build the editor
from source with `raco glaze build --entry main.rkt --out dist`; the
resulting `dist/` runs on macOS (Apple Silicon), Windows x64 and Linux
x64. Releases carry per-platform installers, `SHA256SUMS` and an
Ed25519-signed `update-manifest.json` verified against the key pinned in
`shared/update-public.pem`.

## Run the latency spike

Requirements: Racket 9.0 or later and the [Glaze](https://github.com/turlamai-labs/glaze)
package (`raco pkg install --auto glaze`), plus the platform WebView
runtime that Glaze requires.

```sh
racket main.rkt                        # open the window and type manually
BURIN_BENCH_AUTO=1 racket main.rkt     # scripted benchmark, prints p50/p95/p99
BURIN_TRANSPORT=http racket main.rkt   # same page over the HTTP adapter
```

`BURIN_BENCH_OUT=<file>` also writes the summary as JSON.

## Results so far

Windows x64, Racket 9.3, Glaze 0.20, WebView2, 200 sequential samples:

| path | p50 | p95 | p99 |
| --- | --- | --- | --- |
| native bridge, request → response | 20.8 ms | 22.0 ms | 26.3 ms |
| HTTP adapter, request → response | ~4.5 ms | – | – |
| local update, no bridge | 0.0 ms | 0.1 ms | 0.1 ms |

The native bridge is slower than the HTTP adapter because the Windows host
message loop sleeps 10 ms per iteration and a request crosses it twice.
The budget is p99 below 10 ms, so the host loop must become event-driven
before the architecture is confirmed. macOS and Linux have not been
measured yet.

## License

MIT
