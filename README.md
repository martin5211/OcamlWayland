# OCaml Wayland experiments

Author: Martin Caminoa

Small OCaml programs that talk to the Wayland compositor directly — no GTK,
no SDL, no toolkit. The protocol plumbing (registry, xdg-shell window,
shared-memory double buffering, keyboard and pointer input) lives in one
shared library, `wl-common/wl_common.ml`, so each program is just its own
logic plus a draw callback.

## fractal

A Mandelbrot explorer. Left click or drag to zoom in, right click to zoom
out, r to reset, q to quit. Renders once per view change and presents from
a cached image, so interaction stays instant. See `fractal/README.md`.

![mandelbrot set](fractal/screenshot.png)

## trading-ticker

A minimal trading system after OCaml's classic industrial use cases: a
lock-free ring buffer feeds live Finnhub quotes (or a simulated random
walk) into an EMA-momentum strategy with position and P&L tracking, while
the window shows the chart and the tick-to-render latency percentiles.
Two variants: a price sparkline and a candlestick chart. See
`trading-ticker/README.md`.

![trading candles window](trading-ticker/screenshot-candles.png)

## Build and run

OCaml 5 with dune and the opam packages `wayland`, `cairo2`, `eio_main`
and `mtime`, plus a running Wayland compositor (WSLg works):

```sh
dune build
./_build/default/fractal/fractal.exe
./_build/default/trading-ticker/trading_ticker.exe AAPL
./_build/default/trading-ticker/trading_candles.exe AAPL 5
```
