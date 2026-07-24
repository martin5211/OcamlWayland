# Trading Ticker

Author: Martin Caminoa

Minimal OCaml example built around the language's two classic industrial
use cases: a core trading system and low-latency infrastructure. A native
Wayland window shows real-time quotes from Finnhub.

![trading ticker window](screenshot-ticker.png)

## Code organization

The project is two scripts sharing the repository's `wl_common` library
(`wl-common/wl_common.ml`), which owns all Wayland plumbing: registry,
xdg-shell window, shared-memory double buffering, keyboard input and the
q-to-quit binding. Each script keeps its trading logic self-contained:

- `trading_ticker.ml` renders the live price with a sparkline.
- `trading_candles.ml` is the variant that aggregates ticks into
  time-bucketed OHLC candles.
- `dune` holds one executable stanza per script; the workspace root has
  the `dune-project`.

Each script contains the same three modules plus a thin UI, declared in
dependency order:

- `Infra` is the low-latency plumbing: a lock-free single-producer
  single-consumer ring buffer with preallocated slots (the hot path does
  not allocate), monotonic timestamps and a fixed-window latency
  percentile tracker.
- `Core` is the trading system: market order execution, position keeping,
  mark-to-market P&L and a tiny EMA-momentum strategy. Prices sit in an
  all-float record so tick updates stay unboxed. The candles variant
  additionally buckets ticks into a preallocated OHLC candle ring.
- `Feed` polls the Finnhub quote endpoint from a separate domain and
  pushes ticks into the ring. Without an API key it falls back to a
  simulated random walk so the whole pipeline still runs.
- `Ui` is the Cairo drawing code plus one `Wl_common.run` call at 20 fps.
  It shows price, EMA, position, P&L, the chart, recent fills and the
  tick-to-render latency (p50/p99), and quits on q or window close.

Data flows one way. The feed domain pushes ticks into the ring; the main
domain drains the ring in its render loop, updates `Core`, and draws the
frame into whichever of the two shm buffers the compositor has released.
The only state shared between the domains is the ring: its two atomic
indices and the preallocated tick slots. A `main` entry point at the
bottom of each file wires the three pieces together.

## Requirements

Linux with a Wayland compositor (WSLg works). OCaml 5 with the opam
packages `wayland`, `cairo2`, `eio_main` and `mtime`, plus `curl` on the
path for the live feed.

## Build and run

From the repository root:

```
dune build
FINNHUB_API_KEY=your_key ./_build/default/trading-ticker/trading_ticker.exe AAPL
```

The symbol defaults to AAPL. Leave `FINNHUB_API_KEY` unset to run against
the simulated feed. Get a free key at https://finnhub.io. Press q in the
window (or close it) to quit.

A candlestick variant lives in `trading_candles.ml`: same core and
infrastructure, but ticks aggregate into time-bucketed OHLC candles drawn
as a candle chart. The optional second argument is the candle period in
seconds (default 5):

```
./_build/default/trading-ticker/trading_candles.exe AAPL 5
```

![trading candles window](screenshot-candles.png)

## Notes

The free Finnhub tier has no streaming quotes over REST, so the live feed
polls once per second; the reported latency measures the path from feed
receipt through the ring buffer to the rendered frame. The window renders
at a fixed 640x400 and redraws at 20 fps into one of two shm buffers,
whichever the compositor has released.
