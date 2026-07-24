# fractal

A tiny Mandelbrot explorer written as a single OCaml file that talks to the
Wayland compositor directly — no GTK, no SDL, no toolkit at all. Window and
input plumbing come from the repository's shared `wl_common` library
(`wl-common/wl_common.ml`), leaving this file with just the math and the
interaction logic.

![fractal rendering the Mandelbrot set](screenshot.png)

## Controls

- **left click** — zoom in 2× on that point
- **left drag** — zoom into the selected region
- **right click** — zoom out 2×
- **`r`** — reset to the full view
- **`q`** — quit

## Dependencies

- OCaml ≥ 5.0 and dune
- [`wayland`](https://github.com/talex5/ocaml-wayland) — pure-OCaml Wayland
  protocol implementation
- `eio_main` — the event loop the wayland library runs on
- `cairo2` — pulled in by the shared library

```sh
opam install dune wayland eio_main cairo2
```

A running Wayland compositor is required (WSLg, sway, KDE, GNOME, Weston…).

## Build and run

From the repository root:

```sh
dune build
./_build/default/fractal/fractal.exe
```

Native compilation (`ocamlopt`) matters: every frame runs the escape-time
iteration for over a million pixels.

## How the code is organized

`fractal.ml` reads top to bottom in five parts:

**View** — three refs (`center_re`, `center_im`, `extent`) describe which
rectangle of the complex plane is on screen. `re_at`/`im_at` convert a window
position (as a 0..1 fraction) into a complex coordinate; all zooming is just
arithmetic on these refs. `iterations ()` raises the iteration limit as you
zoom deeper, so detail doesn't wash out.

**Mandelbrot** — `escape_count` is the classic escape-time loop with a
smoothing term (the `log log` bit) so colors blend instead of banding, and it
returns `-1.0` for points inside the set. `inside_main_bulbs` is a closed-form
shortcut that detects the two biggest interior regions instantly, those
pixels are the most expensive ones otherwise, since they never escape.
`color` maps a count to a pixel by sampling three phase-shifted sine waves.

**Image** — the fractal is rendered once per view change into a `Bigarray`
(`fractal`), which the draw callback cheaply blits into the frame each time
the screen needs updating. That's why dragging a selection rectangle is
instant: it redraws from the cache, not from math.

**UI** — a single `Wl_common.run` call in on-demand mode (no `fps`): input
handlers update the view, re-render and call `Wl_common.request_redraw`; the
draw callback blits the cached image and overlays the selection rectangle
through `frame.pixels`. Everything protocol-related — registry, xdg-shell,
shared-memory double buffering, decorations, seat input, q-to-quit — lives in
`wl-common/wl_common.ml`.

## Notes

- The window is fixed at 1200×900.
- Zoom depth is limited by double precision — around 10¹³× the view degrades
  into blocky artifacts. That's `float` running out of digits, not a bug.
