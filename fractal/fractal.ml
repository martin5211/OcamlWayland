(* fractal.ml — minimal Mandelbrot explorer on the shared Wl_common harness.
   Build: dune build (from the repository root)
   Mouse: left click = zoom in, left drag = zoom to region, right click = zoom out.
   Keys:  r = reset view, q = quit. *)

let width = 1200
let height = 900
let aspect = float_of_int height /. float_of_int width

(* ---- view: center and horizontal extent in the complex plane ---- *)

let center_re = ref (-0.5)
let center_im = ref 0.0
let extent = ref 3.2

let reset_view () =
  center_re := -0.5;
  center_im := 0.0;
  extent := 3.2

(* deeper zoom needs more iterations to keep detail *)
let iterations () =
  256 + int_of_float (48.0 *. Float.max 0.0 (log (3.2 /. !extent)))

(* fx, fy are window positions as fractions in 0..1 *)
let re_at fx = !center_re +. ((fx -. 0.5) *. !extent)
let im_at fy = !center_im +. ((fy -. 0.5) *. !extent *. aspect)

(* ---- mandelbrot ---- *)

(* interior shortcut: main cardioid and period-2 bulb *)
let inside_main_bulbs re im =
  let x = re -. 0.25 in
  let q = (x *. x) +. (im *. im) in
  q *. (q +. x) < 0.25 *. im *. im
  || ((re +. 1.0) *. (re +. 1.0)) +. (im *. im) < 0.0625

(* smoothed escape count, or -1.0 when the point never escapes *)
let escape_count limit re im =
  if inside_main_bulbs re im then -1.0
  else
    let rec go x y i =
      let x2 = x *. x and y2 = y *. y in
      if x2 +. y2 > 4.0 then
        float_of_int i -. (log (log (x2 +. y2) /. 2.0) /. log 2.0)
      else if i >= limit then -1.0
      else go (x2 -. y2 +. re) ((2.0 *. x *. y) +. im) (i + 1)
    in
    go re im 0

(* xrgb8888 pixel *)
let color n =
  let t = 0.07 *. n in
  let channel phase = int_of_float (127.5 *. (1.0 +. sin (t +. phase))) in
  Int32.of_int
    (0xFF000000 lor (channel 0.0 lsl 16) lor (channel 2.1 lsl 8) lor channel 4.2)

(* ---- image: the rendered fractal, kept between presents ---- *)

let fractal : Cairo.Image.data32 =
  Bigarray.Array2.create Bigarray.Int32 Bigarray.c_layout height width

let render_fractal () =
  let limit = iterations () in
  for py = 0 to height - 1 do
    for px = 0 to width - 1 do
      let re = re_at (float_of_int px /. float_of_int width) in
      let im = im_at (float_of_int py /. float_of_int height) in
      let n = escape_count limit re im in
      fractal.{py, px} <- (if n < 0.0 then 0xFF000000l else color n)
    done
  done

let draw_selection (data : Cairo.Image.data32) x0 y0 x1 y1 =
  let dot px py =
    if px >= 0 && px < width && py >= 0 && py < height then
      data.{py, px} <- 0xFFFFFFFFl
  in
  for px = x0 to x1 do dot px y0; dot px y1 done;
  for py = y0 to y1 do dot x0 py; dot x1 py done

(* ---- ui ---- *)

let () =
  render_fractal ();
  let pointer_x = ref 0 and pointer_y = ref 0 in
  let selecting = ref false in
  let start_x = ref 0 and start_y = ref 0 in
  let zoom_to t fx fy factor =
    center_re := re_at fx;
    center_im := im_at fy;
    extent := !extent *. factor;
    render_fractal ();
    Wl_common.request_redraw t
  in
  let zoom_at_pointer t factor =
    zoom_to t
      (float_of_int !pointer_x /. float_of_int width)
      (float_of_int !pointer_y /. float_of_int height)
      factor
  in
  let finish_selection t =
    selecting := false;
    let dx = abs (!pointer_x - !start_x) and dy = abs (!pointer_y - !start_y) in
    if dx > 4 && dy > 4 then
      let fx = float_of_int (!start_x + !pointer_x) /. 2.0 /. float_of_int width in
      let fy = float_of_int (!start_y + !pointer_y) /. 2.0 /. float_of_int height in
      let factor =
        Float.max
          (float_of_int dx /. float_of_int width)
          (float_of_int dy /. float_of_int height)
      in
      zoom_to t fx fy factor
    else zoom_at_pointer t 0.5    (* plain click: zoom in on that point *)
  in
  Wl_common.run ~title:"fractal" ~app_id:"fractal" ~width ~height
    ~on_key:(fun t key ->
      if key = 19 (* r *) then begin
        reset_view ();
        render_fractal ();
        Wl_common.request_redraw t
      end)
    ~on_motion:(fun t ~x ~y ->
      pointer_x := x;
      pointer_y := y;
      if !selecting then Wl_common.request_redraw t)
    ~on_button:(fun t ~x:_ ~y:_ ~button ~pressed ->
      match button, pressed with        (* evdev button codes *)
      | 272 (* left *), true ->
        selecting := true;
        start_x := !pointer_x;
        start_y := !pointer_y
      | 272, false when !selecting -> finish_selection t
      | 273 (* right *), true -> zoom_at_pointer t 2.0
      | _ -> ())
    ~draw:(fun _ frame ->
      Bigarray.Array2.blit fractal frame.pixels;
      if !selecting then
        draw_selection frame.pixels
          (min !start_x !pointer_x) (min !start_y !pointer_y)
          (max !start_x !pointer_x) (max !start_y !pointer_y))
    ()
