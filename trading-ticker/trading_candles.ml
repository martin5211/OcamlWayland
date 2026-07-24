(* Candlestick variant of trading_ticker.ml: same core trading system and
   low-latency infrastructure, but ticks aggregate into time-bucketed OHLC
   candles drawn as a candle chart.

   Usage: trading_candles.exe [SYMBOL] [CANDLE_SECONDS]

   Quotes come from the Finnhub REST API when FINNHUB_API_KEY is set;
   otherwise a simulated random walk keeps the pipeline running. *)

module Infra = struct
  let now_ns () = Mtime.to_uint64_ns (Mtime_clock.now ())

  type tick = { mutable price : float; mutable ts_ns : int64 }

  (* Single-producer single-consumer ring: the feed domain pushes, the UI
     domain pops. Slots are preallocated; push/pop only mutate them. *)
  module Ring = struct
    type t = {
      slots : tick array;
      mask : int;
      head : int Atomic.t;
      tail : int Atomic.t;
    }

    let create bits =
      let n = 1 lsl bits in
      { slots = Array.init n (fun _ -> { price = 0.; ts_ns = 0L });
        mask = n - 1;
        head = Atomic.make 0;
        tail = Atomic.make 0 }

    (* Drop the tick when full: never block the producer. *)
    let push t ~price ~ts_ns =
      let h = Atomic.get t.head in
      if h - Atomic.get t.tail <= t.mask then begin
        let s = t.slots.(h land t.mask) in
        s.price <- price;
        s.ts_ns <- ts_ns;
        Atomic.set t.head (h + 1)
      end

    let pop t out =
      let tl = Atomic.get t.tail in
      if tl = Atomic.get t.head then false
      else begin
        let s = t.slots.(tl land t.mask) in
        out.price <- s.price;
        out.ts_ns <- s.ts_ns;
        Atomic.set t.tail (tl + 1);
        true
      end
  end

  (* Fixed-window latency percentiles; sorting happens on the render path,
     recording is a single store. *)
  module Latency = struct
    type t = { samples : float array; mutable count : int; mutable idx : int }

    let create n = { samples = Array.make n 0.; count = 0; idx = 0 }

    let record t v =
      t.samples.(t.idx) <- v;
      t.idx <- (t.idx + 1) mod Array.length t.samples;
      if t.count < Array.length t.samples then t.count <- t.count + 1

    let percentile t p =
      if t.count = 0 then 0.
      else begin
        let s = Array.sub t.samples 0 t.count in
        Array.sort compare s;
        s.(int_of_float (p *. float_of_int (t.count - 1)))
      end
  end
end

let log fmt = Wl_common.log fmt

module Core = struct
  type side = Buy | Sell

  type fill = { side : side; qty : int; price : float }

  (* All-float records: fields stay unboxed, so tick updates do not allocate. *)
  type prices = { mutable last : float; mutable prev : float; mutable ema : float }

  type candle = {
    mutable o : float;
    mutable h : float;
    mutable l : float;
    mutable c : float;
    mutable t0 : float;
  }

  type t = {
    px : prices;
    mutable first : float;
    mutable ticks : int;
    mutable position : int;
    mutable cash : float;
    mutable fills : fill list;
    candles : candle array;
    mutable ncandles : int;
    period : float;
  }

  let max_pos = 100
  let ema_alpha = 0.05
  let warmup = 20
  let visible = 64

  let create ~period =
    { px = { last = 0.; prev = 0.; ema = 0. };
      first = 0.; ticks = 0; position = 0; cash = 0.; fills = [];
      candles =
        Array.init visible (fun _ ->
            { o = 0.; h = 0.; l = 0.; c = 0.; t0 = nan });
      ncandles = 0;
      period }

  let rec take n = function
    | x :: xs when n > 0 -> x :: take (n - 1) xs
    | _ -> []

  let execute t side qty price =
    let signed = match side with Buy -> qty | Sell -> -qty in
    t.position <- t.position + signed;
    t.cash <- t.cash -. float_of_int signed *. price;
    t.fills <- take 4 ({ side; qty; price } :: t.fills)

  let candle t i = t.candles.(i mod visible)

  (* Bucket ticks into fixed wall-clock periods; the slot array is a ring,
     so a new bucket just overwrites the oldest candle in place. *)
  let update_candles t price now =
    let bucket = Float.round (now /. t.period -. 0.5) *. t.period in
    if t.ncandles > 0 && (candle t (t.ncandles - 1)).t0 = bucket then begin
      let cur = candle t (t.ncandles - 1) in
      cur.h <- Float.max cur.h price;
      cur.l <- Float.min cur.l price;
      cur.c <- price
    end
    else begin
      let nc = candle t t.ncandles in
      nc.o <- price; nc.h <- price; nc.l <- price; nc.c <- price;
      nc.t0 <- bucket;
      t.ncandles <- t.ncandles + 1
    end

  (* EMA momentum: hold max_pos above the EMA, flat below. *)
  let on_tick t price now =
    let p = t.px in
    if t.ticks = 0 then begin
      t.first <- price; p.prev <- price; p.ema <- price
    end else
      p.prev <- p.last;
    p.last <- price;
    p.ema <- p.ema +. ema_alpha *. (price -. p.ema);
    update_candles t price now;
    t.ticks <- t.ticks + 1;
    if t.ticks > warmup then begin
      let target = if p.last > p.ema then max_pos else 0 in
      let delta = target - t.position in
      if delta <> 0 then
        execute t (if delta > 0 then Buy else Sell) (abs delta) price
    end

  let pnl t = t.cash +. float_of_int t.position *. t.px.last
end

module Feed = struct
  let float_after body key =
    let klen = String.length key and blen = String.length body in
    let rec search i =
      if i + klen > blen then None
      else if String.sub body i klen = key then begin
        let j = ref (i + klen) in
        while !j < blen
              && (match body.[!j] with
                  | '0' .. '9' | '.' | '-' | '+' | 'e' | 'E' -> true
                  | _ -> false)
        do incr j done;
        float_of_string_opt (String.sub body (i + klen) (!j - i - klen))
      end
      else search (i + 1)
    in
    search 0

  (* The URL (and key) go to curl over stdin, not argv, so the token never
     shows up in the process list. *)
  let fetch_quote symbol token =
    let ic, oc = Unix.open_process "curl -fsS --max-time 3 --config -" in
    Printf.fprintf oc "url = \"https://finnhub.io/api/v1/quote?symbol=%s&token=%s\"\n"
      symbol token;
    close_out oc;
    let body = In_channel.input_all ic in
    match Unix.close_process (ic, oc) with
    | Unix.WEXITED 0 -> (
      match float_after body "\"c\":" with
      | Some p when p > 0. -> Ok p
      | _ ->
        Error
          (Printf.sprintf "unexpected response: %s"
             (String.sub body 0 (min 120 (String.length body)))))
    | Unix.WEXITED n -> Error (Printf.sprintf "curl exited with %d" n)
    | _ -> Error "curl was killed"

  let live_loop ring symbol token =
    while true do
      (try
         match fetch_quote symbol token with
         | Ok p ->
           log "feed: %s %.2f" symbol p;
           Infra.Ring.push ring ~price:p ~ts_ns:(Infra.now_ns ())
         | Error e -> log "feed: %s" e
       with e -> log "feed: %s" (Printexc.to_string e));
      Unix.sleepf 1.0
    done

  let sim_loop ring =
    let rng = Random.State.make_self_init () in
    let price = ref 100. in
    while true do
      let g = Random.State.float rng 1.0 -. 0.5 in
      price := Float.max 1. (!price *. (1. +. 0.0008 *. g));
      Infra.Ring.push ring ~price:!price ~ts_ns:(Infra.now_ns ());
      Unix.sleepf 0.05
    done

  let start ring symbol =
    match Sys.getenv_opt "FINNHUB_API_KEY" with
    | Some token when token <> "" ->
      log "feed: polling finnhub for %s every 1s" symbol;
      ignore (Domain.spawn (fun () -> live_loop ring symbol token));
      "finnhub"
    | _ ->
      log "feed: FINNHUB_API_KEY not set, using simulated random walk";
      ignore (Domain.spawn (fun () -> sim_loop ring));
      "simulated"
end

module Ui = struct
  let width = 640
  let height = 400

  let up_rgb = (0.30, 0.76, 0.54)
  let down_rgb = (0.90, 0.28, 0.30)
  let text_rgb = (0.85, 0.87, 0.90)
  let dim_rgb = (0.45, 0.49, 0.55)

  let text cr ~x ~y ~size ~rgb s =
    let r, g, b = rgb in
    Cairo.set_source_rgb cr r g b;
    Cairo.set_font_size cr size;
    Cairo.move_to cr x y;
    Cairo.show_text cr s

  let candlesticks cr (core : Core.t) ~x ~y ~w ~h =
    let n = min core.ncandles Core.visible in
    if n >= 1 then begin
      let lo = ref infinity and hi = ref neg_infinity in
      for i = core.ncandles - n to core.ncandles - 1 do
        let c = Core.candle core i in
        lo := Float.min !lo c.l;
        hi := Float.max !hi c.h
      done;
      let span = Float.max (!hi -. !lo) 1e-9 in
      let py v = y +. h -. h *. (v -. !lo) /. span in
      let cw = w /. float_of_int Core.visible in
      for i = 0 to n - 1 do
        let c = Core.candle core (core.ncandles - n + i) in
        let cx = x +. w -. (float_of_int (n - i) -. 0.5) *. cw in
        let r, g, b = if c.c >= c.o then up_rgb else down_rgb in
        Cairo.set_source_rgb cr r g b;
        Cairo.set_line_width cr 1.;
        Cairo.move_to cr cx (py c.h);
        Cairo.line_to cr cx (py c.l);
        Cairo.stroke cr;
        let top = Float.min (py c.o) (py c.c) in
        let bh = Float.max 1. (Float.abs (py c.o -. py c.c)) in
        Cairo.rectangle cr (cx -. 0.35 *. cw) top ~w:(0.7 *. cw) ~h:bh;
        Cairo.fill cr
      done;
      text cr ~x:(x +. w -. 60.) ~y:(y +. 12.) ~size:11. ~rgb:dim_rgb
        (Printf.sprintf "%.2f" !hi);
      text cr ~x:(x +. w -. 60.) ~y:(y +. h -. 2.) ~size:11. ~rgb:dim_rgb
        (Printf.sprintf "%.2f" !lo)
    end

  let draw cr (core : Core.t) lat ~symbol ~mode =
    Cairo.set_source_rgb cr 0.055 0.066 0.086;
    Cairo.paint cr;
    Cairo.select_font_face cr "monospace" ~weight:Cairo.Bold;
    text cr ~x:24. ~y:34. ~size:16. ~rgb:text_rgb
      (Printf.sprintf "%s  [%s]  %.0fs candles" symbol mode core.period);
    text cr ~x:490. ~y:34. ~size:12. ~rgb:dim_rgb "wayland / shm";
    if core.ticks = 0 then
      text cr ~x:24. ~y:96. ~size:40. ~rgb:dim_rgb "waiting for feed..."
    else begin
      let dir_rgb =
        if core.px.last > core.px.prev then up_rgb
        else if core.px.last < core.px.prev then down_rgb
        else text_rgb
      in
      text cr ~x:24. ~y:96. ~size:44. ~rgb:dir_rgb
        (Printf.sprintf "%.2f" core.px.last);
      let cur = Core.candle core (core.ncandles - 1) in
      text cr ~x:24. ~y:124. ~size:14.
        ~rgb:(if cur.c >= cur.o then up_rgb else down_rgb)
        (Printf.sprintf "O %.2f  H %.2f  L %.2f  C %.2f   ema %.2f"
           cur.o cur.h cur.l cur.c core.px.ema);
      Cairo.select_font_face cr "monospace";
      text cr ~x:24. ~y:156. ~size:13. ~rgb:text_rgb
        (Printf.sprintf "pos %4d   cash %12.2f   pnl %+10.2f"
           core.position core.cash (Core.pnl core));
      candlesticks cr core ~x:24. ~y:170. ~w:592. ~h:130.;
      text cr ~x:24. ~y:330. ~size:12. ~rgb:dim_rgb
        (Printf.sprintf "tick->render  p50 %.0fus  p99 %.0fus   ticks %d"
           (Infra.Latency.percentile lat 0.5)
           (Infra.Latency.percentile lat 0.99)
           core.ticks);
      List.iteri
        (fun i (f : Core.fill) ->
          let side, rgb =
            match f.side with Buy -> "BUY ", up_rgb | Sell -> "SELL", down_rgb
          in
          text cr ~x:24. ~y:(352. +. 15. *. float_of_int i) ~size:12. ~rgb
            (Printf.sprintf "%s %4d @ %.2f" side f.qty f.price))
        core.fills
    end

  let run ~symbol ~mode ~period ring =
    let core = Core.create ~period in
    let lat = Infra.Latency.create 512 in
    let scratch : Infra.tick = { price = 0.; ts_ns = 0L } in
    Wl_common.run
      ~title:(Printf.sprintf "%s - trading candles" symbol)
      ~app_id:"trading-candles" ~width ~height ~fps:20.
      ~draw:(fun _ frame ->
        let got = ref false in
        while Infra.Ring.pop ring scratch do
          got := true;
          Core.on_tick core scratch.price (Unix.gettimeofday ())
        done;
        if !got then
          Infra.Latency.record lat
            (Int64.to_float (Int64.sub (Infra.now_ns ()) scratch.ts_ns)
            /. 1e3);
        draw frame.cr core lat ~symbol ~mode)
      ()
end

let () =
  let symbol =
    if Array.length Sys.argv > 1 then Sys.argv.(1) else "AAPL" in
  let period =
    if Array.length Sys.argv > 2 then
      Float.max 1. (float_of_string Sys.argv.(2))
    else 5.
  in
  let ring = Infra.Ring.create 10 in
  let mode = Feed.start ring symbol in
  Ui.run ~symbol ~mode ~period ring
