(** Minimal Wayland application harness shared by the examples in this
    repository. It owns the protocol plumbing — registry, xdg-shell window,
    server-side decorations when available, shared-memory double buffering,
    keyboard and pointer input — so applications only provide a draw
    callback and input handlers. *)

type t
(** A running window. *)

type frame = {
  cr : Cairo.context;
      (** Cairo context for vector and text drawing. If you mix it with
          direct [pixels] writes in the same frame, call
          [Cairo.Surface.mark_dirty] in between. *)
  pixels : Cairo.Image.data32;
      (** The same surface as raw xrgb8888 pixels, indexed [{y, x}]. *)
  width : int;
  height : int;
}
(** One frame to draw into; passed to the [draw] callback. *)

val log : ('a, out_channel, unit) format -> 'a
(** Timestamped line on stderr. *)

val request_redraw : t -> unit
(** Draw and present a frame now (or as soon as a buffer is free).
    Only needed by on-demand applications ([fps] = [None]). *)

val close : t -> unit
(** Programmatic quit; equivalent to pressing q or closing the window. *)

val run :
  title:string ->
  ?app_id:string ->
  width:int ->
  height:int ->
  ?fps:float ->
  ?on_key:(t -> int -> unit) ->
  ?on_button:(t -> x:int -> y:int -> button:int -> pressed:bool -> unit) ->
  ?on_motion:(t -> x:int -> y:int -> unit) ->
  draw:(t -> frame -> unit) ->
  unit ->
  unit
(** [run ~title ~width ~height ~draw ()] opens the window and blocks until
    it closes. With [fps] the window redraws continuously at that rate;
    without it the window draws once and then only on {!request_redraw}.

    [on_key] receives evdev keycodes on key press; q (16) always quits and
    is not forwarded. [on_button] receives evdev button codes (272 = left,
    273 = right) with the last known pointer position; [on_motion] receives
    pointer positions in window pixels. The pointer is only requested from
    the compositor when one of these two callbacks is given. *)
