open Wayland
module WC = Wayland.Wayland_client
module Proto = Wayland.Wayland_proto
module Xdg = Wayland_protocols.Xdg_shell_client
module Deco = Wayland_protocols.Xdg_decoration_unstable_v1_client

let log fmt = Printf.eprintf ("[%.3f] " ^^ fmt ^^ "\n%!") (Unix.gettimeofday ())

type frame = {
  cr : Cairo.context;
  pixels : Cairo.Image.data32;
  width : int;
  height : int;
}

type t = {
  mutable running : bool;
  mutable pending : bool;
  mutable present : unit -> unit;
  closed : unit Eio.Promise.t;
  closed_r : unit Eio.Promise.u;
}

let request_redraw t = if t.running then t.present ()

let close t =
  if t.running then begin
    t.running <- false;
    Eio.Promise.resolve t.closed_r ()
  end

let key_q = 16

let shm_fd size =
  let dir = Option.value (Sys.getenv_opt "XDG_RUNTIME_DIR") ~default:"/tmp" in
  let path = Filename.temp_file ~temp_dir:dir "wl-common" ".shm" in
  let fd = Unix.openfile path [ Unix.O_RDWR ] 0o600 in
  Unix.unlink path;
  Unix.ftruncate fd size;
  fd

let run ~title ?(app_id = "wl-common-app") ~width ~height ?fps ?on_key
    ?on_button ?on_motion ~draw () =
  let socket = Unix_transport.socket_path () in
  if not (Sys.file_exists socket) then begin
    log "ui: no wayland socket at %s" socket;
    log "ui: run from a wayland session (on WSL: a WSLg shell; try 'wsl --shutdown' if the display is stuck)";
    exit 1
  end;
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let transport = Unix_transport.connect ~sw ~net:(Eio.Stdenv.net env) () in
  let display = Client.connect ~sw transport in
  log "ui: connected to wayland at %s" socket;
  let closed, closed_r = Eio.Promise.create () in
  let t =
    { running = true; pending = false; present = (fun () -> ()); closed;
      closed_r }
  in
  let reg = Registry.of_display display in
  let compositor = Registry.bind reg @@ new WC.Wl_compositor.v1 in
  let shm =
    Registry.bind reg
    @@ object
         inherit [_] WC.Wl_shm.v1
         method private on_format _ ~format:_ = ()
       end
  in
  let wm_base =
    Registry.bind reg
    @@ object
         inherit [_] Xdg.Xdg_wm_base.v1
         method private on_ping p ~serial = Xdg.Xdg_wm_base.pong p ~serial
       end
  in

  let pointer_x = ref 0 and pointer_y = ref 0 in
  let make_keyboard seat =
    ignore
      (WC.Wl_seat.get_keyboard seat
      @@ object
           inherit [_] WC.Wl_keyboard.v1
           method private on_keymap _ ~format:_ ~fd ~size:_ = Unix.close fd
           method private on_enter _ ~serial:_ ~surface:_ ~keys:_ = ()
           method private on_leave _ ~serial:_ ~surface:_ = ()
           method private on_key _ ~serial:_ ~time:_ ~key ~state =
             (match state with
              | Proto.Wl_keyboard.Key_state.Pressed ->
                let k = Int32.to_int key in
                if k = key_q then begin
                  log "ui: 'q' pressed, exiting";
                  close t
                end
                else Option.iter (fun f -> f t k) on_key
              | _ -> ())
           method private on_modifiers _ ~serial:_ ~mods_depressed:_
               ~mods_latched:_ ~mods_locked:_ ~group:_ = ()
           method private on_repeat_info _ ~rate:_ ~delay:_ = ()
         end)
  in
  let make_pointer seat =
    ignore
      (WC.Wl_seat.get_pointer seat
      @@ object
           inherit [_] WC.Wl_pointer.v1
           method private on_enter _ ~serial:_ ~surface:_ ~surface_x:_
               ~surface_y:_ = ()
           method private on_leave _ ~serial:_ ~surface:_ = ()
           method private on_motion _ ~time:_ ~surface_x ~surface_y =
             pointer_x := Fixed.to_int surface_x;
             pointer_y := Fixed.to_int surface_y;
             Option.iter (fun f -> f t ~x:!pointer_x ~y:!pointer_y) on_motion
           method private on_button _ ~serial:_ ~time:_ ~button ~state =
             let pressed = state = Proto.Wl_pointer.Button_state.Pressed in
             Option.iter
               (fun f ->
                 f t ~x:!pointer_x ~y:!pointer_y
                   ~button:(Int32.to_int button) ~pressed)
               on_button
           method private on_axis _ ~time:_ ~axis:_ ~value:_ = ()
           method private on_axis_source _ ~axis_source:_ = ()
           method private on_axis_stop _ ~time:_ ~axis:_ = ()
           method private on_axis_discrete _ ~axis:_ ~discrete:_ = ()
           method private on_axis_value120 _ ~axis:_ ~value120:_ = ()
           method private on_axis_relative_direction _ ~axis:_ ~direction:_ =
             ()
           method private on_frame _ = ()
           method private on_warp _ ~surface_x:_ ~surface_y:_ = ()
         end)
  in
  let want_pointer = on_button <> None || on_motion <> None in
  let have_keyboard = ref false and have_pointer = ref false in
  let _seat =
    Registry.bind reg
    @@ object
         inherit [_] WC.Wl_seat.v1
         method private on_capabilities seat ~capabilities =
           let has bit = Int32.logand capabilities bit <> 0l in
           if (not !have_keyboard) && has Proto.Wl_seat.Capability.keyboard
           then begin
             have_keyboard := true;
             make_keyboard seat
           end;
           if want_pointer && (not !have_pointer)
              && has Proto.Wl_seat.Capability.pointer
           then begin
             have_pointer := true;
             make_pointer seat
           end
         method private on_name _ ~name:_ = ()
       end
  in

  let surface =
    WC.Wl_compositor.create_surface compositor
    @@ object
         inherit [_] WC.Wl_surface.v1
         method private on_enter _ ~output:_ = ()
         method private on_leave _ ~output:_ = ()
         method private on_preferred_buffer_scale _ ~factor:_ = ()
         method private on_preferred_buffer_transform _ ~transform:_ = ()
       end
  in
  let configured, set_configured = Eio.Promise.create () in
  let xdg_surface =
    Xdg.Xdg_wm_base.get_xdg_surface wm_base ~surface
    @@ object
         inherit [_] Xdg.Xdg_surface.v1
         method private on_configure p ~serial =
           Xdg.Xdg_surface.ack_configure p ~serial;
           ignore (Eio.Promise.try_resolve set_configured ())
       end
  in
  let toplevel =
    Xdg.Xdg_surface.get_toplevel xdg_surface
    @@ object
         inherit [_] Xdg.Xdg_toplevel.v1
         method private on_configure _ ~width:_ ~height:_ ~states:_ = ()
         method private on_close _ =
           log "ui: window closed";
           close t
         method private on_configure_bounds _ ~width:_ ~height:_ = ()
         method private on_wm_capabilities _ ~capabilities:_ = ()
       end
  in
  Xdg.Xdg_toplevel.set_title toplevel ~title;
  Xdg.Xdg_toplevel.set_app_id toplevel ~app_id;
  (* server-side decorations, when the compositor offers them *)
  (match Registry.get reg "zxdg_decoration_manager_v1" with
  | [] -> ()
  | _ ->
    let manager = Registry.bind reg (new Deco.Zxdg_decoration_manager_v1.v1) in
    let decoration =
      Deco.Zxdg_decoration_manager_v1.get_toplevel_decoration manager
        (object
           inherit [_] Deco.Zxdg_toplevel_decoration_v1.v1
           method private on_configure _ ~mode:_ = ()
         end)
        ~toplevel
    in
    Deco.Zxdg_toplevel_decoration_v1.set_mode decoration
      ~mode:Deco.Zxdg_toplevel_decoration_v1.Mode.Server_side);
  WC.Wl_surface.commit surface;
  Eio.Promise.await configured;
  log "ui: window mapped (%dx%d%s, double-buffered shm)" width height
    (match fps with
     | Some f -> Printf.sprintf ", %.0f fps" f
     | None -> ", on-demand");

  (* Two shm buffers shared with the compositor: attach/commit is zero-copy.
     Cairo cannot target mapped memory directly, so drawing goes to a private
     image surface that is blitted into the free buffer per frame. *)
  let stride = Cairo.Image.(stride_for_width RGB24 width) in
  let bufsize = stride * height in
  let fd = shm_fd (2 * bufsize) in
  let data =
    Bigarray.array1_of_genarray
      (Unix.map_file fd Bigarray.int8_unsigned Bigarray.c_layout true
         [| 2 * bufsize |])
  in
  let pool =
    WC.Wl_shm.create_pool shm (new WC.Wl_shm_pool.v1) ~fd
      ~size:(Int32.of_int (2 * bufsize))
  in
  Unix.close fd;
  let busy = [| false; false |] in
  let present_ref = ref (fun () -> ()) in
  let buffers =
    Array.init 2 (fun i ->
        WC.Wl_shm_pool.create_buffer pool
          (object
             inherit [_] WC.Wl_buffer.v1
             method private on_release _ =
               busy.(i) <- false;
               if t.pending && t.running then begin
                 t.pending <- false;
                 !present_ref ()
               end
           end)
          ~offset:(Int32.of_int (i * bufsize))
          ~width:(Int32.of_int width) ~height:(Int32.of_int height)
          ~stride:(Int32.of_int stride) ~format:Proto.Wl_shm.Format.Xrgb8888)
  in
  let img = Cairo.Image.create Cairo.Image.RGB24 ~w:width ~h:height in
  let frame =
    { cr = Cairo.create img; pixels = Cairo.Image.get_data32 img; width;
      height }
  in
  let pixels8 = Cairo.Image.get_data8 img in
  let present () =
    if t.running then
      match
        if not busy.(0) then Some 0 else if not busy.(1) then Some 1 else None
      with
      | None -> t.pending <- true
      | Some i ->
        draw t frame;
        Cairo.Surface.flush img;
        Bigarray.Array1.blit pixels8
          (Bigarray.Array1.sub data (i * bufsize) bufsize);
        WC.Wl_surface.attach surface ~buffer:(Some buffers.(i)) ~x:0l ~y:0l;
        WC.Wl_surface.damage surface ~x:0l ~y:0l ~width:Int32.max_int
          ~height:Int32.max_int;
        WC.Wl_surface.commit surface;
        busy.(i) <- true
  in
  present_ref := present;
  t.present <- present;
  present ();
  (match fps with
  | Some f ->
    let dt = 1. /. f in
    let clock = Eio.Stdenv.clock env in
    while t.running do
      present ();
      Eio.Time.sleep clock dt
    done
  | None -> Eio.Promise.await t.closed);
  Client.stop display
