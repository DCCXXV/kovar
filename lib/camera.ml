let eye_offset = 6.5
let player_height = 7.0
let player_half_width = 1.4
let max_speed = 14.0
let accel_ground = 90.0
let accel_air = 20.0
let friction = 12.0
let air_friction = 3.0
let gravity = 30.0
let jump_vel = 14.0
let mouse_sens = 0.003
let max_pitch = (Float.pi /. 2.) -. 0.01
let skin = 0.001
let push_speed = 18.0
let step_height = 1.0

type event =
  | Nothing
  | Won

type t =
  { mutable cam : Raylib.Camera3D.t
  ; mutable vel : Raylib.Vector3.t
  ; mutable yaw : float
  ; mutable pitch : float
  ; mutable on_ground : bool
  ; mutable smooth_y : float
  ; mutable respawn_pos : Raylib.Vector3.t
  ; mutable touch_death : bool
  ; mutable touch_end : bool
  }

let create () =
  let y = 0.5 +. eye_offset +. 0.1 in
  let center = float World.size /. 2. in
  let pos = Raylib.Vector3.create center y center in
  let target = Raylib.Vector3.create (center +. 1.) y center in
  let cam =
    Raylib.Camera3D.create
      pos
      target
      (Raylib.Vector3.create 0. 1. 0.)
      85.
      Raylib.CameraProjection.Perspective
  in
  let dx = Raylib.Vector3.x target -. Raylib.Vector3.x pos in
  let dz = Raylib.Vector3.z target -. Raylib.Vector3.z pos in
  { cam
  ; vel = Raylib.Vector3.create 0. 0. 0.
  ; yaw = atan2 dz dx
  ; pitch = 0.
  ; on_ground = false
  ; smooth_y = y
  ; respawn_pos = pos
  ; touch_death = false
  ; touch_end = false
  }
;;

let raylib_camera t = t.cam

let render_camera t =
  let pos = Raylib.Camera3D.position t.cam in
  let tgt = Raylib.Camera3D.target t.cam in
  let dy = t.smooth_y -. Raylib.Vector3.y pos in
  Raylib.Camera3D.create
    (Raylib.Vector3.create (Raylib.Vector3.x pos) t.smooth_y (Raylib.Vector3.z pos))
    (Raylib.Vector3.create
       (Raylib.Vector3.x tgt)
       (Raylib.Vector3.y tgt +. dy)
       (Raylib.Vector3.z tgt))
    (Raylib.Camera3D.up t.cam)
    (Raylib.Camera3D.fovy t.cam)
    (Raylib.Camera3D.projection t.cam)
;;

let free_update t =
  Raylib.update_camera (Ctypes.addr t.cam) Raylib.CameraMode.Free;
  t.smooth_y <- Raylib.Vector3.y (Raylib.Camera3D.position t.cam)
;;

let dot_xz a b =
  (Raylib.Vector3.x a *. Raylib.Vector3.x b) +. (Raylib.Vector3.z a *. Raylib.Vector3.z b)
;;

(* min and max corners of the player collision box from the camera position
   the camera sits eye_offset above the feet *)
let player_bounds px py pz =
  let feet = py -. eye_offset in
  let head = feet +. player_height in
  ( px -. player_half_width
  , px +. player_half_width
  , feet
  , head
  , pz -. player_half_width
  , pz +. player_half_width )
;;

let voxel_solid x y z = World.in_bounds x y z && World.is_solid x y z
let neighbor_offsets = [| 1, 0, 0; -1, 0, 0; 0, 1, 0; 0, -1, 0; 0, 0, 1; 0, 0, -1 |]

let push_has_flip_neighbor vx vy vz =
  Array.exists
    (fun (dx, dy, dz) ->
       let nx = vx + dx
       and ny = vy + dy
       and nz = vz + dz in
       World.in_bounds nx ny nz && World.get nx ny nz = World.Flip)
    neighbor_offsets
;;

(* call f on every solid voxel whose 1x1x1 cell overlaps the given player box
   each voxel sits centered on its integer coords so it spans [vx - 0.5, vx + 0.5] *)
let iter_overlapping (xmin, xmax, ymin, ymax, zmin, zmax) f =
  let lo a = int_of_float (Float.floor (a +. 0.5)) in
  let hi a = int_of_float (Float.ceil (a -. 0.5)) in
  for vx = lo xmin to hi xmax do
    for vy = lo ymin to hi ymax do
      for vz = lo zmin to hi zmax do
        if voxel_solid vx vy vz then f vx vy vz
      done
    done
  done
;;

let player_fits px py pz =
  let found = ref false in
  iter_overlapping (player_bounds px py pz) (fun _ _ _ -> found := true);
  not !found
;;

let set_cam_pos t px py pz =
  t.cam
  <- Raylib.Camera3D.create
       (Raylib.Vector3.create px py pz)
       (Raylib.Camera3D.target t.cam)
       (Raylib.Camera3D.up t.cam)
       (Raylib.Camera3D.fovy t.cam)
       (Raylib.Camera3D.projection t.cam)
;;

let resolve_axis t axis dpos =
  let pos = Raylib.Camera3D.position t.cam in
  let px = Raylib.Vector3.x pos in
  let py = Raylib.Vector3.y pos in
  let pz = Raylib.Vector3.z pos in
  let nx, ny, nz =
    match axis with
    | `X -> px +. dpos, py, pz
    | `Y -> px, py +. dpos, pz
    | `Z -> px, py, pz +. dpos
  in
  let resolved = ref (nx, ny, nz) in
  let collided = ref false in
  let push_hit = ref false in
  let pull_hit = ref false in
  let s = if dpos > 0. then 1 else -1 in
  iter_overlapping (player_bounds nx ny nz) (fun vx vy vz ->
    collided := true;
    (match World.get vx vy vz with
     | World.Push ->
       if push_has_flip_neighbor vx vy vz then pull_hit := true else push_hit := true
     | World.Flip ->
       let bx, by, bz =
         match axis with
         | `X -> vx + s, vy, vz
         | `Y -> vx, vy + s, vz
         | `Z -> vx, vy, vz + s
       in
       if World.in_bounds bx by bz && World.get bx by bz = World.Push
       then pull_hit := true
     | World.Death -> t.touch_death <- true
     | World.End -> t.touch_end <- true
     | _ -> ());
    let rx, ry, rz = !resolved in
    match axis with
    | `X ->
      if dpos > 0.
      then resolved := float vx -. 0.5 -. player_half_width -. skin, ry, rz
      else if dpos < 0.
      then resolved := float vx +. 0.5 +. player_half_width +. skin, ry, rz
    | `Y ->
      if dpos > 0.
      then resolved := rx, float vy -. 0.5 -. (player_height -. eye_offset) -. skin, rz
      else if dpos < 0.
      then resolved := rx, float vy +. 0.5 +. eye_offset +. skin, rz
    | `Z ->
      if dpos > 0.
      then resolved := rx, ry, float vz -. 0.5 -. player_half_width -. skin
      else if dpos < 0.
      then resolved := rx, ry, float vz +. 0.5 +. player_half_width +. skin);
  let rx, ry, rz = !resolved in
  t.cam
  <- Raylib.Camera3D.create
       (Raylib.Vector3.create rx ry rz)
       (Raylib.Camera3D.target t.cam)
       (Raylib.Camera3D.up t.cam)
       (Raylib.Camera3D.fovy t.cam)
       (Raylib.Camera3D.projection t.cam);
  if !collided
  then (
    let v = t.vel in
    let vx = Raylib.Vector3.x v in
    let vy = Raylib.Vector3.y v in
    let vz = Raylib.Vector3.z v in
    if !pull_hit
    then (
      (* push with flip attachment on the touched face: pull toward the push *)
      let launch = float s *. push_speed in
      t.vel
      <- (match axis with
          | `X -> Raylib.Vector3.create launch vy vz
          | `Y -> Raylib.Vector3.create vx launch vz
          | `Z -> Raylib.Vector3.create vx vy launch))
    else if !push_hit
    then (
      (* launch along the outward face normal of the touched face *)
      let launch = float (-s) *. push_speed in
      t.vel
      <- (match axis with
          | `X -> Raylib.Vector3.create launch vy vz
          | `Y -> Raylib.Vector3.create vx launch vz
          | `Z -> Raylib.Vector3.create vx vy launch))
    else (
      t.vel
      <- (match axis with
          | `X -> Raylib.Vector3.create 0. vy vz
          | `Y -> Raylib.Vector3.create vx 0. vz
          | `Z -> Raylib.Vector3.create vx vy 0.);
      if axis = `Y && dpos < 0. then t.on_ground <- true))
;;

let update t =
  t.touch_death <- false;
  t.touch_end <- false;
  let dt = Raylib.get_frame_time () in
  (* mouse turns the view *)
  let m = Raylib.get_mouse_delta () in
  t.yaw <- t.yaw +. (Raylib.Vector2.x m *. mouse_sens);
  t.pitch <- t.pitch -. (Raylib.Vector2.y m *. mouse_sens);
  if t.pitch > max_pitch then t.pitch <- max_pitch;
  if t.pitch < -.max_pitch then t.pitch <- -.max_pitch;
  let cy = cos t.yaw
  and sy = sin t.yaw in
  let cp = cos t.pitch
  and sp = sin t.pitch in
  let forward = Raylib.Vector3.create (cp *. cy) sp (cp *. sy) in
  let fwd_h = Raylib.Vector3.create cy 0. sy in
  let right_h = Raylib.Vector3.create (-.sy) 0. cy in
  (* wasd builds the direction the player wants to move in *)
  let wish = ref (Raylib.Vector3.create 0. 0. 0.) in
  let add v = wish := Raylib.Vector3.add !wish v in
  if Raylib.is_key_down Raylib.Key.W then add fwd_h;
  if Raylib.is_key_down Raylib.Key.S then add (Raylib.Vector3.negate fwd_h);
  if Raylib.is_key_down Raylib.Key.D then add right_h;
  if Raylib.is_key_down Raylib.Key.A then add (Raylib.Vector3.negate right_h);
  let wlen = Raylib.Vector3.length !wish in
  let wishdir =
    if wlen > 0.
    then Raylib.Vector3.scale !wish (1. /. wlen)
    else Raylib.Vector3.create 0. 0. 0.
  in
  let wishspeed = if wlen > 0. then max_speed else 0. in
  (* slow down sideways motion, less in the air than on the ground *)
  let f = if t.on_ground then friction else air_friction in
  let speed = sqrt (dot_xz t.vel t.vel) in
  if speed > 0.
  then (
    let drop = speed *. f *. dt in
    let newspeed = Float.max 0. (speed -. drop) in
    let s = newspeed /. speed in
    t.vel
    <- Raylib.Vector3.create
         (Raylib.Vector3.x t.vel *. s)
         (Raylib.Vector3.y t.vel)
         (Raylib.Vector3.z t.vel *. s));
  (* accelerate *)
  if wishspeed > 0.
  then (
    let a = if t.on_ground then accel_ground else accel_air in
    let current = dot_xz t.vel wishdir in
    let add_speed = wishspeed -. current in
    if add_speed > 0.
    then (
      let accel_amt = Float.min (a *. dt *. wishspeed) add_speed in
      t.vel <- Raylib.Vector3.add t.vel (Raylib.Vector3.scale wishdir accel_amt)));
  (* jump *)
  if t.on_ground && Raylib.is_key_down Raylib.Key.Space
  then (
    t.vel
    <- Raylib.Vector3.create (Raylib.Vector3.x t.vel) jump_vel (Raylib.Vector3.z t.vel);
    t.on_ground <- false);
  (* gravity *)
  t.vel
  <- Raylib.Vector3.create
       (Raylib.Vector3.x t.vel)
       (Raylib.Vector3.y t.vel -. (gravity *. dt))
       (Raylib.Vector3.z t.vel);
  (* per-axis movement + collision *)
  let was_on_ground = t.on_ground in
  t.on_ground <- false;
  let dx = Raylib.Vector3.x t.vel *. dt in
  let dy = Raylib.Vector3.y t.vel *. dt in
  let dz = Raylib.Vector3.z t.vel *. dt in
  let pos = Raylib.Camera3D.position t.cam in
  let bx = Raylib.Vector3.x pos
  and by = Raylib.Vector3.y pos
  and bz = Raylib.Vector3.z pos in
  let saved_vx = Raylib.Vector3.x t.vel in
  resolve_axis t `X dx;
  if was_on_ground && abs_float dx > 0.0001
  then (
    let ax = Raylib.Vector3.x (Raylib.Camera3D.position t.cam) in
    if abs_float (ax -. bx) < abs_float dx *. 0.5
    then (
      let sy = by +. step_height in
      if player_fits bx sy bz && player_fits (bx +. dx) sy bz
      then (
        set_cam_pos t bx sy bz;
        t.vel
        <- Raylib.Vector3.create
             saved_vx
             (Raylib.Vector3.y t.vel)
             (Raylib.Vector3.z t.vel);
        resolve_axis t `X dx)));
  let cx = Raylib.Vector3.x (Raylib.Camera3D.position t.cam) in
  let saved_vz = Raylib.Vector3.z t.vel in
  resolve_axis t `Z dz;
  if was_on_ground && abs_float dz > 0.0001
  then (
    let az = Raylib.Vector3.z (Raylib.Camera3D.position t.cam) in
    if abs_float (az -. bz) < abs_float dz *. 0.5
    then (
      let sy = by +. step_height in
      if player_fits cx sy bz && player_fits cx sy (bz +. dz)
      then (
        set_cam_pos t cx sy bz;
        t.vel
        <- Raylib.Vector3.create
             (Raylib.Vector3.x t.vel)
             (Raylib.Vector3.y t.vel)
             saved_vz;
        resolve_axis t `Z dz)));
  resolve_axis t `Y dy;
  (* update look target *)
  let pos = Raylib.Camera3D.position t.cam in
  let target = Raylib.Vector3.add pos forward in
  t.cam
  <- Raylib.Camera3D.create
       pos
       target
       (Raylib.Camera3D.up t.cam)
       (Raylib.Camera3D.fovy t.cam)
       (Raylib.Camera3D.projection t.cam);
  (* snap if falling or launched upward fast (jump/push), lerp for steps *)
  let actual_y = Raylib.Vector3.y pos in
  if actual_y < t.smooth_y || Raylib.Vector3.y t.vel > 2.0
  then t.smooth_y <- actual_y
  else t.smooth_y <- t.smooth_y +. ((actual_y -. t.smooth_y) *. Float.min 1. (12. *. dt));
  (* update respawn point when standing on a respawn block *)
  if t.on_ground
  then (
    let feet = actual_y -. eye_offset in
    let vy = int_of_float (Float.floor feet) in
    let vxl =
      int_of_float (Float.floor (Raylib.Vector3.x pos -. player_half_width +. 0.5))
    in
    let vxh =
      int_of_float (Float.ceil (Raylib.Vector3.x pos +. player_half_width -. 0.5))
    in
    let vzl =
      int_of_float (Float.floor (Raylib.Vector3.z pos -. player_half_width +. 0.5))
    in
    let vzh =
      int_of_float (Float.ceil (Raylib.Vector3.z pos +. player_half_width -. 0.5))
    in
    for vx = vxl to vxh do
      for vz = vzl to vzh do
        if World.in_bounds vx vy vz && World.get vx vy vz = World.Respawn
        then t.respawn_pos <- pos
      done
    done);
  (* death -> teleport to last respawn point *)
  if t.touch_death
  then (
    let rp = t.respawn_pos in
    set_cam_pos t (Raylib.Vector3.x rp) (Raylib.Vector3.y rp) (Raylib.Vector3.z rp);
    t.smooth_y <- Raylib.Vector3.y rp;
    t.vel <- Raylib.Vector3.create 0. 0. 0.;
    t.on_ground <- false);
  if t.touch_end then Won else Nothing
;;
