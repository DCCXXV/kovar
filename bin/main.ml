module World = Kovar.World
module Camera = Kovar.Camera
module Mesh_builder = Kovar.Mesh_builder
module Level = Kovar.Level
open Kovar.Utils

let level_path = "level.kvr"
let world_size = World.size
let set = World.set;;

World.make_room ~width:36 ~depth:36 ~height:16;;

let block_overlaps_player vx vy vz cam =
  let pos = Raylib.Camera3D.position cam in
  let px = v3x pos
  and py = v3y pos
  and pz = v3z pos in
  let half = 1.4 in
  let eye_offset = 6.5 in
  let player_height = 7.0 in
  (* small margin so we never place a block flush against the player AABB,
     which would jitter or clip on the next collision pass *)
  let margin = 0.05 in
  let pxmin = px -. half -. margin
  and pxmax = px +. half +. margin in
  let pymin = py -. eye_offset -. margin
  and pymax = py -. eye_offset +. player_height +. margin in
  let pzmin = pz -. half -. margin
  and pzmax = pz +. half +. margin in
  let bxmin = float vx -. 0.5
  and bxmax = float vx +. 0.5 in
  let bymin = float vy -. 0.5
  and bymax = float vy +. 0.5 in
  let bzmin = float vz -. 0.5
  and bzmax = float vz +. 0.5 in
  pxmin < bxmax
  && pxmax > bxmin
  && pymin < bymax
  && pymax > bymin
  && pzmin < bzmax
  && pzmax > bzmin
;;

let () =
  let screen_w = 800 in
  let screen_h = 450 in
  Raylib.init_window screen_w screen_h "kovar";
  Raylib.disable_cursor ();
  Raylib.Rlgl.disable_backface_culling ();
  let camera = Camera.create () in
  let rcam () = Camera.render_camera camera in
  let dark_face = fun b -> b = World.Wall || b = World.Flip || b = World.Solid in
  let only b' = fun b -> b = b' in
  (* edge meshes are ~24x bigger than face meshes per face, so we size them
     up front to avoid extra grow leaks on the first rebuild *)
  let dark_face_mesh = Mesh_builder.create ~initial_capacity_vertices:32768 () in
  let push_face_mesh = Mesh_builder.create () in
  let wall_edge_mesh = Mesh_builder.create ~initial_capacity_vertices:524288 () in
  let push_edge_mesh = Mesh_builder.create ~initial_capacity_vertices:32768 () in
  let flip_edge_mesh = Mesh_builder.create ~initial_capacity_vertices:32768 () in
  let respawn_face_mesh = Mesh_builder.create () in
  let death_face_mesh = Mesh_builder.create () in
  let barrier_face_mesh = Mesh_builder.create () in
  let end_face_mesh = Mesh_builder.create () in
  let respawn_edge_mesh = Mesh_builder.create () in
  let death_edge_mesh = Mesh_builder.create () in
  let barrier_edge_mesh = Mesh_builder.create () in
  let end_edge_mesh = Mesh_builder.create () in
  let solid_edge_mesh = Mesh_builder.create () in
  let dark_face_mat = Mesh_builder.make_color_material Raylib.Color.black in
  let push_face_mat =
    Mesh_builder.make_color_material (Raylib.Color.create 255 100 20 255)
  in
  let wall_edge_mat =
    Mesh_builder.make_color_material (Raylib.Color.create 25 25 25 255)
  in
  let push_edge_mat =
    Mesh_builder.make_color_material (Raylib.Color.create 255 210 150 255)
  in
  let flip_edge_mat = Mesh_builder.make_color_material Raylib.Color.skyblue in
  let respawn_face_mat =
    Mesh_builder.make_color_material (Raylib.Color.create 0 140 80 255)
  in
  let death_face_mat =
    Mesh_builder.make_color_material (Raylib.Color.create 160 20 20 255)
  in
  let barrier_face_mat =
    Mesh_builder.make_color_material (Raylib.Color.create 230 230 230 70)
  in
  let end_face_mat =
    Mesh_builder.make_color_material (Raylib.Color.create 170 120 0 255)
  in
  let respawn_edge_mat =
    Mesh_builder.make_color_material (Raylib.Color.create 140 255 200 255)
  in
  let death_edge_mat =
    Mesh_builder.make_color_material (Raylib.Color.create 255 140 140 255)
  in
  let barrier_edge_mat =
    Mesh_builder.make_color_material (Raylib.Color.create 210 210 210 255)
  in
  let end_edge_mat =
    Mesh_builder.make_color_material (Raylib.Color.create 255 230 100 255)
  in
  let solid_edge_mat =
    Mesh_builder.make_color_material (Raylib.Color.create 80 80 80 255)
  in
  let identity = Mesh_builder.identity_matrix in
  let is_level_block = function
    | World.Wall | World.Respawn | World.Death | World.Barrier | World.End | World.Solid
      -> true
    | _ -> false
  in
  let won = ref false in
  let rebuild_meshes () =
    Mesh_builder.rebuild_scene
      [| dark_face, dark_face_mesh
       ; only World.Push, push_face_mesh
       ; only World.Respawn, respawn_face_mesh
       ; only World.Death, death_face_mesh
       ; only World.Barrier, barrier_face_mesh
       ; only World.End, end_face_mesh
      |]
      [| only World.Wall, wall_edge_mesh
       ; only World.Push, push_edge_mesh
       ; only World.Flip, flip_edge_mesh
       ; only World.Respawn, respawn_edge_mesh
       ; only World.Death, death_edge_mesh
       ; only World.Barrier, barrier_edge_mesh
       ; only World.End, end_edge_mesh
       ; only World.Solid, solid_edge_mesh
      |]
  in
  rebuild_meshes ();
  let cursor_enabled = ref false in
  let god_mode = ref false in
  let selected_block = ref World.Push in
  let beam_timer = ref 0. in
  let beam_start = ref (Raylib.Vector3.create 0. 0. 0.) in
  let beam_end = ref (Raylib.Vector3.create 0. 0. 0.) in
  Raylib.set_target_fps 240;
  Raylib.set_exit_key Raylib.Key.Q;
  let raycast_voxel () =
    let screen_center =
      Raylib.Vector2.create
        (float (Raylib.get_screen_width ()) /. 2.)
        (float (Raylib.get_screen_height ()) /. 2.)
    in
    let ray = Raylib.get_screen_to_world_ray screen_center (rcam ()) in
    let closest_distance = ref Float.infinity in
    let closest_voxel = ref (-1, -1, -1) in
    let closest_normal = ref (Raylib.Vector3.create 0. 0. 0.) in
    let voxel_found = ref false in
    for x = 0 to world_size - 1 do
      for y = 0 to world_size - 1 do
        for z = 0 to world_size - 1 do
          if World.is_solid x y z
          then (
            let position = Raylib.Vector3.create (float x) (float y) (float z) in
            let half = 0.5 in
            let box =
              Raylib.BoundingBox.create
                (Raylib.Vector3.create
                   (v3x position -. half)
                   (v3y position -. half)
                   (v3z position -. half))
                (Raylib.Vector3.create
                   (v3x position +. half)
                   (v3y position +. half)
                   (v3z position +. half))
            in
            let collision = Raylib.get_ray_collision_box ray box in
            if
              Raylib.RayCollision.hit collision
              && Raylib.RayCollision.distance collision < !closest_distance
            then (
              closest_distance := Raylib.RayCollision.distance collision;
              closest_voxel := x, y, z;
              closest_normal := Raylib.RayCollision.normal collision;
              voxel_found := true))
        done
      done
    done;
    if !voxel_found then Some (!closest_voxel, !closest_normal) else None
  in
  let beam_color = ref Raylib.Color.red in
  let fire_beam ?(color = Raylib.Color.red) target =
    beam_color := color;
    let cam_pos = Raylib.Camera3D.position (rcam ()) in
    let cam_target = Raylib.Camera3D.target (rcam ()) in
    let cam_up = Raylib.Camera3D.up (rcam ()) in
    let forward = Raylib.Vector3.normalize (Raylib.Vector3.subtract cam_target cam_pos) in
    let right = Raylib.Vector3.normalize (Raylib.Vector3.cross_product forward cam_up) in
    let down = Raylib.Vector3.negate cam_up in
    let offset =
      Raylib.Vector3.add (Raylib.Vector3.scale right 0.3) (Raylib.Vector3.scale down 0.2)
    in
    beam_start := Raylib.Vector3.add cam_pos offset;
    beam_end := target;
    beam_timer := 0.2
  in
  while not (Raylib.window_should_close ()) do
    if not !cursor_enabled
    then
      if !god_mode
      then Camera.free_update camera
      else if Camera.update camera = Camera.Won
      then won := true;
    if Raylib.is_key_pressed Raylib.Key.Escape
    then (
      cursor_enabled := not !cursor_enabled;
      if !cursor_enabled then Raylib.enable_cursor () else Raylib.disable_cursor ());
    if !god_mode && Raylib.is_key_pressed Raylib.Key.One then selected_block := World.Wall;
    if Raylib.is_key_pressed Raylib.Key.Two then selected_block := World.Push;
    if Raylib.is_key_pressed Raylib.Key.Three then selected_block := World.Flip;
    if !god_mode && Raylib.is_key_pressed Raylib.Key.Four
    then selected_block := World.Respawn;
    if !god_mode && Raylib.is_key_pressed Raylib.Key.Five
    then selected_block := World.Death;
    if !god_mode && Raylib.is_key_pressed Raylib.Key.Six
    then selected_block := World.Barrier;
    if !god_mode && Raylib.is_key_pressed Raylib.Key.Seven
    then selected_block := World.End;
    if !god_mode && Raylib.is_key_pressed Raylib.Key.Eight
    then selected_block := World.Solid;
    if Raylib.is_key_pressed Raylib.Key.O
    then (
      god_mode := not !god_mode;
      if (not !god_mode) && is_level_block !selected_block
      then selected_block := World.Push);
    if Raylib.is_key_pressed Raylib.Key.F5
    then (
      try
        Level.save level_path;
        Printf.printf "saved %s\n%!" level_path
      with
      | Failure msg -> Printf.printf "save failed: %s\n%!" msg);
    if Raylib.is_key_pressed Raylib.Key.F9
    then (
      try
        Level.load level_path;
        rebuild_meshes ();
        Printf.printf "loaded %s\n%!" level_path
      with
      | Failure msg -> Printf.printf "load failed: %s\n%!" msg
      | Sys_error msg -> Printf.printf "load failed: %s\n%!" msg);
    if Raylib.is_mouse_button_pressed Raylib.MouseButton.Left
    then (
      match raycast_voxel () with
      | None -> ()
      | Some ((x, y, z), _) ->
        let b = World.get x y z in
        if !god_mode || not (is_level_block b)
        then (
          set x y z World.Empty;
          rebuild_meshes ();
          fire_beam (Raylib.Vector3.create (float x) (float y) (float z))));
    if Raylib.is_mouse_button_pressed Raylib.MouseButton.Right
    then (
      match raycast_voxel () with
      | None -> ()
      | Some ((x, y, z), normal) ->
        let nx = int_of_float (Float.round (v3x normal)) in
        let ny = int_of_float (Float.round (v3y normal)) in
        let nz = int_of_float (Float.round (v3z normal)) in
        let px = x + nx
        and py = y + ny
        and pz = z + nz in
        if
          World.in_bounds px py pz
          && (not (World.is_solid px py pz))
          && (!god_mode || not (block_overlaps_player px py pz (rcam ())))
          && (!god_mode || World.get x y z <> World.Solid)
        then (
          set px py pz !selected_block;
          rebuild_meshes ();
          fire_beam
            ~color:Raylib.Color.green
            (Raylib.Vector3.create (float px) (float py) (float pz))));
    Raylib.begin_drawing ();
    Raylib.clear_background Raylib.Color.black;
    Raylib.begin_mode_3d (rcam ());
    Raylib.draw_mesh (Mesh_builder.mesh dark_face_mesh) dark_face_mat identity;
    Raylib.draw_mesh (Mesh_builder.mesh push_face_mesh) push_face_mat identity;
    Raylib.draw_mesh (Mesh_builder.mesh respawn_face_mesh) respawn_face_mat identity;
    Raylib.draw_mesh (Mesh_builder.mesh death_face_mesh) death_face_mat identity;
    Raylib.draw_mesh (Mesh_builder.mesh end_face_mesh) end_face_mat identity;
    Raylib.draw_mesh (Mesh_builder.mesh wall_edge_mesh) wall_edge_mat identity;
    Raylib.draw_mesh (Mesh_builder.mesh push_edge_mesh) push_edge_mat identity;
    Raylib.draw_mesh (Mesh_builder.mesh flip_edge_mesh) flip_edge_mat identity;
    Raylib.draw_mesh (Mesh_builder.mesh respawn_edge_mesh) respawn_edge_mat identity;
    Raylib.draw_mesh (Mesh_builder.mesh death_edge_mesh) death_edge_mat identity;
    Raylib.draw_mesh (Mesh_builder.mesh barrier_edge_mesh) barrier_edge_mat identity;
    Raylib.draw_mesh (Mesh_builder.mesh end_edge_mesh) end_edge_mat identity;
    Raylib.draw_mesh (Mesh_builder.mesh solid_edge_mesh) solid_edge_mat identity;
    Raylib.begin_blend_mode Raylib.BlendMode.Alpha;
    Raylib.draw_mesh (Mesh_builder.mesh barrier_face_mesh) barrier_face_mat identity;
    Raylib.end_blend_mode ();
    if !beam_timer > 0.
    then (
      Raylib.draw_cylinder_ex !beam_start !beam_end 0.04 0.04 6 !beam_color;
      beam_timer := !beam_timer -. Raylib.get_frame_time ());
    Raylib.end_mode_3d ();
    Raylib.draw_text (Printf.sprintf "%d" (Raylib.get_fps ())) 20 20 30 Raylib.Color.green;
    let label =
      match !selected_block with
      | World.Wall -> "wall"
      | World.Push -> "push"
      | World.Flip -> "flip"
      | World.Respawn -> "respawn"
      | World.Death -> "death"
      | World.Barrier -> "barrier"
      | World.End -> "end"
      | World.Solid -> "solid"
      | World.Empty -> ""
    in
    Raylib.draw_text label 20 60 24 Raylib.Color.white;
    if !god_mode then Raylib.draw_text "god" 20 90 24 Raylib.Color.gold;
    if !won
    then
      Raylib.draw_text
        "YOU WIN"
        ((Raylib.get_screen_width () / 2) - 80)
        ((Raylib.get_screen_height () / 2) - 20)
        48
        Raylib.Color.gold;
    Raylib.draw_circle
      (Raylib.get_screen_width () / 2)
      (Raylib.get_screen_height () / 2)
      3.
      Raylib.Color.white;
    Raylib.end_drawing ()
  done;
  Raylib.close_window ()
;;
