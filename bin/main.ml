module World = Kovar.World
module Camera = Kovar.Camera
module Mesh_builder = Kovar.Mesh_builder
open Kovar.Utils

let world_size = World.size
let get = World.get
let set = World.set;;

World.make_room ~width:24 ~depth:24 ~height:16;;

let () =
  let screen_w = 800 in
  let screen_h = 450 in
  Raylib.init_window screen_w screen_h "kovar";
  Raylib.disable_cursor ();
  Raylib.Rlgl.disable_backface_culling ();
  let camera = Camera.create () in
  let rcam () = Camera.raylib_camera camera in
  let face_mesh = ref (Mesh_builder.build_face_mesh ()) in
  let edge_mesh = ref (Mesh_builder.build_edge_mesh ()) in
  let face_mat = Mesh_builder.make_color_material Raylib.Color.black in
  let edge_mat = Mesh_builder.make_color_material Raylib.Color.white in
  let identity = Mesh_builder.identity_matrix in
  let rebuild_meshes () =
    (* note: skipping unload_mesh — would free OCaml-managed buffers and crash;
       leaks the previous GPU VBOs. Fine for occasional edits. *)
    face_mesh := Mesh_builder.build_face_mesh ();
    edge_mesh := Mesh_builder.build_edge_mesh ()
  in
  let cursor_enabled = ref false in
  let beam_timer = ref 0. in
  let beam_start = ref (Raylib.Vector3.create 0. 0. 0.) in
  let beam_end = ref (Raylib.Vector3.create 0. 0. 0.) in
  Raylib.set_target_fps 240;
  Raylib.set_exit_key Raylib.Key.Q;
  while not (Raylib.window_should_close ()) do
    if not !cursor_enabled then Camera.update camera;
    if Raylib.is_key_pressed Raylib.Key.Escape
    then (
      cursor_enabled := not !cursor_enabled;
      if !cursor_enabled then Raylib.enable_cursor () else Raylib.disable_cursor ())
    else if Raylib.is_mouse_button_pressed Raylib.MouseButton.Left
    then (
      let screen_center =
        Raylib.Vector2.create
          (float (Raylib.get_screen_width ()) /. 2.)
          (float (Raylib.get_screen_height ()) /. 2.)
      in
      let ray = Raylib.get_screen_to_world_ray screen_center (rcam ()) in
      let closest_distance = ref Float.infinity in
      let closest_voxel_position = ref (Raylib.Vector3.create (-1.) (-1.) (-1.)) in
      let voxel_found = ref false in
      for x = 0 to world_size - 1 do
        for y = 0 to world_size - 1 do
          for z = 0 to world_size - 1 do
            if get x y z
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
                closest_voxel_position
                := Raylib.Vector3.create (float x) (float y) (float z);
                voxel_found := true))
          done
        done
      done;
      if !voxel_found
      then (
        set
          (int_of_float (v3x !closest_voxel_position))
          (int_of_float (v3y !closest_voxel_position))
          (int_of_float (v3z !closest_voxel_position))
          false;
        rebuild_meshes ();
        let cam_pos = Raylib.Camera3D.position (rcam ()) in
        let cam_target = Raylib.Camera3D.target (rcam ()) in
        let cam_up = Raylib.Camera3D.up (rcam ()) in
        let forward =
          Raylib.Vector3.normalize (Raylib.Vector3.subtract cam_target cam_pos)
        in
        let right =
          Raylib.Vector3.normalize (Raylib.Vector3.cross_product forward cam_up)
        in
        let down = Raylib.Vector3.negate cam_up in
        let offset =
          Raylib.Vector3.add
            (Raylib.Vector3.add
               (Raylib.Vector3.scale right 0.3)
               (Raylib.Vector3.scale down 0.2))
            (Raylib.Vector3.scale forward 0.)
        in
        beam_start := Raylib.Vector3.add cam_pos offset;
        beam_end := !closest_voxel_position;
        beam_timer := 0.2));
    Raylib.begin_drawing ();
    Raylib.clear_background Raylib.Color.black;
    Raylib.begin_mode_3d (rcam ());
    Raylib.draw_mesh !face_mesh face_mat identity;
    Raylib.draw_mesh !edge_mesh edge_mat identity;
    if !beam_timer > 0.
    then (
      Raylib.draw_cylinder_ex !beam_start !beam_end 0.04 0.04 6 Raylib.Color.red;
      beam_timer := !beam_timer -. Raylib.get_frame_time ());
    Raylib.end_mode_3d ();
    Raylib.draw_text (Printf.sprintf "%d" (Raylib.get_fps ())) 20 20 30 Raylib.Color.green;
    Raylib.draw_circle
      (Raylib.get_screen_width () / 2)
      (Raylib.get_screen_height () / 2)
      3.
      Raylib.Color.red;
    Raylib.end_drawing ()
  done;
  Raylib.close_window ()
;;
