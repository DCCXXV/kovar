let world_size = 8
let world_volume = world_size * world_size * world_size
let voxels = Array.make (world_size * world_size * world_size) false
let get x y z = voxels.((x * world_size * world_size) + (y * world_size) + z)
let set x y z v = voxels.((x * world_size * world_size) + (y * world_size) + z) <- v;;

Array.fill voxels 0 world_volume true;;

let ( !& ) = Ctypes.addr
let v3x = Raylib.Vector3.x
let v3y = Raylib.Vector3.y
let v3z = Raylib.Vector3.z

let set_model_color
      ?(mat_index = 0)
      ?(map_index = Raylib.MaterialMapIndex.Albedo)
      model
      color
  =
  let materials = Raylib.Model.materials model in
  let mat = Ctypes.CArray.get materials mat_index in
  let maps = Raylib.Material.maps mat in
  let map = Ctypes.CArray.get maps (Raylib.MaterialMapIndex.to_int map_index) in
  Raylib.MaterialMap.set_color map color
;;

let () =
  let screen_w = 800 in
  let screen_h = 450 in
  Raylib.init_window screen_w screen_h "kovar";
  Raylib.disable_cursor ();
  let camera =
    Raylib.Camera3D.create
      (Raylib.Vector3.create (-2.) 0. (-2.)) (* pos *)
      (Raylib.Vector3.create 0. 0. 0.) (* targ *)
      (Raylib.Vector3.create 0. 1. 0.) (* up *)
      45. (* fovy *)
      Raylib.CameraProjection.Perspective (* proj *)
  in
  let cube_mesh = Raylib.gen_mesh_cube 1. 1. 1. in
  let cube_model = Raylib.load_model_from_mesh cube_mesh in
  set_model_color cube_model Raylib.Color.black;
  Raylib.set_target_fps 240;
  (* main game loop *)
  while not (Raylib.window_should_close ()) do
    Raylib.update_camera !&camera Raylib.CameraMode.First_person;
    (* handle voxel removal with mouse click *)
    if Raylib.is_mouse_button_pressed Raylib.MouseButton.Left
    then (
      let screen_center =
        Raylib.Vector2.create
          (float (Raylib.get_screen_width ()) /. 2.)
          (float (Raylib.get_screen_height ()) /. 2.)
      in
      let ray = Raylib.get_screen_to_world_ray screen_center camera in
      let closest_distance = ref Float.infinity in
      let closest_voxel_position = ref (Raylib.Vector3.create (-1.) (-1.) (-1.)) in
      let voxel_found = ref false in
      for x = 0 to world_size - 1 do
        for y = 0 to world_size - 1 do
          for z = 0 to world_size - 1 do
            if get x y z
            then (
              (* skip empty voxels*)
              let position = Raylib.Vector3.create (float x) (float y) (float z) in
              let box =
                Raylib.BoundingBox.create
                  (Raylib.Vector3.create
                     (v3x position -. 0.5)
                     (v3y position -. 0.5)
                     (v3z position -. 0.5))
                  (Raylib.Vector3.create
                     (v3x position +. 0.5)
                     (v3y position +. 0.5)
                     (v3z position +. 0.5))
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
      then
        set
          (int_of_float (v3x !closest_voxel_position))
          (int_of_float (v3y !closest_voxel_position))
          (int_of_float (v3z !closest_voxel_position))
          false);
    (************************************ draw ***********************************)
    Raylib.begin_drawing ();
    Raylib.clear_background Raylib.Color.black;
    Raylib.begin_mode_3d camera;
    Raylib.draw_grid 10 1.;
    (* draw all voxels *)
    for x = 0 to world_size - 1 do
      for y = 0 to world_size - 1 do
        for z = 0 to world_size - 1 do
          if get x y z
          then (
            let position = Raylib.Vector3.create (float x) (float y) (float z) in
            Raylib.draw_model cube_model position 1. Raylib.Color.black;
            Raylib.draw_cube_wires position 1. 1. 1. Raylib.Color.white)
        done
      done
    done;
    Raylib.end_mode_3d ();
    Raylib.draw_circle
      (Raylib.get_screen_width () / 2)
      (Raylib.get_screen_height () / 2)
      4.
      Raylib.Color.red;
    Raylib.end_drawing ()
  done;
  Raylib.close_window ()
;;
