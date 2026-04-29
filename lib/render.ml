let faces =
  [| (1, 0, 0), [| 0.5, -0.5, -0.5; 0.5, 0.5, -0.5; 0.5, 0.5, 0.5; 0.5, -0.5, 0.5 |]
   ; (-1, 0, 0), [| -0.5, -0.5, -0.5; -0.5, -0.5, 0.5; -0.5, 0.5, 0.5; -0.5, 0.5, -0.5 |]
   ; (0, 1, 0), [| -0.5, 0.5, -0.5; -0.5, 0.5, 0.5; 0.5, 0.5, 0.5; 0.5, 0.5, -0.5 |]
   ; (0, -1, 0), [| -0.5, -0.5, -0.5; 0.5, -0.5, -0.5; 0.5, -0.5, 0.5; -0.5, -0.5, 0.5 |]
   ; (0, 0, 1), [| -0.5, -0.5, 0.5; 0.5, -0.5, 0.5; 0.5, 0.5, 0.5; -0.5, 0.5, 0.5 |]
   ; (0, 0, -1), [| -0.5, -0.5, -0.5; -0.5, 0.5, -0.5; 0.5, 0.5, -0.5; 0.5, -0.5, -0.5 |]
  |]
;;

let edge_radius = 0.03

let draw_voxel_wires x y z color =
  Array.iter
    (fun (dir, corners) ->
       if World.face_visible x y z dir
       then (
         let pts =
           Array.map
             (fun (cx, cy, cz) ->
                Raylib.Vector3.create (float x +. cx) (float y +. cy) (float z +. cz))
             corners
         in
         for i = 0 to 3 do
           Raylib.draw_cylinder_ex
             pts.(i)
             pts.((i + 1) mod 4)
             edge_radius
             edge_radius
             6
             color
         done))
    faces
;;
