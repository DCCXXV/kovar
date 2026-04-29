let faces =
  [| (1, 0, 0), [| 0.5, -0.5, -0.5; 0.5, 0.5, -0.5; 0.5, 0.5, 0.5; 0.5, -0.5, 0.5 |]
   ; (-1, 0, 0), [| -0.5, -0.5, -0.5; -0.5, -0.5, 0.5; -0.5, 0.5, 0.5; -0.5, 0.5, -0.5 |]
   ; (0, 1, 0), [| -0.5, 0.5, -0.5; -0.5, 0.5, 0.5; 0.5, 0.5, 0.5; 0.5, 0.5, -0.5 |]
   ; (0, -1, 0), [| -0.5, -0.5, -0.5; 0.5, -0.5, -0.5; 0.5, -0.5, 0.5; -0.5, -0.5, 0.5 |]
   ; (0, 0, 1), [| -0.5, -0.5, 0.5; 0.5, -0.5, 0.5; 0.5, 0.5, 0.5; -0.5, 0.5, 0.5 |]
   ; (0, 0, -1), [| -0.5, -0.5, -0.5; -0.5, 0.5, -0.5; 0.5, 0.5, -0.5; 0.5, -0.5, -0.5 |]
  |]
;;

let draw_voxel_wires x y z color =
  let vs = World.voxel_size in
  Array.iter
    (fun (dir, corners) ->
       if World.face_visible x y z dir
       then (
         let pts =
           Array.map
             (fun (cx, cy, cz) ->
                Raylib.Vector3.create
                  ((float x +. cx) *. vs)
                  ((float y +. cy) *. vs)
                  ((float z +. cz) *. vs))
             corners
         in
         let r = vs *. 0.03 in
         for i = 0 to 3 do
           Raylib.draw_cylinder_ex pts.(i) pts.((i + 1) mod 4) r r 6 color
         done))
    faces
;;
