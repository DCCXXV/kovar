let edge_radius = 0.03

let faces =
  [| (1, 0, 0), [| 0.5, -0.5, -0.5; 0.5, 0.5, -0.5; 0.5, 0.5, 0.5; 0.5, -0.5, 0.5 |]
   ; (-1, 0, 0), [| -0.5, -0.5, -0.5; -0.5, -0.5, 0.5; -0.5, 0.5, 0.5; -0.5, 0.5, -0.5 |]
   ; (0, 1, 0), [| -0.5, 0.5, -0.5; -0.5, 0.5, 0.5; 0.5, 0.5, 0.5; 0.5, 0.5, -0.5 |]
   ; (0, -1, 0), [| -0.5, -0.5, -0.5; 0.5, -0.5, -0.5; 0.5, -0.5, 0.5; -0.5, -0.5, 0.5 |]
   ; (0, 0, 1), [| -0.5, -0.5, 0.5; 0.5, -0.5, 0.5; 0.5, 0.5, 0.5; -0.5, 0.5, 0.5 |]
   ; (0, 0, -1), [| -0.5, -0.5, -0.5; -0.5, 0.5, -0.5; 0.5, 0.5, -0.5; 0.5, -0.5, -0.5 |]
  |]
;;

(* iterate visible (voxel, face) pairs, calling f on each *)
let iter_visible_faces f =
  for x = 0 to World.size - 1 do
    for y = 0 to World.size - 1 do
      for z = 0 to World.size - 1 do
        if World.get x y z
        then
          Array.iter
            (fun (dir, corners) -> if World.face_visible x y z dir then f x y z corners)
            faces
      done
    done
  done
;;

let count_visible_faces () =
  let n = ref 0 in
  iter_visible_faces (fun _ _ _ _ -> incr n);
  !n
;;

let build_face_mesh () =
  let nf = count_visible_faces () in
  let nv = nf * 6 in
  let verts = Ctypes.CArray.make Ctypes.float (nv * 3) in
  let vi = ref 0 in
  let pushv x y z =
    Ctypes.CArray.set verts !vi x;
    incr vi;
    Ctypes.CArray.set verts !vi y;
    incr vi;
    Ctypes.CArray.set verts !vi z;
    incr vi
  in
  iter_visible_faces (fun x y z corners ->
    let pts =
      Array.map (fun (cx, cy, cz) -> float x +. cx, float y +. cy, float z +. cz) corners
    in
    let p0x, p0y, p0z = pts.(0) in
    let p1x, p1y, p1z = pts.(1) in
    let p2x, p2y, p2z = pts.(2) in
    let p3x, p3y, p3z = pts.(3) in
    pushv p0x p0y p0z;
    pushv p1x p1y p1z;
    pushv p2x p2y p2z;
    pushv p0x p0y p0z;
    pushv p2x p2y p2z;
    pushv p3x p3y p3z);
  let m = Raylib.Mesh.create () in
  Raylib.Mesh.set_vertex_count m nv;
  Raylib.Mesh.set_triangle_count m (nf * 2);
  Raylib.Mesh.set_vertices m verts;
  Raylib.upload_mesh (Ctypes.addr m) false;
  m
;;

(* push 12 triangles (36 vertices) of an axis aligned box into the vert array *)
let push_box pushv (mnx, mny, mnz) (mxx, mxy, mxz) =
  (* -Z *)
  pushv mnx mny mnz;
  pushv mxx mny mnz;
  pushv mxx mxy mnz;
  pushv mnx mny mnz;
  pushv mxx mxy mnz;
  pushv mnx mxy mnz;
  (* +Z *)
  pushv mnx mny mxz;
  pushv mxx mxy mxz;
  pushv mxx mny mxz;
  pushv mnx mny mxz;
  pushv mnx mxy mxz;
  pushv mxx mxy mxz;
  (* -Y *)
  pushv mnx mny mnz;
  pushv mxx mny mxz;
  pushv mxx mny mnz;
  pushv mnx mny mnz;
  pushv mnx mny mxz;
  pushv mxx mny mxz;
  (* +Y *)
  pushv mnx mxy mnz;
  pushv mxx mxy mnz;
  pushv mxx mxy mxz;
  pushv mnx mxy mnz;
  pushv mxx mxy mxz;
  pushv mnx mxy mxz;
  (* -X *)
  pushv mnx mny mnz;
  pushv mnx mxy mnz;
  pushv mnx mxy mxz;
  pushv mnx mny mnz;
  pushv mnx mxy mxz;
  pushv mnx mny mxz;
  (* +X *)
  pushv mxx mny mnz;
  pushv mxx mny mxz;
  pushv mxx mxy mxz;
  pushv mxx mny mnz;
  pushv mxx mxy mxz;
  pushv mxx mxy mnz
;;

let build_edge_mesh () =
  let nf = count_visible_faces () in
  let r = edge_radius in
  let nv = nf * 4 * 36 in
  let verts = Ctypes.CArray.make Ctypes.float (nv * 3) in
  let vi = ref 0 in
  let pushv x y z =
    Ctypes.CArray.set verts !vi x;
    incr vi;
    Ctypes.CArray.set verts !vi y;
    incr vi;
    Ctypes.CArray.set verts !vi z;
    incr vi
  in
  iter_visible_faces (fun x y z corners ->
    let pts =
      Array.map (fun (cx, cy, cz) -> float x +. cx, float y +. cy, float z +. cz) corners
    in
    for i = 0 to 3 do
      let ax, ay, az = pts.(i) in
      let bx, by, bz = pts.((i + 1) mod 4) in
      let mn = Float.min ax bx -. r, Float.min ay by -. r, Float.min az bz -. r in
      let mx = Float.max ax bx +. r, Float.max ay by +. r, Float.max az bz +. r in
      push_box pushv mn mx
    done);
  let m = Raylib.Mesh.create () in
  Raylib.Mesh.set_vertex_count m nv;
  Raylib.Mesh.set_triangle_count m (nv / 3);
  Raylib.Mesh.set_vertices m verts;
  Raylib.upload_mesh (Ctypes.addr m) false;
  m
;;

let identity_matrix = Raylib.Matrix.create 1. 0. 0. 0. 0. 1. 0. 0. 0. 0. 1. 0. 0. 0. 0. 1.

let make_color_material color =
  let mat = Raylib.load_material_default () in
  let maps = Raylib.Material.maps mat in
  let map =
    Ctypes.CArray.get maps (Raylib.MaterialMapIndex.to_int Raylib.MaterialMapIndex.Albedo)
  in
  Raylib.MaterialMap.set_color map color;
  mat
;;
