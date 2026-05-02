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

(*
  iterate visible (voxel, face) pairs, calling f on each
  filter picks which block types to include
*)
let iter_visible_faces ?(filter = fun _ -> true) f =
  for x = 0 to World.size - 1 do
    for y = 0 to World.size - 1 do
      for z = 0 to World.size - 1 do
        let b = World.get x y z in
        if b <> World.Empty && filter b
        then
          Array.iter
            (fun (dir, corners) -> if World.face_visible x y z dir then f x y z corners)
            faces
      done
    done
  done
;;

let count_visible_faces ?(filter = fun _ -> true) () =
  let n = ref 0 in
  iter_visible_faces ~filter (fun _ _ _ _ -> incr n);
  !n
;;

(*
  a mesh whose CPU + GPU buffers we keep around between rebuilds
  triangle_count tracks the live portion of the buffer
*)
type t =
  { mutable mesh : Raylib.Mesh.t
  ; mutable verts : float Ctypes.CArray.t
  ; mutable capacity_vertices : int
  }

let allocate_mesh capacity_vertices =
  let nv = max 3 capacity_vertices in
  let verts = Ctypes.CArray.make Ctypes.float (nv * 3) in
  let m = Raylib.Mesh.create () in
  Raylib.Mesh.set_vertex_count m nv;
  Raylib.Mesh.set_triangle_count m 0;
  Raylib.Mesh.set_vertices m verts;
  (* upload as dynamic, since we expect to update_mesh_buffer often *)
  Raylib.upload_mesh (Ctypes.addr m) true;
  m, verts
;;

let create ?(initial_capacity_vertices = 8192) () =
  let cap = max 3 initial_capacity_vertices in
  let mesh, verts = allocate_mesh cap in
  { mesh; verts; capacity_vertices = cap }
;;

let mesh t = t.mesh

(*
  grow if needed; old GPU VBO is leaked once per grow (rare with 2x growth).
  keep_floats preserves that many floats from the start of the old buffer
  into the new one, so callers can safely grow mid-write.
*)
let ensure_capacity ?(keep_floats = 0) t needed =
  if needed > t.capacity_vertices
  then (
    let new_cap = max needed (t.capacity_vertices * 2) in
    let mesh, verts = allocate_mesh new_cap in
    for i = 0 to keep_floats - 1 do
      Ctypes.CArray.set verts i (Ctypes.CArray.get t.verts i)
    done;
    t.mesh <- mesh;
    t.verts <- verts;
    t.capacity_vertices <- new_cap)
;;

let upload_verts t ~vertex_count ~triangle_count =
  if vertex_count > 0
  then (
    let bytes = vertex_count * 3 * 4 in
    let ptr = Ctypes.to_voidp (Ctypes.CArray.start t.verts) in
    Raylib.update_mesh_buffer t.mesh 0 ptr bytes 0);
  Raylib.Mesh.set_vertex_count t.mesh vertex_count;
  Raylib.Mesh.set_triangle_count t.mesh triangle_count
;;

let rebuild_faces ?(filter = fun _ -> true) t =
  let nf = count_visible_faces ~filter () in
  let nv = nf * 6 in
  ensure_capacity t (max 3 nv);
  let vi = ref 0 in
  let pushv x y z =
    Ctypes.CArray.set t.verts !vi x;
    incr vi;
    Ctypes.CArray.set t.verts !vi y;
    incr vi;
    Ctypes.CArray.set t.verts !vi z;
    incr vi
  in
  iter_visible_faces ~filter (fun x y z corners ->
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
  upload_verts t ~vertex_count:nv ~triangle_count:(nf * 2)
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

let rebuild_edges ?(filter = fun _ -> true) t =
  let nf = count_visible_faces ~filter () in
  let r = edge_radius in
  let nv = nf * 4 * 36 in
  ensure_capacity t (max 3 nv);
  let vi = ref 0 in
  let pushv x y z =
    Ctypes.CArray.set t.verts !vi x;
    incr vi;
    Ctypes.CArray.set t.verts !vi y;
    incr vi;
    Ctypes.CArray.set t.verts !vi z;
    incr vi
  in
  iter_visible_faces ~filter (fun x y z corners ->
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
  upload_verts t ~vertex_count:nv ~triangle_count:(nv / 3)
;;

(*
  rebuild all face and edge meshes in a single world pass.
  face_targets / edge_targets are (filter, mesh) pairs.
  Reduces 26 separate world scans to 1
*)
let rebuild_scene face_targets edge_targets =
  let nf = Array.length face_targets in
  let ne = Array.length edge_targets in
  let fvi = Array.make nf 0 in
  let evi = Array.make ne 0 in
  let r = edge_radius in
  for x = 0 to World.size - 1 do
    for y = 0 to World.size - 1 do
      for z = 0 to World.size - 1 do
        let b = World.get x y z in
        if b <> World.Empty
        then
          Array.iter
            (fun (dir, corners) ->
               if World.face_visible x y z dir
               then (
                 let fx = float x
                 and fy = float y
                 and fz = float z in
                 let cx0, cy0, cz0 = corners.(0) in
                 let cx1, cy1, cz1 = corners.(1) in
                 let cx2, cy2, cz2 = corners.(2) in
                 let cx3, cy3, cz3 = corners.(3) in
                 let p0x = fx +. cx0
                 and p0y = fy +. cy0
                 and p0z = fz +. cz0 in
                 let p1x = fx +. cx1
                 and p1y = fy +. cy1
                 and p1z = fz +. cz1 in
                 let p2x = fx +. cx2
                 and p2y = fy +. cy2
                 and p2z = fz +. cz2 in
                 let p3x = fx +. cx3
                 and p3y = fy +. cy3
                 and p3z = fz +. cz3 in
                 for i = 0 to nf - 1 do
                   let filter, mesh = face_targets.(i) in
                   if filter b
                   then (
                     let v = fvi.(i) in
                     if (v / 3) + 6 > mesh.capacity_vertices
                     then
                       ensure_capacity
                         ~keep_floats:v
                         mesh
                         (max ((v / 3) + 6) (mesh.capacity_vertices * 2));
                     let c = mesh.verts in
                     Ctypes.CArray.set c v p0x;
                     Ctypes.CArray.set c (v + 1) p0y;
                     Ctypes.CArray.set c (v + 2) p0z;
                     Ctypes.CArray.set c (v + 3) p1x;
                     Ctypes.CArray.set c (v + 4) p1y;
                     Ctypes.CArray.set c (v + 5) p1z;
                     Ctypes.CArray.set c (v + 6) p2x;
                     Ctypes.CArray.set c (v + 7) p2y;
                     Ctypes.CArray.set c (v + 8) p2z;
                     Ctypes.CArray.set c (v + 9) p0x;
                     Ctypes.CArray.set c (v + 10) p0y;
                     Ctypes.CArray.set c (v + 11) p0z;
                     Ctypes.CArray.set c (v + 12) p2x;
                     Ctypes.CArray.set c (v + 13) p2y;
                     Ctypes.CArray.set c (v + 14) p2z;
                     Ctypes.CArray.set c (v + 15) p3x;
                     Ctypes.CArray.set c (v + 16) p3y;
                     Ctypes.CArray.set c (v + 17) p3z;
                     fvi.(i) <- v + 18)
                 done;
                 for i = 0 to ne - 1 do
                   let filter, mesh = edge_targets.(i) in
                   if filter b
                   then (
                     if (evi.(i) / 3) + 144 > mesh.capacity_vertices
                     then
                       ensure_capacity
                         ~keep_floats:evi.(i)
                         mesh
                         (max ((evi.(i) / 3) + 144) (mesh.capacity_vertices * 2));
                     let pushv px py pz =
                       let vv = evi.(i) in
                       Ctypes.CArray.set mesh.verts vv px;
                       Ctypes.CArray.set mesh.verts (vv + 1) py;
                       Ctypes.CArray.set mesh.verts (vv + 2) pz;
                       evi.(i) <- vv + 3
                     in
                     let do_edge ax ay az bx by bz =
                       push_box
                         pushv
                         (Float.min ax bx -. r, Float.min ay by -. r, Float.min az bz -. r)
                         (Float.max ax bx +. r, Float.max ay by +. r, Float.max az bz +. r)
                     in
                     do_edge p0x p0y p0z p1x p1y p1z;
                     do_edge p1x p1y p1z p2x p2y p2z;
                     do_edge p2x p2y p2z p3x p3y p3z;
                     do_edge p3x p3y p3z p0x p0y p0z)
                 done))
            faces
      done
    done
  done;
  for i = 0 to nf - 1 do
    let nv = fvi.(i) / 3 in
    let _, mesh = face_targets.(i) in
    upload_verts mesh ~vertex_count:nv ~triangle_count:(nv / 3)
  done;
  for i = 0 to ne - 1 do
    let nv = evi.(i) / 3 in
    let _, mesh = edge_targets.(i) in
    upload_verts mesh ~vertex_count:nv ~triangle_count:(nv / 3)
  done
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
