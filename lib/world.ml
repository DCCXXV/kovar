type block =
  | Empty
  | Wall
  | Push
  | Flip
  | Respawn
  | Death
  | Barrier
  | End
  | Solid

let size = 128
let volume = size * size * size
let voxels = Array.make volume Empty
let idx x y z = (x * size * size) + (y * size) + z
let get x y z = voxels.(idx x y z)
let set x y z v = voxels.(idx x y z) <- v
let fill v = Array.fill voxels 0 volume v
let in_bounds x y z = x >= 0 && y >= 0 && z >= 0 && x < size && y < size && z < size
let is_solid x y z = get x y z <> Empty

let face_visible x y z (dx, dy, dz) =
  let nx, ny, nz = x + dx, y + dy, z + dz in
  (not (in_bounds nx ny nz)) || not (is_solid nx ny nz)
;;

let make_floor () =
  fill Empty;
  for x = 0 to size - 1 do
    for z = 0 to size - 1 do
      set x 0 z Wall
    done
  done
;;

let make_room ~width ~depth ~height =
  fill Empty;
  let x0 = (size - width) / 2 in
  let z0 = (size - depth) / 2 in
  let y0 = 0 in
  for x = x0 to x0 + width - 1 do
    for y = y0 to y0 + height - 1 do
      for z = z0 to z0 + depth - 1 do
        let on_x = x = x0 || x = x0 + width - 1 in
        let on_y = y = y0 || y = y0 + height - 1 in
        let on_z = z = z0 || z = z0 + depth - 1 in
        if on_x || on_y || on_z then set x y z Wall
      done
    done
  done
;;
