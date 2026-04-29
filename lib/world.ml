let size = 12
let volume = size * size * size
let voxel_size = 0.25
let voxels = Array.make volume false
let idx x y z = (x * size * size) + (y * size) + z
let get x y z = voxels.(idx x y z)
let set x y z v = voxels.(idx x y z) <- v
let fill v = Array.fill voxels 0 volume v
let in_bounds x y z = x >= 0 && y >= 0 && z >= 0 && x < size && y < size && z < size

let face_visible x y z (dx, dy, dz) =
  let nx, ny, nz = x + dx, y + dy, z + dz in
  (not (in_bounds nx ny nz)) || not (get nx ny nz)
;;
