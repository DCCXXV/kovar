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
