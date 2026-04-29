let create () =
  Raylib.Camera3D.create
    (Raylib.Vector3.create (-2.) 0. (-2.))
    (Raylib.Vector3.create 0. 0. 0.)
    (Raylib.Vector3.create 0. 1. 0.)
    85.
    Raylib.CameraProjection.Perspective
;;

let update camera =
  Raylib.update_camera (Utils.( !& ) camera) Raylib.CameraMode.First_person
;;
