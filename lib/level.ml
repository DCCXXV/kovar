(*
  4 bytes  magic "KVR1"
  1 byte   version (cur 1)
  2 bytes  size (uint16 little-endian)
  then RLE runs covering size^3 voxels in (x outer, y, z inner) order:
  2 bytes count (uint16 LE), 1 byte kind
*)

let magic = "KVR1"
let version = 1
let max_run = 0xFFFF

let kind_to_byte = function
  | World.Empty -> 0
  | World.Wall -> 1
  | World.Push -> 2
  | World.Flip -> 3
  | World.Respawn -> 4
  | World.Death -> 5
  | World.Barrier -> 6
  | World.End -> 7
  | World.Solid -> 8
;;

let kind_of_byte = function
  | 0 -> World.Empty
  | 1 -> World.Wall
  | 2 -> World.Push
  | 3 -> World.Flip
  | 4 -> World.Respawn
  | 5 -> World.Death
  | 6 -> World.Barrier
  | 7 -> World.End
  | 8 -> World.Solid
  | b -> failwith (Printf.sprintf "level: unknown kind byte %d" b)
;;

let write_u16_le oc n =
  output_char oc (Char.chr (n land 0xFF));
  output_char oc (Char.chr ((n lsr 8) land 0xFF))
;;

let read_u16_le ic =
  let lo = input_byte ic in
  let hi = input_byte ic in
  lo lor (hi lsl 8)
;;

let save path =
  let oc = open_out_bin path in
  output_string oc magic;
  output_char oc (Char.chr version);
  write_u16_le oc World.size;
  let emit_run count kind =
    write_u16_le oc count;
    output_char oc (Char.chr (kind_to_byte kind))
  in
  let cur = ref None in
  let count = ref 0 in
  let flush () =
    match !cur with
    | None -> ()
    | Some k ->
      emit_run !count k;
      cur := None;
      count := 0
  in
  for x = 0 to World.size - 1 do
    for y = 0 to World.size - 1 do
      for z = 0 to World.size - 1 do
        let b = World.get x y z in
        match !cur with
        | Some k when k = b && !count < max_run -> incr count
        | _ ->
          flush ();
          cur := Some b;
          count := 1
      done
    done
  done;
  flush ();
  close_out oc
;;

let load path =
  let ic = open_in_bin path in
  let fail msg =
    close_in ic;
    failwith msg
  in
  let buf = Bytes.create 4 in
  really_input ic buf 0 4;
  if Bytes.to_string buf <> magic then fail "level: bad magic";
  let v = input_byte ic in
  if v <> version then fail (Printf.sprintf "level: unsupported version %d" v);
  let n = read_u16_le ic in
  if n > World.size
  then fail (Printf.sprintf "level: file size %d exceeds world size %d" n World.size);
  (* center smaller saves in x/z; y stays grounded at 0 *)
  let ox = (World.size - n) / 2 in
  let oz = (World.size - n) / 2 in
  let file_volume = n * n * n in
  let written = ref 0 in
  (try
     while !written < file_volume do
       let count = read_u16_le ic in
       let kind = kind_of_byte (input_byte ic) in
       if !written + count > file_volume then fail "level: run overflows volume";
       for i = 0 to count - 1 do
         let p = !written + i in
         let fz = p mod n in
         let fy = p / n mod n in
         let fx = p / (n * n) in
         let wx = fx + ox
         and wy = fy
         and wz = fz + oz in
         if World.in_bounds wx wy wz then World.set wx wy wz kind
       done;
       written := !written + count
     done
   with
   | End_of_file -> fail "level: truncated file");
  close_in ic
;;
