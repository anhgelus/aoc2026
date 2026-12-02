open Aoc2026.Day2

let () =
  if dist 'r' 'o' != 1 then failwith "invalid distance for r to o";
  if dist 'r' 'r' != 6 then failwith "invalid distance for r to r"

let exemples_one =
  [ ("obbvb", 16); ("roygbv", 11); ("vbgyor", 30); ("vvvvvv", 35) ]

let exemples_two =
  [
    ("rybryb", 32);
    ("vrvbvg", 33);
    ("groovyyoyo", 55);
    ("roygbvroygbvroygbv", 103);
  ]

let () =
  List.iter
    (fun (v, res) ->
      let r = part_one v in
      if r != res then
        failwith @@ "invalid value " ^ string_of_int r ^ " for " ^ v)
    exemples_one;
  List.iter
    (fun (v, res) ->
      let r = part_two v in
      if r != res then
        failwith @@ "invalid value " ^ string_of_int r ^ " for " ^ v)
    exemples_two
